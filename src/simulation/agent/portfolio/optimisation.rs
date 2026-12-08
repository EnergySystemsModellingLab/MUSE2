//! The optimisation problem solved to select assets.
use crate::asset::{AssetCapacity, AssetRef};
use crate::commodity::Commodity;
use crate::model::Model;
use crate::optimisation::{ModelError, Variable, apply_highs_options_from_toml, solve_optimal};
use crate::process::ProcessID;
use crate::simulation::ActivityMap;
use crate::simulation::agent::DemandMap;
use crate::simulation::prices::Prices;
use crate::time_slice::{TimeSliceID, TimeSliceInfo};
use crate::units::{Activity, Capacity};
use anyhow::{Context, Result};
use highs::{RowProblem as Problem, Sense};
use indexmap::IndexMap;
use itertools::{Itertools, chain};
use std::collections::HashMap;

use super::constraints::{
    add_activity_constraints, add_demand_constraints, add_total_capacity_constraints,
    add_utilisation_peak_constraints,
};
use crate::simulation::agent::costs::annual_fixed_cost;

/// Tolerance when converting a capacity limit to a whole number of tranches
const TRANCHE_LIMIT_TOLERANCE: f64 = 1e-6;

/// Map containing optimisation results and coefficients
pub struct ResultsMap {
    /// Capacities
    pub capacities: IndexMap<AssetRef, AssetCapacity>,
    /// Activity variables in each time slice
    pub activities: ActivityMap,
}

/// A capacity decision variable for an asset
#[derive(Clone, Copy)]
pub struct CapacityVar {
    /// The decision variable
    pub var: Variable,
    /// The tranche size, if the variable is an integer counting tranches.
    ///
    /// Otherwise the variable is continuous and holds the absolute capacity.
    pub tranche_size: Option<Capacity>,
}

impl CapacityVar {
    /// The capacity represented by one unit of the variable
    pub fn scale(&self) -> f64 {
        self.tranche_size.map_or(1.0, |size| size.value())
    }
}

/// Adds capacity variables to the problem, one per asset.
///
/// The variable for a continuous asset represents its absolute capacity. For an asset with
/// discrete capacity it is an integer variable counting tranches. In both cases the cost coefficient
/// is the asset's annual fixed cost for the capacity represented by one unit of the variable.
/// Bounds are `0..=upper`, where `upper` is:
/// - for candidates (at most one per process), the process addition limit, if any (otherwise
///   unbounded), rounded down to a whole number of tranches if discrete
/// - for existing assets, their total capacity, including any mothballed capacity (they can be
///   reduced, but not increased)
///
/// Committed assets have their capacity fixed at their active capacity. Variables are added for
/// committed assets first, then for selectable assets.
fn add_capacity_vars(
    problem: &mut Problem,
    committed: &[AssetRef],
    selectable: &[AssetRef],
    addition_limits: &HashMap<ProcessID, Capacity>,
) -> IndexMap<AssetRef, CapacityVar> {
    assert!(problem.num_cols() > 0); // must come after activity variables
    let mut vars = IndexMap::new();
    for asset in committed {
        let cost = annual_fixed_cost(asset).value();
        // For committed assets, only consider non-mothballed (active) capacity
        let capacity = asset.active_capacity().value();
        let var = problem.add_column(cost, capacity..=capacity);
        vars.insert(
            asset.clone(),
            CapacityVar {
                var,
                tranche_size: None,
            },
        );
    }
    for asset in selectable {
        let cost = annual_fixed_cost(asset).value();
        let capacity_var = match asset.capacity() {
            AssetCapacity::Discrete {
                num_tranches,
                tranche_size,
            } if tranche_size > Capacity(0.0) => {
                let scale = tranche_size.value();
                let max_tranches = if asset.is_candidate() {
                    addition_limits.get(asset.process_id()).map(|limit| {
                        (limit.value() / scale + TRANCHE_LIMIT_TOLERANCE)
                            .floor()
                            .max(0.0)
                    })
                } else {
                    // We allow non-committed existing assets to be de-mothballed, so use all
                    // tranches
                    Some(f64::from(num_tranches))
                };
                let var = match max_tranches {
                    Some(max) => problem.add_integer_column(cost * scale, 0.0..=max),
                    None => problem.add_integer_column(cost * scale, 0.0..),
                };
                CapacityVar {
                    var,
                    tranche_size: Some(tranche_size),
                }
            }
            _ => {
                let var = if asset.is_candidate() {
                    match addition_limits.get(asset.process_id()) {
                        Some(limit) => problem.add_column(cost, 0.0..=limit.value()),
                        None => problem.add_column(cost, 0.0..),
                    }
                } else {
                    // We allow non-committed existing assets to be de-mothballed, so use the whole
                    // capacity
                    let capacity = asset.total_capacity().value();
                    problem.add_column(cost, 0.0..=capacity)
                };
                CapacityVar {
                    var,
                    tranche_size: None,
                }
            }
        };
        vars.insert(asset.clone(), capacity_var);
    }
    vars
}

/// Adds activity variables to the problem, one per time slice.
///
/// The cost coefficient of each variable is the asset's operating cost (variable operating cost,
/// levies and flow costs) plus the cost of its inputs at market prices.
///
/// Returns a map from (asset, time slice) to the corresponding decision variable.
fn add_activity_vars(
    problem: &mut Problem,
    assets: &[AssetRef],
    time_slice_info: &TimeSliceInfo,
    prices: &Prices,
    year: u32,
) -> IndexMap<(AssetRef, TimeSliceID), Variable> {
    assert_eq!(problem.num_cols(), 0); // must come first
    let mut activity_vars = IndexMap::new();
    for asset in assets {
        for time_slice in time_slice_info.iter_ids() {
            let cost = asset.get_operating_cost(year, time_slice)
                + asset.get_input_cost_from_prices(&prices.market, time_slice);
            let var = problem.add_column(cost.value(), 0.0..);
            activity_vars.insert((asset.clone(), time_slice.clone()), var);
        }
    }
    activity_vars
}

/// Adds constraints to the problem.
#[allow(clippy::too_many_arguments)]
fn add_constraints(
    problem: &mut Problem,
    model: &Model,
    assets: &[AssetRef],
    commodity: &Commodity,
    activity_vars: &IndexMap<(AssetRef, TimeSliceID), Variable>,
    capacity_vars: &IndexMap<AssetRef, CapacityVar>,
    total_limits: &HashMap<ProcessID, Capacity>,
    demand: &DemandMap,
) {
    add_total_capacity_constraints(problem, assets, capacity_vars, total_limits);
    add_activity_constraints(
        problem,
        assets,
        activity_vars,
        capacity_vars,
        &model.time_slice_info,
    );
    add_utilisation_peak_constraints(problem, model, assets, activity_vars);
    add_demand_constraints(
        problem,
        assets,
        commodity,
        &model.time_slice_info,
        demand,
        activity_vars,
    );
    // TODO: equal utilisation constraints do not work with flexible capacities
    // add_equal_utilisation_constraints(problem, activity_vars, &model.time_slice_info, assets);
}

/// Performs optimisation for the given assets, given the prices and demand.
///
/// Committed assets have fixed capacity, whereas the capacities of `selectable` assets are chosen
/// by the optimisation.
#[allow(clippy::too_many_arguments)]
pub fn perform_optimisation(
    model: &Model,
    committed: &[AssetRef],
    selectable: &[AssetRef],
    commodity: &Commodity,
    prices: &Prices,
    year: u32,
    addition_limits: &HashMap<ProcessID, Capacity>,
    total_limits: &HashMap<ProcessID, Capacity>,
    demand: &DemandMap,
) -> Result<ResultsMap> {
    // Create problem
    let assets = chain(committed, selectable).cloned().collect_vec();
    let assets = &assets;
    let mut problem = Problem::default();
    let activity_vars =
        add_activity_vars(&mut problem, assets, &model.time_slice_info, prices, year);
    let capacity_vars = add_capacity_vars(&mut problem, committed, selectable, addition_limits); // must come after activity vars

    // Add constraints
    add_constraints(
        &mut problem,
        model,
        assets,
        commodity,
        &activity_vars,
        &capacity_vars,
        total_limits,
        demand,
    );

    // Solve model
    let mut highs_model = problem.optimise(Sense::Minimise);
    apply_highs_options_from_toml(&mut highs_model, &model.parameters.highs.appraisal_options)
        .context("Failed to apply custom HiGHS options to appraisal optimisation")?;
    // Enforce single-threaded solving: when appraisals run in parallel via Rayon each HiGHS
    // instance must not spawn additional worker threads. Setting `parallel="off"` disables
    // HiGHS's concurrent simplex strategy without touching the global thread-pool scheduler
    // (setting `threads=N` would fail if the scheduler was already initialised on this thread
    // by a previous solve with a different count).
    highs_model.set_option("parallel", "off");
    let solution = solve_optimal(highs_model)
        .map_err(ModelError::into_anyhow)?
        .get_solution();

    // Extract asset activities and capacities. Columns are in the order they were added to the
    // problem: activity variables, then capacity variables.
    let solution_values = solution.columns();
    let (activity_values, remaining_values) = solution_values.split_at(activity_vars.len());
    let capacity_values = &remaining_values[..capacity_vars.len()];

    let activities: ActivityMap = activity_vars
        .keys()
        .zip(activity_values)
        .map(|(key, &value)| (key.clone(), Activity::new(value)))
        .collect();
    let capacities: IndexMap<_, _> = capacity_vars
        .keys()
        .zip(capacity_values)
        .map(|(asset, &value)| {
            // Solver noise can give tiny negative values
            let value = value.max(0.0);
            let capacity = match capacity_vars[asset].tranche_size {
                // Integer variables are only integral to within the solver's tolerance
                #[allow(clippy::cast_sign_loss, clippy::cast_possible_truncation)]
                Some(tranche_size) => AssetCapacity::discrete(value.round() as u32, tranche_size),
                None => AssetCapacity::continuous(Capacity::new(value)),
            };
            (asset.clone(), capacity)
        })
        .collect();

    Ok(ResultsMap {
        capacities,
        activities,
    })
}
