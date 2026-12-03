//! The optimisation problem solved to select assets.
use crate::asset::AssetRef;
use crate::commodity::Commodity;
use crate::model::Model;
use crate::optimisation::{ModelError, apply_highs_options_from_toml, solve_optimal};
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
use super::costs::annual_fixed_cost;

/// A decision variable in the optimisation
///
/// This alias represents a column created in the `highs` solver. Callers rely on the order
/// in which columns are added to the problem when extracting solution values.
pub type Variable = highs::Col;

/// Map containing optimisation results and coefficients
pub struct ResultsMap {
    /// Capacities
    pub capacities: IndexMap<AssetRef, Capacity>,
    /// Activity variables in each time slice
    pub activities: ActivityMap,
}

/// Adds capacity variables to the problem, one per asset.
///
/// Each variable is continuous and represents the asset's absolute capacity, with a cost
/// coefficient equal to the asset's annual fixed cost. Bounds are `0..=upper`, where `upper` is:
/// - for candidates (at most one per process), the process addition limit, if any (otherwise
///   unbounded)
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
) -> IndexMap<AssetRef, Variable> {
    assert!(problem.num_cols() > 0); // must come after activity variables
    let mut vars = IndexMap::new();
    for asset in committed {
        let cost = annual_fixed_cost(asset).value();
        // For committed assets, only consider non-mothballed (active) capacity
        let capacity = asset.active_capacity().value();
        vars.insert(asset.clone(), problem.add_column(cost, capacity..=capacity));
    }
    for asset in selectable {
        let cost = annual_fixed_cost(asset).value();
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
        vars.insert(asset.clone(), var);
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
    capacity_vars: &IndexMap<AssetRef, Variable>,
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
        .map(|(asset, &value)| (asset.clone(), Capacity::new(value)))
        .collect();

    Ok(ResultsMap {
        capacities,
        activities,
    })
}
