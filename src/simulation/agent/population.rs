//! The population agent algorithm.
//!
//! Each option is appraised once against the full demand profile. Feasible options are then
//! selected in merit order, scaling their fitted profiles to the remaining demand.
mod constraints;
mod metrics;
mod optimisation;
mod output;

use crate::agent::{Agent, AgentID};
use crate::asset::{Asset, AssetCapacity, AssetRef};
use crate::commodity::{Commodity, CommodityID};
use crate::model::Model;
use crate::output::DebugDataWriter;
use crate::process::{Process, ProcessID};
use crate::region::RegionID;
use crate::simulation::ActivityMap;
use crate::simulation::PriceMap;
use crate::simulation::agent::{
    AllDemandMap, AssetOptions, DemandMap, Selection, add_own_demand, get_agent_markets,
    get_demand_portion_for_market, get_market_asset_options, ignore_surplus,
    update_demand_with_inputs,
};
use crate::simulation::prices::Prices;
use crate::units::{Activity, Capacity, Dimensionless, Flow};
use anyhow::{Result, anyhow};
use indexmap::IndexSet;
use itertools::{Itertools, chain};
use log::debug;
use metrics::{AppraisalOutput, count_equal_and_best_appraisal_outputs, sort_appraisal_outputs};
use optimisation::perform_optimisation;
use output::write_debug_info;
use rayon::prelude::*;
use std::collections::HashMap;
use std::sync::Arc;

/// Run the population algorithm for an agent in a region, for all the markets it is responsible
/// for.
///
/// The agent's markets are solved in turn. In each market, the agent meets its share of the
/// external demand plus its own net demand, which is updated with the inputs of the assets
/// selected for each market in turn.
///
/// # Arguments
///
/// * `model` - The model
/// * `agent` - The agent selecting assets
/// * `region_id` - The region
/// * `year` - Current milestone year
/// * `demand` - External demand profiles, of which the agent meets its portion
/// * `own_demand` - Net demand from the agent's own assets, which the agent meets in full
/// * `assets` - Assets available to agents
/// * `prices` - Market prices used to calculate input costs
/// * `excluded_processes` - Processes which must not be selected
/// * `debug_writer` - Optional debug writer
///
/// # Returns
///
/// The assets selected by the agent along with their activities, or an error.
#[allow(clippy::too_many_arguments)]
pub fn run_agent(
    model: &Model,
    agent: &Agent,
    region_id: &RegionID,
    year: u32,
    demand: &AllDemandMap,
    own_demand: &AllDemandMap,
    assets: &[AssetRef],
    prices: &Prices,
    excluded_processes: &IndexSet<ProcessID>,
    mut debug_writer: Option<&mut DebugDataWriter>,
) -> Result<Selection> {
    let mut own_demand = own_demand.clone();
    let mut agent_selection = Selection::default();
    for (commodity_id, commodity_portion) in get_agent_markets(model, agent, region_id, year) {
        debug!(
            "Running agent '{}' in market '{commodity_id}|{region_id}'",
            agent.id
        );
        let commodity = &model.commodities[&commodity_id];
        let mut market_demand = get_demand_portion_for_market(
            &model.time_slice_info,
            demand,
            commodity,
            region_id,
            commodity_portion,
        );
        add_own_demand(&mut market_demand, &own_demand, commodity, region_id);
        ignore_surplus(&mut market_demand);
        let options = get_market_asset_options(
            model,
            agent,
            commodity,
            region_id,
            year,
            assets,
            excluded_processes,
        );
        let selection = run_market(
            model,
            agent,
            commodity,
            region_id,
            &market_demand,
            &options,
            prices,
            year,
            debug_writer.as_deref_mut(),
        )?;
        update_demand_with_inputs(&mut own_demand, &selection.flow_map(), &selection.assets);
        agent_selection.extend(selection);
    }

    Ok(agent_selection)
}

/// Run the population algorithm for an agent to meet its share of demand for a commodity.
///
/// Existing assets and candidates are merit-ordered together to meet demand.
///
/// # Arguments
///
/// * `model` - The model
/// * `agent` - The agent selecting assets
/// * `commodity` - The commodity for which demand must be met
/// * `region_id` - The region
/// * `demand` - The agent's share of demand for the commodity in the region
/// * `options` - Existing assets, processes and capacity limits available to the agent
/// * `prices` - Market prices used to calculate input costs
/// * `year` - Current milestone year
/// * `debug_writer` - Optional debug writer
///
/// # Returns
///
/// The selected assets and their activities, or an error if demand cannot be met.
#[allow(clippy::too_many_arguments)]
fn run_market(
    model: &Model,
    agent: &Agent,
    commodity: &Commodity,
    region_id: &RegionID,
    demand: &DemandMap,
    options: &AssetOptions,
    prices: &Prices,
    year: u32,
    debug_writer: Option<&mut DebugDataWriter>,
) -> Result<Selection> {
    // Existing assets retain their current capacity as the maximum retention amount. All capacities
    // are continuous, as population agents cannot have discrete capacities (checked on input).
    let opt_assets = chain(
        options.existing.iter().cloned(),
        get_candidate_assets(&options.processes, region_id, year),
    )
    .collect::<Vec<_>>();

    select_best_assets(
        model,
        &opt_assets,
        options.addition_limits.clone(),
        options.total_limits.clone(),
        commodity,
        agent,
        region_id,
        prices,
        demand,
        year,
        debug_writer,
    )
}

/// Construct candidates with zero continuous capacity.
///
/// No demand-derived candidate capacity scale is needed because capacity is a free variable during
/// appraisal.
///
/// # Arguments
///
/// * `processes` - Processes available in the agent's search space
/// * `region_id` - The region in which the candidate is located
/// * `year` - The candidate's commission year
pub fn get_candidate_assets<'a>(
    processes: &'a [Arc<Process>],
    region_id: &'a RegionID,
    year: u32,
) -> impl Iterator<Item = AssetRef> + 'a {
    processes.iter().map(move |process| {
        let mut asset =
            Asset::new_candidate(process.clone(), region_id.clone(), Capacity(0.0), year).unwrap();
        asset.set_capacity(AssetCapacity::continuous(Capacity(0.0)));
        asset.into()
    })
}

/// Select existing and candidate assets in merit order.
///
/// Every option is appraised once against the original demand profile. Since a feasible appraisal
/// reproduces that profile exactly, selecting a fraction of its capacity supplies the same fraction
/// of every demand selection; the remaining demand therefore retains the original shape.
///
/// Existing assets and candidates compete together. Candidate additions are bounded by addition
/// and total limits; existing retention is bounded by the asset's capacity and total limits.
///
/// # Returns
///
/// The assets needed to meet demand, along with their selected activities. Returns an error if the
/// available profiles and limits cannot meet demand.
#[allow(clippy::too_many_arguments)]
pub fn select_best_assets(
    model: &Model,
    opt_assets: &[AssetRef],
    agent_addition_limits: HashMap<ProcessID, Capacity>,
    agent_total_limits: HashMap<ProcessID, Capacity>,
    commodity: &Commodity,
    agent: &Agent,
    region_id: &RegionID,
    prices: &Prices,
    demand: &DemandMap,
    year: u32,
    debug_writer: Option<&mut DebugDataWriter>,
) -> Result<Selection> {
    let tolerance = model.parameters.remaining_demand_absolute_tolerance;
    let mut remaining_demand = demand.clone();
    let mut selected = Vec::new();
    let mut activities = ActivityMap::new();

    // With no material demand, there is no profile to appraise and no existing asset or candidate
    // needs to be retained or built.
    if !is_any_remaining_demand(&remaining_demand, tolerance) {
        return Ok(Selection::default());
    }

    // Appraise each option against the same full profile exactly once. Candidates include
    // annualised capital costs.
    let mut option_appraisals =
        appraise_assets(model, opt_assets, commodity, &prices.market, demand, year)?;
    if let Some(writer) = debug_writer {
        // Write the complete appraisal set once rather than repeating it after each selection.
        let run_description = format!("{} {} {}", commodity.id, region_id, agent.id);
        write_debug_info(
            writer,
            year,
            &run_description,
            &option_appraisals,
            demand,
            commodity.time_slice_level,
        )?;
    }

    sort_appraisal_outputs(&mut option_appraisals);
    log_on_equal_appraisal_outputs(&option_appraisals, &agent.id, &commodity.id, region_id);

    // Limits are applied to selected capacity, not to the full-demand capacity used for appraisal.
    let mut addition_limits = agent_addition_limits;
    let mut total_limits = agent_total_limits;
    for appraisal in option_appraisals {
        if !is_any_remaining_demand(&remaining_demand, tolerance) {
            break;
        }

        // Scale the capacity needed for the full profile to the remaining demand
        let requested_capacity =
            appraisal.capacity * remaining_demand_fraction(demand, &remaining_demand);
        let selected_capacity = selectable_capacity(
            &appraisal.asset,
            requested_capacity,
            &total_limits,
            &addition_limits,
        );

        if selected_capacity <= Capacity(0.0) {
            continue;
        }

        let new_asset = select_asset(&appraisal.asset, selected_capacity, agent);
        selected.push((appraisal.asset.clone(), new_asset));
        // The fitted profile is linear in capacity, so use the selected capacity to update both
        // activities and every selection of the remaining demand map.
        apply_appraisal(
            &appraisal,
            selected_capacity,
            demand,
            &mut remaining_demand,
            &mut activities,
        );

        subtract_capacity_limit(
            appraisal.asset.process_id(),
            selected_capacity,
            &mut total_limits,
        );
        if appraisal.asset.is_candidate() {
            subtract_capacity_limit(
                appraisal.asset.process_id(),
                selected_capacity,
                &mut addition_limits,
            );
        }
        debug!(
            "Selected {} asset '{}' (capacity: {selected_capacity})",
            appraisal.asset.state(),
            appraisal.asset.process_id()
        );
    }

    if is_any_remaining_demand(&remaining_demand, tolerance) {
        return Err(no_options_error(
            !opt_assets.is_empty(),
            agent,
            commodity,
            region_id,
            year,
        ));
    }

    Ok(Selection::from_optimisation(selected, &activities))
}

/// The largest capacity of `asset` that can be selected without exceeding `requested`, the asset's
/// own capacity (for existing assets) or any remaining limit.
fn selectable_capacity(
    asset: &AssetRef,
    requested: Capacity,
    total_limits: &HashMap<ProcessID, Capacity>,
    addition_limits: &HashMap<ProcessID, Capacity>,
) -> Capacity {
    let mut limit = requested;
    if !asset.is_candidate() {
        // Existing assets may be retained or mothballed, but never expanded.
        limit = limit.min(asset.total_capacity());
    }
    if let Some(total_limit) = total_limits.get(asset.process_id()) {
        limit = limit.min(*total_limit);
    }
    if asset.is_candidate()
        && let Some(addition_limit) = addition_limits.get(asset.process_id())
    {
        limit = limit.min(*addition_limit);
    }
    limit
}

/// Appraise each asset once against the full demand profile.
///
/// Assets that cannot reproduce the profile, or that require no capacity, are omitted (see
/// [`perform_optimisation`]).
fn appraise_assets(
    model: &Model,
    assets: &[AssetRef],
    commodity: &Commodity,
    market_prices: &PriceMap,
    demand: &DemandMap,
    year: u32,
) -> Result<Vec<AppraisalOutput>> {
    // Appraisals are independent and can run in parallel. Infeasible profiles are expected and
    // omitted; configuration and other solver errors propagate.
    let results = assets
        .par_iter()
        .map(|asset| -> Result<Option<AppraisalOutput>> {
            let Some(results) =
                perform_optimisation(model, asset, commodity, market_prices, year, demand)?
            else {
                return Ok(None);
            };
            Ok(Some(AppraisalOutput::new(
                asset.clone(),
                results.capacity,
                &results.activity,
                results.metric,
            )))
        })
        .collect::<Result<Vec<_>>>()?;
    Ok(results.into_iter().flatten().collect())
}

/// Create the asset to be selected for `capacity`, ready to be retained or commissioned.
fn select_asset(asset: &AssetRef, capacity: Capacity, agent: &Agent) -> AssetRef {
    // Retained commissioned assets are unmothballed before reducing their capacity. Candidates are
    // marked ready for investment before their selected capacity is assigned.
    let mut selected_asset = asset.clone().with_no_mothballed_capacity();
    let inner = selected_asset.make_mut();
    if inner.is_candidate() {
        inner.select_candidate_for_investment(agent.id.clone());
    }
    inner.set_capacity(AssetCapacity::continuous(capacity));
    selected_asset
}

/// Add the activity for `capacity` of an appraised asset and subtract its supply from the
/// remaining demand.
fn apply_appraisal(
    appraisal: &AppraisalOutput,
    capacity: Capacity,
    original_demand: &DemandMap,
    remaining_demand: &mut DemandMap,
    activities: &mut ActivityMap,
) {
    if capacity <= Capacity(0.0) {
        return;
    }
    // The appraisal matches original demand at `appraisal.capacity`; scaling capacity scales its
    // activity and supply profile by the same factor.
    let fraction = Dimensionless((capacity / appraisal.capacity).value());
    for (time_slice, activity_per_capacity) in &appraisal.activity_per_capacity {
        *activities
            .entry((appraisal.asset.clone(), time_slice.clone()))
            .or_insert(Activity(0.0)) += *activity_per_capacity * capacity;
    }
    for (selection, original_flow) in original_demand {
        let flow = (remaining_demand[selection] - *original_flow * fraction).max(Flow(0.0));
        remaining_demand.insert(selection.clone(), flow);
    }
}

/// Calculate the residual demand as a fraction of the original profile.
///
/// Every selected option supplies a scalar multiple of the original profile, so the ratio of
/// total flows is also the ratio for each time-slice selection.
fn remaining_demand_fraction(original: &DemandMap, remaining: &DemandMap) -> Dimensionless {
    let original_total: Flow = original.values().copied().sum();
    if original_total <= Flow(0.0) {
        return Dimensionless(0.0);
    }
    let remaining_total: Flow = remaining.values().copied().sum();
    (remaining_total / original_total).min(Dimensionless(1.0))
}

/// Reduce a process limit by selected capacity, if that process has a configured limit.
fn subtract_capacity_limit(
    process_id: &ProcessID,
    capacity: Capacity,
    limits: &mut HashMap<ProcessID, Capacity>,
) {
    if let Some(limit) = limits.get_mut(process_id) {
        *limit = (*limit - capacity).max(Capacity(0.0));
    }
}

/// Check whether any demand selection remains above the model's absolute tolerance.
fn is_any_remaining_demand(demand: &DemandMap, absolute_tolerance: Flow) -> bool {
    demand.values().any(|flow| *flow > absolute_tolerance)
}

/// Log when multiple options share the same best metric and fallback ordering.
fn log_on_equal_appraisal_outputs(
    outputs: &[AppraisalOutput],
    agent_id: &AgentID,
    commodity_id: &CommodityID,
    region_id: &RegionID,
) {
    let num_identical = count_equal_and_best_appraisal_outputs(outputs);
    if num_identical == 0 {
        return;
    }

    let asset_details = outputs[..=num_identical]
        .iter()
        .map(|output| {
            let asset = &output.asset;
            format!(
                "Process ID: '{}' (State: {}{}, Commission year: {})",
                asset.process_id(),
                asset.state(),
                asset.id().map_or_default(|id| format!(", Asset ID: {id}")),
                asset.commission_year()
            )
        })
        .join(", ");
    debug!(
        "Found equally good appraisals for Agent ID: {agent_id}, Commodity: '{commodity_id}', \
        Region: {region_id}. Options: [{asset_details}]. Selecting first option.",
    );
}

/// Create the error returned when available options and limits cannot meet demand.
fn no_options_error(
    has_options: bool,
    agent: &Agent,
    commodity: &Commodity,
    region_id: &RegionID,
    year: u32,
) -> anyhow::Error {
    if has_options {
        anyhow!(
            "Failed to meet demand for commodity '{}' in region '{region_id}' with provided \
            investment options. This may be due to overly restrictive process investment \
            constraints.",
            commodity.id
        )
    } else {
        anyhow!(
            "Agent '{}' cannot meet its demand for commodity '{}' in region '{region_id}' in \
            year {year} with its existing assets",
            agent.id,
            commodity.id
        )
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::agent::AgentID;
    use crate::commodity::CommodityID;
    use crate::fixture::build_patched_simple_tempdir;
    use crate::fixture::process;
    use crate::input::load_model;
    use crate::simulation::agent::AssetOptions;
    use crate::simulation::prices::Prices;
    use crate::units::Activity;
    use float_cmp::assert_approx_eq;
    use rstest::rstest;

    #[rstest]
    fn candidate_assets_have_zero_continuous_capacity(process: Process) {
        let candidates = get_candidate_assets(&[Arc::new(process)], &RegionID::from("GBR"), 2020)
            .collect::<Vec<_>>();

        assert_eq!(candidates.len(), 1);
        assert_eq!(
            candidates[0].capacity(),
            AssetCapacity::continuous(Capacity(0.0))
        );
    }

    #[test]
    fn run_agent_supplies_the_full_demand_profile() {
        let model_dir = build_patched_simple_tempdir(Vec::new());
        let model = load_model(model_dir.path()).unwrap();
        let year = model.base_year();
        let agent = &model.agents[&AgentID::from("A0_RES")];
        let commodity = &model.commodities[&CommodityID::from("RSHEAT")];
        let region_id = RegionID::from("GBR");
        let process = agent
            .iter_search_space(&region_id, &commodity.id, year)
            .next()
            .unwrap()
            .clone();
        let candidate = get_candidate_assets(std::slice::from_ref(&process), &region_id, year)
            .next()
            .unwrap();
        let flow_coefficient = candidate.get_flow(&commodity.id).unwrap().coeff;
        let demand: DemandMap = model
            .time_slice_info
            .iter_selections_at_level(commodity.time_slice_level)
            .map(|selection| {
                let maximum_activity = *candidate
                    .get_activity_per_capacity_limits_for_selection(&selection)
                    .end();
                (
                    selection,
                    maximum_activity * Capacity(1.0) * flow_coefficient,
                )
            })
            .collect();
        let options = AssetOptions {
            processes: vec![process],
            ..AssetOptions::default()
        };
        let selection = run_market(
            &model,
            agent,
            commodity,
            &region_id,
            &demand,
            &options,
            &Prices::default(),
            year,
            None,
        )
        .unwrap();

        assert_eq!(selection.assets.len(), 1);
        let selected_asset = &selection.assets[0];
        for (time_selection, required_flow) in &demand {
            let supplied_flow: Flow = time_selection
                .iter(&model.time_slice_info)
                .map(|(time_slice, _)| {
                    selection
                        .activity
                        .get(&(selected_asset.clone(), time_slice.clone()))
                        .copied()
                        .unwrap_or(Activity(0.0))
                        * flow_coefficient
                })
                .sum();
            assert_approx_eq!(f64, supplied_flow.value(), required_flow.value());
        }
    }
}
