//! The portfolio agent algorithm.
//!
//! Rather than selecting assets one at a time, a single optimisation chooses the capacities of all
//! existing and candidate assets at once so as to meet demand at least cost.
use crate::agent::Agent;
use crate::asset::{Asset, AssetCapacity, AssetRef};
use crate::commodity::Commodity;
use crate::model::Model;
use crate::output::DebugDataWriter;
use crate::process::{Process, ProcessID};
use crate::region::RegionID;
use crate::simulation::agent::{
    AllDemandMap, AllFlowMap, AssetOptions, DemandMap, Selection, add_own_demand,
    get_agent_markets, get_demand_portion_for_market, get_market_asset_options,
    subtract_retained_flows, update_demand_with_inputs,
};
use crate::simulation::prices::Prices;
use crate::units::Capacity;
use anyhow::{Context, Result, ensure};
use indexmap::IndexSet;
use itertools::chain;
use log::debug;
use std::sync::Arc;

mod constraints;
mod optimisation;
mod output;
use optimisation::perform_optimisation;
use output::write_debug_info;

/// Run the portfolio algorithm for an agent in a region, for all the markets it is responsible
/// for.
///
/// The agent's markets are solved in turn. In each market, the agent meets its share of the
/// external demand, plus all of the demand arising from the inputs of assets it selected for the
/// markets before, adjusted by the net flows of any of its assets retained from the first pass of
/// the circularity algorithm.
///
/// # Arguments
///
/// * `model` - The model
/// * `agent` - The agent selecting assets
/// * `region_id` - The region
/// * `year` - Current milestone year
/// * `demand` - External demand profiles, of which the agent meets its portion
/// * `retained_flows` - Net flows of the agent's assets retained from the first pass of the
///   circularity algorithm, which the agent's demand is adjusted by
/// * `assets` - Assets available to agents
/// * `prices` - Commodity prices from the previous ironing-out iteration or seed dispatch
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
    retained_flows: &AllFlowMap,
    assets: &[AssetRef],
    prices: &Prices,
    excluded_processes: &IndexSet<ProcessID>,
    mut debug_writer: Option<&mut DebugDataWriter>,
) -> Result<Selection> {
    let mut own_demand = AllDemandMap::new();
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
        subtract_retained_flows(&mut market_demand, retained_flows, commodity, region_id);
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

/// Run the portfolio algorithm for an agent to meet its share of demand for a commodity in a
/// region.
///
/// Existing assets of the agent which produce the commodity and one candidate for each available
/// process are considered together in a single optimisation.
///
/// # Arguments
///
/// * `model` - The model
/// * `agent` - The agent selecting assets
/// * `commodity` - The commodity for which demand must be met
/// * `region_id` - The region
/// * `demand` - The agent's share of demand for the commodity in the region
/// * `options` - Existing assets, processes and capacity limits available to the agent
/// * `prices` - Commodity prices from the previous ironing-out iteration or seed dispatch
/// * `year` - Current milestone year
/// * `debug_writer` - Optional debug writer
///
/// # Returns
///
/// The assets selected (including retained commissioned assets) along with their activities from
/// the optimisation, or an error. An error is also returned if demand cannot be met.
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
    writer: Option<&mut DebugDataWriter>,
) -> Result<Selection> {
    let assets = chain!(
        options.existing.iter().cloned(),
        get_candidate_assets(&options.processes, region_id, year),
    )
    .collect::<Vec<_>>();

    let agent_id = &agent.id;
    let commodity_id = &commodity.id;

    // With no assets there is nothing to optimise (the LP would be empty)
    if assets.is_empty() {
        let tolerance = model.parameters.remaining_demand_absolute_tolerance;
        ensure!(
            demand.values().all(|flow| *flow <= tolerance),
            "Agent '{agent_id}' cannot meet its demand for commodity '{commodity_id}' in region \
            '{region_id}' in year {year} with its existing assets"
        );
        return Ok(Selection::default());
    }

    // Perform optimisation
    let results = perform_optimisation(
        model,
        &assets,
        commodity,
        prices,
        year,
        &options.addition_limits,
        &options.total_limits,
        demand,
    )
    .with_context(|| {
        if options.processes.is_empty() {
            format!(
                "Agent '{agent_id}' cannot meet its demand for commodity '{commodity_id}' in \
                region '{region_id}' in year {year} with its existing assets"
            )
        } else {
            format!(
                "Portfolio optimisation failed for agent '{agent_id}', commodity \
                '{commodity_id}', region '{region_id}' in year {year}"
            )
        }
    })?;

    // Write optimisation results
    if let Some(writer) = writer {
        write_debug_info(
            writer,
            year,
            &format!("{commodity_id} {region_id} {agent_id}"),
            &results,
        )?;
    }

    // Assemble assets from optimisation result
    let mut selected = Vec::new();
    for asset in &assets {
        let capacity = results.capacities[asset];
        if capacity.is_zero() {
            continue; // existing assets left out here are mothballed by the pool
        }

        // Selected assets are unmothballed. This must happen before `set_capacity`.
        let mut selected_asset = asset.clone().with_no_mothballed_capacity();
        let inner = selected_asset.make_mut();
        if inner.is_candidate() {
            inner.select_candidate_for_investment(agent.id.clone());
        }
        inner.set_capacity(capacity);
        selected.push((asset.clone(), selected_asset));
    }

    Ok(Selection::from_optimisation(selected, &results.activities))
}

/// Get candidate assets which produce a particular commodity from the given processes.
///
/// Candidates have zero capacity, as the investment optimisation determines how much to build.
/// Capacity is discrete (in tranches of `tranche_size`) for processes with a defined
/// `tranche_size` and continuous otherwise.
fn get_candidate_assets<'a>(
    processes: &'a [Arc<Process>],
    region_id: &'a RegionID,
    year: u32,
) -> impl Iterator<Item = AssetRef> + 'a {
    processes.iter().map(move |process| {
        let asset = if let Some(tranche_size) = process.tranche_size {
            Asset::new_candidate(process.clone(), region_id.clone(), tranche_size, year).unwrap()
        } else {
            let mut asset =
                Asset::new_candidate(process.clone(), region_id.clone(), Capacity(0.0), year)
                    .unwrap();
            asset.set_capacity(AssetCapacity::continuous(Capacity(0.0)));
            asset
        };
        asset.into()
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::agent::AgentID;
    use crate::asset::AssetPool;
    use crate::commodity::CommodityID;
    use crate::fixture::build_patched_simple_tempdir;
    use crate::input::load_model;
    use crate::output::DataWriter;
    use crate::units::Flow;
    use tempfile::tempdir;

    /// Run the portfolio algorithm with only existing assets (no candidate processes) for the
    /// residential consumer in the simple example, with the given demand in each time slice.
    /// Returns the agent's existing assets alongside the result.
    fn run_existing(demand_per_time_slice: Flow) -> (Vec<AssetRef>, Result<Selection>) {
        let model_dir = build_patched_simple_tempdir(Vec::new());
        let model = load_model(model_dir.path()).unwrap();
        let year = model.base_year();
        let mut pool = AssetPool::new();
        pool.commission_new(year, &mut model.user_assets.clone());

        let agent = &model.agents[&AgentID::from("A0_RES")];
        let commodity = &model.commodities[&CommodityID::from("RSHEAT")];
        let region_id = RegionID::from("GBR");
        let existing = pool
            .iter()
            .filter(|asset| asset.agent_id() == Some(&agent.id))
            .cloned()
            .collect::<Vec<_>>();
        let options = AssetOptions {
            existing: existing.clone(),
            ..AssetOptions::default()
        };
        let demand = model
            .time_slice_info
            .iter_selections_at_level(commodity.time_slice_level)
            .map(|selection| (selection, demand_per_time_slice))
            .collect();

        let dir = tempdir().unwrap();
        let mut writer = DataWriter::create(dir.path(), dir.path(), false).unwrap();
        let result = run_market(
            &model,
            agent,
            commodity,
            &region_id,
            &demand,
            &options,
            &Prices::default(),
            year,
            writer.debug_writer(),
        );
        (existing, result)
    }

    #[test]
    fn run_agent_retains_existing_assets_to_meet_demand() {
        let (existing, result) = run_existing(Flow(1.0));
        let selection = result.unwrap();

        assert_ne!(existing.len(), 0);
        assert_ne!(selection.assets.len(), 0);
        for asset in &selection.assets {
            assert!(existing.iter().any(|existing| existing.id() == asset.id()));
            assert!(
                selection
                    .activity
                    .keys()
                    .any(|(activity_asset, _)| activity_asset == asset)
            );
        }
    }

    #[test]
    fn run_agent_errors_if_existing_assets_cannot_meet_demand() {
        let (_, result) = run_existing(Flow(1e12));
        let error = result.err().unwrap();
        assert_eq!(
            error.to_string(),
            "Agent 'A0_RES' cannot meet its demand for commodity 'RSHEAT' in region 'GBR' in \
            year 2020 with its existing assets"
        );
        assert!(error.chain().count() > 1);
    }
}
