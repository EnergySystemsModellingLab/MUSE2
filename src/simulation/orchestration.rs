//! Coordinates agent runs across markets and planning years.
use super::agent::run_agent;
use super::agent::{
    AllDemandMap, AllFlowMap, Selection, get_retained_flows, update_demand_with_external_inputs,
};
use crate::agent::{Agent, AgentID};
use crate::asset::AssetRef;
use crate::commodity::{CommodityID, CommodityMap};
use crate::graph::agents::{AgentRegion, AgentSet};
use crate::model::Model;
use crate::output::{DataWriter, DebugDataWriter};
use crate::process::ProcessID;
use crate::region::RegionID;
use crate::simulation::prices::Prices;
use crate::timeit::InvestmentTimer;
use crate::units::Dimensionless;
use anyhow::{Context, Result};
use context_manager;
use indexmap::IndexSet;
use itertools::Itertools;
use log::debug;
use rayon::prelude::*;
use std::collections::HashMap;
use std::sync::Mutex;

/// Runs agents for a given agent set, and passes through the shared context needed by
/// single-agent, cycle, or layered runs.
///
/// # Arguments
///
/// * `agent_set` – Agent set to run.
/// * `model` – Simulation model supplying parameters, processes, and dispatch.
/// * `year` – Planning year being solved.
/// * `demand` – Net demand profiles available to all markets before selection.
/// * `assets` – Assets available to agents in this agent set.
/// * `prices` – Commodity price assumptions to use when valuing investments.
/// * `debug_writer` – Optional debug writer, shared between agent sets run in parallel.
///
/// # Returns
///
/// The selected assets along with their activities from the agent runs.
#[allow(clippy::too_many_arguments)]
pub fn run_agent_set(
    agent_set: &AgentSet,
    model: &Model,
    year: u32,
    demand: &AllDemandMap,
    assets: &[AssetRef],
    prices: &Prices,
    debug_writer: Option<&Mutex<DebugDataWriter>>,
) -> Result<Selection> {
    match agent_set {
        AgentSet::Single((agent_id, region_id)) => run_agent_region(
            model,
            agent_id,
            region_id,
            year,
            demand,
            &AllFlowMap::new(),
            assets,
            prices,
            &IndexSet::new(),
            debug_writer,
        ),
        AgentSet::Cycle {
            agents,
            feedback_processes,
        } => {
            debug!(
                "Starting agent runs for cycle '{agent_set}' with feedback processes: [{}]",
                feedback_processes
                    .iter()
                    .map(|(process_id, region_id, agent_id)| {
                        format!("{process_id}|{region_id}|{agent_id}")
                    })
                    .join(", ")
            );
            run_cycle(
                model,
                agents,
                feedback_processes,
                year,
                demand,
                assets,
                prices,
                debug_writer,
            )
            .with_context(|| {
                format!(
                    "Investments failed for agent set {agent_set} with cyclical dependencies. \
                         Please note that the investment algorithm is currently experimental for \
                         models with circular dependencies and may not be able to find a solution \
                         in all cases."
                )
            })
        }
        AgentSet::Layer(agent_sets) => {
            debug!("Starting agent runs for layer '{agent_set}'");
            let selection = run_layer(
                agent_sets,
                model,
                year,
                demand,
                assets,
                prices,
                debug_writer,
            )?;
            debug!("Completed agent runs for layer '{agent_set}'");
            Ok(selection)
        }
    }
}

/// Runs each agent set in a layer. The agent sets are independent of one another, so they all see
/// the same demand and are run in parallel.
///
/// The results are combined in the order of `agent_sets`, regardless of the order in which the runs
/// finish, so that the selection (and hence the IDs of commissioned assets) is deterministic. For the
/// same reason, if more than one run fails, the error from the first in order is returned.
fn run_layer(
    agent_sets: &[AgentSet],
    model: &Model,
    year: u32,
    demand: &AllDemandMap,
    assets: &[AssetRef],
    prices: &Prices,
    debug_writer: Option<&Mutex<DebugDataWriter>>,
) -> Result<Selection> {
    // NB: Collecting into a `Vec<Result<_>>` rather than a `Result<Vec<_>>`, as the latter would
    // return whichever error happened to occur first
    let selections: Vec<Result<Selection>> = agent_sets
        .par_iter()
        .map(|agent_set| {
            run_agent_set(agent_set, model, year, demand, assets, prices, debug_writer)
        })
        .collect();

    let mut layer_selection = Selection::default();
    for selection in selections {
        layer_selection.extend(selection?);
    }
    Ok(layer_selection)
}

/// Run an agent for all the markets it is responsible for in a region in a given year.
///
/// How the agent handles its markets is up to its agent type. The agent meets its portion of the
/// external `demand`, adjusted by its `retained_flows` (see [`run_agent`]).
///
/// Returns the assets selected by the agent along with their activities.
#[allow(clippy::too_many_arguments)]
pub fn run_agent_region(
    model: &Model,
    agent_id: &AgentID,
    region_id: &RegionID,
    year: u32,
    demand: &AllDemandMap,
    retained_flows: &AllFlowMap,
    assets: &[AssetRef],
    prices: &Prices,
    excluded_processes: &IndexSet<ProcessID>,
    debug_writer: Option<&Mutex<DebugDataWriter>>,
) -> Result<Selection> {
    run_agent(
        model,
        &model.agents[agent_id],
        region_id,
        year,
        demand,
        retained_flows,
        assets,
        prices,
        excluded_processes,
        debug_writer,
    )
}

/// Iterates through a pre-ordered set of agents forming a cycle, running each agent for all of its
/// markets in turn.
///
/// `feedback_processes` identifies primary processes (given as process, region and owning agent) of
/// cycle agents which consume from an agent earlier in the solve order. Assets and activities for
/// these processes are retained from the first pass, then the remaining assets are selected in a
/// second pass that excludes those processes. After each agent, the flows of the selected assets
/// are used to update demand for subsequent agents.
#[allow(clippy::too_many_arguments, clippy::too_many_lines)]
pub fn run_cycle(
    model: &Model,
    agents: &[AgentRegion],
    feedback_processes: &IndexSet<(ProcessID, RegionID, AgentID)>,
    year: u32,
    demand: &AllDemandMap,
    assets: &[AssetRef],
    prices: &Prices,
    debug_writer: Option<&Mutex<DebugDataWriter>>,
) -> Result<Selection> {
    let is_feedback_asset = |asset: &AssetRef| {
        feedback_processes.contains(&(
            asset.process_id().clone(),
            asset.region_id().clone(),
            asset
                .agent_id()
                .expect("Assets must come from the commissioned or ready asset pool")
                .clone(),
        ))
    };

    // First pass: iterate over the agents in order, considering all processes. The feedback assets
    // selected are retained, and set up the demand for the second pass: their consumption of other
    // agents' commodities adds to the external demand, while their flows of their owner's own
    // commodities adjust the owner's demand.
    let mut net_demand = demand.clone();
    let mut second_pass_demand = demand.clone();
    let mut retained_flows = HashMap::new();
    let mut retained_first_pass = Selection::default();
    for agent_region in agents {
        let (agent_id, region_id) = agent_region;

        // Select assets for this agent
        debug!("Running {agent_id}|{region_id} selection pass 1");
        let selection = run_agent_region(
            model,
            agent_id,
            region_id,
            year,
            &net_demand,
            &AllFlowMap::new(),
            assets,
            prices,
            &IndexSet::new(),
            debug_writer,
        )?;
        debug!("Completed {agent_id}|{region_id} selection pass 1");

        // If no assets have been selected, skip to the next agent
        if selection.is_empty() {
            debug!("No assets selected for '{agent_id}|{region_id}'");
            continue;
        }

        // Update demand map with flows from newly selected assets
        let flows = selection.flow_map();
        update_demand_with_external_inputs(model, year, &mut net_demand, &flows, &selection.assets);

        // Retain the feedback assets and set up demand for the second pass from their flows
        let mut retained = selection;
        retained.retain(is_feedback_asset);
        update_demand_with_external_inputs(
            model,
            year,
            &mut second_pass_demand,
            &flows,
            &retained.assets,
        );
        retained_flows.insert(
            agent_region,
            get_retained_flows(&model.agents[agent_id], year, &flows, &retained.assets),
        );
        retained_first_pass.extend(retained);
    }

    // Second pass: iterate over the agents in the same order, excluding feedback processes
    let mut net_demand = second_pass_demand;
    let mut second_pass = Selection::default();
    for agent_region in agents {
        let (agent_id, region_id) = agent_region;
        let excluded_processes: IndexSet<ProcessID> = feedback_processes
            .iter()
            .filter_map(|(p, r, a)| (r == region_id && a == agent_id).then_some(p.clone()))
            .collect();

        // Select assets for this agent
        debug!("Running {agent_id}|{region_id} selection pass 2");
        let selection = run_agent_region(
            model,
            agent_id,
            region_id,
            year,
            &net_demand,
            &retained_flows.remove(agent_region).unwrap_or_default(),
            assets,
            prices,
            &excluded_processes,
            debug_writer,
        )?;
        debug!("Completed {agent_id}|{region_id} selection pass 2");

        // If no assets have been selected, skip to the next agent
        if selection.is_empty() {
            debug!("No assets selected for '{agent_id}|{region_id}'");
            continue;
        }

        // Update demand map with flows from newly selected assets
        let flows = selection.flow_map();
        update_demand_with_external_inputs(model, year, &mut net_demand, &flows, &selection.assets);
        second_pass.extend(selection);
    }

    retained_first_pass.extend(second_pass);
    Ok(retained_first_pass)
}

/// Get the agents responsible for a given market in a given year along with the commodity
/// portion for which they are responsible
pub fn get_responsible_agents<'a, I>(
    agents: I,
    commodity_id: &'a CommodityID,
    region_id: &'a RegionID,
    year: u32,
) -> impl Iterator<Item = (&'a Agent, Dimensionless)>
where
    I: Iterator<Item = &'a Agent>,
{
    agents.filter_map(move |agent| {
        if !agent.regions.contains(region_id) {
            return None;
        }
        let portion = agent
            .commodity_portions
            .get(&(commodity_id.clone(), year))?;

        Some((agent, *portion))
    })
}

/// Run agents for a milestone year, choosing which existing assets to retain and (except in the
/// base year) which candidates to invest in.
///
/// # Arguments
///
/// * `model` - The model
/// * `year` - Milestone year being processed
/// * `assets` - The existing assets which may be retained
/// * `prices` - Commodity prices from the previous ironing-out iteration (or, for the first
///   iteration in the base year, from the seed dispatch)
/// * `writer` - Data writer
///
/// # Returns
///
/// The assets returned by the agents for the given `year`, along with their activities, or an
/// error.
#[context_manager::wrap(InvestmentTimer)]
pub fn run_year(
    model: &Model,
    year: u32,
    assets: &[AssetRef],
    prices: &Prices,
    writer: &mut DataWriter,
) -> Result<Selection> {
    // Initialise net demand map
    let mut net_demand = collect_preset_demands_for_year(&model.commodities, year);

    // Keep track of all the assets selected
    // This includes existing assets that are selected for retention, and new candidate assets
    let mut all_selected = Selection::default();

    let agent_order = &model.agent_order[&year];
    debug!(
        "Agent order for year '{year}': {}",
        agent_order.iter().join(" -> ")
    );

    // Iterate over agent sets in the agent order for this year
    let debug_writer = writer.shared_debug_writer();
    for agent_set in agent_order {
        // Select assets for this agent set
        let selection = run_agent_set(
            agent_set,
            model,
            year,
            &net_demand,
            assets,
            prices,
            debug_writer,
        )?;

        // If no assets have been selected, move on
        if selection.is_empty() {
            debug!("No assets selected for '{agent_set}'");
            continue;
        }

        // Determine the flows of the newly selected assets
        let flows = selection.flow_map();

        // Update demand map with flows from newly selected assets
        update_demand_with_external_inputs(model, year, &mut net_demand, &flows, &selection.assets);

        // Add the selected assets to the list of all selected assets
        all_selected.extend(selection);
    }

    Ok(all_selected)
}

/// Collect the preset commodity demands for a given year into a map of commodity, region and
/// time slice selection to demand.
///
/// Demand for each commodity is stored at its natural time-slice selection level, matching the
/// balance level at which the investment appraisal operates.
pub fn collect_preset_demands_for_year(commodities: &CommodityMap, year: u32) -> AllDemandMap {
    let mut demand_map = AllDemandMap::new();
    for (commodity_id, commodity) in commodities {
        for ((region_id, data_year, time_slice_selection), demand) in &commodity.demand {
            if *data_year != year {
                continue;
            }
            demand_map.insert(
                (
                    commodity_id.clone(),
                    region_id.clone(),
                    time_slice_selection.clone(),
                ),
                *demand,
            );
        }
    }
    demand_map
}
