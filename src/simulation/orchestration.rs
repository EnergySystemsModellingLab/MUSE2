//! Coordinates agent runs across markets and planning years.
use super::FlowMap;
use super::agent::run_agent;
use super::agent::{
    AllDemandMap, Selection, update_demand_with_external_inputs, update_demand_with_inputs,
    update_demand_with_primary_outputs,
};
use crate::agent::{Agent, AgentID};
use crate::asset::AssetRef;
use crate::commodity::{CommodityID, CommodityMap};
use crate::graph::agents::{AgentRegion, AgentSet};
use crate::model::Model;
use crate::output::DataWriter;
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
/// * `writer` – Data sink used to log optimisation artefacts.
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
    writer: &mut DataWriter,
) -> Result<Selection> {
    match agent_set {
        AgentSet::Single((agent_id, region_id)) => run_agent_region(
            model,
            agent_id,
            region_id,
            year,
            demand,
            assets,
            prices,
            &IndexSet::new(),
            writer,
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
                writer,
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
            let selection = run_layer(agent_sets, model, year, demand, assets, prices, writer)?;
            debug!("Completed agent runs for layer '{agent_set}'");
            Ok(selection)
        }
    }
}

/// Runs each agent set in a layer. The agent sets are independent of one another, so they all see
/// the same demand.
fn run_layer(
    agent_sets: &[AgentSet],
    model: &Model,
    year: u32,
    demand: &AllDemandMap,
    assets: &[AssetRef],
    prices: &Prices,
    writer: &mut DataWriter,
) -> Result<Selection> {
    let mut layer_selection = Selection::default();
    for agent_set in agent_sets {
        let selection = run_agent_set(agent_set, model, year, demand, assets, prices, writer)?;
        layer_selection.extend(selection);
    }
    Ok(layer_selection)
}

/// Run an agent for all the markets it is responsible for in a region in a given year.
///
/// How the agent handles its markets is up to its agent type.
///
/// Returns the assets selected by the agent along with their activities.
#[allow(clippy::too_many_arguments)]
pub fn run_agent_region(
    model: &Model,
    agent_id: &AgentID,
    region_id: &RegionID,
    year: u32,
    demand: &AllDemandMap,
    assets: &[AssetRef],
    prices: &Prices,
    excluded_processes: &IndexSet<ProcessID>,
    writer: &mut DataWriter,
) -> Result<Selection> {
    run_agent(
        model,
        &model.agents[agent_id],
        region_id,
        year,
        demand,
        assets,
        prices,
        excluded_processes,
        writer.debug_writer(),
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
    writer: &mut DataWriter,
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

    // First pass: iterate over the agents in order, considering all processes
    let mut net_demand = demand.clone();
    let mut retained_first_pass = Selection::default();
    let mut excluded_flows = FlowMap::new();
    for (agent_id, region_id) in agents {
        // Select assets for this agent
        debug!("Running {agent_id}|{region_id} selection pass 1");
        let selection = run_agent_region(
            model,
            agent_id,
            region_id,
            year,
            &net_demand,
            assets,
            prices,
            &IndexSet::new(),
            writer,
        )?;
        debug!("Completed {agent_id}|{region_id} selection pass 1");

        // If no assets have been selected, skip to the next agent
        if selection.is_empty() {
            debug!("No assets selected for '{agent_id}|{region_id}'");
            continue;
        }

        let mut retained = selection.clone();
        retained.retain(is_feedback_asset);
        retained_first_pass.extend(retained);

        // Determine the flows of the newly selected assets
        let flows = selection.flow_map();

        // Update demand map with flows from newly selected assets
        for ((asset, commodity_id, time_slice), flow) in &flows {
            if is_feedback_asset(asset) {
                excluded_flows
                    .entry((asset.clone(), commodity_id.clone(), time_slice.clone()))
                    .and_modify(|stored_flow| *stored_flow += *flow)
                    .or_insert(*flow);
            }
        }
        update_demand_with_external_inputs(model, year, &mut net_demand, &flows, &selection.assets);
    }

    // Second pass: iterate over the agents in the same order, excluding feedback processes. The
    // consumption of the feedback assets retained from the first pass is added to demand for all
    // agents, but their production only meets the demand of the agent which owns them.
    let mut net_demand = demand.clone();
    update_demand_with_inputs(
        &mut net_demand,
        &excluded_flows,
        &retained_first_pass.assets,
    );
    let mut second_pass = Selection::default();
    for (agent_id, region_id) in agents {
        let excluded_processes: IndexSet<ProcessID> = feedback_processes
            .iter()
            .filter_map(|(p, r, a)| (r == region_id && a == agent_id).then_some(p.clone()))
            .collect();

        let retained_assets = retained_first_pass
            .assets
            .iter()
            .filter(|asset| asset.agent_id() == Some(agent_id) && asset.region_id() == region_id)
            .cloned()
            .collect::<Vec<_>>();
        let mut agent_demand = net_demand.clone();
        update_demand_with_primary_outputs(&mut agent_demand, &excluded_flows, &retained_assets);

        // Select assets for this agent
        debug!("Running {agent_id}|{region_id} selection pass 2");
        let selection = run_agent_region(
            model,
            agent_id,
            region_id,
            year,
            &agent_demand,
            assets,
            prices,
            &excluded_processes,
            writer,
        )?;
        debug!("Completed {agent_id}|{region_id} selection pass 2");

        // If no assets have been selected, skip to the next agent
        if selection.is_empty() {
            debug!("No assets selected for '{agent_id}|{region_id}'");
            continue;
        }

        // Determine the flows of the newly selected assets
        let flows = selection.flow_map();

        // Update demand map with flows from newly selected assets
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
    for agent_set in agent_order {
        // Select assets for this agent set
        let selection = run_agent_set(agent_set, model, year, &net_demand, assets, prices, writer)?;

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
