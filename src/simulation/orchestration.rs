//! Coordinates agent runs across markets and planning years.
use super::FlowMap;
use super::agent::run_agent;
use super::agent::{AllDemandMap, AssetOptions, DemandMap, Selection};
use crate::agent::{Agent, AgentID};
use crate::asset::{AssetIterator, AssetRef};
use crate::commodity::{Commodity, CommodityID, CommodityMap};
use crate::graph2::{AgentRegion, AgentSet};
use crate::model::Model;
use crate::output::DataWriter;
use crate::process::ProcessID;
use crate::region::RegionID;
use crate::simulation::market::MarketSet;
use crate::simulation::prices::Prices;
use crate::time_slice::TimeSliceInfo;
use crate::timeit::InvestmentTimer;
use crate::units::{Capacity, Dimensionless, Flow};
use anyhow::{Context, Result};
use context_manager;
use indexmap::IndexSet;
use itertools::Itertools;
use log::debug;
use std::collections::HashMap;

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

/// Get the markets an agent is responsible for in a region and year, along with the agent's
/// portion of each commodity.
///
/// The markets are returned in their order in the commodity investment order, so that an agent
/// which owns both sides of a flow solves the consuming market first. Markets which are not in the
/// investment order are skipped.
fn get_agent_markets(
    model: &Model,
    agent: &Agent,
    region_id: &RegionID,
    year: u32,
) -> Vec<(CommodityID, Dimensionless)> {
    let investment_order: Vec<_> = model.investment_order[&year]
        .iter()
        .flat_map(MarketSet::iter_markets)
        .collect();

    agent
        .commodity_portions
        .iter()
        .filter(|((_, portion_year), _)| *portion_year == year)
        .filter_map(|((commodity_id, _), portion)| {
            let rank = investment_order
                .iter()
                .position(|(c, r)| c == commodity_id && r == region_id)?;
            Some((rank, commodity_id, *portion))
        })
        .sorted_by_key(|(rank, ..)| *rank)
        .map(|(_, commodity_id, portion)| (commodity_id.clone(), portion))
        .collect()
}

/// Run an agent for all the markets it is responsible for in a region in a given year.
///
/// The agent's markets are solved in turn, with the demand for the inputs of selected assets
/// accounted for in the markets that follow.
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
    let agent = &model.agents[agent_id];
    let mut net_demand = demand.clone();
    let mut agent_selection = Selection::default();
    for (commodity_id, commodity_portion) in get_agent_markets(model, agent, region_id, year) {
        let selection = run_agent_market(
            model,
            agent,
            commodity_portion,
            &commodity_id,
            region_id,
            year,
            &net_demand,
            assets,
            prices,
            excluded_processes,
            writer,
        )?;
        update_demand_with_inputs(&mut net_demand, &selection.flow_map(), &selection.assets);
        agent_selection.extend(selection);
    }

    Ok(agent_selection)
}

/// Run an agent for a single market in a given year.
///
/// Returns the assets selected by the agent for this market, along with their activities.
#[allow(clippy::too_many_arguments)]
fn run_agent_market(
    model: &Model,
    agent: &Agent,
    commodity_portion: Dimensionless,
    commodity_id: &CommodityID,
    region_id: &RegionID,
    year: u32,
    demand: &AllDemandMap,
    assets: &[AssetRef],
    prices: &Prices,
    excluded_processes: &IndexSet<ProcessID>,
    writer: &mut DataWriter,
) -> Result<Selection> {
    let commodity = &model.commodities[commodity_id];
    debug!(
        "Running agent '{}' in market '{}|{}'",
        agent.id, commodity_id, region_id
    );

    // Get demand portion for this market for this agent in this year
    let demand_portion_for_market = get_demand_portion_for_market(
        &model.time_slice_info,
        demand,
        commodity,
        region_id,
        commodity_portion,
    );

    // Collect the relevant assets owned by this agent
    let agent_assets: Vec<AssetRef> = assets
        .iter()
        .filter_agent(&agent.id)
        .filter_region(region_id)
        .filter_primary_producers_of(commodity_id)
        .filter(|asset| !excluded_processes.contains(asset.process_id()))
        .cloned()
        .collect();

    let options = collect_asset_options(
        agent,
        agent_assets,
        region_id,
        commodity_id,
        year,
        year == model.base_year(),
        excluded_processes,
    );

    // Choose assets from among existing pool and candidates
    run_agent(
        model,
        agent,
        commodity,
        region_id,
        &demand_portion_for_market,
        &options,
        prices,
        year,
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
        asset.agent_id().is_some_and(|agent_id| {
            feedback_processes.contains(&(
                asset.process_id().clone(),
                asset.region_id().clone(),
                agent_id.clone(),
            ))
        })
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
        update_demand_with_inputs(&mut net_demand, &flows, &selection.assets);
    }

    // Second pass: iterate over the agents in the same order, excluding feedback processes, with
    // demand updated to account for the flows of feedback assets retained from the first pass
    let mut net_demand = demand.clone();
    update_demand_with_flows(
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

        // Select assets for this agent
        debug!("Running {agent_id}|{region_id} selection pass 2");
        let selection = run_agent_region(
            model,
            agent_id,
            region_id,
            year,
            &net_demand,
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
        update_demand_with_inputs(&mut net_demand, &flows, &selection.assets);
        second_pass.extend(selection);
    }

    retained_first_pass.extend(second_pass);
    Ok(retained_first_pass)
}

/// Get a portion of the demand profile for this market
///
/// Negative net demand (i.e. a surplus) is treated as zero demand.
pub fn get_demand_portion_for_market(
    time_slice_info: &TimeSliceInfo,
    demand: &AllDemandMap,
    commodity: &Commodity,
    region_id: &RegionID,
    commodity_portion: Dimensionless,
) -> DemandMap {
    time_slice_info
        .iter_selections_at_level(commodity.time_slice_level)
        .map(|ts_selection| {
            let demand_for_selection = *demand
                .get(&(
                    commodity.id.clone(),
                    region_id.clone(),
                    ts_selection.clone(),
                ))
                .unwrap_or(&Flow(0.0));
            (
                ts_selection,
                commodity_portion * demand_for_selection.max(Flow(0.0)),
            )
        })
        .collect()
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

/// Builds the assets, processes and capacity limits available to an agent for a given market.
///
/// In the base year, only the agent's existing assets are available for selection: there are no
/// candidate processes or capacity limits, so agents cannot invest. In other years, the agent's
/// assets and search-space processes are available for selection (excluding any processes in
/// `excluded_processes`), along with the addition and total capacity limits defined for the agent.
///
/// # Arguments
///
/// * `agent` – Agent for which options are collected.
/// * `agent_assets` – Assets owned by the agent which are relevant to this market, already
///   excluding any whose process is in `excluded_processes`.
/// * `region_id` – Region of the market.
/// * `commodity_id` – Commodity of the market.
/// * `year` – Milestone year being solved.
/// * `is_base_year` – Whether `year` is the base year.
/// * `excluded_processes` – Processes which must not be selected.
fn collect_asset_options(
    agent: &Agent,
    agent_assets: Vec<AssetRef>,
    region_id: &RegionID,
    commodity_id: &CommodityID,
    year: u32,
    is_base_year: bool,
    excluded_processes: &IndexSet<ProcessID>,
) -> AssetOptions {
    if is_base_year {
        return AssetOptions {
            existing: agent_assets,
            ..AssetOptions::default()
        };
    }

    let (addition_limits, total_limits) =
        collect_agent_limits(agent, region_id, commodity_id, year);
    AssetOptions {
        existing: agent_assets,
        processes: agent
            .iter_search_space(region_id, commodity_id, year)
            .filter(|process| !excluded_processes.contains(&process.id))
            .cloned()
            .collect(),
        addition_limits,
        total_limits,
    }
}

/// Collects capacity limits for all processes in the agent's search space for a given market.
///
/// Processes without a defined limit are excluded from the returned maps.
pub fn collect_agent_limits(
    agent: &Agent,
    region_id: &RegionID,
    commodity_id: &CommodityID,
    year: u32,
) -> (HashMap<ProcessID, Capacity>, HashMap<ProcessID, Capacity>) {
    let mut addition_limits = HashMap::new();
    let mut total_limits = HashMap::new();
    for process in agent.iter_search_space(region_id, commodity_id, year) {
        let Some(constraint) = process.investment_constraint(&agent.id, region_id, year) else {
            continue;
        };
        if let Some(limit) = constraint.addition_limit {
            addition_limits.insert(process.id.clone(), limit);
        }
        if let Some(limit) = constraint.total_capacity_limit {
            total_limits.insert(process.id.clone(), limit);
        }
    }
    (addition_limits, total_limits)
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
        update_demand_with_inputs(&mut net_demand, &flows, &selection.assets);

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

/// Update net demand map with flows from a set of assets
///
/// Non-primary output flows are ignored. This way, demand profiles aren't affected by production
/// of side-products from other assets. The result is that all commodity demands must be met by
/// assets with that commodity as their primary output. Effectively, agents do not see production of
/// side-products from other assets when making investment decisions.
///
/// TODO: this is a very flawed approach. The proper solution might be for agents to consider
/// multiple commodities simultaneously, but that would require substantial work to implement.
pub fn update_demand_with_flows(demand: &mut AllDemandMap, flows: &FlowMap, assets: &[AssetRef]) {
    apply_flows_to_demand(demand, flows, assets, true);
}

/// Update the demand map with the input flows of a set of assets only.
///
/// Unlike [`update_demand_with_flows`], production of primary outputs does not reduce demand. This
/// way, all agents responsible for a market see the same demand and take their own portion of it,
/// regardless of whether the agents sharing the market have already been solved.
pub fn update_demand_with_inputs(demand: &mut AllDemandMap, flows: &FlowMap, assets: &[AssetRef]) {
    apply_flows_to_demand(demand, flows, assets, false);
}

/// Apply the flows of a set of assets to the demand map, optionally including primary outputs
fn apply_flows_to_demand(
    demand: &mut AllDemandMap,
    flows: &FlowMap,
    assets: &[AssetRef],
    include_primary_outputs: bool,
) {
    for ((asset, commodity_id, time_slice), flow) in flows {
        if assets.contains(asset) {
            // Only consider input flows and (optionally) output flows from the primary output
            // commodity (excluding secondary outputs)
            if (flow < &Flow(0.0))
                || (include_primary_outputs
                    && asset
                        .primary_output()
                        .is_some_and(|p| &p.commodity.id == commodity_id))
            {
                let level = asset
                    .get_flow(commodity_id)
                    .unwrap()
                    .commodity
                    .time_slice_level;
                let selection = level.containing_selection(time_slice);
                let key = (commodity_id.clone(), asset.region_id().clone(), selection);
                // Note: we use the negative of the flow as input flows are negative in the flow map.
                // Net demand may become negative, representing a surplus.
                demand
                    .entry(key)
                    .and_modify(|value| *value -= *flow)
                    .or_insert(-*flow);
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::agent::{
        Agent, AgentCommodityPortionsMap, AgentObjectiveMap, AgentType, DecisionRule,
    };
    use crate::asset::Asset;
    use crate::fixture::{asset, process, region_id};
    use crate::process::{Process, ProcessInvestmentConstraint};
    use crate::region::RegionID;
    use crate::units::Capacity;
    use rstest::rstest;
    use std::collections::HashMap;
    use std::sync::Arc;

    fn agent_with_process(
        process: Process,
        region_id: &RegionID,
        commodity_id: &CommodityID,
    ) -> Agent {
        let mut search_space = HashMap::new();
        search_space.insert(
            (commodity_id.clone(), region_id.clone(), 2015),
            Arc::new(vec![Arc::new(process)]),
        );
        Agent {
            id: "agent1".into(),
            description: String::new(),
            commodity_portions: AgentCommodityPortionsMap::new(),
            search_space,
            agent_type: AgentType::default(),
            decision_rule: DecisionRule::Single,
            regions: [region_id.clone()].into(),
            objectives: AgentObjectiveMap::new(),
        }
    }

    #[rstest]
    fn collect_agent_limits_uses_agent_specific_limits(mut process: Process, region_id: RegionID) {
        process.investment_constraints.insert(
            ("agent1".into(), region_id.clone(), 2015),
            Arc::new(ProcessInvestmentConstraint {
                addition_limit: Some(Capacity(10.0)),
                total_capacity_limit: Some(Capacity(100.0)),
            }),
        );
        process.investment_constraints.insert(
            ("agent2".into(), region_id.clone(), 2015),
            Arc::new(ProcessInvestmentConstraint {
                addition_limit: Some(Capacity(20.0)),
                total_capacity_limit: Some(Capacity(200.0)),
            }),
        );
        let commodity_id = "commodity".into();
        let process_id = process.id.clone();
        let agent = agent_with_process(process, &region_id, &commodity_id);

        let (addition_limits, total_limits) =
            collect_agent_limits(&agent, &region_id, &commodity_id, 2015);
        assert_eq!(addition_limits.get(&process_id), Some(&Capacity(10.0)));
        assert_eq!(total_limits.get(&process_id), Some(&Capacity(100.0)));

        let options = collect_asset_options(
            &agent,
            Vec::new(),
            &region_id,
            &commodity_id,
            2015,
            false,
            &IndexSet::new(),
        );
        assert_eq!(options.addition_limits, addition_limits);
        assert_eq!(options.total_limits, total_limits);

        let other_agent = Agent {
            id: "agent2".into(),
            ..agent
        };
        let (addition_limits, total_limits) =
            collect_agent_limits(&other_agent, &region_id, &commodity_id, 2015);
        assert_eq!(addition_limits.get(&process_id), Some(&Capacity(20.0)));
        assert_eq!(total_limits.get(&process_id), Some(&Capacity(200.0)));
    }

    #[rstest]
    #[case::base_year(true)]
    #[case::later_year(false)]
    fn collect_asset_options_only_offers_investment_after_base_year(
        #[case] is_base_year: bool,
        mut process: Process,
        asset: Asset,
        region_id: RegionID,
    ) {
        process.investment_constraints.insert(
            ("agent1".into(), region_id.clone(), 2015),
            Arc::new(ProcessInvestmentConstraint {
                addition_limit: Some(Capacity(10.0)),
                total_capacity_limit: Some(Capacity(100.0)),
            }),
        );
        let commodity_id = "commodity".into();
        let agent = agent_with_process(process, &region_id, &commodity_id);
        let existing = AssetRef::from(asset);

        let options = collect_asset_options(
            &agent,
            vec![existing.clone()],
            &region_id,
            &commodity_id,
            2015,
            is_base_year,
            &IndexSet::new(),
        );

        // Existing assets are always available
        assert_eq!(options.existing, [existing]);

        // Candidate processes and limits are only available after the base year
        assert_eq!(options.processes.len(), usize::from(!is_base_year));
        assert_eq!(options.addition_limits.len(), usize::from(!is_base_year));
        assert_eq!(options.total_limits.len(), usize::from(!is_base_year));
    }

    #[rstest]
    fn collect_agent_limits_excludes_processes_without_limits(
        process: Process,
        region_id: RegionID,
    ) {
        let commodity_id = "commodity".into();
        let process_id = process.id.clone();
        let agent = agent_with_process(process, &region_id, &commodity_id);

        let (result, _) = collect_agent_limits(&agent, &region_id, &commodity_id, 2015);

        assert!(!result.contains_key(&process_id));
    }
}
