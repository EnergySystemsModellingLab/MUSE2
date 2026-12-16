//! Code for running agent optimisations.
use super::market::MarketSet;
use super::{ActivityMap, FlowMap, create_flow_map};
use crate::agent::{Agent, AgentType};
use crate::asset::{AssetIterator, AssetPool, AssetRef};
use crate::commodity::{Commodity, CommodityID};
use crate::model::Model;
use crate::output::DebugDataWriter;
use crate::process::{Process, ProcessID};
use crate::region::RegionID;
use crate::simulation::prices::Prices;
use crate::time_slice::{TimeSliceInfo, TimeSliceSelection};
use crate::units::{Capacity, Dimensionless, Flow};
use anyhow::Result;
use indexmap::{IndexMap, IndexSet};
use itertools::Itertools;
use std::collections::HashMap;
use std::sync::Arc;

pub mod competitive;
pub mod population;
pub mod portfolio;

mod comparison;
mod costs;

/// A map of demand across time-slice selections for a specific market
pub type DemandMap = IndexMap<TimeSliceSelection, Flow>;

/// The assets selected by agents, along with the activities determined during asset selection
#[derive(Clone, Default)]
pub struct Selection {
    /// The selected assets (including retained commissioned assets)
    pub assets: Vec<AssetRef>,
    /// The activity of each selected asset in each time slice
    pub activity: ActivityMap,
}

impl Selection {
    /// Create a [`Selection`] from the results of an asset selection optimisation.
    ///
    /// `selected` pairs each asset as it appears in `activity` with the asset that was ultimately
    /// selected. These may compare unequal (e.g. candidates are assigned an agent on selection), so
    /// activities are re-keyed to the selected assets. Activities of assets which were not selected
    /// are discarded.
    pub fn from_optimisation(selected: Vec<(AssetRef, AssetRef)>, activity: &ActivityMap) -> Self {
        let activity = {
            let selected_by_original: HashMap<_, _> =
                selected.iter().map(|(old, new)| (old, new)).collect();
            activity
                .iter()
                .filter_map(|((asset, time_slice), activity)| {
                    let asset = selected_by_original.get(asset)?;
                    Some((((*asset).clone(), time_slice.clone()), *activity))
                })
                .collect::<ActivityMap>()
        };
        debug_assert!(
            selected
                .iter()
                .all(|(_, new)| activity.keys().any(|(asset, _)| asset == new)),
            "All selected assets must have activities"
        );
        debug_assert!(
            activity
                .keys()
                .all(|(asset, _)| selected.iter().any(|(_, new)| asset == new)),
            "Activities must only be provided for selected assets"
        );
        let assets = selected.into_iter().map(|(_, new)| new).collect();

        Self { assets, activity }
    }

    /// Whether no assets were selected
    pub fn is_empty(&self) -> bool {
        self.assets.is_empty()
    }

    /// Add the assets and activities from another [`Selection`]
    pub fn extend(&mut self, other: Selection) {
        debug_assert!(
            other
                .assets
                .iter()
                .all(|asset| !self.assets.contains(asset)),
            "Assets cannot be selected more than once"
        );
        self.assets.extend(other.assets);
        self.activity.extend(other.activity);
    }

    /// Retain only the assets (and their activities) for which `predicate` returns true
    pub fn retain<F>(&mut self, predicate: F)
    where
        F: Fn(&AssetRef) -> bool,
    {
        self.assets.retain(&predicate);
        self.activity.retain(|(asset, _), _| predicate(asset));
    }

    /// Add the selected assets to the pool, re-keying activities to newly commissioned assets.
    ///
    /// Returns the newly commissioned assets. Retained assets keep their selected capacities.
    pub fn commission<'a>(&mut self, pool: &'a mut AssetPool) -> &'a [AssetRef] {
        let new_assets = pool.extend(self.assets.iter().cloned());
        let mut commissioned = new_assets.iter();
        let selected = self
            .assets
            .iter()
            .map(|asset| {
                let selected = if asset.id().is_none() {
                    commissioned.next().expect("Missing commissioned asset")
                } else {
                    asset
                };
                (asset.clone(), selected.clone())
            })
            .collect();
        *self = Self::from_optimisation(selected, &self.activity);
        new_assets
    }

    /// Create a map of commodity flows from the activities of the selected assets
    pub fn flow_map(&self) -> FlowMap {
        create_flow_map(
            self.activity
                .iter()
                .map(|((asset, time_slice), activity)| (asset, time_slice, *activity)),
        )
    }
}

/// The assets and processes available to an agent to meet its share of demand for one market, along
/// with the capacity limits which apply to them
#[derive(Default)]
pub struct AssetOptions {
    /// Existing assets which may be retained in full, in part or not at all
    pub existing: Vec<AssetRef>,
    /// Processes from which the algorithm may create candidate assets
    pub processes: Vec<Arc<Process>>,
    /// Addition limits defined for candidate processes for this agent
    pub addition_limits: HashMap<ProcessID, Capacity>,
    /// Total capacity limits defined for processes for this agent
    pub total_limits: HashMap<ProcessID, Capacity>,
}

/// Demand for a given combination of commodity, region and time-slice selection
pub type AllDemandMap = IndexMap<(CommodityID, RegionID, TimeSliceSelection), Flow>;

/// Net flows (production positive, consumption negative) for a given combination of commodity,
/// region and time-slice selection
pub type AllFlowMap = IndexMap<(CommodityID, RegionID, TimeSliceSelection), Flow>;

/// Run the agent in a region and year, for all the markets it is responsible for.
///
/// The algorithm selected by the agent's type decides how the agent's markets are handled.
///
/// # Arguments
///
/// * `model` - The model
/// * `agent` - The agent selecting assets
/// * `region_id` - The region
/// * `year` - Milestone year being solved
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
    debug_writer: Option<&mut DebugDataWriter>,
) -> Result<Selection> {
    let run_agent = match agent.agent_type {
        AgentType::Competitive => competitive::run_agent,
        AgentType::Population => population::run_agent,
        AgentType::Portfolio => portfolio::run_agent,
    };
    run_agent(
        model,
        agent,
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

/// Get the markets an agent is responsible for in a region and year, along with the agent's
/// portion of each commodity.
///
/// The markets are returned in their order in the market order, so that a portfolio agent which
/// owns both sides of a flow solves the consuming market first. Markets which are not in the
/// market order are skipped.
pub fn get_agent_markets(
    model: &Model,
    agent: &Agent,
    region_id: &RegionID,
    year: u32,
) -> Vec<(CommodityID, Dimensionless)> {
    let market_order: Vec<_> = model.market_order[&year]
        .iter()
        .flat_map(MarketSet::iter_markets)
        .collect();

    agent
        .commodity_portions
        .iter()
        .filter(|((_, portion_year), _)| *portion_year == year)
        .filter_map(|((commodity_id, _), portion)| {
            let rank = market_order
                .iter()
                .position(|(c, r)| c == commodity_id && r == region_id)?;
            Some((rank, commodity_id, *portion))
        })
        .sorted_by_key(|(rank, ..)| *rank)
        .map(|(_, commodity_id, portion)| (commodity_id.clone(), portion))
        .collect()
}

/// Builds the assets, processes, and capacity limits available to an agent for a market.
///
/// Existing assets are filtered to those owned by the agent, located in the market's region, and
/// producing the market's commodity. Assets and candidate processes in `excluded_processes` are
/// omitted.
///
/// In the base year, only the agent's existing assets are available: candidate processes and
/// capacity limits are omitted, so agents cannot invest. In later years, the agent's search-space
/// processes and their addition and total capacity limits are also included.
///
/// # Arguments
///
/// * `model` - The model, used to determine the base year.
/// * `agent` - The agent selecting assets.
/// * `commodity` - The commodity of the market.
/// * `region_id` - The region of the market.
/// * `year` - Milestone year being solved.
/// * `assets` - Assets available to agents, from which this agent's market assets are selected.
/// * `excluded_processes` - Processes which must not be selected.
pub fn get_market_asset_options(
    model: &Model,
    agent: &Agent,
    commodity: &Commodity,
    region_id: &RegionID,
    year: u32,
    assets: &[AssetRef],
    excluded_processes: &IndexSet<ProcessID>,
) -> AssetOptions {
    // Collect the relevant assets owned by this agent
    let agent_assets: Vec<AssetRef> = assets
        .iter()
        .filter_agent(&agent.id)
        .filter_region(region_id)
        .filter_primary_producers_of(&commodity.id)
        .filter(|asset| !excluded_processes.contains(asset.process_id()))
        .cloned()
        .collect();

    if year == model.base_year() {
        return AssetOptions {
            existing: agent_assets,
            ..AssetOptions::default()
        };
    }

    let (addition_limits, total_limits) =
        collect_agent_limits(agent, region_id, &commodity.id, year);
    AssetOptions {
        existing: agent_assets,
        processes: agent
            .iter_search_space(region_id, &commodity.id, year)
            .filter(|process| !excluded_processes.contains(&process.id))
            .cloned()
            .collect(),
        addition_limits,
        total_limits,
    }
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

/// Get the net flows of the assets an agent retained from the first pass of the circularity
/// algorithm.
///
/// Only input and primary output flows are included, so production of side-products does not count
/// towards the agent's demand. The result is that all commodity demands must be met by assets with
/// that commodity as their primary output.
pub fn get_retained_flows(flows: &FlowMap, assets: &[AssetRef]) -> AllFlowMap {
    let mut retained_flows = AllFlowMap::new();
    let market_flows = iter_market_flows(flows, assets, |asset, commodity_id, flow| {
        flow < Flow(0.0)
            || asset
                .primary_output()
                .is_some_and(|p| &p.commodity.id == commodity_id)
    });
    for (key, flow) in market_flows {
        *retained_flows.entry(key).or_insert(Flow(0.0)) += flow;
    }
    retained_flows
}

/// Update the demand map with the input flows of a set of assets only.
///
/// This increases demand by the consumption of the assets. As production does not reduce demand,
/// all agents responsible for a market see the same demand and take their own portion of it,
/// regardless of whether the agents sharing the market have already been solved.
pub fn update_demand_with_inputs(demand: &mut AllDemandMap, flows: &FlowMap, assets: &[AssetRef]) {
    apply_flows_to_demand(demand, flows, assets, |_, _, flow| flow < Flow(0.0));
}

/// Update the demand map with the external input flows of a set of assets only.
///
/// This is like [`update_demand_with_inputs`], but skips consumption of commodities which the
/// consuming asset's agent is responsible for, since the agent meets all of that demand itself.
pub fn update_demand_with_external_inputs(
    model: &Model,
    year: u32,
    demand: &mut AllDemandMap,
    flows: &FlowMap,
    assets: &[AssetRef],
) {
    apply_flows_to_demand(demand, flows, assets, |asset, commodity_id, flow| {
        let agent_id = asset
            .agent_id()
            .expect("Selected assets must have an agent");
        flow < Flow(0.0) && !model.agents[agent_id].is_responsible_for(commodity_id, year)
    });
}

/// Add the demand which arises from an agent's own assets to the demand for a market.
///
/// This is needed by agents which solve their markets in turn: the agent's share of the external
/// demand for a commodity does not include the demand from its own assets, but the agent must
/// meet that in full.
fn add_own_demand(
    market_demand: &mut DemandMap,
    own_demand: &AllDemandMap,
    commodity: &Commodity,
    region_id: &RegionID,
) {
    for (ts_selection, demand) in market_demand {
        let key = (
            commodity.id.clone(),
            region_id.clone(),
            ts_selection.clone(),
        );
        if let Some(own) = own_demand.get(&key) {
            *demand += *own;
        }
    }
}

/// Subtract the net flows of an agent's retained assets (see [`get_retained_flows`]) from its demand
/// for a market.
///
/// The agent's share of the external demand for a commodity does not account for its retained
/// assets, so their production reduces the demand which the agent must meet and their consumption
/// increases it. Production may exceed demand, so the result is limited to be non-negative.
fn subtract_retained_flows(
    market_demand: &mut DemandMap,
    retained_flows: &AllFlowMap,
    commodity: &Commodity,
    region_id: &RegionID,
) {
    for (ts_selection, demand) in market_demand {
        let key = (
            commodity.id.clone(),
            region_id.clone(),
            ts_selection.clone(),
        );
        if let Some(flow) = retained_flows.get(&key) {
            *demand = (*demand - *flow).max(Flow(0.0));
        }
    }
}

/// Apply the flows of a set of assets to the demand map, considering only those flows for which
/// `include` returns true.
///
/// Consumption increases demand and production reduces it. Net demand may become negative,
/// representing a surplus.
fn apply_flows_to_demand(
    demand: &mut AllDemandMap,
    flows: &FlowMap,
    assets: &[AssetRef],
    include: impl Fn(&AssetRef, &CommodityID, Flow) -> bool,
) {
    for (key, flow) in iter_market_flows(flows, assets, include) {
        // Input flows are negative, so subtracting them increases demand
        *demand.entry(key).or_insert(Flow(0.0)) -= flow;
    }
}

/// Iterate over the flows of a set of assets for which `include` returns true, keyed by commodity,
/// region and the time-slice selection at the commodity's time-slice level
fn iter_market_flows<'a>(
    flows: &'a FlowMap,
    assets: &'a [AssetRef],
    include: impl Fn(&AssetRef, &CommodityID, Flow) -> bool + 'a,
) -> impl Iterator<Item = ((CommodityID, RegionID, TimeSliceSelection), Flow)> + 'a {
    flows
        .iter()
        .filter(move |((asset, commodity_id, _), flow)| {
            assets.contains(asset) && include(asset, commodity_id, **flow)
        })
        .map(|((asset, commodity_id, time_slice), flow)| {
            let level = asset
                .get_flow(commodity_id)
                .unwrap()
                .commodity
                .time_slice_level;
            let selection = level.containing_selection(time_slice);
            (
                (commodity_id.clone(), asset.region_id().clone(), selection),
                *flow,
            )
        })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::agent::{AgentCommodityPortionsMap, AgentObjectiveMap, DecisionRule};
    use crate::asset::Asset;
    use crate::fixture::{
        agent_id, process, process_flows_map, region_id, svd_commodity, time_slice,
    };
    use crate::process::{FlowType, Process, ProcessFlow, ProcessInvestmentConstraint};
    use crate::time_slice::TimeSliceID;
    use crate::units::{Activity, Capacity, Flow, FlowPerActivity, MoneyPerFlow};
    use indexmap::indexmap;
    use rstest::rstest;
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

    fn candidate(process: &Process, commission_year: u32) -> AssetRef {
        Asset::new_candidate(
            Arc::new(process.clone()),
            "GBR".into(),
            Capacity(1.0),
            commission_year,
        )
        .unwrap()
        .into()
    }

    #[rstest]
    fn selection_from_optimisation_rekeys_activity(process: Process, time_slice: TimeSliceID) {
        let selected_candidate = candidate(&process, 2015);
        let unselected_candidate = candidate(&process, 2016);
        let mut selected_asset = selected_candidate.clone();
        selected_asset
            .make_mut()
            .select_candidate_for_investment(agent_id());
        assert_ne!(selected_candidate, selected_asset);

        let activity = indexmap! {
            (selected_candidate.clone(), time_slice.clone()) => Activity(1.0),
            (unselected_candidate, time_slice.clone()) => Activity(2.0),
        };
        let selection = Selection::from_optimisation(
            vec![(selected_candidate, selected_asset.clone())],
            &activity,
        );

        assert_eq!(selection.assets, [selected_asset.clone()]);
        assert_eq!(
            selection.activity,
            indexmap! { (selected_asset, time_slice) => Activity(1.0) }
        );
    }

    #[rstest]
    fn selection_commission_rekeys_activity_to_commissioned_assets(
        process: Process,
        time_slice: TimeSliceID,
    ) {
        let mut pool = AssetPool::new();

        let mut retained = candidate(&process, 2015);
        retained
            .make_mut()
            .select_candidate_for_investment(agent_id());
        let retained = pool.extend([retained])[0].clone();
        pool.take();
        let retained_id = retained.id();

        let mut ready = candidate(&process, 2020);
        ready.make_mut().select_candidate_for_investment(agent_id());
        let mut selection = Selection {
            assets: vec![ready.clone(), retained.clone()],
            activity: indexmap! {
                (ready, time_slice.clone()) => Activity(1.0),
                (retained.clone(), time_slice.clone()) => Activity(2.0),
            },
        };

        let new_assets = selection.commission(&mut pool).to_vec();

        assert_eq!(new_assets.len(), 1);
        assert!(new_assets[0].id().is_some());
        assert_eq!(selection.assets, [new_assets[0].clone(), retained.clone()]);
        assert_eq!(selection.assets[1].id(), retained_id);
        assert_eq!(
            selection.activity,
            indexmap! {
                (new_assets[0].clone(), time_slice.clone()) => Activity(1.0),
                (retained, time_slice) => Activity(2.0),
            }
        );
    }

    #[rstest]
    fn selection_retain_filters_assets_and_activity(process: Process, time_slice: TimeSliceID) {
        let asset1 = candidate(&process, 2015);
        let asset2 = candidate(&process, 2016);
        let mut selection = Selection {
            assets: vec![asset1.clone(), asset2.clone()],
            activity: indexmap! {
                (asset1.clone(), time_slice.clone()) => Activity(1.0),
                (asset2.clone(), time_slice.clone()) => Activity(2.0),
            },
        };

        selection.retain(|asset| *asset == asset2);

        assert_eq!(selection.assets, std::slice::from_ref(&asset2));
        assert_eq!(
            selection.activity,
            indexmap! { (asset2, time_slice) => Activity(2.0) }
        );
    }

    #[rstest]
    fn selection_flow_map_multiplies_activity_by_coeff(
        mut process: Process,
        svd_commodity: Commodity,
        time_slice: TimeSliceID,
    ) {
        let commodity = Arc::new(svd_commodity);
        let process_flow = ProcessFlow {
            commodity: Arc::clone(&commodity),
            coeff: FlowPerActivity(2.0),
            kind: FlowType::Fixed,
            cost: MoneyPerFlow(0.0),
        };
        process.flows = process_flows_map(
            process.regions.clone(),
            Arc::new(indexmap! { commodity.id.clone() => process_flow }),
        );
        let asset = candidate(&process, 2015);
        let selection = Selection {
            assets: vec![asset.clone()],
            activity: indexmap! { (asset.clone(), time_slice.clone()) => Activity(3.0) },
        };

        assert_eq!(
            selection.flow_map(),
            indexmap! { (asset, commodity.id.clone(), time_slice) => Flow(6.0) }
        );
    }
}
