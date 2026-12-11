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
/// * `demand` - Net demand profiles available to all markets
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
        assets,
        prices,
        excluded_processes,
        debug_writer,
    )
}

/// Get the markets an agent is responsible for in a region and year, along with the agent's
/// portion of each commodity.
///
/// The markets are returned in their order in the market order, so that an agent
/// which owns both sides of a flow solves the consuming market first. Markets which are not in the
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

/// Get the agent's portion of demand for a market, along with the assets and processes it can
/// choose from to meet it.
///
/// # Arguments
///
/// * `model` - The model
/// * `agent` - The agent selecting assets
/// * `commodity_portion` - The agent's portion of the commodity in this market
/// * `commodity` - The commodity of the market
/// * `region_id` - The region of the market
/// * `year` - Milestone year being solved
/// * `demand` - Net demand profiles available to all markets
/// * `assets` - Assets available to agents
/// * `excluded_processes` - Processes which must not be selected
#[allow(clippy::too_many_arguments)]
pub fn get_market_inputs(
    model: &Model,
    agent: &Agent,
    commodity_portion: Dimensionless,
    commodity: &Commodity,
    region_id: &RegionID,
    year: u32,
    demand: &AllDemandMap,
    assets: &[AssetRef],
    excluded_processes: &IndexSet<ProcessID>,
) -> (DemandMap, AssetOptions) {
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
        .filter_primary_producers_of(&commodity.id)
        .filter(|asset| !excluded_processes.contains(asset.process_id()))
        .cloned()
        .collect();

    let options = collect_asset_options(
        agent,
        agent_assets,
        region_id,
        &commodity.id,
        year,
        year == model.base_year(),
        excluded_processes,
    );

    (demand_portion_for_market, options)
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
    use crate::agent::{AgentCommodityPortionsMap, AgentObjectiveMap, DecisionRule};
    use crate::asset::Asset;
    use crate::fixture::{
        agent_id, asset, process, process_flows_map, region_id, svd_commodity, time_slice,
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
