//! Agents drive the economy of the MUSE2 simulation, through relative investment in different
//! assets.
use crate::commodity::CommodityID;
use crate::id::define_id_type;
use crate::process::Process;
use crate::region::RegionID;
use crate::units::Dimensionless;
use indexmap::{IndexMap, IndexSet};
use serde::Deserialize;
use std::collections::HashMap;
use std::sync::Arc;

define_id_type! {AgentID, "agent ID"}

/// A map of [`Agent`]s, keyed by agent ID
pub type AgentMap = IndexMap<AgentID, Agent>;

/// A map of commodity portions for an agent, keyed by commodity and year
pub type AgentCommodityPortionsMap = IndexMap<(CommodityID, u32), Dimensionless>;

/// A map for the agent's search space, keyed by commodity, region, and year
pub type AgentSearchSpaceMap = HashMap<(CommodityID, RegionID, u32), Arc<Vec<Arc<Process>>>>;

/// A map of objectives for an agent, keyed by year.
///
/// NB: As we currently only support the "single" decision rule, the only parameter we need for
/// objectives is the type.
pub type AgentObjectiveMap = HashMap<u32, ObjectiveType>;

/// An agent in the simulation
#[derive(Debug, Clone, PartialEq)]
pub struct Agent {
    /// A unique identifier for the agent.
    pub id: AgentID,
    /// A text description of the agent.
    pub description: String,
    /// The proportion of the commodity production that the agent is responsible for.
    pub commodity_portions: AgentCommodityPortionsMap,
    /// The processes that the agent will consider investing in.
    pub search_space: AgentSearchSpaceMap,
    /// The algorithm that the agent uses to select assets.
    pub agent_type: AgentType,
    /// The decision rule that the agent uses to decide investment.
    pub decision_rule: DecisionRule,
    /// The regions in which this agent operates.
    pub regions: IndexSet<RegionID>,
    /// The agent's objectives.
    pub objectives: AgentObjectiveMap,
}

impl Agent {
    /// Whether the agent has a demand share for the commodity in the given year.
    ///
    /// Such an agent is responsible for meeting all of the demand for the commodity which arises
    /// from its own assets, in addition to its share of the external demand.
    pub fn is_responsible_for(&self, commodity_id: &CommodityID, year: u32) -> bool {
        self.commodity_portions
            .contains_key(&(commodity_id.clone(), year))
    }

    /// Whether the agent has a non-zero share of the external demand for the commodity in the given
    /// year.
    ///
    /// An agent with a share of zero is responsible only for the demand arising from its own assets
    /// (see [`Agent::is_responsible_for`]).
    pub fn has_external_share_of(&self, commodity_id: &CommodityID, year: u32) -> bool {
        self.commodity_portions
            .get(&(commodity_id.clone(), year))
            .is_some_and(|portion| *portion > Dimensionless(0.0))
    }

    /// Get all the processes in this agent's search space which produce the commodity in the given
    /// region and year.
    ///
    /// # Panics
    ///
    /// If the agent does not operate in the given region or is not responsible for the given
    /// commodity in the given year.
    pub fn iter_search_space(
        &self,
        region_id: &RegionID,
        commodity_id: &CommodityID,
        year: u32,
    ) -> impl Iterator<Item = &Arc<Process>> {
        self.search_space[&(commodity_id.clone(), region_id.clone(), year)].iter()
    }
}

/// The type of an agent, which determines the asset selection algorithm that it uses
#[derive(Debug, Clone, Copy, Default, PartialEq, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum AgentType {
    /// The capacities of all existing and candidate assets are chosen together in a single
    /// optimisation
    #[default]
    Portfolio,
    /// Existing and candidate assets compete in rounds, with the best option according to the
    /// agent's objective selected in each round
    Competitive,
    /// Each option is appraised once against the full demand profile. Feasible options are then
    /// selected in merit order, scaling their fitted profiles to the remaining demand.
    Population,
}

/// The decision rule for a particular objective
#[derive(Debug, Clone, PartialEq)]
pub enum DecisionRule {
    /// Used when there is only a single objective
    Single,
    /// A simple weighting of objectives
    Weighted,
    /// Objectives are considered in a specific order
    Lexicographical {
        /// The tolerance around the main objective to consider secondary objectives. This is an absolute value of maximum deviation in the units of the main objective.
        tolerance: f64,
    },
}

/// The type of objective for the agent
#[derive(Debug, Clone, Copy, PartialEq, Deserialize)]
pub enum ObjectiveType {
    /// Average cost of one unit of output commodity over its lifetime
    #[serde(rename = "lcox")]
    LevelisedCostOfX,
    /// Net present value
    #[serde(rename = "npv")]
    NetPresentValue,
}
