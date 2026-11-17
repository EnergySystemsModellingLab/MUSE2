//! Placeholder for the population agent algorithm.
use crate::agent::Agent;
use crate::commodity::Commodity;
use crate::model::Model;
use crate::output::DebugDataWriter;
use crate::region::RegionID;
use crate::simulation::agent::{AssetOptions, DemandMap, Selection};
use crate::simulation::prices::Prices;
use anyhow::{Result, bail};

/// Run a population agent.
///
/// Population agents are not yet implemented, so this always returns an error.
#[allow(clippy::too_many_arguments)]
pub fn run_agent(
    _model: &Model,
    agent: &Agent,
    _commodity: &Commodity,
    _region_id: &RegionID,
    _demand: &DemandMap,
    _options: &AssetOptions,
    _prices: &Prices,
    _year: u32,
    _debug_writer: Option<&mut DebugDataWriter>,
) -> Result<Selection> {
    bail!("Population agent '{}' is not yet implemented", agent.id)
}
