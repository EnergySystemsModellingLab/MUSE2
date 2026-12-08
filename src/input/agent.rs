//! Code for reading in agent-related data from CSV files.
use super::{input_err_msg, read_csv};
use crate::agent::{
    Agent, AgentCommodityPortionsMap, AgentID, AgentMap, AgentObjectiveMap, AgentSearchSpaceMap,
    AgentType, DecisionRule,
};
use crate::commodity::CommodityMap;
use crate::process::ProcessMap;
use crate::region::{RegionID, parse_region_str};
use anyhow::{Context, Result, bail, ensure};
use indexmap::IndexSet;
use itertools::Itertools;
use serde::Deserialize;
use std::collections::BTreeSet;
use std::path::Path;

mod objective;
use objective::read_agent_objectives;
mod search_space;
use search_space::{AGENT_SEARCH_SPACES_FILE_NAME, read_agent_search_spaces};
mod commodity_portion;
use commodity_portion::read_agent_commodity_portions;

const AGENT_FILE_NAME: &str = "agents.csv";

/// An agent in the simulation
#[derive(Debug, Deserialize, PartialEq, Clone)]
struct AgentRaw {
    /// A unique identifier for the agent.
    id: String,
    /// A text description of the agent.
    description: String,
    /// The region(s) in which the agent operates.
    regions: String,
    /// The algorithm that the agent uses to select assets (defaults to `competitive`).
    #[serde(default)]
    agent_type: AgentType,
    /// The decision rule that the agent uses to decide investment.
    decision_rule: String,
    /// The tolerance around the main objective to consider secondary objectives.
    decision_lexico_tolerance: Option<f64>,
}

/// Read agents info from various CSV files.
///
/// # Arguments
///
/// * `model_dir` - Folder containing model configuration files
/// * `commodities` - Commodities for the model
/// * `processes` - Processes available in the model
/// * `region_ids` - The possible valid region IDs
/// * `milestone_years` - Milestone years in the model
///
/// # Returns
///
/// A map of agents keyed by agent ID
pub fn read_agents(
    model_dir: &Path,
    commodities: &CommodityMap,
    processes: &ProcessMap,
    region_ids: &IndexSet<RegionID>,
    milestone_years: &[u32],
) -> Result<AgentMap> {
    let mut agents = read_agents_file(model_dir, region_ids)?;

    // We read commodity portions first as they are required by `read_agent_search_spaces`
    let mut agent_commodities = read_agent_commodity_portions(
        model_dir,
        &agents,
        commodities,
        region_ids,
        milestone_years,
    )?;
    for (id, agent) in &mut agents {
        agent.commodity_portions = agent_commodities
            .remove(id)
            .with_context(|| format!("Missing commodity portions for agent {id}"))?;
    }

    let mut objectives = read_agent_objectives(model_dir, &agents, milestone_years)?;
    let commodity_ids = commodities.keys().cloned().collect();
    let mut search_spaces = read_agent_search_spaces(
        model_dir,
        &agents,
        processes,
        &commodity_ids,
        milestone_years,
    )?;

    for (id, agent) in &mut agents {
        agent.objectives = objectives.remove(id).unwrap();
        agent.search_space = search_spaces.remove(id).unwrap();
        validate_search_space_capacity_type(agent)?;
    }

    Ok(agents)
}

/// Check that a population agent's search space has no processes with a `tranche_size`.
///
/// Population agents represent large numbers of small assets, so discrete capacities do not apply
/// to them.
fn validate_search_space_capacity_type(agent: &Agent) -> Result<()> {
    if agent.agent_type != AgentType::Population {
        return Ok(());
    }

    let discrete_processes = agent
        .search_space
        .values()
        .flat_map(|processes| processes.iter())
        .filter(|process| process.tranche_size.is_some())
        .map(|process| process.id.to_string())
        .collect::<BTreeSet<_>>();
    ensure!(
        discrete_processes.is_empty(),
        "Population agent {} has processes with a tranche_size in its search space: {}. Discrete \
        capacities are not supported for population agents; remove the tranche_size or restrict \
        the agent's search space in {AGENT_SEARCH_SPACES_FILE_NAME}",
        agent.id,
        discrete_processes.iter().join(", ")
    );

    Ok(())
}

/// Read agents info from the `agents.csv` file.
///
/// # Arguments
///
/// * `model_dir` - Folder containing model configuration files
/// * `region_ids` - The possible valid region IDs
///
/// # Returns
///
/// A map of agents keyed by agent ID
fn read_agents_file(model_dir: &Path, region_ids: &IndexSet<RegionID>) -> Result<AgentMap> {
    let file_path = model_dir.join(AGENT_FILE_NAME);
    let agents_csv = read_csv(&file_path)?;
    read_agents_file_from_iter(agents_csv, region_ids).with_context(|| input_err_msg(&file_path))
}

/// Read agents info from an iterator.
fn read_agents_file_from_iter<I>(iter: I, region_ids: &IndexSet<RegionID>) -> Result<AgentMap>
where
    I: Iterator<Item = AgentRaw>,
{
    let mut agents = AgentMap::new();
    for agent_raw in iter {
        // Parse region ID
        let regions = parse_region_str(&agent_raw.regions, region_ids)?;

        // Parse decision rule
        let decision_rule = match agent_raw.decision_rule.to_ascii_lowercase().as_str() {
            "single" => DecisionRule::Single,
            "weighted" => DecisionRule::Weighted,
            "lexico" => {
                let tolerance = agent_raw
                    .decision_lexico_tolerance
                    .with_context(|| "Missing tolerance for lexico decision rule")?;
                ensure!(
                    tolerance >= 0.0,
                    "Lexico tolerance must be non-negative, got {tolerance}"
                );
                DecisionRule::Lexicographical { tolerance }
            }
            invalid_rule => bail!("Invalid decision rule: {invalid_rule}"),
        };

        ensure!(
            decision_rule == DecisionRule::Single,
            "Currently only the \"single\" decision rule is supported"
        );

        let agent = Agent {
            id: AgentID(agent_raw.id.into()),
            description: agent_raw.description,
            commodity_portions: AgentCommodityPortionsMap::new(),
            search_space: AgentSearchSpaceMap::new(),
            agent_type: agent_raw.agent_type,
            decision_rule,
            regions,
            objectives: AgentObjectiveMap::new(),
        };

        ensure!(
            agents.insert(agent.id.clone(), agent).is_none(),
            "Duplicate agent ID"
        );
    }

    Ok(agents)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::agent::DecisionRule;
    use crate::fixture::{assert_patched_runs_ok_simple, patch_and_validate_simple};
    use crate::patch::FilePatch;
    use itertools::Itertools;
    use rstest::rstest;
    use std::{fs, iter};
    use tempfile::tempdir;

    #[test]
    fn read_agents_file_from_iter_works() {
        // Valid case
        let region_ids = IndexSet::from(["GBR".into()]);
        let agent = AgentRaw {
            id: "agent".into(),
            description: String::new(),
            agent_type: AgentType::default(),
            decision_rule: "single".into(),
            decision_lexico_tolerance: None,
            regions: "GBR".into(),
        };
        let agent_out = Agent {
            id: "agent".into(),
            description: String::new(),
            commodity_portions: AgentCommodityPortionsMap::new(),
            search_space: AgentSearchSpaceMap::new(),
            agent_type: AgentType::Portfolio,
            decision_rule: DecisionRule::Single,
            regions: IndexSet::from(["GBR".into()]),
            objectives: AgentObjectiveMap::new(),
        };
        let expected = AgentMap::from_iter(iter::once(("agent".into(), agent_out)));
        let actual = read_agents_file_from_iter(iter::once(agent), &region_ids).unwrap();
        assert_eq!(actual, expected);

        // Duplicate agent ID
        let agents = [
            AgentRaw {
                id: "agent".into(),
                description: String::new(),
                agent_type: AgentType::default(),
                decision_rule: "single".into(),
                decision_lexico_tolerance: None,
                regions: "GBR".into(),
            },
            AgentRaw {
                id: "agent".into(),
                description: String::new(),
                agent_type: AgentType::default(),
                decision_rule: "single".into(),
                decision_lexico_tolerance: None,
                regions: "GBR".into(),
            },
        ];
        read_agents_file_from_iter(agents.into_iter(), &region_ids).unwrap_err();

        // Lexico tolerance missing for lexico decision rule
        let agent = AgentRaw {
            id: "agent".into(),
            description: String::new(),
            agent_type: AgentType::default(),
            decision_rule: "lexico".into(),
            decision_lexico_tolerance: None,
            regions: "GBR".into(),
        };
        read_agents_file_from_iter(iter::once(agent), &region_ids).unwrap_err();
    }

    #[rstest]
    #[case(
        "id,description,regions,decision_rule\nagent,,GBR,single\n",
        Some(AgentType::Portfolio)
    )]
    #[case(
        "id,description,regions,decision_rule,agent_type\nagent,,GBR,single,competitive\n",
        Some(AgentType::Competitive)
    )]
    #[case(
        "id,description,regions,decision_rule,agent_type\nagent,,GBR,single,portfolio\n",
        Some(AgentType::Portfolio)
    )]
    #[case(
        "id,description,regions,decision_rule,agent_type\nagent,,GBR,single,population\n",
        Some(AgentType::Population)
    )]
    fn read_agents_file_agent_type(#[case] csv: &str, #[case] expected: Option<AgentType>) {
        let dir = tempdir().unwrap();
        fs::write(dir.path().join(AGENT_FILE_NAME), csv).unwrap();

        let region_ids = IndexSet::from(["GBR".into()]);
        let result = read_agents_file(dir.path(), &region_ids);
        match expected {
            Some(agent_type) => assert_eq!(result.unwrap()["agent"].agent_type, agent_type),
            None => {
                result.unwrap_err();
            }
        }
    }

    #[rstest]
    #[case::default_search_space(&[])]
    #[case::explicit_search_space(&[
        "agent_id,commodity_id,years,search_space",
        "A0_RES,RSHEAT,all,RGASBR;RELCHP",
    ])]
    fn population_agent_search_space_cannot_have_tranche_size(#[case] search_space: &[&str]) {
        let mut patches = vec![
            FilePatch::new("processes.csv")
                .with_deletion("RGASBR,Gas boiler,all,RSHEAT,2020,2040,1.0,")
                .with_addition("RGASBR,Gas boiler,all,RSHEAT,2020,2040,1.0,1000"),
        ];
        if !search_space.is_empty() {
            patches.push(FilePatch::new("agent_search_spaces.csv").with_replacement(search_space));
        }

        let error = patch_and_validate_simple!(patches).unwrap_err();
        assert!(
            error.to_string().starts_with(
                "Population agent A0_RES has processes with a tranche_size in its search \
                space: RGASBR."
            ),
            "Unexpected error: {error}"
        );
    }

    #[rstest]
    #[case::all_competitive(["competitive"; 4])]
    #[case::all_portfolio(["portfolio"; 4])]
    #[case::mixed(["competitive", "portfolio", "competitive", "portfolio"])]
    fn model_runs_with_agent_types(#[case] agent_types: [&str; 4]) {
        let mut lines = vec![
            "id,description,regions,decision_rule,decision_lexico_tolerance,agent_type".to_string(),
        ];
        for (id, agent_type) in ["A0_GEX", "A0_GPR", "A0_ELC", "A0_RES"]
            .iter()
            .zip(agent_types)
        {
            lines.push(format!("{id},,all,single,,{agent_type}"));
        }
        let lines = lines.iter().map(String::as_str).collect_vec();
        assert_patched_runs_ok_simple!(vec![
            FilePatch::new(AGENT_FILE_NAME).with_replacement(&lines)
        ]);
    }
}
