//! Module for creating and analysing agent-to-agent commodity flow graphs
use crate::agent::{Agent, AgentID, AgentMap, AgentType};
use crate::asset::UserAsset;
use crate::commodity::CommodityID;
use crate::graph::ordering::{compute_layers, feedback_edges, order_scc_nodes};
use crate::process::{FlowDirection, ProcessID, ProcessMap};
use crate::region::RegionID;
use anyhow::{Context, Result, ensure};
use indexmap::{IndexMap, IndexSet};
use itertools::{Itertools, iproduct};
use petgraph::algo::{condensation, toposort};
use petgraph::dot::Dot;
use petgraph::graph::{EdgeReference, Graph, NodeIndex};
use petgraph::visit::EdgeRef;
use petgraph::{Directed, Direction};
use std::collections::{HashMap, HashSet};
use std::fmt::Display;
use std::fs::File;
use std::io::Write as IoWrite;
use std::path::Path;

/// A graph of agent-to-agent commodity flows for a given year.
pub type AgentGraph = Graph<AgentGraphNode, AgentGraphEdge, Directed>;

#[derive(Eq, PartialEq, Clone, Hash, derive_more::Display)]
/// A node in an agent graph.
pub enum AgentGraphNode {
    /// A node representing an agent in a region
    #[display("{_0} | {_1}")]
    Agent(AgentID, RegionID),
    /// A source node for processes that have no inputs
    #[display("SOURCE")]
    Source,
    /// A sink node for processes that have no outputs
    #[display("SINK")]
    Sink,
}

#[derive(Eq, PartialEq, Clone, Hash, derive_more::Display)]
/// An edge in the agent graph.
pub enum AgentGraphEdge {
    /// A primary flow of a process installed in the given region for an agent.
    #[display("{_0} | {_1} | {_2}")]
    Primary(ProcessID, RegionID, AgentID),
    /// A secondary flow of a process installed in the given region for an agent.
    #[display("{_0} | {_1} | {_2}")]
    Secondary(ProcessID, RegionID, AgentID),
}

/// An agent in a particular region
pub type AgentRegion = (AgentID, RegionID);

/// Represents a set of agents which are solved together.
#[derive(PartialEq, Debug, Clone, Eq)]
pub enum AgentSet {
    /// A single agent in a region that isn't part of a cycle
    Single(AgentRegion),
    /// A group of agents which depend on one another, forming a cycle
    Cycle {
        /// The agents (in regions) in the cycle, in solve order
        agents: Vec<AgentRegion>,
        /// Primary processes of cycle agents which consume from an agent that appears earlier in
        /// the solve order, given as (process, region, agent that owns the process)
        feedback_processes: IndexSet<(ProcessID, RegionID, AgentID)>,
    },
    /// A layer of independent [`AgentSet`]s
    Layer(Vec<AgentSet>),
}

/// Format an agent and region as `agent|region`
fn format_agent_region((agent_id, region_id): &AgentRegion) -> String {
    format!("{agent_id}|{region_id}")
}

impl Display for AgentSet {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            AgentSet::Single(agent) => write!(f, "{}", format_agent_region(agent)),
            AgentSet::Cycle { agents, .. } => {
                write!(f, "({})", agents.iter().map(format_agent_region).join(", "))
            }
            AgentSet::Layer(sets) => write!(f, "[{}]", sets.iter().join(", ")),
        }
    }
}

/// Gets graph nodes for agents with a non-zero share of the external demand for a commodity in the
/// given region and year.
///
/// Agents with a share of zero are excluded, as they only supply their own assets.
fn get_agent_market_nodes(
    agents: &AgentMap,
    commodity_id: &CommodityID,
    region_id: &RegionID,
    year: u32,
) -> Vec<AgentGraphNode> {
    agents
        .values()
        .filter(|agent| {
            agent.regions.contains(region_id) && agent.has_external_share_of(commodity_id, year)
        })
        .map(|agent| AgentGraphNode::Agent(agent.id.clone(), region_id.clone()))
        .collect()
}

/// Gets the IDs of the processes an agent could own in the given region.
///
/// These are the processes of the agent's user assets plus those in its search space (for any
/// year). Whether a process is actually operating in a given year is determined separately.
fn get_ownable_process_ids<'a>(
    agent: &'a Agent,
    user_assets: &'a [UserAsset],
    region_id: &RegionID,
) -> HashSet<&'a ProcessID> {
    let user_asset_processes = user_assets
        .iter()
        .filter(|asset| asset.agent_id() == Some(&agent.id) && asset.region_id() == region_id)
        .map(|asset| asset.process_id());

    let searchable_processes = agent
        .search_space
        .iter()
        .filter(|((_, region, _), _)| region == region_id)
        .flat_map(|(_, search_space)| search_space.iter().map(|process| &process.id));

    user_asset_processes.chain(searchable_processes).collect()
}

/// Creates an agent-to-agent graph of commodity flows for a given year.
///
/// Each market node is mapped directly to its agent, so an agent is represented by a single node
/// even when it owns shares of multiple commodities. Any agent with a non-zero share of an input
/// commodity can supply it, unless the agent that could own the process is responsible for it (even
/// with a share of zero), in which case that agent supplies it alone. Outputs only serve the agent
/// that could own the process. Edges retain
/// the process, region, and agent that could own the process (see [`get_ownable_process_ids`]),
/// for processes operating in the year. Processes with no agent-supplied inputs (e.g. only OTH
/// flows) use the `Source` node, and those with no outputs the owning agent has a share of use the
/// `Sink` node.
///
/// An error is returned if an agent other than a portfolio agent could own a process with flows of
/// more than one commodity it is responsible for. Such agents solve each of their markets
/// separately, so cannot own processes which link them.
fn create_agent_graph_for_year(
    processes: &ProcessMap,
    agents: &AgentMap,
    user_assets: &[UserAsset],
    year: u32,
) -> Result<AgentGraph> {
    let mut graph = Graph::new();
    let mut node_index = HashMap::new();

    for agent in agents.values() {
        for region_id in &agent.regions {
            let ownable_process_ids = get_ownable_process_ids(agent, user_assets, region_id);

            for process in processes
                .values()
                .filter(|process| ownable_process_ids.contains(&process.id))
            {
                let Some(flows) = process.flows_for_year(&(region_id.clone(), year)) else {
                    // Process doesn't operate in this region/year
                    continue;
                };

                let (input_flows, output_flows): (Vec<_>, Vec<_>) = flows
                    .values()
                    .filter(|flow| flow.direction() != FlowDirection::Zero)
                    .partition(|flow| flow.direction() == FlowDirection::Input);

                let num_owned_flows = input_flows
                    .iter()
                    .chain(&output_flows)
                    .filter(|flow| agent.is_responsible_for(&flow.commodity.id, year))
                    .count();
                ensure!(
                    agent.agent_type == AgentType::Portfolio || num_owned_flows <= 1,
                    "Agent '{agent_id}' cannot own process '{process_id}' in region \
                     '{region_id}' in year {year}, as it has flows that cover more than one commodity \
                     the agent is responsible for. Only portfolio agents can own processes which \
                     link their markets.",
                    agent_id = agent.id,
                    process_id = process.id,
                );

                // Commodities enter a common regional market, so any agent with a non-zero share
                // can supply this process's input. The exception is an input which the owning agent
                // is responsible for (even with a share of zero): the owner meets all of its own
                // demand for it, so no other agent supplies it.
                let owner = AgentGraphNode::Agent(agent.id.clone(), region_id.clone());
                let mut inputs: IndexSet<_> = input_flows
                    .iter()
                    .flat_map(|flow| {
                        if agent.is_responsible_for(&flow.commodity.id, year) {
                            vec![owner.clone()]
                        } else {
                            get_agent_market_nodes(agents, &flow.commodity.id, region_id, year)
                        }
                    })
                    .collect();

                // Outputs only serve the demand portion of the owning agent. Outputs of commodities
                // the owner has no share of serve no agent. Keep each output's primary/secondary
                // status. Duplicates (e.g. several secondary outputs) collapse into one entry.
                let mut outputs: IndexSet<_> = output_flows
                    .iter()
                    .filter(|flow| agent.is_responsible_for(&flow.commodity.id, year))
                    .map(|flow| {
                        let is_primary =
                            process.primary_output.as_ref() == Some(&flow.commodity.id);
                        (owner.clone(), is_primary)
                    })
                    .collect();

                // Use `Source` node if no inputs, `Sink` node if no outputs
                if inputs.is_empty() {
                    inputs.insert(AgentGraphNode::Source);
                }
                if outputs.is_empty() {
                    outputs.insert((AgentGraphNode::Sink, false));
                }

                // Create edges from all inputs to all outputs. Edges from an agent to itself are
                // skipped, but the agent's node is still added, so that the agent is solved even
                // if it has no edges to other agents.
                for (input, (output, is_primary)) in iproduct!(inputs, outputs) {
                    let source_node_index = *node_index
                        .entry(input.clone())
                        .or_insert_with(|| graph.add_node(input.clone()));
                    let target_node_index = *node_index
                        .entry(output.clone())
                        .or_insert_with(|| graph.add_node(output.clone()));
                    if source_node_index == target_node_index {
                        continue;
                    }

                    let edge_kind: fn(ProcessID, RegionID, AgentID) -> AgentGraphEdge =
                        if is_primary {
                            AgentGraphEdge::Primary
                        } else {
                            AgentGraphEdge::Secondary
                        };
                    graph.add_edge(
                        source_node_index,
                        target_node_index,
                        edge_kind(process.id.clone(), region_id.clone(), agent.id.clone()),
                    );
                }
            }
        }
    }

    Ok(graph)
}

/// Builds agent graphs for each year, covering all agents and regions.
///
/// An error is returned if an agent could own a process which covers multiple commodities that it
/// owns, unless it is a portfolio agent.
pub fn build_agent_graphs_for_model(
    processes: &ProcessMap,
    agents: &AgentMap,
    user_assets: &[UserAsset],
    years: &[u32],
) -> Result<IndexMap<u32, AgentGraph>> {
    years
        .iter()
        .map(|&year| {
            let graph = create_agent_graph_for_year(processes, agents, user_assets, year)?;
            Ok((year, graph))
        })
        .collect()
}

/// Determines the order in which agents should be solved, grouped into layers and cycles.
///
/// Steps:
/// 1. Remove `Source` and `Sink` nodes, which are not agents.
/// 2. Condense strongly connected components (cycles between agents) into single nodes, and order
///    the agents within each one (see `order_scc`). These become `AgentSet::Cycle`s.
/// 3. Perform a topological sort on the condensed graph.
/// 4. Compute layers based on the topological order, grouping independent sets into
///    `AgentSet::Layer`s (see [`compute_layers`]).
///
/// # Returns
///
/// A Vec of `AgentSet`s in the order they should be solved, with downstream agents first. Cycles
/// are grouped into `AgentSet::Cycle`s and independent sets into `AgentSet::Layer`s. An error is
/// returned if the agents in a cycle cannot be ordered.
pub fn solve_agent_order(graph: &AgentGraph) -> Result<Vec<AgentSet>> {
    // Keep only agents. Each node's weight is its index in the agent graph.
    let agents_only = graph.filter_map(
        |idx, node| matches!(node, AgentGraphNode::Agent(..)).then_some(idx),
        |_, edge| Some(edge.clone()),
    );

    // Condense strongly connected components, so that each node holds the agent graph indices of
    // one or more agents
    let mut condensed_graph = condensation(agents_only, true);

    // Order the agents within each strongly connected component
    for scc in condensed_graph.node_weights_mut() {
        if scc.len() > 1 {
            order_scc(graph, scc)?;
        }
    }

    // Convert each node to an `AgentSet`
    let agent_set_graph = condensed_graph.map(|_, scc| to_agent_set(graph, scc), |_, e| e.clone());

    // Perform a topological sort on the condensed graph
    // We can safely unwrap because `toposort` will only return an error in case of cycles, which
    // have been condensed
    let order = toposort(&agent_set_graph, None).unwrap();

    Ok(compute_layers(&agent_set_graph, &order, AgentSet::Layer))
}

/// Solves the agent order for each year, given the agent graphs
pub fn solve_agent_order_for_model(
    agent_graphs: &IndexMap<u32, AgentGraph>,
) -> Result<HashMap<u32, Vec<AgentSet>>> {
    agent_graphs
        .iter()
        .map(|(&year, graph)| {
            let order = solve_agent_order(graph)
                .with_context(|| format!("Could not solve agent order for year {year}"))?;
            Ok((year, order))
        })
        .collect()
}

/// Get the agent and region at a node of the agent graph
fn agent_region(graph: &AgentGraph, idx: NodeIndex) -> AgentRegion {
    match &graph[idx] {
        AgentGraphNode::Agent(agent_id, region_id) => (agent_id.clone(), region_id.clone()),
        _ => panic!("Strongly connected components should only contain agents"),
    }
}

/// Convert the agent graph indices of a strongly connected component into an `AgentSet`
///
/// Components with one agent become `AgentSet::Single`, and those with multiple agents become
/// `AgentSet::Cycle`, which expects the component to already be in solve order (see
/// [`order_scc`]).
fn to_agent_set(graph: &AgentGraph, scc: &[NodeIndex]) -> AgentSet {
    match scc {
        [idx] => AgentSet::Single(agent_region(graph, *idx)),
        [_, _, ..] => AgentSet::Cycle {
            agents: scc.iter().map(|&idx| agent_region(graph, idx)).collect(),
            feedback_processes: find_feedback_processes(graph, scc),
        },
        [] => panic!("unexpected empty SCC"),
    }
}

/// Find the feedback processes for an ordered strongly connected component (SCC).
///
/// A feedback process is a primary process producing for an SCC agent which consumes from another
/// SCC agent that appears earlier in the solve order, so the earlier agent cannot know about its
/// demand when it is solved.
fn find_feedback_processes(
    graph: &AgentGraph,
    scc: &[NodeIndex],
) -> IndexSet<(ProcessID, RegionID, AgentID)> {
    feedback_edges(graph, scc)
        // Keep the primary processes
        .filter_map(|edge| match edge {
            AgentGraphEdge::Primary(process_id, region_id, agent_id) => {
                Some((process_id.clone(), region_id.clone(), agent_id.clone()))
            }
            AgentGraphEdge::Secondary(..) => None,
        })
        .collect()
}

/// Order the agents in a strongly connected component (SCC) using a mixed-integer linear program.
///
/// The agents in an SCC (i.e. a cycle) depend on one another, so they cannot be put in an order
/// that respects every dependency. The order is found using [`order_scc_nodes`], where:
/// * An edge from agent `i` to agent `j` within the SCC penalises placing `i` before `j`. Parallel
///   edges (and secondary flows) count once.
/// * Agents with an edge to an agent outside the SCC are given a small bias to be placed earlier.
///   Edges to the `Sink` do not count.
/// * Each agent must keep at least one primary process which is not a feedback process, i.e. one
///   whose inputs from within the SCC all come from agents later in the order. Processes fed by
///   `Source`, or by agents outside the SCC, always qualify.
///
/// `scc` holds the agent graph indices of the SCC's agents, and is sorted in place into the final
/// order. An error is returned if the MILP cannot be solved (e.g. if no agent in the SCC has a
/// primary process that doesn't depend on the cycle).
fn order_scc(graph: &AgentGraph, scc: &mut [NodeIndex]) -> Result<()> {
    const EXTERNAL_BIAS: f64 = 0.1;
    let n = scc.len();

    // Build a fast lookup from agent graph index to position in the SCC slice
    let index_position: HashMap<_, _> = scc
        .iter()
        .enumerate()
        .map(|(pos, &idx)| (idx, pos))
        .collect();

    // Record whether any edge inside the SCC goes from agent i to agent j; these become penalties
    let mut penalties = vec![vec![0.0f64; n]; n];
    let mut has_external_outgoing = vec![false; n];
    for (i, &idx) in scc.iter().enumerate() {
        for edge in graph.edges_directed(idx, Direction::Outgoing) {
            if let Some(&j) = index_position.get(&edge.target()) {
                penalties[i][j] = 1.0;
            } else if matches!(graph[edge.target()], AgentGraphNode::Agent(..)) {
                has_external_outgoing[i] = true;
            }
        }
    }

    // Bias: penalise putting any other agent before an agent with edges to outside the SCC
    for (j, _) in has_external_outgoing
        .iter()
        .enumerate()
        .filter(|&(_, &e)| e)
    {
        for (i, row) in penalties.iter_mut().enumerate() {
            if i != j {
                row[j] += EXTERNAL_BIAS;
            }
        }
    }

    // Group each agent's primary producers by process, collecting the positions of each
    // producer's inputs from within the SCC (excluding the agent itself)
    let producers: Vec<Vec<Vec<usize>>> = scc
        .iter()
        .enumerate()
        .map(|(i, &idx)| {
            let mut producers: IndexMap<&AgentGraphEdge, Vec<usize>> = IndexMap::new();
            for edge in graph.edges_directed(idx, Direction::Incoming) {
                if matches!(edge.weight(), AgentGraphEdge::Primary(..)) {
                    let input_position = index_position.get(&edge.source()).filter(|&&j| j != i);
                    producers
                        .entry(edge.weight())
                        .or_default()
                        .extend(input_position);
                }
            }
            producers.into_values().collect()
        })
        .collect();

    let order = order_scc_nodes(&penalties, &producers).with_context(|| {
        format!(
            "Could not find a valid order for circular dependency {} between agents. \
            Check that at least one agent in this cycle has a primary process that does not \
            depend on the cycle.",
            to_agent_set(graph, scc)
        )
    })?;

    // Rewrite the SCC in the new order
    let ordered: Vec<_> = order.into_iter().map(|i| scc[i]).collect();
    scc.copy_from_slice(&ordered);

    Ok(())
}

/// Gets custom DOT attributes for edges in an agent graph.
fn get_agent_edge_attributes(_: &AgentGraph, edge_ref: EdgeReference<AgentGraphEdge>) -> String {
    match edge_ref.weight() {
        // Use dashed lines for secondary flows
        AgentGraphEdge::Secondary(..) => "style=dashed".to_string(),
        // Other edges use default attributes
        AgentGraphEdge::Primary(..) => String::new(),
    }
}

/// Saves agent graphs to file
///
/// The graphs are saved as DOT files to the specified output path, one file per year, with a
/// `_agents` suffix.
pub fn save_agent_graphs_for_model(
    agent_graphs: &IndexMap<u32, AgentGraph>,
    output_path: &Path,
) -> Result<()> {
    for (year, graph) in agent_graphs {
        let dot = Dot::with_attr_getters(graph, &[], &get_agent_edge_attributes, &|_, _| {
            String::new()
        });
        let mut file = File::create(output_path.join(format!("{year}_agents.dot")))?;
        write!(file, "{dot}")?;
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::agent::{Agent, AgentID, AgentSearchSpaceMap};
    use crate::commodity::Commodity;
    use crate::fixture::{agents, assert_error, svd_commodity};
    use crate::process::{FlowType, Process, ProcessFlow};
    use crate::units::{ActivityPerCapacity, Dimensionless, FlowPerActivity, MoneyPerFlow};
    use indexmap::{IndexSet, indexmap};
    use petgraph::visit::EdgeRef;
    use rstest::rstest;
    use std::sync::Arc;

    fn commodity(id: &str) -> Arc<Commodity> {
        let mut commodity = svd_commodity();
        commodity.id = id.into();
        Arc::new(commodity)
    }

    fn process_flow(commodity: Arc<Commodity>, coefficient: f64) -> ProcessFlow {
        ProcessFlow {
            commodity,
            coeff: FlowPerActivity(coefficient),
            kind: FlowType::Fixed,
            cost: MoneyPerFlow(0.0),
        }
    }

    fn process_with_flows(
        id: &str,
        region_id: &RegionID,
        year: u32,
        flows: IndexMap<CommodityID, ProcessFlow>,
        primary_output: Option<CommodityID>,
    ) -> Arc<Process> {
        Arc::new(Process {
            id: id.into(),
            description: String::new(),
            years: year..=year,
            activity_limits: HashMap::new(),
            flows: HashMap::from([((region_id.clone(), year), Arc::new(flows))]),
            parameters: HashMap::new(),
            regions: IndexSet::from([region_id.clone()]),
            primary_output,
            capacity_to_activity: ActivityPerCapacity(1.0),
            investment_constraints: HashMap::new(),
            tranche_size: None,
        })
    }

    fn agent_with_share(
        template: &Agent,
        id: AgentID,
        commodity: &Commodity,
        region_id: &RegionID,
        year: u32,
        process: Option<Arc<Process>>,
    ) -> Agent {
        let mut agent = template.clone();
        agent.id = id;
        agent.commodity_portions.clear();
        agent
            .commodity_portions
            .insert((commodity.id.clone(), year), Dimensionless(0.5));
        if let Some(process) = process {
            agent.search_space = AgentSearchSpaceMap::from([(
                (commodity.id.clone(), region_id.clone(), year),
                Arc::new(vec![process]),
            )]);
        }
        agent
    }

    fn graph_node(graph: &AgentGraph, expected: &AgentGraphNode) -> NodeIndex {
        graph
            .node_indices()
            .find(|&node| &graph[node] == expected)
            .unwrap()
    }

    fn has_edge<N>(
        graph: &Graph<N, AgentGraphEdge, Directed>,
        source: NodeIndex,
        target: NodeIndex,
        expected_edge: &AgentGraphEdge,
    ) -> bool {
        graph.edge_references().any(|edge| {
            edge.source() == source && edge.target() == target && edge.weight() == expected_edge
        })
    }

    #[test]
    fn graph_connects_outputs_only_to_owning_agent() {
        let region_id: RegionID = "GBR".into();
        let input_commodity = commodity("commodity1");
        let primary_commodity = commodity("commodity2");
        let secondary_commodity = commodity("commodity3");
        let year = 2020;
        let process = process_with_flows(
            "producer",
            &region_id,
            year,
            indexmap! {
                input_commodity.id.clone() => process_flow(input_commodity.clone(), -1.0),
                primary_commodity.id.clone() => process_flow(primary_commodity.clone(), 1.0),
                secondary_commodity.id.clone() => process_flow(secondary_commodity.clone(), 1.0),
            },
            Some(primary_commodity.id.clone()),
        );
        let processes = indexmap! {process.id.clone() => process.clone()};
        let mut agents = agents(IndexSet::from([region_id.clone()]));
        let input_agent_id: AgentID = "agent1".into();
        let process_agent_id: AgentID = "agent2".into();
        let other_shareholder_id: AgentID = "agent3".into();
        agents
            .get_mut(&input_agent_id)
            .unwrap()
            .commodity_portions
            .insert((input_commodity.id.clone(), year), Dimensionless(0.5));
        let template = agents[&input_agent_id].clone();
        let mut process_agent = agent_with_share(
            &template,
            process_agent_id.clone(),
            &primary_commodity,
            &region_id,
            year,
            Some(process.clone()),
        );
        process_agent
            .commodity_portions
            .insert((secondary_commodity.id.clone(), year), Dimensionless(0.5));
        agents.insert(process_agent_id.clone(), process_agent);
        // Shares both output commodities but doesn't own the process
        let mut other_shareholder = agent_with_share(
            &template,
            other_shareholder_id.clone(),
            &primary_commodity,
            &region_id,
            year,
            None,
        );
        other_shareholder
            .commodity_portions
            .insert((secondary_commodity.id.clone(), year), Dimensionless(0.5));
        agents.insert(other_shareholder_id.clone(), other_shareholder);

        let graphs = build_agent_graphs_for_model(&processes, &agents, &[], &[year]).unwrap();
        let graph = &graphs[&year];

        assert_eq!(graph.node_count(), 2);
        assert_eq!(graph.edge_count(), 2);
        let input_node = graph_node(
            graph,
            &AgentGraphNode::Agent(input_agent_id.clone(), region_id.clone()),
        );
        let owner_node = graph_node(
            graph,
            &AgentGraphNode::Agent(process_agent_id.clone(), region_id.clone()),
        );
        assert!(!graph.node_weights().any(|node| {
            node == &AgentGraphNode::Agent(other_shareholder_id.clone(), region_id.clone())
        }));

        assert!(has_edge(
            graph,
            input_node,
            owner_node,
            &AgentGraphEdge::Primary(
                "producer".into(),
                region_id.clone(),
                process_agent_id.clone(),
            ),
        ));
        assert!(has_edge(
            graph,
            input_node,
            owner_node,
            &AgentGraphEdge::Secondary("producer".into(), region_id, process_agent_id),
        ));
    }

    #[rstest]
    #[case::competitive_input(AgentType::Competitive, -1.0, false)]
    #[case::population_secondary_output(AgentType::Population, 1.0, false)]
    #[case::portfolio(AgentType::Portfolio, -1.0, true)]
    fn graph_only_portfolio_agents_link_markets(
        #[case] agent_type: AgentType,
        #[case] coeff: f64,
        #[case] expected_ok: bool,
    ) {
        // A process producing commodity A with a flow of commodity B, both of which the agent has a
        // share of
        let region_id: RegionID = "GBR".into();
        let commodity_a = commodity("A");
        let commodity_b = commodity("B");
        let year = 2020;
        let process = process_with_flows(
            "process",
            &region_id,
            year,
            indexmap! {
                commodity_a.id.clone() => process_flow(commodity_a.clone(), 1.0),
                commodity_b.id.clone() => process_flow(commodity_b.clone(), coeff),
            },
            Some(commodity_a.id.clone()),
        );
        let processes = indexmap! {process.id.clone() => process.clone()};
        let template = agents(IndexSet::from([region_id.clone()]))["agent1"].clone();
        let mut agent = agent_with_share(
            &template,
            "agent1".into(),
            &commodity_a,
            &region_id,
            year,
            Some(process),
        );
        agent.agent_type = agent_type;
        agent
            .commodity_portions
            .insert((commodity_b.id.clone(), year), Dimensionless(0.5));
        let agents = indexmap! {agent.id.clone() => agent};

        let result = build_agent_graphs_for_model(&processes, &agents, &[], &[year]);
        assert_eq!(result.is_ok(), expected_ok);
    }

    #[test]
    fn graph_preserves_source_and_sink_edges() {
        let region_id: RegionID = "GBR".into();
        let input_commodity = commodity("input");
        let output_commodity = commodity("output");
        let year = 2020;
        let source_process = process_with_flows(
            "source_process",
            &region_id,
            year,
            indexmap! {
                output_commodity.id.clone() => process_flow(output_commodity.clone(), 1.0),
            },
            Some(output_commodity.id.clone()),
        );
        let sink_process = process_with_flows(
            "sink_process",
            &region_id,
            year,
            indexmap! {
                input_commodity.id.clone() => process_flow(input_commodity.clone(), -1.0),
            },
            None,
        );

        let processes = indexmap! {
            source_process.id.clone() => source_process.clone(),
            sink_process.id.clone() => sink_process.clone(),
        };
        let mut agents = agents(IndexSet::from([region_id.clone()]));
        let template = agents.values().next().unwrap().clone();
        agents.clear();
        let input_agent_id: AgentID = "input_agent".into();
        let output_agent_id: AgentID = "output_agent".into();
        let input_agent = agent_with_share(
            &template,
            input_agent_id.clone(),
            &input_commodity,
            &region_id,
            year,
            Some(sink_process),
        );
        let output_agent = agent_with_share(
            &template,
            output_agent_id.clone(),
            &output_commodity,
            &region_id,
            year,
            Some(source_process),
        );
        agents.insert(input_agent_id.clone(), input_agent);
        agents.insert(output_agent_id.clone(), output_agent);

        let graphs = build_agent_graphs_for_model(&processes, &agents, &[], &[year]).unwrap();
        let graph = &graphs[&year];
        let input_node = graph_node(
            graph,
            &AgentGraphNode::Agent(input_agent_id.clone(), region_id.clone()),
        );
        let output_node = graph_node(
            graph,
            &AgentGraphNode::Agent(output_agent_id.clone(), region_id.clone()),
        );
        let source_node = graph_node(graph, &AgentGraphNode::Source);
        let sink_node = graph_node(graph, &AgentGraphNode::Sink);

        assert_eq!(graph.node_count(), 4);
        assert_eq!(graph.edge_count(), 2);
        assert!(has_edge(
            graph,
            source_node,
            output_node,
            &AgentGraphEdge::Primary("source_process".into(), region_id.clone(), output_agent_id),
        ));
        assert!(has_edge(
            graph,
            input_node,
            sink_node,
            &AgentGraphEdge::Secondary("sink_process".into(), region_id, input_agent_id),
        ));
    }

    /// Parse an agent name of the form `agent` or `agent@region` (the region defaults to "GBR")
    fn parse_agent(name: &str) -> AgentRegion {
        let (agent, region) = name.split_once('@').unwrap_or((name, "GBR"));
        (agent.into(), region.into())
    }

    /// Create an agent graph from `(input, output)` edges. The names `SOURCE` and `SINK` refer to
    /// the corresponding special nodes; all other names are agents, optionally with a region (see
    /// `parse_agent`). The processes are owned by "agent" in the region of the edge.
    fn agent_graph(edges: &[(&str, &str)]) -> AgentGraph {
        let mut graph = AgentGraph::new();
        for &(input, output) in edges {
            let mut region_id = None;
            let [source, target] = [input, output].map(|name| {
                let node = match name {
                    "SOURCE" => AgentGraphNode::Source,
                    "SINK" => AgentGraphNode::Sink,
                    _ => {
                        let (agent_id, region) = parse_agent(name);
                        region_id = Some(region.clone());
                        AgentGraphNode::Agent(agent_id, region)
                    }
                };
                graph
                    .node_indices()
                    .find(|&idx| graph[idx] == node)
                    .unwrap_or_else(|| graph.add_node(node))
            });
            let process_id = format!("{input}_to_{output}");
            graph.add_edge(
                source,
                target,
                AgentGraphEdge::Primary(
                    process_id.into(),
                    region_id.expect("Edge must include an agent"),
                    "agent".into(),
                ),
            );
        }
        graph
    }

    #[rstest]
    #[case::linear(&[("a", "b"), ("b", "c")], &["c", "b", "a"])]
    #[case::diamond(&[("a", "b"), ("a", "c"), ("b", "d"), ("c", "d")], &["d", "[b, c]", "a"])]
    #[case::disconnected(&[("a", "b"), ("c", "d")], &["[b, d]", "[a, c]"])]
    #[case::uneven_branches(&[("a", "b"), ("b", "c"), ("a", "c"), ("d", "c")], &["c", "b", "[a, d]"])]
    #[case::parallel_edges(&[("a", "b"), ("a", "b")], &["b", "a"])]
    #[case::source_and_sink(&[("SOURCE", "a"), ("a", "b"), ("b", "SINK")], &["b", "a"])]
    #[case::source_and_sink_do_not_add_ranks(
        &[("SOURCE", "a"), ("SOURCE", "b"), ("b", "SINK"), ("c", "SINK")],
        &["[a, b, c]"]
    )]
    fn solve_agent_order_layers(#[case] edges: &[(&str, &str)], #[case] expected: &[&str]) {
        let order = solve_agent_order(&agent_graph(edges))
            .unwrap()
            .iter()
            .map(|set| set.to_string().replace("|GBR", ""))
            .collect::<Vec<_>>();
        assert_eq!(order, expected);
    }

    /// Create an `AgentSet::Cycle` from agent names (see `parse_agent`) and the processes that
    /// feed back, which are owned by "agent" in the region "GBR" (see `agent_graph`)
    fn cycle(agents: &[&str], feedback_processes: &[&str]) -> AgentSet {
        AgentSet::Cycle {
            agents: agents.iter().map(|&agent| parse_agent(agent)).collect(),
            feedback_processes: feedback_processes
                .iter()
                .map(|&process| (process.into(), "GBR".into(), "agent".into()))
                .collect(),
        }
    }

    fn single(agent: &str) -> AgentSet {
        AgentSet::Single(parse_agent(agent))
    }

    #[rstest]
    #[case::simple_cycle(
        // Cycle a <- b <- c <- a, where c also feeds downstream agent x, and b is fed by agent y
        // upstream of the cycle. See the doc comment of `graph::markets::order_scc`.
        &[("b", "a"), ("c", "b"), ("a", "c"), ("c", "x"), ("y", "b")],
        &[single("x"), cycle(&["c", "a", "b"], &["c_to_b"]), single("y")]
    )]
    #[case::source_supply(
        // As above, but b is fed by `Source` rather than an upstream agent
        &[("b", "a"), ("c", "b"), ("a", "c"), ("c", "x"), ("SOURCE", "b")],
        &[single("x"), cycle(&["c", "a", "b"], &["c_to_b"])]
    )]
    #[case::sink_is_not_external(
        // a feeds only the sink, so has no bias to go earlier. Both are supplied from outside.
        &[("a", "b"), ("b", "a"), ("SOURCE", "a"), ("SOURCE", "b"), ("a", "SINK")],
        &[cycle(&["a", "b"], &["a_to_b"])]
    )]
    fn solve_agent_order_cycles(#[case] edges: &[(&str, &str)], #[case] expected: &[AgentSet]) {
        assert_eq!(solve_agent_order(&agent_graph(edges)).unwrap(), expected);
    }

    #[test]
    fn solve_agent_order_cycle_in_layer() {
        // The cycle (a, b) is independent of d, so they share a layer
        let graph = agent_graph(&[
            ("SOURCE", "a"),
            ("a", "b"),
            ("b", "a"),
            ("SOURCE", "d"),
            ("d", "SINK"),
        ]);
        let order = solve_agent_order(&graph).unwrap();
        assert_eq!(order.len(), 1);
        let AgentSet::Layer(sets) = &order[0] else {
            panic!("Expected a layer");
        };
        assert_eq!(sets.len(), 2);
        assert!(sets.contains(&single("d")));
        assert!(sets.iter().any(|set| matches!(set, AgentSet::Cycle { .. })));
    }

    #[test]
    fn solve_agent_order_closed_cycle() {
        // A cycle with no supply from outside it
        let graph = agent_graph(&[("a", "b"), ("b", "a")]);
        assert_error!(
            solve_agent_order(&graph),
            "Could not find a valid order for circular dependency (a|GBR, b|GBR) between agents. \
             Check that at least one agent in this cycle has a primary process that does not \
             depend on the cycle."
        );
    }
}
