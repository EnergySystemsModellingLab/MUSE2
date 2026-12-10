//! Module for creating and analysing agent-to-agent commodity flow graphs
use crate::agent::{AgentID, AgentMap};
use crate::commodity::CommodityID;
use crate::graph::ordering::order_scc_nodes;
use crate::process::{FlowDirection, Process, ProcessFlow, ProcessID, ProcessMap};
use crate::region::RegionID;
use anyhow::{Context, Result};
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
use std::sync::Arc;

/// A graph of agent-to-agent commodity flows for a given year.
pub type AgentGraph = Graph<AgentGraphNode, GraphEdge, Directed>;

#[derive(Eq, PartialEq, Clone, Hash, derive_more::Display)]
/// A node in an agent graph.
pub enum AgentGraphNode {
    /// A node representing an agent
    #[display("{_0}")]
    Agent(AgentID),
    /// A source node for processes that have no inputs
    #[display("SOURCE")]
    Source,
    /// A sink node for processes that have no outputs
    #[display("SINK")]
    Sink,
}

#[derive(Eq, PartialEq, Clone, Hash, derive_more::Display)]
/// An edge in the agent graph.
pub enum GraphEdge {
    /// A primary flow of a process installed in the given region for an agent.
    #[display("{_0} | {_1} | {_2}")]
    Primary(ProcessID, RegionID, AgentID),
    /// A secondary flow of a process installed in the given region for an agent.
    #[display("{_0} | {_1} | {_2}")]
    Secondary(ProcessID, RegionID, AgentID),
}

/// Represents a set of agents which are solved together.
#[derive(PartialEq, Debug, Clone, Eq)]
pub enum AgentSet {
    /// A single agent that isn't part of a cycle
    Single(AgentID),
    /// A group of agents which depend on one another, forming a cycle
    Cycle {
        /// The agents in the cycle, in solve order
        agents: Vec<AgentID>,
        /// Primary processes of cycle agents which consume from an agent that appears earlier in
        /// the solve order, given as (process, region, agent that owns the process)
        feedback_processes: IndexSet<(ProcessID, RegionID, AgentID)>,
    },
    /// A layer of independent [`AgentSet`]s
    Layer(Vec<AgentSet>),
}

impl Display for AgentSet {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            AgentSet::Single(agent_id) => write!(f, "{agent_id}"),
            AgentSet::Cycle { agents, .. } => write!(f, "({})", agents.iter().join(", ")),
            AgentSet::Layer(sets) => write!(f, "[{}]", sets.iter().join(", ")),
        }
    }
}

/// Helper function to return a possible flow operating in the requested year
///
/// We are only interested in the flow directions, which are constant across years. This
/// function checks whether the process can be operating in the target region and year and, if so,
/// returns its flows. It considers both the commission year and the process lifetime, since a
/// process may operate for years after its commission window. If the process cannot be operating
/// in the target region/year, `None` is returned.
fn get_flow_for_year(
    process: &Process,
    target: (RegionID, u32),
) -> Option<Arc<IndexMap<CommodityID, ProcessFlow>>> {
    // If its already in the map, we return it
    if process.flows.contains_key(&target) {
        return process.flows.get(&target).cloned();
    }

    // Otherwise we try to find one that operates in the target year. It is assumed that
    // parameters are defined for at least the same (region, year) combinations as flows.
    let (target_region, target_year) = target;
    for ((region, year), value) in &process.flows {
        if *region != target_region {
            continue;
        }
        if year + process.parameters[&(region.clone(), *year)].lifetime >= target_year {
            return Some(value.clone());
        }
    }
    None
}

/// Gets graph nodes for agents with a share of a commodity in the given region and year.
fn get_agent_market_nodes(
    agents: &AgentMap,
    commodity_id: &CommodityID,
    region_id: &RegionID,
    year: u32,
) -> Vec<AgentGraphNode> {
    agents
        .values()
        .filter(|agent| {
            agent.regions.contains(region_id)
                && agent
                    .commodity_portions
                    .contains_key(&(commodity_id.clone(), year))
        })
        .map(|agent| AgentGraphNode::Agent(agent.id.clone()))
        .collect()
}

/// Creates an agent-to-agent graph of commodity flows for a given year.
///
/// Each market node is mapped directly to its agent, so an agent is represented by a single node
/// even when it owns shares of multiple commodities. Edges retain the process, region, and agent
/// whose search space includes the process. Processes without inputs or outputs use `Source` and
/// `Sink` nodes, respectively.
fn create_agent_graph_for_year(processes: &ProcessMap, agents: &AgentMap, year: u32) -> AgentGraph {
    let mut graph = Graph::new();
    let mut node_index = HashMap::new();

    for agent in agents.values() {
        for region_id in &agent.regions {
            // A process may appear in multiple commodity-specific search spaces.
            let search_space_process_ids: HashSet<_> = agent
                .search_space
                .iter()
                .filter(|((_, search_region, search_year), _)| {
                    search_region == region_id && *search_year == year
                })
                .flat_map(|(_, search_space)| search_space.iter().map(|process| &process.id))
                .collect();

            for process in processes
                .values()
                .filter(|process| search_space_process_ids.contains(&process.id))
            {
                let Some(flows) = get_flow_for_year(process, (region_id.clone(), year)) else {
                    // Process doesn't operate in this region/year
                    continue;
                };

                let (input_flows, output_flows): (Vec<_>, Vec<_>) = flows
                    .values()
                    .partition(|flow| flow.direction() == FlowDirection::Input);

                // Commodities enter a common regional market, so any agent with a share can
                // supply this process's input.
                let mut inputs: Vec<_> = input_flows
                    .iter()
                    .flat_map(|flow| {
                        get_agent_market_nodes(agents, &flow.commodity.id, region_id, year)
                    })
                    .collect();
                // Keep each output's primary/secondary status while mapping its market to agents.
                let mut outputs: Vec<_> = output_flows
                    .iter()
                    .flat_map(|flow| {
                        let is_primary =
                            process.primary_output.as_ref() == Some(&flow.commodity.id);
                        get_agent_market_nodes(agents, &flow.commodity.id, region_id, year)
                            .into_iter()
                            .map(move |node| (node, is_primary))
                    })
                    .collect();

                // Use `Source` node if no inputs, `Sink` node if no outputs
                if input_flows.is_empty() {
                    inputs.push(AgentGraphNode::Source);
                }
                if output_flows.is_empty() {
                    outputs.push((AgentGraphNode::Sink, false));
                }

                // Skip processes when no owned market is available on either side.
                if inputs.is_empty() || outputs.is_empty() {
                    continue;
                }

                // Create edges from all inputs to all outputs.
                // Multiple markets owned by the same agent can create parallel edges. Edges from
                // an agent to itself are skipped,.
                for (input, (output, is_primary)) in iproduct!(inputs, outputs) {
                    if input == output {
                        continue;
                    }
                    let source_node_index = *node_index
                        .entry(input.clone())
                        .or_insert_with(|| graph.add_node(input.clone()));
                    let target_node_index = *node_index
                        .entry(output.clone())
                        .or_insert_with(|| graph.add_node(output.clone()));

                    graph.add_edge(
                        source_node_index,
                        target_node_index,
                        if is_primary {
                            GraphEdge::Primary(
                                process.id.clone(),
                                region_id.clone(),
                                agent.id.clone(),
                            )
                        } else {
                            GraphEdge::Secondary(
                                process.id.clone(),
                                region_id.clone(),
                                agent.id.clone(),
                            )
                        },
                    );
                }
            }
        }
    }

    graph
}

/// Builds agent graphs for each year, covering all agents and regions.
pub fn build_agent_graphs_for_model(
    processes: &ProcessMap,
    agents: &AgentMap,
    years: &[u32],
) -> IndexMap<u32, AgentGraph> {
    years
        .iter()
        .map(|&year| {
            let graph = create_agent_graph_for_year(processes, agents, year);
            (year, graph)
        })
        .collect()
}

/// Determines the order in which agents should be solved, grouped into layers and cycles.
///
/// Steps:
/// 1. Remove `Source` and `Sink` nodes, which are not agents.
/// 2. Condense strongly connected components (cycles between agents) into single nodes, and order
///    the agents within each one (see [`order_scc`]). These become `AgentSet::Cycle`s.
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
        |idx, node| matches!(node, AgentGraphNode::Agent(_)).then_some(idx),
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

    Ok(compute_layers(&agent_set_graph, &order))
}

/// Get the ID of the agent at a node of the agent graph
fn agent_id(graph: &AgentGraph, idx: NodeIndex) -> AgentID {
    match &graph[idx] {
        AgentGraphNode::Agent(agent_id) => agent_id.clone(),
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
        [idx] => AgentSet::Single(agent_id(graph, *idx)),
        [_, _, ..] => AgentSet::Cycle {
            agents: scc.iter().map(|&idx| agent_id(graph, idx)).collect(),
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
    scc.iter()
        .enumerate()
        // Get edges into each agent from agents earlier in the order
        .flat_map(|(i, &idx)| {
            graph
                .edges_directed(idx, Direction::Incoming)
                .filter(move |edge| scc[..i].contains(&edge.source()))
        })
        // Keep the primary processes
        .filter_map(|edge| match edge.weight() {
            GraphEdge::Primary(process_id, region_id, agent_id) => {
                Some((process_id.clone(), region_id.clone(), agent_id.clone()))
            }
            GraphEdge::Secondary(..) => None,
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
            } else if matches!(graph[edge.target()], AgentGraphNode::Agent(_)) {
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
            let mut producers: IndexMap<&GraphEdge, Vec<usize>> = IndexMap::new();
            for edge in graph.edges_directed(idx, Direction::Incoming) {
                if matches!(edge.weight(), GraphEdge::Primary(..)) {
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

/// Compute layers of agent sets from the topological order
///
/// The rank of each set is the length of the longest path from any root set to it. Sets with the
/// same rank are independent and can be solved together, so they are grouped into an
/// `AgentSet::Layer`. Ranks are returned from highest (leaf sets) to lowest (root sets). A set
/// alone in its rank is left as is (i.e. `Single` or `Cycle`).
///
/// # Arguments
///
/// * `graph` - A graph of agent sets with no cycles. Any cycles MUST have already been condensed.
/// * `order` - The topological order of the graph nodes, computed using `petgraph::algo::toposort`
fn compute_layers(
    graph: &Graph<AgentSet, GraphEdge, Directed>,
    order: &[NodeIndex],
) -> Vec<AgentSet> {
    // Update the rank of each node's successors to be at least one more than its own, traversing
    // in topological order so that its rank is final by the time it is visited
    let mut ranks = vec![0; graph.node_count()];
    for &node in order {
        let rank = ranks[node.index()];
        for successor in graph.neighbors_directed(node, Direction::Outgoing) {
            let successor_rank = &mut ranks[successor.index()];
            *successor_rank = (*successor_rank).max(rank + 1);
        }
    }

    // Group sets by rank. `condensation` returns components in reverse of the order they were
    // discovered in, so reverse to keep sets in the same order as in the agent graph.
    let max_rank = ranks.iter().copied().max().unwrap_or(0);
    let mut groups = vec![Vec::new(); max_rank + 1];
    for node in graph.node_indices().rev() {
        groups[ranks[node.index()]].push(graph[node].clone());
    }

    // Ranks are contiguous, so only an empty graph produces an empty group
    groups
        .into_iter()
        .rev()
        .filter(|group| !group.is_empty())
        .map(|mut group| {
            if group.len() == 1 {
                group.remove(0)
            } else {
                AgentSet::Layer(group)
            }
        })
        .collect()
}

/// Gets custom DOT attributes for edges in an agent graph.
fn get_agent_edge_attributes(_: &AgentGraph, edge_ref: EdgeReference<GraphEdge>) -> String {
    match edge_ref.weight() {
        // Use dashed lines for secondary flows
        GraphEdge::Secondary(..) => "style=dashed".to_string(),
        // Other edges use default attributes
        GraphEdge::Primary(..) => String::new(),
    }
}

/// Saves agent graphs to file
///
/// The graphs are saved as DOT files to the specified output path, one file per year, with a
/// `_v3` suffix.
pub fn save_agent_graphs_for_model(
    agent_graphs: &IndexMap<u32, AgentGraph>,
    output_path: &Path,
) -> Result<()> {
    for (year, graph) in agent_graphs {
        let dot = Dot::with_attr_getters(graph, &[], &get_agent_edge_attributes, &|_, _| {
            String::new()
        });
        let mut file = File::create(output_path.join(format!("{year}_v3.dot")))?;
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
    use crate::process::{FlowType, ProcessFlow};
    use crate::units::{ActivityPerCapacity, Dimensionless, FlowPerActivity, MoneyPerFlow};
    use indexmap::{IndexSet, indexmap};
    use petgraph::visit::EdgeRef;
    use rstest::rstest;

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
        graph: &Graph<N, GraphEdge, Directed>,
        source: NodeIndex,
        target: NodeIndex,
        expected_edge: &GraphEdge,
    ) -> bool {
        graph.edge_references().any(|edge| {
            edge.source() == source && edge.target() == target && edge.weight() == expected_edge
        })
    }

    #[test]
    fn graph_connects_shared_markets_only_to_agents_with_shares() {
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
        let secondary_owner_id: AgentID = "agent3".into();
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
        let secondary_owner = agent_with_share(
            &template,
            secondary_owner_id.clone(),
            &secondary_commodity,
            &region_id,
            year,
            None,
        );
        agents.insert(secondary_owner_id.clone(), secondary_owner);

        let graphs = build_agent_graphs_for_model(&processes, &agents, &[year]);
        let graph = &graphs[&year];

        assert_eq!(graph.node_count(), 3);
        assert_eq!(graph.edge_count(), 3);
        let input_node = graph_node(graph, &AgentGraphNode::Agent(input_agent_id.clone()));
        let primary_output_node =
            graph_node(graph, &AgentGraphNode::Agent(process_agent_id.clone()));
        let secondary_output_node =
            graph_node(graph, &AgentGraphNode::Agent(secondary_owner_id.clone()));

        assert!(has_edge(
            graph,
            input_node,
            primary_output_node,
            &GraphEdge::Primary(
                "producer".into(),
                region_id.clone(),
                process_agent_id.clone(),
            ),
        ));
        assert!(has_edge(
            graph,
            input_node,
            primary_output_node,
            &GraphEdge::Secondary(
                "producer".into(),
                region_id.clone(),
                process_agent_id.clone(),
            ),
        ));
        assert!(has_edge(
            graph,
            input_node,
            secondary_output_node,
            &GraphEdge::Secondary("producer".into(), region_id, process_agent_id,),
        ));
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

        let graphs = build_agent_graphs_for_model(&processes, &agents, &[year]);
        let graph = &graphs[&year];
        let input_node = graph_node(graph, &AgentGraphNode::Agent(input_agent_id.clone()));
        let output_node = graph_node(graph, &AgentGraphNode::Agent(output_agent_id.clone()));
        let source_node = graph_node(graph, &AgentGraphNode::Source);
        let sink_node = graph_node(graph, &AgentGraphNode::Sink);

        assert_eq!(graph.node_count(), 4);
        assert_eq!(graph.edge_count(), 2);
        assert!(has_edge(
            graph,
            source_node,
            output_node,
            &GraphEdge::Primary("source_process".into(), region_id.clone(), output_agent_id),
        ));
        assert!(has_edge(
            graph,
            input_node,
            sink_node,
            &GraphEdge::Secondary("sink_process".into(), region_id, input_agent_id),
        ));
    }

    /// Create an agent graph from `(input, output)` edges. The names `SOURCE` and `SINK` refer to
    /// the corresponding special nodes; all other names are agents.
    fn agent_graph(edges: &[(&str, &str)]) -> AgentGraph {
        let mut graph = AgentGraph::new();
        for &(input, output) in edges {
            let [source, target] = [input, output].map(|name| {
                let node = match name {
                    "SOURCE" => AgentGraphNode::Source,
                    "SINK" => AgentGraphNode::Sink,
                    _ => AgentGraphNode::Agent(name.into()),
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
                GraphEdge::Primary(process_id.into(), "GBR".into(), "agent".into()),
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
            .map(ToString::to_string)
            .collect::<Vec<_>>();
        assert_eq!(order, expected);
    }

    /// Create an `AgentSet::Cycle` from agent names and the processes that feed back, which are
    /// owned by "agent" in the region "GBR" (see `agent_graph`)
    fn cycle(agents: &[&str], feedback_processes: &[&str]) -> AgentSet {
        AgentSet::Cycle {
            agents: agents.iter().map(|&agent| agent.into()).collect(),
            feedback_processes: feedback_processes
                .iter()
                .map(|&process| (process.into(), "GBR".into(), "agent".into()))
                .collect(),
        }
    }

    fn single(agent: &str) -> AgentSet {
        AgentSet::Single(agent.into())
    }

    #[rstest]
    #[case::simple_cycle(
        // Cycle a <- b <- c <- a, where c also feeds downstream agent x, and b is fed by agent y
        // upstream of the cycle. See the doc comment of `graph::investment::order_scc`.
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
            "Could not find a valid order for circular dependency (a, b) between agents. \
             Check that at least one agent in this cycle has a primary process that does not \
             depend on the cycle."
        );
    }
}
