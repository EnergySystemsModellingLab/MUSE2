//! Module for creating and analysing commodity graphs
use crate::commodity::CommodityID;
use crate::process::{FlowDirection, ProcessID, ProcessMap};
use crate::region::RegionID;
use anyhow::Result;
use indexmap::{IndexMap, IndexSet};
use itertools::iproduct;
use petgraph::Directed;
use petgraph::dot::Dot;
use petgraph::graph::{EdgeReference, Graph};
use std::collections::HashMap;
use std::fs::File;
use std::io::Write as IoWrite;
use std::path::Path;

pub mod agents;
pub mod markets;
pub mod ordering;
pub mod validate;

/// A graph of commodity flows for a given region and year
pub type CommoditiesGraph = Graph<CommodityGraphNode, CommodityGraphEdge, Directed>;

#[derive(Eq, PartialEq, Clone, Hash, derive_more::Display)]
/// A node in the commodity graph
pub enum CommodityGraphNode {
    /// A node representing a commodity in a specific region
    #[display("{_0} | {_1}")]
    CommodityMarket(CommodityID, RegionID),
    /// A source node for processes that have no inputs
    #[display("SOURCE")]
    Source,
    /// A sink node for processes that have no outputs
    #[display("SINK")]
    Sink,
    /// A demand node for commodities with service demands
    #[display("DEMAND")]
    Demand,
}

#[derive(Eq, PartialEq, Clone, Hash, derive_more::Display)]
/// An edge in the commodity graph
pub enum CommodityGraphEdge {
    /// An edge representing a primary flow of a process installed in the given region
    #[display("{_0} | {_1}")]
    Primary(ProcessID, RegionID),
    /// An edge representing a secondary (non-primary) flow of a process installed in the given region
    #[display("{_0} | {_1}")]
    Secondary(ProcessID, RegionID),
    /// An edge representing a service demand
    #[display("DEMAND")]
    Demand,
}

/// Creates a directed graph of commodity flows for a given year, covering all regions.
///
/// The graph contains nodes for all `(commodity, region)` pairs that may be consumed/produced
/// by processes in the specified year across all regions. There will be an edge from node
/// `(A, R)` to `(B, R)` if there exists a process in region R that consumes commodity A and
/// produces commodity B. Processes currently only consume and produce commodities in their own
/// region, so there are no edges between nodes in different regions.
///
/// There are also special `Source` and `Sink` nodes, which are used for processes that have no
/// inputs or outputs.
///
/// The graph does not take into account process availabilities or commodity demands, both of which
/// can vary by time slice. See `prepare_commodities_graph_for_validation`.
fn create_commodities_graph_for_year(
    processes: &ProcessMap,
    region_ids: &IndexSet<RegionID>,
    year: u32,
) -> CommoditiesGraph {
    let mut graph = Graph::new();
    let mut node_index = HashMap::new();

    for region_id in region_ids {
        let key = (region_id.clone(), year);
        for process in processes.values() {
            let Some(flows) = process.flows_for_year(&key) else {
                // Process doesn't operate in this region/year
                continue;
            };

            // Get output nodes for the process
            // For now, we assume processes always output commodities in their own region
            let mut outputs: Vec<_> = flows
                .values()
                .filter(|flow| flow.direction() == FlowDirection::Output)
                .map(|flow| {
                    CommodityGraphNode::CommodityMarket(
                        flow.commodity.id.clone(),
                        region_id.clone(),
                    )
                })
                .collect();

            // Get input nodes for the process
            // For now, we assume processes always input commodities in their own region
            let mut inputs: Vec<_> = flows
                .values()
                .filter(|flow| flow.direction() == FlowDirection::Input)
                .map(|flow| {
                    CommodityGraphNode::CommodityMarket(
                        flow.commodity.id.clone(),
                        region_id.clone(),
                    )
                })
                .collect();

            // Use `Source` node if no inputs, `Sink` node if no outputs
            if inputs.is_empty() {
                inputs.push(CommodityGraphNode::Source);
            }
            if outputs.is_empty() {
                outputs.push(CommodityGraphNode::Sink);
            }

            // Get primary output for the process
            let primary_output = &process.primary_output;

            // Create edges from all inputs to all outputs.
            // Edges carry the asset's installing region so the availability filter in
            // validation can look up `(process_id, asset_region, year)`.
            for (input, output) in iproduct!(inputs, outputs) {
                let source_node_index = *node_index
                    .entry(input.clone())
                    .or_insert_with(|| graph.add_node(input.clone()));
                let target_node_index = *node_index
                    .entry(output.clone())
                    .or_insert_with(|| graph.add_node(output.clone()));
                let is_primary = match &output {
                    CommodityGraphNode::CommodityMarket(commodity_id, _) => {
                        primary_output.as_ref() == Some(commodity_id)
                    }
                    _ => false,
                };

                graph.add_edge(
                    source_node_index,
                    target_node_index,
                    if is_primary {
                        CommodityGraphEdge::Primary(process.id.clone(), region_id.clone())
                    } else {
                        CommodityGraphEdge::Secondary(process.id.clone(), region_id.clone())
                    },
                );
            }
        }
    }

    graph
}

/// Builds base commodity graphs for each year, covering all regions.
///
/// These do not take into account demand and process availability.
pub fn build_commodity_graphs_for_model(
    processes: &ProcessMap,
    region_ids: &IndexSet<RegionID>,
    years: &[u32],
) -> IndexMap<u32, CommoditiesGraph> {
    years
        .iter()
        .map(|&year| {
            let graph = create_commodities_graph_for_year(processes, region_ids, year);
            (year, graph)
        })
        .collect()
}

/// Gets custom DOT attributes for edges in a commodity graph
fn get_edge_attributes(
    _: &CommoditiesGraph,
    edge_ref: EdgeReference<CommodityGraphEdge>,
) -> String {
    match edge_ref.weight() {
        // Use dashed lines for secondary flows
        CommodityGraphEdge::Secondary(..) => "style=dashed".to_string(),
        // Other edges use default attributes
        _ => String::new(),
    }
}

/// Saves commodity graphs to file
///
/// The graphs are saved as DOT files to the specified output path, one file per year.
pub fn save_commodity_graphs_for_model(
    commodity_graphs: &IndexMap<u32, CommoditiesGraph>,
    output_path: &Path,
) -> Result<()> {
    for (year, graph) in commodity_graphs {
        let dot = Dot::with_attr_getters(
            graph,
            &[],
            &get_edge_attributes,  // Custom attributes for edges
            &|_, _| String::new(), // Use default attributes for nodes
        );
        let mut file = File::create(output_path.join(format!("{year}.dot")))?;
        write!(file, "{dot}")?;
    }
    Ok(())
}
