//! Code for ordering the nodes of a strongly connected component (i.e. a cycle) of a graph
use crate::optimisation::{ModelError, solve_optimal};
use anyhow::Result;
use highs::{Col, RowProblem, Sense};

/// Order the nodes in a strongly connected component (SCC) using a mixed-integer linear program.
///
/// The nodes in an SCC (i.e. a cycle) depend on one another, so they cannot be put in an order
/// that respects every dependency. They still require an internal ordering so that they can be
/// treated as near-acyclic chains, minimising potential disruption.
///
/// To rank the nodes, we construct a mixed integer linear program (MILP). This MILP is adapted
/// from the classical Linear Ordering Problem:
///
/// Marti, Rafael, and G Reinelt.
/// The Linear Ordering Problem: Exact and Heuristic Methods in Combinatorial Optimization.
/// 1st ed. 2011. Berlin: Springer-Verlag, 2011. Web.
///
/// The main features of the MILP are:
/// * Binary variables `x[i][j]` represent whether node `i` should appear before node `j`.
/// * Antisymmetry constraints force each pair `(i, j)` to choose exactly one direction (i.e. if
///   `i` comes before `j`, then `j` cannot be before `i`).
/// * Transitivity constraints prevent 3-cycles, ensuring the resulting relation is acyclic (i.e. if
///   `i` comes before `j` and `j` comes before `k`, then `k` cannot come before `i`).
/// * Producer constraints require every node to keep at least one primary producer that is not a
///   feedback process, i.e. one whose inputs from within the SCC all appear after the node in the
///   order. Producers with no inputs from within the SCC always qualify.
/// * The objective minimises the total penalty of the pairs placed in the "forward" order. Callers
///   penalise edges that would point from an earlier node to a later one, and may add a small bias
///   (<1) to nudge nodes with outgoing edges beyond the SCC earlier without outweighing the main
///   objective.
///
/// Once the MILP is solved, nodes are scored by the number of pairwise "wins" (how many other
/// nodes they precede). Sorting by this score — using the original index as a tiebreaker to keep
/// relative order stable — yields the final sequence. At least one pairwise mismatch is always
/// inevitable.
///
/// # Arguments
///
/// * `penalties` - A square matrix where `penalties[i][j]` is the cost of placing node `i` before
///   node `j`. The diagonal is ignored.
/// * `producers` - For each node, its primary producers. Each producer is given as the positions of
///   its inputs from within the SCC (excluding the node itself). A node with no producers is
///   unconstrained.
///
/// # Returns
///
/// The positions of the nodes in their final order. An error is returned if the MILP cannot be
/// solved (e.g. if no node in the SCC has supply from outside it).
pub fn order_scc_nodes(
    penalties: &[Vec<f64>],
    producers: &[Vec<Vec<usize>>],
) -> Result<Vec<usize>> {
    let n = penalties.len();

    // Build a MILP whose binary variables x[i][j] indicate "i is ordered before j".
    // Objective: minimise Σ penalty[i][j] · x[i][j], so forward edges (and any bias) add cost.
    let mut problem = RowProblem::default();
    let mut vars: Vec<Vec<Option<Col>>> = vec![vec![None; n]; n];
    for (i, row) in vars.iter_mut().enumerate() {
        for (j, slot) in row.iter_mut().enumerate() {
            if i == j {
                continue;
            }
            let cost = penalties[i][j];

            // Create binary variable x[i][j]
            *slot = Some(problem.add_integer_column(cost, 0..=1));
        }
    }

    // Enforce antisymmetry: for each pair (i, j), exactly one of x[i][j] and x[j][i] is 1.
    // i.e. if i comes before j, then j cannot come before i.
    for (i, row) in vars.iter().enumerate() {
        for (j, _) in row.iter().enumerate().skip(i + 1) {
            let Some(x_ij) = vars[i][j] else { continue };
            let Some(x_ji) = vars[j][i] else { continue };
            problem.add_row(1.0..=1.0, [(x_ij, 1.0), (x_ji, 1.0)]);
        }
    }

    // Enforce transitivity to avoid 3-cycles: x[i][j] + x[j][k] + x[k][i] ≤ 2.
    // i.e. if i comes before j and j comes before k, then k cannot come before i.
    for (i, row) in vars.iter().enumerate() {
        for j in 0..row.len() {
            if i == j {
                continue;
            }
            for k in 0..vars.len() {
                if i == k || j == k {
                    continue;
                }
                let Some(x_ij) = vars[i][j] else { continue };
                let Some(x_jk) = vars[j][k] else { continue };
                let Some(x_ki) = vars[k][i] else { continue };
                problem.add_row(..=2.0, [(x_ij, 1.0), (x_jk, 1.0), (x_ki, 1.0)]);
            }
        }
    }

    // Every node must keep at least one primary producer which isn't a feedback process, i.e.
    // whose inputs from within the SCC all come after the node in the order
    for (i, node_producers) in producers.iter().enumerate() {
        // Skip nodes with a producer that has no inputs from within the SCC (as it can never be a
        // feedback process), or with no primary producers at all
        if node_producers.is_empty() || node_producers.iter().any(Vec::is_empty) {
            continue;
        }

        // Add a binary variable y for each producer, which can only be 1 if node i comes before
        // all of the producer's inputs. At least one y must be 1.
        let mut producer_terms = Vec::new();
        for inputs in node_producers {
            let y = problem.add_integer_column(0.0, 0..=1);
            for &j in inputs {
                // y <= x[i][j]
                problem.add_row(0.0.., [(vars[i][j].unwrap(), 1.0), (y, -1.0)]);
            }
            producer_terms.push((y, 1.0));
        }
        problem.add_row(1.0.., producer_terms);
    }

    // Solve model
    let model = problem.optimise(Sense::Minimise);
    let solved = solve_optimal(model).map_err(ModelError::into_anyhow)?;
    let solution = solved.get_solution();

    // Score each node by the number of "wins" it achieves (times it must precede another).
    let mut wins = vec![0usize; n];
    for (i, row) in vars.iter().enumerate() {
        for (j, var) in row.iter().enumerate() {
            if i == j {
                continue;
            }
            if var.is_some_and(|col| solution[col] > 0.5) {
                wins[i] += 1;
            }
        }
    }

    // Sort by descending win count; break ties on the original index so equal-score nodes keep
    // their relative order.
    let mut order: Vec<usize> = (0..n).collect();
    order.sort_by(|&a, &b| wins[b].cmp(&wins[a]).then_with(|| a.cmp(&b)));
    Ok(order)
}
