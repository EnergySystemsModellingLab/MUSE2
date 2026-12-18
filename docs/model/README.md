<!-- markdownlint-disable MD033 -->
<!-- allow inline html -->
<!-- markdownlint-disable MD028 -->
<!-- allow adjacent block elements -->

# Model Description

The purpose of MUSE2 (**M**od**U**lar energy systems **S**imulation **E**nvironment) is to
provide users with a framework to simulate pathways of energy system transition, usually in the
context of climate change mitigation.

## Model Concept

MUSE2 is a bottom-up engineering-economic modelling framework that computes a price-induced
supply-demand equilibrium on a set of user-defined commodities.
It does this for each milestone time period within a user-defined time horizon (see documentation on
[Time](time.md)).
This is a "partial equilibrium" in the sense that the framework equilibrates only the user-defined
commodities, as opposed to a whole economy.

MUSE2 is data-driven in the sense that model processing and data are entirely independent, and
user-defined data is at the heart of how the model behaves. It is also "bottom-up" in nature, which
means that it requires users to characterise each individual process that produces or consumes each
commodity, along with a range of other physical, economic and agent parameters.

MUSE2 does not require a single set of physical units, but the units used within each model must be
consistent. See [Units and Dimensions](units_and_dimensions.md) for how capacity, activity,
commodity flows, and monetary values are related.

At a high level, the user defines:

1) The overall temporal arrangements, including the base time period, milestone time periods and
   time horizon, and within-period time slice lengths.

2) The service demands for each end-use (e.g. residential heating, steel production), for each
   region, and how that demand is distributed between the user-defined time slices within the year.
   Service demands must be given a value for the base time period and all milestone time periods in
   each region.

3) The existing capacity of each process (i.e. assets) in the base time period, and the year in
   which it was commissioned or will be decommissioned.

4) The techno-economic attributes (e.g. capital cost, operating costs, efficiency, lifetime, input
   and output commodities, etc) of each process. This must include attributes of processes existing
   in the base time period (i.e. assets) and possible future processes that could be adopted in
   future milestone time periods.

5) The agents that choose between processes by applying search spaces, objectives and decision
   rules. Portions of demand for each commodity must be assigned to an agent, and the sum of these
   portions must be one. Each agent has an agent type, which determines the algorithm it uses to
   select assets (see [Agents][agents]).

## Framework Overview

The model operates sequentially across a series of milestone years (MSYs). For the base year,
existing assets are commissioned and a [dispatch optimisation][dispatch-optimisation] is run to
obtain seed prices, which are the starting prices for the first agent investment pass. For every
MSY, including the base year, the model then performs the following steps. In the base year, agents
can only choose which existing assets to retain: they cannot invest in new assets, and an error is
raised if the existing assets cannot meet demand.

### 1. Decommission end-of-life assets

Assets whose scheduled decommissioning year has been reached are removed from the active pool.

### 2. Agent investment

Agents select assets to meet commodity demand for the current MSY. In the base year, only existing
assets are available; in later years agents also consider candidate assets. Agents are run in a
pre-computed **investment order**, derived from a graph of which agents (in each region) supply
commodities to which others, based on the processes that each agent could own. Agents are run from
the most downstream to the most upstream, so that the demand an agent's assets create for other
agents' commodities is known before those agents are run. Agents that do not depend on one another
are grouped into **layers** and run in parallel. Each agent selects assets for all of its markets in
a region using the algorithm for its [agent type][agents]. See [Investment][investment] for full
details.

Each agent returns its selected assets and their activities. MUSE2 derives commodity flows from
those activities and updates net demand as it works through the investment order, so input flows
create demand for upstream agents without a separate system-dispatch solve.

### 3. Mothballing and decommissioning

Capacity of previously commissioned assets that was not selected for retention is mothballed. This
may be the whole of an asset or only some of its capacity. Any capacity that has remained mothballed
for `mothball_years` (defined in [`model.toml`][model-toml]) is permanently decommissioned.

### 4. Ironing-out loop

Agent investment and price calculation are repeated to resolve price instability introduced by new
capacity commitments. Each iteration calculates prices from the activities returned by the agent
investment pass. The loop terminates when time-slice-weighted market prices have converged within
`price_tolerance`, or when `max_ironing_out_iterations` is reached (both defined in
[`model.toml`][model-toml]).

### 5. Write milestone-year results

The selected assets are commissioned, and their activities are used to derive the flows and
commodity prices written to the output files. The prices are carried forward as the price basis for
the next MSY's investment.

[investment]: ./investment.md
[agents]: ./agents.md
[dispatch-optimisation]: ./dispatch_optimisation.md
[model-toml]: ../file_formats/input_files.md#model-parameters-modeltoml
