# Upcoming release of MUSE2

## New features

- Seasonal/annual utilisation penalties are now included in the investment mini-dispatch ([#1548])
- The number of price calculation iterations for cyclically-dependent markets can now be configured
 with `price_cycle_iterations` in `model.toml` (default: 1)
- Circular commodity dependencies are now handled with a two-pass investment algorithm ([#1557])
- Agents now have an agent type, set with the new optional `agent_type` column in `agents.csv`. The
  new `portfolio` agent type selects assets for all of its markets in a region by solving a single
  optimisation, rather than appraising options one at a time ([#1574])
- A new `population` agent type represents a population of discrete entities with identical needs,
  such as households, and selects assets in merit order ([#1603])
- The `portfolio` agent type now handles discrete capacities (from `tranche_size` in `processes.csv`
  or `num_tranches` in `assets.csv`) properly, using integer variables in its optimisation rather than
  rounding capacities up afterwards. This can make the optimisation slower ([#1619])
- A negligible cost per unit of capacity is added in the `portfolio` agent optimisation, so that
  agents don't retain capacity they don't need when it has no fixed costs. It can be configured with
  `capacity_epsilon_cost` in `model.toml` (default: 1e-6)
- Independent agents are now run in parallel during investment, which should make models with many
  agents or regions faster to run. Rows in debug output files may be written in a different order
  between runs as a result ([#1616])
- The number of threads used can now be set with the `--threads` command-line option or the
  `threads` option in `settings.toml`. By default, all available cores are used ([#1490])
- Agents can now have a commodity portion of zero in `agent_commodity_portions.csv`. Such an agent
  meets none of the external demand for the commodity, but still meets all of the demand for it from
  its own assets

## Breaking changes

- Process investment constraints in `process_investment_constraints.csv` now require an `agent_id`
  and apply directly to that agent instead of being scaled by its share of demand.
- Discrete capacities are no longer supported for `population` agents: a `population` agent cannot
  own an asset with `num_tranches` (or whose process has a `tranche_size`), and processes with a
  `tranche_size` cannot be in the search space of a `population` agent ([#1619])
- The `capacity_margin` parameter has been removed ([#1557])
- `portfolio` is now the default agent type. To keep the previous investment behaviour, set
  `agent_type` to `competitive` in `agents.csv` ([#1574])
- The `shadow` and `scarcity` pricing strategies have been removed. Commodities using them in
  `commodities.csv`, or `fallback_pricing_strategy` in `model.toml`, must switch to another strategy
- Prices in cyclically-dependent markets are now seeded with the previous year's (or previous
  ironing-out iteration's) prices, or zero if there are none, rather than with shadow prices
- The base year is now treated like every other year: agents choose which existing assets to retain,
  and existing capacity that is not needed is mothballed (and later decommissioned) rather than
  always being dispatched. Agents still cannot invest in new assets in the base year, and an error
  is raised if existing assets cannot meet base-year demand. Base-year results may therefore differ
  from previous versions. A warning is now logged for any existing capacity that is mothballed in
  the base year
- An agent's commodity portion is now its share of the *external* demand for a commodity. An agent
  with a portion of a commodity is responsible for meeting all of the demand for that commodity
  from its own assets, rather than only its portion of it.
- Competitive and population agents can no longer own processes which link their markets, i.e.
  processes with flows of more than one commodity which the agent is responsible for (such as a
  process consuming one of the agent's commodities to produce another). Use a portfolio agent for
  such processes instead.

## Bug fixes

[#1490]: https://github.com/EnergySystemsModellingLab/MUSE2/issues/1490
[#1548]: https://github.com/EnergySystemsModellingLab/MUSE2/pull/1548
[#1557]: https://github.com/EnergySystemsModellingLab/MUSE2/pull/1557
[#1574]: https://github.com/EnergySystemsModellingLab/MUSE2/pull/1574
[#1603]: https://github.com/EnergySystemsModellingLab/MUSE2/pull/1603
[#1616]: https://github.com/EnergySystemsModellingLab/MUSE2/issues/1616
[#1619]: https://github.com/EnergySystemsModellingLab/MUSE2/issues/1619
