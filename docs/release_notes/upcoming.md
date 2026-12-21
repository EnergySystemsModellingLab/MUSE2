# Upcoming release of MUSE2

## New features

- Seasonal/annual utilisation penalties are now included in the mini-dispatch optimisation used by
  `competitive` agents to appraise investment options ([#1548])
- The number of price calculation iterations for cyclically-dependent markets can now be configured
 with `price_cycle_iterations` in `model.toml` (default: 1) ([#1555])
- Circular dependencies between agents are now handled with a two-pass investment algorithm. The
  investment order is now determined from a graph of the agents in each region, rather than of
  commodity markets, so a loop between commodities that are all the responsibility of the same
  `portfolio` agent is handled within that agent's own optimisation ([#1557], [#1645])
- Agents now have an agent type, set with the new optional `agent_type` column in `agents.csv`. The
  new `portfolio` agent type selects assets for all of its markets in a region by solving a single
  optimisation, rather than appraising options one at a time ([#1574], [#1648])
- A new `population` agent type represents a population of discrete entities with identical needs,
  such as households, and selects assets in merit order ([#1603])
- Assets can once again have a continuous capacity, rather than being made up of tranches. Assets
  defined in `assets.csv` have a continuous capacity unless `num_tranches` is given or their process
  has a `tranche_size`, and `portfolio` and `population` agents invest in continuous capacity for
  processes without a `tranche_size` ([#1573])
- The `portfolio` agent type now handles discrete capacities (from `tranche_size` in
  `processes.csv` or `num_tranches` in `assets.csv`) properly, using integer variables in its
  optimisation rather than rounding capacities up afterwards. This can make the optimisation slower
  ([#1641])
- A negligible cost per unit of capacity is added in the `portfolio` agent optimisation, so that
  agents don't retain capacity they don't need when it has no fixed costs. It can be configured with
  `capacity_epsilon_cost` in `model.toml` (default: 1e-6) ([#1648])
- `competitive` agents now appraise each option alongside the assets they have already selected,
  rather than in isolation, and use market prices rather than shadow prices in appraisal ([#1563],
  [#1587])
- Independent agents are now run in parallel during investment, which should make models with many
  agents or regions faster to run. Rows in debug output files may be written in a different order
  between runs as a result ([#1661])
- The number of threads used can now be set with the `--threads` command-line option or the
  `threads` option in `settings.toml`. By default, all available cores are used ([#1661])
- Agents can now have a commodity portion of zero in `agent_commodity_portions.csv`. Such an agent
  meets none of the external demand for the commodity, but still meets all of the demand for it from
  its own assets ([#1662])
- The time taken to load the model and to calculate prices is now logged ([#1652])

## Breaking changes

- Asset activities, commodity flows and prices now come from the agents' own optimisations, rather
  than from a full-system dispatch optimisation. A full-system dispatch is now only run in the base
  year, to obtain seed prices. As a result, constraints in `commodity_constraints.csv` currently
  only affect these base-year seed prices ([#1613])
- Process investment constraints in `process_investment_constraints.csv` now require an `agent_id`
  and apply directly to that agent instead of being scaled by its share of demand ([#1604])
- Discrete capacities are no longer supported for `population` agents: a `population` agent cannot
  own an asset with `num_tranches` (or whose process has a `tranche_size`), and processes with a
  `tranche_size` cannot be in the search space of a `population` agent ([#1641])
- The `capacity_margin` parameter has been removed ([#1557])
- `portfolio` is now the default agent type. To keep the previous investment behaviour, set
  `agent_type` to `competitive` in `agents.csv` ([#1574])
- The `shadow` and `scarcity` pricing strategies have been removed. Commodities using them in
  `commodities.csv`, or `fallback_pricing_strategy` in `model.toml`, must switch to another strategy
  ([#1589])
- Prices in cyclically-dependent markets are now seeded with the previous year's (or previous
  ironing-out iteration's) prices, or zero if there are none, rather than with shadow prices
  ([#1589])
- The base year is now treated like every other year: agents choose which existing assets to retain,
  and existing capacity that is not needed is mothballed (and later decommissioned) rather than
  always being dispatched. Agents still cannot invest in new assets in the base year, and an error
  is raised if existing assets cannot meet base-year demand. Base-year results may therefore differ
  from previous versions. A warning is now logged for any existing capacity that is mothballed in
  the base year ([#1644])
- An agent's commodity portion is now its share of the *external* demand for a commodity. An agent
  with a portion of a commodity is responsible for meeting all of the demand for that commodity
  from its own assets, rather than only its portion of it ([#1655])
- Competitive and population agents can no longer own processes which link their markets, i.e.
  processes with flows of more than one commodity which the agent is responsible for (such as a
  process consuming one of the agent's commodities to produce another). Use a portfolio agent for
  such processes instead ([#1645])

## Bug fixes

[#1548]: https://github.com/EnergySystemsModellingLab/MUSE2/pull/1548
[#1555]: https://github.com/EnergySystemsModellingLab/MUSE2/pull/1555
[#1557]: https://github.com/EnergySystemsModellingLab/MUSE2/pull/1557
[#1563]: https://github.com/EnergySystemsModellingLab/MUSE2/pull/1563
[#1573]: https://github.com/EnergySystemsModellingLab/MUSE2/pull/1573
[#1574]: https://github.com/EnergySystemsModellingLab/MUSE2/pull/1574
[#1587]: https://github.com/EnergySystemsModellingLab/MUSE2/pull/1587
[#1589]: https://github.com/EnergySystemsModellingLab/MUSE2/pull/1589
[#1603]: https://github.com/EnergySystemsModellingLab/MUSE2/pull/1603
[#1604]: https://github.com/EnergySystemsModellingLab/MUSE2/pull/1604
[#1613]: https://github.com/EnergySystemsModellingLab/MUSE2/pull/1613
[#1641]: https://github.com/EnergySystemsModellingLab/MUSE2/pull/1641
[#1644]: https://github.com/EnergySystemsModellingLab/MUSE2/pull/1644
[#1645]: https://github.com/EnergySystemsModellingLab/MUSE2/pull/1645
[#1648]: https://github.com/EnergySystemsModellingLab/MUSE2/pull/1648
[#1652]: https://github.com/EnergySystemsModellingLab/MUSE2/pull/1652
[#1655]: https://github.com/EnergySystemsModellingLab/MUSE2/pull/1655
[#1661]: https://github.com/EnergySystemsModellingLab/MUSE2/pull/1661
[#1662]: https://github.com/EnergySystemsModellingLab/MUSE2/pull/1662
