# Commodity Prices

This section describes how commodity prices are calculated in MUSE2 at the end of each
milestone year iteration. The pricing algorithm uses asset activities selected by agents, translating
the resulting flows and capacities into commodity market prices.

## Pricing Strategies

Each commodity is configured with a specific `pricing_strategy` via [`commodities.csv`].
The options are:

- **`marginal`**: Prices are set to the marginal cost of the highest-cost active asset producing the
commodity.
- **`marginal_average`**: Prices are set to the output-weighted average marginal cost across all
active assets.
- **`full`**: Prices are set to the full cost (marginal cost + annual fixed/capital costs) of the
highest-cost active asset producing the commodity.
- **`full_average`**: Prices are set to the output-weighted average full cost across all active
assets. This is the default for SVD and SED commodities.
- **`unpriced`**: No prices are calculated for the commodity. This is mandatory for all OTH
(Other)-type commodities.

### Cost Calculations

Cost-based prices (`marginal`, `marginal_average`, `full`, `full_average`) are calculated based on
process cost parameters, asset capacities and dispatch flows. For assets producing multiple output
commodities (e.g. an asset producing both oil and gas), generic activity costs and fixed costs are
shared between outputs according to output flow coefficients.

#### Generic Activity Cost

The generic activity cost comprises all operating expenditures, input purchases, and flow costs/levies
not associated with specific SED/SVD outputs:
\\[
\mathrm{GenericActivityCost} = \mathrm{VariableOpex} + \mathrm{InputPurchases} + \sum \mathrm{GenericFlowCosts}
\\]

This is shared equally over all SED/SVD outputs in proportion to their output coefficients to
compute a generic cost per unit of output flow:
\\[
\mathrm{GenericCostPerOutput} = \frac{\mathrm{GenericActivityCost}}{\sum_{c \in \mathrm{SED,\,SVD}}
\mathrm{OutputCoefficient}_c}
\\]

#### Marginal Cost

The marginal cost of an output commodity \\( c \\) is the sum of the generic cost per output and any
commodity-specific costs (e.g., production levies, flow costs):
\\[
\mathrm{MarginalCost}_c = \mathrm{GenericCostPerOutput} + \mathrm{SpecificCostPerOutput}_c
\\]

#### Full Cost

The full cost includes the marginal cost plus annualised capital and fixed operating costs.

Annualised capital costs are calculated using the [Capital Recovery Factor] (CRF):
\\[
\mathrm{AnnualCapitalCostPerCapacity} = \mathrm{TotalCapitalCostPerCapacity} \times \mathrm{CRF}
\\]

The annualised fixed cost (AFC) is:
\\[
\mathrm{AFC} = (\mathrm{AnnualCapitalCostPerCapacity} + \mathrm{AnnualFixedOpex}) \times \mathrm{TotalCapacity}
\\]

This is divided by annual activity to get a cost per unit of activity:
\\[
\mathrm{AnnualFixedCostPerActivity} = \frac{\mathrm{AFC}}{\mathrm{AnnualActivity}}
\\]

This is divided again by the sum of SED/SVD output coefficients to get a cost per unit output:
\\[
\mathrm{AnnualFixedCostPerOutput} =
\frac{\mathrm{AnnualFixedCostPerActivity}}{\sum_{c \in \mathrm{SED,\,SVD}} \mathrm{OutputCoefficient}_c}
\\]

> Note: this only works if all SED/SVD output commodities are measured in the same units (e.g. PJ).
> For this reason, MUSE2 disallows processes that have SED/SVD outputs with differing unit labels.
> MUSE2 compares the labels but does not interpret or convert them.

The final full cost of output commodity \\( c \\) is:
\\[
\mathrm{FullCost}_c = \mathrm{MarginalCost}_c + \mathrm{AnnualFixedCostPerOutput}
\\]

### Candidate asset fallback

For cost-based strategies (`marginal`, `marginal_average`, `full`, `full_average`), if no active
producers exist in the current year, prices are calculated by looking at candidate assets for
investment in the following milestone year. Prices are set by the candidate asset with the lowest
marginal/full cost, calculated assuming full utilisation (i.e. assuming annual activity equals the
maximum annual activity limit).

In the final milestone year, prices for commodities with no active producer are omitted.

### Time Slice Aggregation

For commodities defined at coarser time slice levels (e.g. seasonal or annual), prices are
calculated by weighting asset costs across time slices by activity to yield a flat price for the
season/year. For candidate assets, or assets with zero activity across the selection, upper activity
limits are used as weights.

## Price Calculation Order

Prices are calculated sequentially starting from upstream commodities (e.g. raw fuels) and moving
downstream to intermediate energy carriers and final service demands.

This order is determined from the commodity graph, which puts markets in order from downstream to
upstream; prices are calculated in the **reverse** of this order. This ensures that the prices of
input commodities (from upstream markets) are calculated and known before they are consumed as
inputs by downstream processes evaluating marginal or full cost pricing. For details of how this
order is determined, see [Commodity Graphs](./commodity_graphs.md#investment-and-price-order).

## Circularities

Within a [circularity][graph-circularities], markets are priced in the reverse of the order chosen
for them. As with investment, some processes need the price of an input that hasn't been calculated
yet: these are exactly the [feedback processes][graph-circularities]. For these inputs, MUSE2 uses
the price from the previous milestone year (or the previous
[ironing-out loop][framework-overview] iteration, if enabled) as an estimate. If there is no
previous price (e.g. in the first year), zero is used.

In the [example model][graph-example], hydrogen comes before electricity in the market order, so
prices are calculated in this order:

1. **Electricity** is priced first. The hydrogen turbine (H2YGEN) is a feedback process, and the
   price of hydrogen hasn't been calculated yet, so the previous price of hydrogen is used for its
   input.
2. **Hydrogen** is then priced, using the electricity price from step 1 for the electrolyser's
   (H2YPRO) input.

To reduce the effect of the initial estimate, you can repeat these steps by setting
`price_cycle_iterations` in [`model.toml`][model-toml] (default: 1). With more than one iteration,
step 1 is repeated using the hydrogen price from step 2, and so on.

<!-- markdownlint-disable MD024 -->
## Example

The following example demonstrates the calculation of full-cost prices for two commodities using the
`full` pricing strategy.

### GASPRD

In this scenario, GASPRD (raw gas) is produced by a single GASDRV (dry gas extraction) asset. This
asset produces 1 unit of GASPRD per unit of activity, along with 5.113 units of CO₂ emissions.
Suppose an annual utilisation of 0.20786471743 units of activity per unit of capacity.

#### Marginal Cost

The asset incurs a CO₂ levy (0.04/unit) and a variable operating cost of 2.0:

\\[
\mathrm{MarginalCost}_{\mathrm{GASPRD}} = ( 5.113 \times 0.04) + 2.0 = 2.20452
\\]

#### Full Cost

Using a lifetime of 25 years, a discount rate of 10%, annual fixed costs of 0.3 per unit capacity,
and a total capital cost of 10 per unit capacity:

\\[
\begin{aligned}
\mathrm{CRF} &= 0.11016807219 \\\\
\mathrm{AnnualFixedCostPerCapacity} &= (10 \times 0.11016807219 + 0.3) = 1.4016807219
\end{aligned}
\\]

Accounting for annual utilisation:
\\[
\mathrm{AnnualFixedCostPerActivity} = \frac{1.4016807219}{0.20786471743} = 6.7432354044
\\]

Accounting for the output coefficient:
\\[
\mathrm{AnnualFixedCostPerOutput} = \frac{6.7432354044}{1} = 6.7432354044
\\]

The full cost is:
\\[
\mathrm{FullCost}_{\mathrm{GASPRD}} = 2.20452 + 6.7432354044 = 8.9477554044
\\]

### GASNAT

Following on from the above scenario, GASNAT (processed natural gas) is produced by a single GASPRC
(gas processing) asset, which consumes GASPRD as an input fuel. This asset consumes 1.05 units of
GASPRD and produces 1 unit of GASNAT per unit of activity, along with 2.5565 units of CO₂ emissions.
Suppose an annual utilisation of 0.2094885671 units of activity per unit of capacity.

#### Marginal Cost

The asset incurs a CO₂ levy (0.04/unit), a variable operating cost of 0.5 and fuel purchases:

\\[
\begin{aligned}
\mathrm{CO2Levy} &= 2.5565 \times 0.04 = 0.10226 \\\\
\mathrm{InputPurchases} &= 8.9477554044 \times 1.05 = 9.39514317462 \\\\
\mathrm{MarginalCost}_{\mathrm{GASNAT}} &= 0.10226 + 0.5 + 9.39514317462 = 9.99740317462
\end{aligned}
\\]

#### Full Cost

Using the same lifetime and discount rate, along with annual fixed costs of 0.21 per unit capacity,
and a total capital cost of 7 per unit capacity:

\\[
\begin{aligned}
\mathrm{CRF} &= 0.11016807219 \\\\
\mathrm{AnnualFixedCostPerCapacity} &= (7 \times 0.11016807219 + 0.21) = 0.98117650533
\end{aligned}
\\]

Accounting for annual utilisation:
\\[
\mathrm{AnnualFixedCostPerActivity} = \frac{0.98117650533}{0.2094885671} = 4.6836756722
\\]

Accounting for the output coefficient:
\\[
\mathrm{AnnualFixedCostPerOutput} = \frac{4.6836756722}{1} = 4.6836756722
\\]

The full cost is:
\\[
\mathrm{FullCost}_{\mathrm{GASNAT}} = 9.99740317462 + 4.6836756722 = 14.6810788468
\\]

This example illustrates the sequential nature of price calculation: the GASPRD price is
calculated first and then used as an input cost when calculating the GASNAT price.

[Capital Recovery Factor]: https://homerenergy.com/products/pro/docs/latest/capital_recovery_factor.html
[`commodities.csv`]: ../file_formats/input_files.md#commoditiescsv
[graph-circularities]: ./commodity_graphs.md#circularities
[graph-example]: ./commodity_graphs.md#example
[model-toml]: ../file_formats/input_files.md#model-parameters-modeltoml
[framework-overview]: index.html#framework-overview
