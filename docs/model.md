# Mathematical model and experimental design

## State and events

At each weekly step, each household is searching, in transaction, has bought, or has abandoned. Each home is available, reserved or sold. The simulation starts with five households and three homes. Each of 208 weeks follows the order: complete pending transactions; generate new households and homes; update available prices; collect simultaneous applications; allocate homes and begin transactions; process abandonment; record the state.

## Inputs (V9)

| Quantity | Setting |
| --- | --- |
| Household arrivals | Poisson(2) per week |
| Home arrivals | Poisson(1.5) per week (baseline) |
| Household income | Lognormal with log-mean log(38000), log-SD 0.35 |
| Savings | Gamma(shape 2, scale 15000) |
| Budget | 3.5 × income + savings + applicable subsidy |
| Minimum rooms | Ceiling of household size / 2, at least 1 |
| Initial home price | 110000 × exp(0.22 × (rooms − 1) + normal(0, 0.25²)) |
| Informed search probability | 0.70 when compatible homes exist |
| Transaction failure probability | 0.30 |
| Transaction duration | Discrete uniform from 1 to 3 weeks |
| Abandonment probability | min(0.005 + 0.0015 × (weeks searching − 1), 0.15) |
| Price adjustment | ±0.5% weekly when demand or supply exceeds the other by a factor of 1.20; additional 0.2% discount for available homes aged ≥12 weeks |

All values are synthetic assumptions, not estimated from market data.

## Policy scenarios

- Baseline (`base`): no intervention.
- `rebaja_precios`: reduce initial home prices by 10%.
- `ayuda_renta`: subsidy max(0, 30000 × (1 − income / 50000)).
- `ayuda_universal`: fixed subsidy of 15000 per purchasing household.
- `mas_viviendas`: raise the home arrival rate by 25% to 1.875.

Subsidies increase purchasing capacity and are counted in public expenditure only upon successful purchase. The supply increase has no fiscal cost assigned in this model; this does not imply it is costless in reality.

## Monte Carlo design

For each pair r, two vectors of uniforms generate household and home arrivals, and the antithetic side uses 1 − U. All five scenarios share the arrival uniforms within each side; the supply scenario changes the Poisson parameter. The simulation also resets its custom generator seed per run, but later random draws are not fully synchronized.

Let C(p,r,s) be the number of completed purchases in policy p, pair r and side s. The paired difference is

`D(p,r) = [(C(p,r,1) − C(base,r,1)) + (C(p,r,2) − C(base,r,2))] / 2`.

The estimate is the mean of D over the 100 archived pairs. The nominal 95% t interval is the mean plus or minus t(0.975, 99) times the sample standard deviation divided by sqrt(100). Independence between pairs is an assumption, not a verified property of the adjacent seed scheme. The full configuration runs 1,000 markets; those runs are not treated as 1,000 independent observations.

Other outcomes include purchase and abandonment rates among all simulated households, mean time to purchase and transaction price conditional on completed purchase, and subsidy expenditure. Households still searching or transacting at the horizon are not classified as buyers or abandoners.

## Reproducibility and next steps

The archived CSVs were checked for row counts, pair IDs and consistency of mean differences with the aggregate results. The supplied V9 code was split into the simulation and the experiment with minimal changes; it retains the original event logic and generator. The original diagnostics remain a separate script. The added smoke test checks conservation of entities, purchase/reservation consistency, subsidy accounting and deterministic reruns. These tests are not yet executed in R. Before public release, rerun the model, compare the generated CSVs with the archived values, record R version, and investigate random-stream independence and variance reduction using a separate experimental baseline. Do not equate synthetic scenario results with evidence about actual markets.
