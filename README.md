# Stochastic housing market simulation

**Javier Andrés García Rodríguez** · Mathematical Engineering, Universidad Complutense de Madrid (UCM) · 2026

A weekly stochastic simulation of a synthetic housing purchase market, implemented in base R to investigate how households and homes interact under alternative housing policies.

[Model and experimental design](docs/model.md) · [Personal portfolio](https://javieragarrod.github.io/)

## Motivation and contribution

This project was developed for the Logistics Systems Simulation course within a broader group assignment. I independently designed the simultaneous-search model, implemented its nine successive versions in R and analysed its results. Other team members developed separate queue-based approaches, which are not included here.

The simulator is intended as an educational computational experiment, not as a calibrated forecast or causal evaluation of actual housing policies.

## Model at a glance

- Weekly time steps over 208 weeks, with stochastic arrivals and heterogeneous households and homes.
- Simultaneous applications, random allocation among competing households, transaction delays and possible failures.
- Partially informed search, budget and room constraints, dynamic prices and time-dependent abandonment.
- Custom random-variate generation (Lehmer generator, inversion, Box–Muller, rejection and transformation methods).
- Five scenarios, including a baseline; partial common random numbers and antithetic arrival uniforms.

## Archived results

![Additional completed purchases and nominal 95% confidence intervals](figures/policy_comparison.png)

The supplied V9 CSV files contain 100 paired differences per scenario. The following summaries and nominal Student-t intervals were recalculated from those archived differences; they have not yet been reproduced by running R in this repository. Each estimate compares completed purchases with the baseline (mean 286.295).

| Scenario | Mean additional purchases | Nominal 95% interval |
| --- | ---: | ---: |
| 25% more arrivals of homes | 64.75 | [63.31, 66.20] |
| 10% initial price reduction | 11.10 | [10.20, 12.00] |
| Universal purchase subsidy | 6.75 | [5.87, 7.62] |
| Income-based purchase subsidy | 1.85 | [0.98, 2.73] |

Within the specific model assumptions, increasing the home arrival rate produced the largest mean increase in purchases. This is not a real-world policy recommendation; costs and calibration are not comparable across policies. The intervals assume independent paired observations, which has not been independently established for the chosen pseudorandom streams.

## Run locally

Requires R (base R; no external packages are used). Open a terminal in the repository root and run:

```sh
Rscript tests/smoke_test.R
Rscript run_experiment.R 2
```

The first command checks basic model invariants and deterministic repeatability; the second runs a small end-to-end experiment. For the archived V9 configuration (100 pairs × 2 sides × 5 scenarios = 1,000 market runs), use:

```sh
Rscript run_experiment.R
```

Run the original random-generator diagnostic script separately with `Rscript scripts/validate_generators.R`. Generated CSVs and PDFs go to `outputs/` (ignored by Git). The original CSVs in `results/` are not overwritten. The full run may be computationally expensive.

## Repository structure

```text
src/                  Simulation model and original random generators
run_experiment.R      Paired Monte Carlo experiment and export
scripts/              Original random-generator diagnostics
tests/                Smoke checks added during repository packaging
results/              Archived V9 CSVs, unchanged
figures/              Archived V9 PDFs and chart derived from archived CSVs
docs/                 Model description and reproducibility notes
```

## Status and limitations

- Research/academic code; no real data calibration, housing supply cost model or causal inference.
- The original coursework report used 20 pairs; this repository documents the later 100-pair configuration and its exported CSVs. The older report is not distributed here.
- Common random numbers and antithetic sampling are only partial: subsequent random draws may diverge across scenarios. Effective variance reduction has not been demonstrated against independent sampling.
- Adjacent seeds in the custom generator do not establish independent random streams. Confidence intervals are nominal, not validated uncertainty estimates.
- Packaging changes separate model and experiment, allow a smaller run, and export outputs. The original model logic and Spanish code comments are retained. R execution is pending verification by the author.

No license has been assigned pending the author's review of publication rights.
