# Primary DGP Simulation

This standalone R project generates synthetic populations from the primary
empagliflozin versus sitagliptin DGP specified in `../simulation_setup.qmd`.

## Run

From this directory, restore the isolated environment and run:

```r
renv::restore()
```

```sh
Rscript R/run_study.R configuration.yaml
```

The prototype profile writes a DuckDB database and a self-contained pilot
diagnostics report to `output/`:

```text
primary_dgp_prototype.duckdb
primary_dgp_prototype_pilot_diagnostics.html
```

## Data Boundaries

- `analysis.core_dataset` contains the 25 core baseline variables, factual
  treatment, and factual outcome.
- `analysis.augmented_dataset` additionally contains the 10 nuisance features.
- `truth.effects` is private simulator truth and must never be supplied to a
  learner.
- `diagnostics` contains calibration-only internal quantities for configured
  population splits.
- The HTML report contains private truth and internal diagnostics; it must not
  be supplied to learner code.

All numerical values in `configuration.yaml` are provisional. The pilot
calibration report identifies which targets require adjustment; it never tunes
parameters automatically.
