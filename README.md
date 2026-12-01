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

## OMOP CDM Materialization

The simulator persists a factual event ledger alongside the raw analysis
tables. Materialize train and test people into a separate OMOP CDM v5.4 DuckDB
database with:

```sh
Rscript R/run_omop_materialization.R \
  output/primary_dgp_prototype.duckdb \
  output/primary_dgp_prototype_omop.duckdb \
  output/primary_dgp_prototype_omop_private.duckdb
```

`mapping.yaml` defines the fixed index date, cohort IDs, logical event mappings,
and the curated standard concepts. The mapper reads the local Athena export in
`vocabulary/`, validates every mapped concept, and writes only the study's
required vocabulary subset to the CDM database. The vocabulary directory is
local input and is intentionally ignored by Git.

The first materialization creates
`vocabulary/study_vocabulary_subset.rds` after scanning `CONCEPT.csv`.
Subsequent materializations reuse that local cache. Delete the cache and
increment `vocabulary.subset_version` in `mapping.yaml` after changing a
mapping or replacing the Athena export.

The CDM database contains only factual clinical events and cohort rows. The
private sidecar contains the simulator-to-CDM subject crosswalk; simulator
truth remains in the raw simulator database and is never copied to the CDM.

For PLCE extraction, use the appropriate `results.cohort_train_<replicate>` or
`results.cohort_test_<replicate>` table. Prior HHF is intentionally retained,
so configure `removeSubjectsWithPriorOutcome = FALSE`.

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
