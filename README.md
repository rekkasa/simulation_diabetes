# Primary DGP Simulation

This standalone R project generates synthetic populations from the primary
empagliflozin versus sitagliptin DGP specified in `../simulation_setup.qmd`.

## Shared-Test Design

Schema v2 generates one shared test population of `test_n: 100000` and
`replicates` independent training populations per run. Thus, `replicates` counts
independent training datasets, not test datasets. Fit each model on its training
replicate and evaluate every fitted model on the same shared test population.
Keep validation and model selection within the training data, separate from the
shared test set; do not use test outcomes or truth to tune or select models.

Compare methods using paired results within each training replicate on the shared
test population, then summarize those paired differences across replicates. The
replicates capture training-sample variability conditional on this test sample;
they do not provide independent test samples or measure test-sample variability.
Each DGP scenario requires its own scenario-specific generated data and shared
test set; do not reuse a test set from a different scenario.

With a fixed base seed and otherwise unchanged generation settings, increasing
the replicate count should preserve existing training-replicate seeds and data.
Do not assume that changing `test_n` preserves a prefix of the test population,
or that CDM person IDs remain stable when population sizes or replicate counts
change. Use the materialized crosswalk for the particular database instead of
matching CDM IDs across runs.

Legacy schema v1 databases and their materialized CDMs must be regenerated for
the shared-test design; they cannot be relabeled as schema v2 outputs.

## Run

From this directory, restore the isolated environment and run:

```r
renv::restore()
```

```sh
Rscript R/run_study.R configuration.yaml
```

The schema v2 prototype uses run name `primary_dgp_prototype_shared_test` and
writes these outputs in `output/`:

```text
primary_dgp_prototype_shared_test.duckdb
primary_dgp_prototype_shared_test_pilot_diagnostics.html
```

Preserve existing outputs: database overwrite is disabled by default. Use
distinct paths for each run and scenario, and enable overwrite only deliberately
after verifying which database would be replaced. The pilot report can also be
overwritten when its output path is reused.

## OMOP CDM Materialization

The simulator persists a factual event ledger alongside the raw analysis
tables. Materialize train and test people into a separate OMOP CDM v5.4 DuckDB
database with:

```sh
Rscript R/run_omop_materialization.R \
  output/primary_dgp_prototype_shared_test.duckdb \
  output/primary_dgp_prototype_shared_test_omop.duckdb
```

Materialization also refuses to overwrite an existing destination by default;
choose a new destination rather than replacing an existing CDM.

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

The `cdm` and `results` schemas contain factual clinical data and cohort rows.
The separate `truth.person_truth` schema table contains the simulator-to-CDM
crosswalk and train/test counterfactual truth; it is not an OMOP CDM table.
The raw simulator database retains the original `truth.effects` source.
The schemas are a workflow boundary, not access control: anyone with file access
can query truth. Never use truth as a covariate, cohort criterion, learner input,
or model-selection feature.

After fitting and predicting, source `R/omop_evaluation.R` and call
`readPredictionTruth(predictions, population, cdmDatabasePath)`, where
`population` is the collected `PlceData@population` table. Pass its result to
`calculateCateMetrics()` for RMSE, MAE, mean error, and correlation. Extraction
continues to use only `cdm` and `results`.

PLCE extraction uses the appropriate `results.cohort_train_<replicate>` for
training and `results.cohort_test_shared` for every fitted model's final
evaluation. Prior HHF is intentionally retained, so configure
`removeSubjectsWithPriorOutcome = FALSE`.

## RMSE Study

From `simulation/`, restore the simulation environment as above, then generate
and materialize the dedicated study data:

```sh
Rscript R/run_study.R configuration_rmse_study.yaml
Rscript R/run_omop_materialization.R \
  output/primary_dgp_rmse_study_shared_test.duckdb \
  output/primary_dgp_rmse_study_shared_test_omop.duckdb
```

This configuration retains the prototype DGP and 100,000-person pilot, but
generates 50 training replicates of 5,000 people and one shared test population
of 100,000. It uses a separate run name and database filename, disables the
HTML report, and refuses to overwrite an existing raw database. Materialization
also refuses to overwrite the destination. The pilot calibration metrics are
still stored, but failed calibration does not stop generation; inspect them
before interpreting results. Generation or materialization errors can leave
partial files: inspect them and choose fresh paths rather than assuming a file
represents a completed run.

Run the analysis from `simulation/` with the required package dependencies
installed, including PatientLevelCausalEffect, PatientLevelPrediction,
FeatureExtraction, and DatabaseConnector:

```sh
Rscript R/run_rmse_study.R \
  output/primary_dgp_rmse_study_shared_test_omop.duckdb \
  output/rmse_study_results
```

The runner requires an existing CDM file and a new output directory whose parent
already exists. It runs S, T, and X learners for replicates 1 through 50, writes
model artifacts under `replicate_<id>/<learner>/`, and checkpoints `results.csv`
after each replicate with one success or failure row per replicate and learner,
including seeds, metrics, failure stages, and error messages. The file
`reproducibility.rds` records settings, population metadata, package versions,
and run status. Training extraction, fit, prediction, and
evaluation failures are recorded per learner and do not stop the remaining fits;
the command exits unsuccessfully if any learner fails.
Setup or shared-test extraction failures stop the run; an interrupted run may
leave partial artifacts or an incomplete `results.csv`. There is no resume option in the
CLI, and the runner refuses an existing output directory, so use a fresh path.

Analysis should extract factual baseline covariates from `cdm` and `results`,
not simulator truth or diagnostic tables. The raw core dataset has 25 baseline
variables and the augmented dataset adds 10 nuisance features; OMOP extraction
does not automatically imply a one-to-one reconstruction of those raw columns.
The runner uses gender, age, prior conditions, long-term drug exposures,
measurement values, and visit concept counts, with a baseline window of days
-365 through -1. It excludes concepts 45774751 and 1580747 and their descendants.
The same extraction settings apply to train and test, retaining prior HHF. Its
binary outcome and X-learner weighting models use the PatientLevelPrediction
(PLP) ridge regression backend; X-learner effect models use linear regression
with cross-validated regularization. The package also supports a glmnet outcome
backend, but this runner does not select it for its binary models.

Report per-replicate metrics and failures as well as summaries, and compare
methods on matched successful replicates. All fits share the same test sample:
variation across replicates reflects training-sample variability conditional on
that sample, not independent test-sample variability. Keep test outcomes and
truth out of training, tuning, and model selection.

## Data Boundaries

- `analysis.core_dataset` contains the 25 core baseline variables, factual
  treatment, and factual outcome.
- `analysis.augmented_dataset` additionally contains the 10 nuisance features.
- `truth.effects` is private simulator truth and must never be supplied to a
  learner.
- The OMOP database's `truth.person_truth` is evaluation-only and must never be
  supplied to a learner.
- `diagnostics` contains calibration-only internal quantities for configured
  population splits.
- The HTML report contains private truth and internal diagnostics; it must not
  be supplied to learner code.

All numerical values in `configuration.yaml` are provisional. The pilot
calibration report identifies which targets require adjustment; it never tunes
parameters automatically.
