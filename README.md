# Primary DGP Simulation

This standalone R project generates synthetic populations from the primary
empagliflozin versus sitagliptin DGP specified in `../simulation_setup.qmd`.

## Latent-Variable Relationships

The DGP draws correlated latent liabilities. The table lists each liability's
direct links to observed baseline variables; other associations can arise
through the observed variables' dependency structure.

| Latent variable | Linked variables |
| --- | --- |
| Cardiometabolic liability (`g`) | Body mass index (`bmi`), systolic blood pressure (`sbp`), glycated hemoglobin (`hba1c`), urine albumin-to-creatinine ratio category (`uacr_category`), number of prior glucose-lowering drug classes (`prior_glucose_class_count`), baseline insulin use (`baseline_insulin_use`) |
| Renal liability (`r`) | Estimated glomerular filtration rate (`egfr`), urine albumin-to-creatinine ratio category (`uacr_category`) |
| Vascular liability (`v`) | Coronary artery disease (`coronary_artery_disease`), prior stroke or transient ischemic attack (`prior_stroke_tia`), peripheral arterial disease (`peripheral_arterial_disease`), prior myocardial infarction (`prior_myocardial_infarction`) |
| Heart-failure liability (`h`) | Atrial fibrillation (`atrial_fibrillation`), prior heart failure (`prior_hf`), number of prior heart-failure hospitalizations (`prior_hhf_count`), days since previous heart-failure hospitalization (`days_since_previous_hhf`), non-heart-failure hospitalizations (`non_hf_hospital_count`), emergency-department visits (`emergency_visit_count`), loop-diuretic use (`loop_diuretic_use`) |
| Frailty and utilization liability (`f`) | Frailty (`frailty`), non-heart-failure hospitalizations (`non_hf_hospital_count`), emergency-department visits (`emergency_visit_count`) |
| Musculoskeletal liability (`w_msk`) | Osteoarthritis (`osteoarthritis`), chronic back pain (`chronic_back_pain`), orthopedic visit (`orthopedic_visit`), joint imaging (`joint_imaging`), physical therapy (`physical_therapy`) |
| Routine-care liability (`w_care`) | Vaccination (`vaccination`), preventive visit (`preventive_visit`), screening (`screening`), routine laboratory-order count (`routine_lab_order_count`), minor-diagnosis count (`minor_diagnosis_count`) |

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

Every `runStudy()` invocation creates its own log under
`<output_directory>/study_logs/<UTC timestamp>_<PID>_<counter>/run.log` and
prints the run ID and chosen path to stderr at startup. The terminal shows
compact progress summaries intended to fit on one line of about 100 columns;
long error messages and paths wrap onto indented continuation lines, and an
indivisible long path or identifier may exceed that target. The log records the
study plan, database and metadata milestones, each population's start and
completion, calibration pass/fail counts and failed targets, report status,
analysis view creation, database closure, R warnings and messages, and the
terminal `run_completed`, `run_failed`, or `run_aborted` event with elapsed
time, using a complete one-event-per-line record with all identifiers and
seeds. Logs are retained across reruns and database overwrite attempts, so a
refused overwrite still leaves a failed invocation log. Failures before the
logger is initialized, such as an unreadable configuration, may have no log,
and the absence of a terminal event means the run did not record completion;
inspect the database, report, and log before retrying.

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

Every `runOmopMaterialization()` invocation creates its own log under
`<cdm-parent>/omop_materialization_logs/<UTC timestamp>_<PID>_<counter>/run.log`
and prints the destination database name and chosen path to stderr at startup.
The terminal shows compact stage progress and clinical-table milestones; the
log retains complete stage context, row counts, warnings and messages, and
file-only cohort-table records. A successful run ends with `run_completed`; a
materialization error ends with `run_failed` at the failing stage and, when
available, component, and an interrupted invocation records `run_aborted` when
possible. Logger initialization failures, such as a missing destination parent directory, stop
the invocation before materialization and may leave no log. An abrupt
termination can leave no terminal record, so the absence of `run_completed`
means the run did not record completion. As before, a failed materialization can
leave a partially created CDM database.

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

Generation reads the YAML and embeds a snapshot of the parsed configuration and
its hash in the raw database; materialization copies that snapshot into
`metadata.run` in the CDM. The current `rmse_study` profile retains the
prototype DGP and uses a 10,000-person pilot, 50 training replicates of 500
people, and one shared test population of 100,000. It uses a separate run name
and database filename, disables the HTML report, and refuses to overwrite an
existing raw database. Materialization also refuses to overwrite the
destination. The pilot calibration metrics are still stored, but failed
calibration does not stop generation; inspect them before interpreting results.
Generation or materialization errors can leave partial files: inspect them and
choose fresh paths rather than assuming a file represents a completed run.

Analysis derives the training and test population sizes, replicate count, active
profile, and configuration hash from the CDM snapshot, not from the YAML file on
disk. To change any of those values, edit the YAML, generate a new raw database,
and materialize a new CDM under fresh paths that respect the existing overwrite
rules. A CDM materialized from an earlier configuration continues to use that
saved configuration even if the YAML file has since changed.

Run the analysis from `simulation/` with the required package dependencies
installed, including PatientLevelCausalEffect, PatientLevelPrediction,
FeatureExtraction, DatabaseConnector, and `readr`:

```sh
Rscript R/run_rmse_study.R \
  output/primary_dgp_rmse_study_shared_test_omop.duckdb \
  output/rmse_study_results --workers 2
```

No population-size or replicate-count flags are required because the runner
resolves them from the CDM snapshot and prints them at startup, for example:

```text
RMSE study: profile=rmse_study; training replicates=50/50; train_n=500;
test_n=100000; configuration_sha256=<hash>
```

The CDM must contain a valid schema-v2 saved configuration and population plan
(layout `shared_test_v1`, simulator version `0.2.0`) in `metadata.run` and
`metadata.population`. A database with missing, malformed, or unsupported
metadata is rejected before any learner starts.

From R, `runRmseStudy()` accepts an optional `replicateIds` subset and optional
`expectedTrainN` and `expectedTestN` assertions. Leaving `replicateIds = NULL`
selects every training replicate in the saved plan; an explicit subset runs only
those replicates in the caller's order. Explicit sizes must match the saved
profile. `preflightRmseStudy()` performs the same resolution and cohort checks
without fitting learners.

`--workers N` sets the maximum number of persistent worker processes (default
2). `--threads-per-worker N` sets the DuckDB thread limit and common OpenMP,
BLAS, and NumExpr thread environment variables for workers (default 1). Whether
each numerical backend honors the environment settings depends on that backend.
Size the worker count for available CPU and memory: each worker extracts and
holds its own shared-test data and may hold fitted models.

Parallel operation depends on shared read-only DuckDB extraction. Every process
accessing the shared CDM must use a read-only connection, and no writer or
materialization process may hold or modify the database during the study. Run
the integration test below as a deployment gate before relying on concurrent
extraction. The runner does not automatically execute that test; a skipped test
is not proof that the extraction stack supports concurrent read-only access.

The runner uses an existing CDM file and, for a new run, an output directory
whose parent exists. It runs S, T, and X learners for every selected training
replicate from the saved plan, with artifacts isolated under
`replicate_<id>/<learner>/attempt_<n>/`. The coordinator checkpoints `results.csv`
after each wave of completed worker jobs; it contains the latest success or
failure row per replicate and learner, including attempt, worker, seeds, metrics,
failure stage, and error message. `manifest.rds` records the inputs and
integrity information used to validate resume, including the resolved
replicate IDs, population sizes, active profile, configured replicate count,
configuration hash, and helper-source hashes. `reproducibility.rds` records run
metadata and status. Setup and shared-test extraction failures stop the run.
Training extraction, fit, prediction, and evaluation failures are reported per
learner; the command exits unsuccessfully when failures remain.

Pass `--resume` with the same CDM and output directory to continue missing work.
Existing failed rows are retained unless `--retry-failed` is also supplied;
successful rows are not retried. Resume requires `manifest.rds` to match the
current database, study inputs, source files, R version, and library paths.
Manifests written by this runner use version 3. A study created by the previous
version-2 runner cannot be resumed with the changed source and manifest format;
continue it with its original code or rerun it into a new output directory.
For a version-3 study, resume also requires the source files recorded in its
manifest; use the original source to continue an older run.
Preserve the output and metadata: interrupted work can leave partial attempt
directories, and subsequent attempts use new directories rather than replacing
them. If a worker process dies, the coordinator stops without committing its
current wave. A surviving worker may continue its current task briefly after
the coordinator exits; check for remaining worker processes before resuming.
Inspect errors and checkpoints before retrying.

The coordinator writes `summary.csv` beside the detailed `results.csv`. It has
one row per learner (`S`, `T`, `X`) and these columns, in order:
`learner`, `n_selected`, `n_completed`, `n_success`, `n_failed`, `n_pending`,
`n_correlation`, `rmse_mean`, `rmse_sd`, `mae_mean`, `mae_sd`,
`mean_error_mean`, `mean_error_sd`, `correlation_mean`, and
`correlation_sd`. Selected counts use the replicate IDs saved in the manifest;
completed counts include successes and failures, and pending counts are
selected IDs without a checkpoint row. Metric means are arithmetic means of
successful replication-level metrics, and SDs are sample standard deviations
across those rows. Correlation statistics use only defined correlations;
`n_correlation` reports their usable count. Missing means and SDs are written as
`NA` when no values or fewer than two values are available, respectively.
Failures never contribute metrics.

The summary is refreshed after each committed worker wave and rebuilt from
`results.csv` when a run is resumed. The detailed checkpoint remains authoritative
and contains the replication-level values and failure information. The two CSVs
are replaced atomically one at a time, so an interruption between replacements
can leave a stale summary until resume or explicit regeneration.

Use the summary-only command to rebuild it without opening the historical CDM or
starting learners:

```sh
Rscript R/run_rmse_study.R --summarize-existing output/rmse_study_results
```

This command requires a valid version-3 `manifest.rds` and `results.csv`. It
validates saved population provenance and every checkpoint row, then exits
successfully when the summary is written, including for partial checkpoints or
checkpoints with learner failures. It uses the same `.coordinator-lock` as a
normal run and will not proceed while another coordinator owns the directory;
the lock cleanup guidance below applies to it as well. Summary regeneration does
not check historical source hashes, so an older version-3 study can be
summarized with the current runner even when it cannot be resumed without its
original source.

Only one coordinator can use an output directory at a time. The coordinator
creates `.coordinator-lock` and removes it on normal cleanup. A lock left by an
interrupted process must not be removed until its owner is known to be stopped.
Do not delete the lock merely because a run appears slow.

To exercise the extraction integration test, set `RMSE_INTEGRATION_CDM` to an
existing materialized shared-test CDM with `results.cohort_test_shared` and run
`Rscript tests/testthat.R` from `simulation/`. The test requires the extraction
packages and two local R worker processes. It skips explicitly without the
fixture or dependencies; extraction or read-only failures with an available
fixture are test failures.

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

Compare learners using matched successful replication rows in `results.csv`;
per-learner averages are not paired comparisons. All fits share the same test
sample, so across-replication variation is conditional on that sample and does
not measure independent test-sample variability. Keep test outcomes and truth
out of training, tuning, and model selection.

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
