# Code Implementation Plan

## Overview

Add a per-learner summary of the RMSE study's replication-level results, and
make the same summary available for checkpoints produced by the current runner.
The R coordinator will derive `summary.csv` from the existing validated
`results.csv`, while a summary-only CLI path will load an existing version-3
manifest and checkpoint without accessing the CDM or fitting learners. The
implementation uses the existing `testthat` infrastructure and adds `readr`
for consistent checkpoint parsing and summary CSV output.

## Assumptions and Decisions

1. **The requested combined result is an aggregate, not a prediction file.**
   Produce one row per S, T, and X learner; retain the existing per-replication
   `results.csv` and its return value.
2. **Use arithmetic means and sample standard deviations across replications.**
   In particular, `rmse_mean` is the mean of per-replication RMSEs, not the
   square root of the mean of their squares. No additional paired-comparison
   file is part of this request.
3. **Include incomplete and failed studies.** Write a summary from an empty or
   partial checkpoint, report failures and missing rows explicitly, and allow
   summary-only processing of completed, interrupted, or failed studies.
4. **Existing studies means the current version-3 manifest format.** Reject
   missing, malformed, or other-version manifests instead of guessing selected
   replicate IDs or population provenance from the rows present.
5. **The current source-hash resume contract remains unchanged.** An older
   version-3 study can be summarized using the new source, but can be resumed
   only with the source that matches its manifest. The summary-only path does
   not perform or bypass a normal study resume.
6. **Summary and checkpoint are individually atomic, not a two-file
   transaction.** `results.csv` is authoritative. A crash between replacements
   can leave `summary.csv` behind it; resume or the summary-only command
   regenerates the summary from the checkpoint.
7. **No `.project/OBJECTIVES.md`, `ARCHITECTURE.md`, or `STYLE_GUIDE.md` is
   present.** The agreed conversation and the existing coordinator, manifest,
   checkpoint, and README contracts are the inputs to this plan.

## Language and Stack

- **Language:** R; the project lockfile specifies R 4.6.1.
- **Existing packages:** `dplyr`, `tibble`, `withr`, `digest`, `DBI`, `duckdb`,
  and `testthat`, plus the existing learner and extraction packages.
- **New direct package:** `readr` 2.2.0, recorded in `renv.lock` along with any
  missing recursive dependencies. Include `readr` in the runner's resolved
  package list because it is used while processing a study checkpoint.
- **Style:** Preserve existing public names and argument order. Use `snake_case`
  for new helpers, explicit package namespaces, named arguments, native `|>`
  where appropriate, and the project's required R style for newly written code.
  Avoid an unrelated whole-file style rewrite.

## File Layout

```text
project-root/
├── R/
│   └── run_rmse_study.R                    (modify)
├── tests/
│   └── testthat/
│       ├── test-rmse-configuration.R        (modify)
│       └── test-rmse-summary.R              (new)
├── README.md                                (modify)
└── renv.lock                                (modify)
```

No package `DESCRIPTION` or `NAMESPACE` exists in this standalone project.
Keep the user's current `configuration_rmse_study.yaml` edits intact.

## Module Specifications

### `R/run_rmse_study.R` — Modify

**Responsibility:** Continue coordinating and validating the RMSE study; add a
derived summary, shared checkpoint-reading logic, and an independent path for
summarizing existing checkpoints.

#### Summary data contract

Write `<outputDirectory>/summary.csv` with these columns, in this order:

| Column | R type | Definition |
|---|---|---|
| `learner` | `character` | Always `S`, `T`, `X`, in that order. |
| `n_selected` | `integer` | Number of replicate IDs selected in the manifest, not the full configured count when a subset was selected. |
| `n_completed` | `integer` | Number of checkpoint rows for this learner: successful plus failed. |
| `n_success` | `integer` | Number of rows with `status == "success"`. |
| `n_failed` | `integer` | Number of rows with `status == "failed"`. |
| `n_pending` | `integer` | `n_selected - n_completed`; selected IDs without a checkpoint row. |
| `n_correlation` | `integer` | Number of successful rows with a non-missing correlation. |
| `rmse_mean`, `rmse_sd` | `numeric` | Mean and sample SD of successful replication-level RMSE values. |
| `mae_mean`, `mae_sd` | `numeric` | Mean and sample SD of successful replication-level MAE values. |
| `mean_error_mean`, `mean_error_sd` | `numeric` | Mean and sample SD of successful replication-level mean errors. |
| `correlation_mean`, `correlation_sd` | `numeric` | Mean and sample SD of defined correlations on successful rows. |

The checkpoint validator already guarantees finite RMSE, MAE, and mean error
for successful rows; correlation can legitimately be `NA`. Ignore failed rows
for all metric calculations. For each metric, return `NA_real_` for its mean
when it has no usable values, and `NA_real_` for its SD when it has fewer than
two usable values. Never write `NaN`. The SD uses denominator `n - 1`. Do not
sum `person_count`: every replication uses the same shared-test population.

`n_pending` describes absent checkpoint rows, not actively running jobs. During
a retry, a previously failed row remains failed in the summary until its new
attempt is committed to `results.csv`.

#### New internal helper: `summarize_rmse_metric(values)`

- **Purpose:** Calculate a stable count, mean, and sample SD for one metric.
- **Argument:** `values` (`numeric` vector), with missing correlations allowed.
- **Returns:** Named `list` with `n` (`integer[1]`), `mean` (`numeric[1]`), and
  `sd` (`numeric[1]`).
- **Precondition:** Values are finite or `NA`, as established by checkpoint
  validation.
- **Pseudocode:** Remove `NA` values; return the number retained; return the
  arithmetic mean only when at least one value remains; return `stats::sd()`
  only when at least two values remain. Otherwise return `NA_real_` for the
  relevant statistic.

#### New internal helper: `summarize_rmse_results(results, replicate_ids)`

- **Purpose:** Convert validated checkpoint rows into the three-row summary.
- **Arguments:**
  - `results` (`data.frame`): Zero or more rows conforming to
    `emptyRmseResults()` and already validated against the study inputs.
  - `replicate_ids` (nonempty `integer` or whole-number `numeric` vector): The
    unique selected training IDs from the active run or saved manifest.
- **Returns:** A `data.frame` with the exact summary schema and row order above.
- **Errors:** Reject invalid or duplicate `replicate_ids`; callers must run
  `validateRmseResults()` before passing checkpoint data, so do not duplicate
  its seed, provenance, or failure-detail validation here.
- **Pseudocode:**
  1. Initialize exactly three rows in `S`, `T`, `X` order, even when `results`
     is empty or all rows for one learner failed.
  2. For each learner, select its checkpoint rows and count success and failure
     statuses. Set selected, completed, and pending counts from the selected
     IDs and those rows.
  3. Restrict metric inputs to successful rows. Summarize RMSE, MAE, mean
     error, and correlation with `summarize_rmse_metric()`; use the correlation
     result's count for `n_correlation`.
  4. Return only the columns in the documented order, with stable types.

#### New internal helper: `read_rmse_checkpoint(path)`

- **Purpose:** Read a new or existing `results.csv` consistently for normal
  resume and summary-only processing.
- **Argument:** `path` (`character[1]`): Existing checkpoint path.
- **Returns:** A plain `data.frame` with the exact column names and order of
  `emptyRmseResults()`; character columns are character and every numeric
  column is numeric, including for a header-only file.
- **Errors:** Stop with `Invalid results checkpoint:` and the cause for a
  missing/unreadable file, malformed CSV, parse problem, or incorrect schema.
- **Pseudocode:**
  1. Derive the expected header from `emptyRmseResults()`. Read with
     `readr::read_csv()`, an explicit column specification: `learner`,
     `configuration_sha256`, `status`, `failure_stage`, and `error` are
     character; all other columns are double. Use `na = "NA"`,
     `name_repair = "minimal"`, `trim_ws = FALSE`, `num_threads = 1`, and
     disable progress and column-type messages. Read eagerly.
  2. Reject any `readr::problems()` rather than silently turning an invalid
     numeric value into an allowed missing value. Reject missing, extra,
     reordered, or duplicate headers.
  3. Convert the result to a plain `data.frame`. Return it without changing
     strings, including quoted commas, quotes, and embedded newlines in error
     messages.
  4. Replace the existing inline `utils::read.csv()` block in `runRmseStudy()`
     with this helper. Keep the existing subsequent `validateRmseResults()`
     call, so the CSV schema, keys, provenance, and metrics remain enforced.

Add round-trip tests with files produced by the existing
`writeRmseCheckpoint()`; the old writer remains in use for `results.csv`.
Tests must cover empty files with headers, quoted failure messages, missing
values, invalid numeric text, and exact column names/order.

#### New internal helper: `write_rmse_summary(summary, path)`

- **Purpose:** Atomically replace one derived summary file.
- **Arguments:** `summary` (`data.frame`) in the documented summary schema;
  `path` (`character[1]`) is the destination `summary.csv` path.
- **Returns:** Destination path (`character[1]`), invisibly.
- **Errors:** Stop with `Could not atomically replace RMSE summary:` and the
  destination on a write or rename failure.
- **Pseudocode:** Create a uniquely named temporary CSV in `dirname(path)`;
  register cleanup immediately; write with `readr::write_csv()` and `na = "NA"`;
  rename to the destination with the same same-directory atomic-replacement
  pattern as `writeRmseCheckpoint()`; propagate failure. Never delete or
  rewrite `results.csv` in this helper.

#### New internal helper: `acquire_rmse_lock(output_directory, started_at)`

- **Purpose:** Use the same exclusive directory lock for the coordinator and
  summary-only operations.
- **Arguments:** `output_directory` (`character[1]`, existing normalized
  directory); `started_at` (`POSIXct[1]`).
- **Returns:** The created lock path (`character[1]`).
- **Errors:** Preserve the existing `Study is locked by another coordinator or
  a stale lock:` error if `.coordinator-lock` cannot be created. If writing its
  owner record fails, remove the lock just created and propagate the error.
- **Pseudocode:** Atomically create `.coordinator-lock`, then write `owner.rds`
  with `pid`, `host`, and `startedAt` exactly as the coordinator currently
  does. Each caller registers `on.exit()` to remove the returned directory
  immediately after acquisition. Do not remove a lock created by another
  process. Refactor the existing coordinator lock block to use this helper.

#### New internal helper: `validate_summary_manifest(manifest)`

- **Purpose:** Validate the saved information needed to summarize even a
  header-only checkpoint, without trusting the current database or source hash.
- **Argument:** `manifest` (`list`) read from `manifest.rds`.
- **Returns:** A named `list` with `replicate_ids`, `seed`, `expected_train_n`,
  `expected_test_n`, and `metadata`; `metadata` contains `populations` and
  `configurationHash` in the shape expected by `validateRmseResults()`.
- **Errors:** Stop with `Invalid or unsupported RMSE summary manifest:` and a
  meaningful field description for missing, invalid, or unsupported values.
- **Pseudocode:**
  1. Require manifest version `3L`; require a nonempty vector of unique, finite,
     positive whole-number `replicateIds` within the integer seed range.
  2. Require positive whole-number `seed`, `expectedTrainN`, and
     `expectedTestN` no greater than `.Machine$integer.max`; check the existing
     `seed + 3 * max(replicateIds)` bound.
  3. Require a non-missing 64-character hexadecimal `configurationHash`.
  4. Require `populationMetadata` to be a data frame with non-missing `split`,
     `replicate_id`, and numeric whole-number `seed`; require exactly one
     `test` row with replicate ID 0, and exactly one `train` row for each
     selected ID, with no other rows or duplicate IDs. Require valid positive
     population seeds within the supported integer range.
  5. Return the mapped fields. Do not open the CDM, reconstruct settings, compare
     source/package hashes, or assume that a missing checkpoint row was a
     failure.

The helper validates only fields needed for aggregation and row provenance; it
does not claim to revalidate the historical CDM or the historical source. The
existing `validateRmseResults()` checks each actual row against these saved
values after the CSV is read.

#### New internal helper: `summarize_existing_rmse_study(output_directory)`

- **Purpose:** Generate or regenerate `summary.csv` from an existing version-3
  study directory, including a partial checkpoint.
- **Argument:** `output_directory` (`character[1]`): Existing study directory.
- **Returns:** The three-row summary (`data.frame`), invisibly.
- **Errors:** Reject an invalid directory, missing/unreadable manifest or
  checkpoint, invalid manifest or results, a held/stale coordinator lock, or a
  failed summary write. Fail before replacing `summary.csv` if validation
  fails.
- **Pseudocode:**
  1. Require one nonempty existing directory and the `readr` package; normalize
     the directory. Acquire `.coordinator-lock` and register its cleanup.
  2. Read `<output_directory>/manifest.rds`, validating its fields with
     `validate_summary_manifest()`; read `results.csv` with
     `read_rmse_checkpoint()`.
  3. Call `validateRmseResults()` with the saved IDs, learner seed, expected
     sizes, population metadata, and configuration hash. This also rejects
     duplicate learner/replicate keys and mismatched row provenance.
  4. Call `summarize_rmse_results()` and atomically write `summary.csv`. Return
     the summary and release the lock.

Do not call `runRmseStudy()`, `preflightRmseStudy()`, learner setup, DuckDB, or
worker initialization. Do not modify the manifest, checkpoint,
`reproducibility.rds`, or attempt directories. This path can summarize a valid
checkpoint whose original CDM is unavailable or whose recorded source hashes no
longer match.

#### Modify `runRmseStudy()`

- **Existing arguments and return:** Keep the existing signature and continue
  returning one latest result row per selected replicate and learner.
- **Dependency validation:** Check that `readr` is available alongside the
  existing `digest` check before creating a new output directory. Add `readr`
  to `packageNames`, so new manifests record its resolved version and path.
  Retain manifest version `3L`, existing source hashes, and the strict normal
  resume comparison.
- **Changed sequence:**
  1. Use the shared lock and `read_rmse_checkpoint()` helpers. Validate the
     loaded results and reproducibility metadata as today.
  2. After marking the invocation `running` and registering its existing
     aborted-status cleanup, compute and write the summary from the validated
     checkpoint. This initializes an all-pending summary for a new run and
     repairs a missing or stale summary on resume, including when there are no
     jobs to run.
  3. After each worker wave, retain existing validation, replacement of old
     retry rows, ordering, and `results.csv` checkpoint write. Only after that
     checkpoint succeeds, summarize the new `results` and atomically replace
     `summary.csv`.
  4. Mark the invocation completed or completed-with-failures only after the
     final required summary write succeeds. A summary write failure propagates;
     the existing cleanup marks the invocation aborted. The already committed
     `results.csv` remains authoritative and can be summarized on resume.
  5. Preserve the existing CLI failure status when learner failures remain.

#### Modify `runRmseStudyCli(arguments, sourceDirectory = NULL)`

- **Existing interface:** Keep normal `<cdm.duckdb> <output> [options]`
  behavior and exit statuses.
- **Add exact summary-only form:**

  ```sh
  Rscript R/run_rmse_study.R --summarize-existing <output-directory>
  ```

- **Parsing:** Recognize `--summarize-existing` only as the first argument and
  require exactly one following directory argument that does not start with
  `--`. Reject missing, extra, or repeated arguments with an updated usage
  message. A directory literally beginning with `--` can be supplied with a
  `./` or absolute path prefix. This branch runs before the normal CDM and
  worker-option parsing.
- **Execution and return:** Call `summarize_existing_rmse_study()`, print the
  resulting summary path once, and return `0L` on a successful write even if
  the checkpoint contains failed or pending learner rows. Errors propagate and
  produce a nonzero process exit. Do not start a resume or fit learners.

**Dependencies:** Existing functions `emptyRmseResults()`,
`validateRmseResults()`, `writeRmseCheckpoint()`, and `writeRmseMetadata()`;
`readr`, `dplyr`/`tibble` as needed, and base R. No worker changes are needed.

### `tests/testthat/test-rmse-summary.R` — New

**Responsibility:** Test summary calculations, checkpoint compatibility, and
the summary-only path independently of learner fitting or a real CDM. Source
the runner into an isolated environment, as in `newRmseRunner()`, and construct
small version-3 manifests and schema-compliant checkpoint fixtures locally so
the file does not depend on test-file execution order.

Add these meaningful cases:

1. **Metric arithmetic:** With successful RMSEs 1 and 3, assert mean `2` and
   sample SD `sqrt(2)` rather than pooled RMSE `sqrt(5)`. Verify MAE and signed
   mean-error means/SDs from independently chosen values.
2. **Statuses and subsets:** Include successes, failures, absent rows, and a
   nonconsecutive selected-ID subset. Assert every count, one row per S/T/X in
   fixed order, and that failures never contribute metrics.
3. **Missing values:** Check an all-empty checkpoint, all-failed learner, one
   successful value, all-missing correlations, and a mix of defined/missing
   correlations. Assert `n_correlation`, `NA` means/SDs where specified, and no
   `NaN` values.
4. **Old CSV compatibility:** Produce files with the existing atomic checkpoint
   writer, including a header-only file and failure text containing commas,
   quotes, and an embedded newline. Check exact parsed schema, types, and
   values. Reject invalid numeric cells and missing, extra, duplicate, or
   reordered headers.
5. **Historical checkpoint:** Use a valid version-3 manifest with an
   intentionally nonexistent historical CDM path and mismatching source hash.
   Summarize complete and partial checkpoints, compare the written summary with
   the in-memory result, and confirm the manifest, checkpoint, and
   reproducibility metadata are not changed.
6. **Rejections and lock cleanup:** Cover missing/invalid/unsupported manifests,
   malformed population metadata, mismatched row seeds or configuration hash,
   duplicate keys, missing checkpoint, and a preexisting coordinator lock.
   Verify invalid input leaves any existing summary untouched and the helper
   releases only locks it created, including after a write error.
7. **CLI:** Check the summary-only argument count and usage errors, successful
   status `0L` with failed rows, and that normal CLI parsing/status behavior is
   unchanged. Exercise the real script entry point at least once with a
   temporary output directory to verify the documented `Rscript` form.

### `tests/testthat/test-rmse-configuration.R` — Modify

**Responsibility:** Extend existing coordinator/resume coverage using its
DuckDB fixture and isolated runner.

1. Extend the existing completed-checkpoint resume test: remove or make stale
   `summary.csv`, resume with matching current sources and no jobs, and assert
   it is regenerated from all nine checkpoint rows before completion. Assert
   the returned results and manifest matching semantics remain unchanged.
2. Assert that `readr` is included in newly written manifest package records.
3. Add a controlled coordinator test that exercises real wave handling without
   fitting models. In a temporary source directory, copy the real
   `configuration.R` and `duckdb_storage.R`; provide a worker-side
   `run_rmse_study.R` wrapper that sources the real runner and overrides
   `createRmseSettings()` with the same deterministic settings stub used by the
   coordinator; provide `omop_evaluation.R` and a stub
   `rmse_parallel_worker.R`. The latter implements worker initialization,
   replicate execution, and cleanup without PLCE. Return rows with valid
   seeds, population provenance, metric values, and worker IDs. Use the existing
   small CDM fixture and a real one-worker PSOCK cluster; instrument the
   coordinator's summary writer to inspect the initial and per-wave files.
4. Make one stub learner fail on attempt 1 and succeed on attempt 2. Assert
   `--retry-failed`/`retryFailed = TRUE` replaces that checkpoint row and
   updates counts and metrics once, without double-counting the old attempt.
5. Simulate a summary-write failure immediately after a successful checkpoint
   replacement. Assert the invocation is aborted, the checkpoint is intact, and
   a subsequent resume or summary-only regeneration repairs the summary.
6. Assert a source-hash mismatch still rejects normal resume, while the
   summary-only path can process the same otherwise-valid checkpoint.

The temporary worker fixture must not change production worker files or require
PLCE fitting. Preserve existing manifest, preflight, and resume assertions.

### `README.md` — Modify

In the RMSE study section:

1. Describe `summary.csv`, its exact column names, arithmetic means, sample SDs,
   missing-correlation handling, and selected/completed/success/failure/pending
   counts. Explain that it is refreshed after each checkpoint and rebuilt on
   resume, and that `results.csv` remains the authoritative detailed file.
2. State that across-replication variation is conditional on the shared test
   sample and that comparisons between learners should use matched successful
   replication rows in `results.csv`.
3. Document the summary-only command, its version-3 manifest and checkpoint
   requirements, and that it needs neither the CDM nor a learner fit. Explain
   that it uses the coordinator lock and works on partial checkpoints when no
   coordinator owns the directory.
4. Explain the existing source-hash restriction: old runs can be summarized with
   the new command but require their original source to resume. Explain that
   regeneration repairs a stale summary after an interrupted two-file update.
5. Add `readr` to the required analysis dependencies and retain the existing
   instructions for resolving a stale lock and interpreting failures.

### `renv.lock` — Modify

**Responsibility:** Make the new direct dependency reproducible in the standalone
project environment.

1. Restore the existing project environment first; install `readr` 2.2.0 into
   the project library.
2. Record `readr` and missing recursive dependencies with
   `renv::snapshot(packages = "readr", update = TRUE, prompt = FALSE)`.
3. Review the lockfile diff: keep existing package records and the locked R
   version intact; add only `readr` and its needed new dependency records.

## Data Flow

```text
New or resumed run                         Existing study directory
       │                                              │
       ├─ acquire coordinator lock                   ├─ acquire same lock
       ├─ read/validate manifest and results          ├─ read version-3 manifest
       ├─ summarize initial checkpoint                └─ read/validate results.csv
       ├─ run/validate workers by wave                               │
       └─ atomically checkpoint results.csv                          │
                         │                                           │
                         └───────────────┬───────────────────────────┘
                                         ▼
                          summarize_rmse_results()
                            S/T/X counts + metric mean/SD
                                         │
                                         ▼
                          atomic <output>/summary.csv
```

The checkpoint is authoritative. Both paths use the same aggregation, and the
summary-only path never constructs a study run.

## Execution Checklist

1. [x] Install `readr` and record it with its recursive dependencies in the
   lockfile; inspect the lockfile diff for unrelated changes.
2. [x] Add the summary schema and metric/results aggregation helpers with
   roxygen comments and stable empty/one-value behavior.
3. [x] Add explicit checkpoint parsing and CSV round-trip tests; replace the
   coordinator's inline CSV read while retaining existing result validation.
4. [x] Add the atomic summary writer and shared coordinator-lock helper; wire
   the existing coordinator to the lock helper without changing its semantics.
5. [x] Add version-3 summary-manifest validation and the summary-only helper,
   including lock cleanup and no-CDM behavior.
6. [x] Add and document the exact `--summarize-existing` CLI branch and its
   argument and exit-status behavior.
7. [x] Wire initial, resumed, and per-wave summary writes into `runRmseStudy()`;
   add `readr` to dependency checks and manifest package records.
8. [x] Add aggregation, CSV compatibility, manifest rejection, locking, and CLI
   tests in `test-rmse-summary.R`.
9. [x] Extend the existing coordinator fixture tests for no-job resume,
   per-wave updates, failed retries, write failure/recovery, and strict resume.
10. [x] Update the README with the summary contract, existing-run command,
    shared-test interpretation, locking, and source-hash behavior.
11. [ ] Run focused tests from the project root (not run, per user request):

    ```sh
    Rscript -e 'testthat::test_dir(path = "tests/testthat", filter = "rmse-(summary|configuration)", reporter = "summary")'
    ```

12. [ ] Run `Rscript tests/testthat.R` from the project root (not run, per user
    request); report any skipped
    integration test and its missing fixture or dependency rather than treating
    a skip as a pass.
13. [x] Review the final diff, verify the existing user-edited YAML is intact,
    and confirm no generated study outputs or temporary lock directories are
    included.
