# Implementation Plan: OMOP Materialization Logging

## Overview

Reuse the logging infrastructure behind `R/run_study.R` for OMOP
materialization. Each runner invocation will write a complete, structured log
while showing compact progress summaries on stderr.

The runner currently delegates nearly all work to `materializeOmopCdm()` in
`R/omop_cdm.R`. Meaningful progress and failure-stage reporting therefore
require instrumentation in both files. Direct calls to
`materializeOmopCdm()` will remain supported without a logger.

## Decisions and Observable Behavior

- **Log location:**
  `<cdm-parent>/omop_materialization_logs/<UTC timestamp>_<PID>_<counter>/run.log`.
- **Invocation identity:** Use the destination database basename as `run_id`.
  Once the raw metadata has been validated, include its actual study identifier
  as `source_run_id` in subsequent records. This allows failures while reading
  the mapping or raw database to be logged before the study ID is available.
- **Destination parent:** It must already exist. Logger initialization will not
  create it, matching the materializer's current expectation. An initialization
  failure stops the invocation before materialization begins and may leave no
  log.
- **File records:** Retain the study logger's UTC timestamp, level, event,
  stage, run ID, escaped key/value fields, one-record-per-line format, and
  flush-after-write behavior.
- **Console output:** Use the existing compact formatter, selected fields, and
  approximately 100-column wrapping. Show stage progress and clinical-table
  milestones; keep detailed cohort-table records file-only.
- **Failure policy:** Require the initial `run_started` record. After
  initialization, a file-write failure is reported once to stderr and
  materialization continues, as with study logging. Warnings and messages
  remain observable by callers; errors retain their original condition.
- **Materialization semantics:** Keep raw validation ahead of destination
  opening or overwrite, preserve the current CLI arguments and return values,
  and leave direct materialization calls unlogged by default.

## Language and Stack

- **Language:** R, using the version recorded in `renv.lock`.
- **Existing packages:** DBI, duckdb, stringr, yaml, and testthat; no new
  package dependency is needed.
- **Style:** New R helpers use snake_case, explicit package namespaces, and
  named arguments. Existing public function names remain unchanged.

## File Layout

```text
.project/TASKS/04-omop-materialization-logging.md  (this plan)
R/
  study_logging.R                               (modify)
  run_omop_materialization.R                    (modify)
  omop_cdm.R                                    (modify)
tests/testthat/
  helper-load.R                                 (modify)
  helper-omop-fixtures.R                        (new)
  test-omop-logging.R                           (new)
  test-omop-materialization.R                   (modify)
README.md                                       (modify)
```

## Module Specifications

### `R/study_logging.R` — Modify

**Responsibility:** Share logger initialization and compact formatting between
study and OMOP materialization invocations.

Extract the shared initialization logic from `create_study_logger()` into an
internal constructor:

```text
create_invocation_logger(
  output_directory, run_id, log_subdirectory, start_fields,
  label, create_parent = TRUE
) -> environment
```

- `output_directory`, `run_id`, `log_subdirectory`, and `label`: scalar
  `character`.
- `start_fields`: named `list` of values for the first record.
- `create_parent`: scalar `logical`.
- Returns the existing mutable logger environment, including its connection,
  path, context, elapsed-time origin, active flag, and diagnostic label.
- Errors if the log directory, unique invocation directory, file, or required
  initial record cannot be created.

The constructor will retain the timestamp/PID/counter directory reservation
and append `process_id` and `log_version` to the required `run_started` record.
With `create_parent = FALSE`, it must not recursively create a missing output
parent.

Keep the existing `create_study_logger()` signature as a wrapper around this
constructor. Preserve its current paths, startup fields, announcements, and
diagnostics so existing study runs and tests continue to behave as before.

Add an OMOP wrapper:

```text
create_omop_logger(
  raw_database_path, cdm_database_path, mapping_path, overwrite
) -> environment
```

The three paths are scalar `character` values and `overwrite` is scalar
`logical`. The function errors if the parent directory or the log cannot be
used. It will:

1. Require `dirname(cdm_database_path)` to exist.
2. Use `basename(cdm_database_path)` as `run_id`.
3. Initialize the logger under `omop_materialization_logs`, without creating
   the CDM parent.
4. Put `raw_database_path`, `cdm_database_path`, `mapping_path`, and
   `overwrite` in `run_started`.
5. Announce the OMOP materialization run and log path on stderr.

Make logger diagnostics use the invocation label, while retaining the existing
"Study" wording for study loggers and test loggers without an explicit label.

Extend `study_console_event_fields()` with selections for:

- `stage_started`: stage.
- `stage_completed`: stage, relevant available counts, and elapsed time.
- `clinical_table_written`: table and row count.
- `ledger_mapping_started` / `ledger_mapping_completed`: event count and, on
  completion, elapsed time.

Add an optional `component` field to the existing `run_failed` and
`run_aborted` console selections. Existing study output remains unchanged when
that field is absent.

### `R/run_omop_materialization.R` — Modify

**Responsibility:** Own the OMOP logger lifecycle and preserve the existing
command-line and programmatic runner interfaces.

Keep the public signature and return contract:

```text
runOmopMaterialization(
  rawDatabasePath, cdmDatabasePath,
  mappingPath = "mapping.yaml", overwrite = FALSE
) -> invisible(character)
```

All paths are scalar `character`; `overwrite` is scalar `logical`. On success,
the function still returns `cdmDatabasePath` invisibly. Logger initialization
and materialization errors are propagated to the caller.

Implementation sequence:

1. Source `study_logging.R` from `sourceOmopMaterializationFiles()`.
2. Initialize the OMOP logger before calling the materializer.
3. Register `on.exit()` to close it and, if no terminal event was attempted,
   record `run_aborted` with the last stage, reason, and elapsed time.
4. Call `materializeOmopCdm(..., logger = logger)` inside the same
   `withCallingHandlers()` / `tryCatch()` pattern used by `runStudy()`:
   - Record warnings and messages as file-only `condition` events, including
     condition class and message.
   - Do **not** muffle them.
   - On error, attempt one `run_failed` event with error class, message, stage,
     component if present, and elapsed time; rethrow the original error.
5. After materialization returns successfully, including database closure,
   record `run_completed` with total elapsed time.
6. Close the logger on every exit path.

Change the command-line guard to `sys.nframe() == 0L && !interactive()`,
matching `R/run_study.R`. This allows the runner to be sourced in a
non-interactive test or R session without accidentally executing the CLI.

### `R/omop_cdm.R` — Modify

**Responsibility:** Emit materialization progress and preserve useful failure
context without changing the generated CDM.

Extend the existing materializer with one optional final argument:

```text
materializeOmopCdm(
  rawDatabasePath, cdmDatabasePath,
  mappingPath = "mapping.yaml", overwrite = FALSE, logger = NULL
) -> invisible(list(cdmDatabasePath = character))
```

The paths are scalar `character`, `overwrite` is scalar `logical`, and
`logger` is either the logger `environment` or `NULL`. Existing validation,
database, and materialization errors continue to propagate. When the logger is
`NULL`, instrumentation must not evaluate logger functions, so callers that
source the materialization modules without `study_logging.R` continue to work.

Add small internal helpers for starting and completing a stage and setting a
component. A stage start will set logger context, record `stage_started`, and
return a `proc.time()[["elapsed"]]` value; completion will record
`stage_completed` with elapsed seconds. Once validated, `source_run_id` is
carried in stage context. All helpers are no-ops when `logger = NULL`.

#### Stage Sequence

Emit start and completion records around the existing operations in this
order. Preserve the current validation and write order.

| Stage | Existing operation | Console |
|---|---|---|
| `mapping` | Read and validate mapping YAML. | File only |
| `raw_open` | Open raw DuckDB read-only. | File only |
| `raw_metadata_validation` | Validate study metadata; record source run ID, configuration hash, and population count. | File only |
| `raw_data_validation` | Validate raw person keys, counts, and event ledger. | Start and completion |
| `raw_data_loading` | Read people, ledger, and truth; reject an empty train/test population. Record row counts. | Start and completion |
| `destination_open` | Apply overwrite policy, open the CDM, and create its tables. | Start and completion |
| `metadata_copy` | Copy run and population metadata. | File only |
| `vocabulary` | Load/build and write the vocabulary subset. Record directory, subset version, and concept count. | Start and completion |
| `person_map` | Build the simulator-to-CDM person mapping. | Start and completion |
| `clinical_tables` | Materialize clinical tables. | Start and completion, plus table milestones |
| `cohorts` | Write common and split cohorts and definitions. | Start and completion |
| `truth` | Write the person-truth table; record row count only. | Start and completion |
| `output_validation` | Run existing CDM validation. | Start and completion |
| `database_close` | Close both database connections. | Start and completion |

Record counts from data frames already in memory or existing return values; do
not add full-table queries solely for logging. Do not log individual patient or
truth values.

#### Clinical and Cohort Details

Add `logger = NULL` as a final optional argument to:

```text
writeCdmClinicalTables(connection, people, ledger, mapping, logger = NULL)
  -> list(ledger, people, visit)

writeCdmCohorts(connection, materialized, mapping, logger = NULL)
  -> invisible(cohort data frame)
```

`connection` is a DBI connection; `people` and `ledger` are data frames;
`mapping` and `materialized` are lists; and `logger` is an environment or
`NULL`. Their existing materialization errors continue to propagate.

- For each successful clinical-table write, emit `clinical_table_written` with
  `table` and `n_rows`, using the already-created data frame. Cover person,
  observation period, visits, conditions, measurements, drugs, and procedures.
- Emit a start/completion pair around the potentially lengthy ledger join and
  concept mapping.
- Set `component` before preparing or writing a clinical table, or mapping the
  ledger. A failure then identifies both `stage=clinical_tables` and the
  component.
- Emit file-only `cohort_table_written` records for common, split/replicate,
  and definition tables, with table name and row count; include split and
  replicate where applicable.

For example, stderr could contain:

```text
OMOP materialization run: study_omop.duckdb
OMOP materialization log: output/omop_materialization_logs/.../run.log
10:12:36Z INFO stage_started stage=vocabulary
10:12:51Z INFO stage_completed stage=vocabulary n_concepts=56 elapsed=15s
10:13:01Z INFO clinical_table_written table=measurement n_rows=12345
10:13:25Z INFO run_completed elapsed=49s
```

The file record for each event retains its complete fields and context.

#### Connection Cleanup

Make successful closure explicit before returning from `materializeOmopCdm()`,
so `database_close` completes before `run_completed` is emitted. Retain
`on.exit()` fallback cleanup for failures and interruptions:

- Attempt to close any connection still held.
- Prevent a fallback cleanup failure from masking the original materialization
  error; report it to stderr as the study runner does.
- Protect `openOmopDatabase()` against a connection leak if table creation
  fails after connection but before the connection is returned.
- Preserve the current treatment of partially created destination files;
  logging does not make materialization transactional.

### Tests — New and Modify

**Responsibility:** Verify logging behavior against real, small materialization
inputs and protect the existing study and OMOP behavior.

Add helpers in `tests/testthat/helper-omop-fixtures.R` that create:

1. A small schema-v2 raw database using the existing generation, population
   plan, metadata, and persistence functions.
2. A temporary copy of the real mapping and a tiny synthetic Athena-style
   vocabulary export containing the mapped and supporting concept IDs,
   required columns, domains, and standard-concept values.

This exercises the actual vocabulary and materialization code without requiring
the ignored local `vocabulary/` directory. Update the existing successful OMOP
integration test to use that vocabulary fixture. Load the runner from
`tests/testthat/helper-load.R`.

In `tests/testthat/test-omop-logging.R`, cover:

- **Success:** one unique log per invocation; ordered stages and terminal event;
  correct source ID, paths, counts, and elapsed fields; readable log after
  return.
- **Console versus file:** compact selected console fields and wrapping, with
  detailed fields and file-only cohort records retained in the log.
- **Compatibility:** compare representative CDM tables produced with and
  without logging; verify the raw database is unchanged; verify a direct
  materializer call works when logging helpers have not been sourced.
- **Overwrite and validation:** invalid raw data with `overwrite = TRUE` leaves
  an existing sentinel destination intact; an overwrite refusal records
  `run_failed` at `destination_open` and preserves the destination.
- **Failures and cleanup:** inject failures in vocabulary or clinical work and
  during database closure; check stage/component, original error, absence of
  `run_completed`, and connection cleanup.
- **Conditions:** warnings and messages remain observable and appear in the
  file; a warning promoted to an error remains an error. Exercise the
  `run_aborted` fallback with a simulated interruption.
- **Logger failures:** initialization failure prevents materialization; a later
  file-write failure is reported once and does not mask a subsequent
  materialization error.
- **CLI and sourcing:** command-line success and failure produce separate logs,
  and sourcing the runner does not execute it.

Run the existing study logger and runner tests as regression coverage for the
shared-constructor extraction.

### `README.md` — Modify

Add a short logging description to the OMOP section covering the path, startup
announcements, compact console versus detailed file records, terminal events,
and the fact that initialization failures or abrupt termination may leave no
terminal record. Retain the existing guidance that failed materialization can
leave a partial CDM.

## Data Flow

1. `run_omop_materialization.R` creates an invocation logger and passes it to
   `materializeOmopCdm()`.
2. `omop_cdm.R` updates logger stage and component context and emits milestones
   using existing input data, return values, and elapsed times.
3. `study_logging.R` writes complete records to the invocation log and selected,
   wrapped summaries to stderr.
4. The runner records the terminal outcome and closes the logger after database
   cleanup.

## Execution Checklist

1. [ ] Extract the shared invocation logger and preserve study defaults and
   diagnostics.
2. [ ] Add the OMOP logger constructor and compact event-field selections.
3. [ ] Add runner lifecycle, condition handling, terminal events, and the safe
   sourcing guard.
4. [ ] Add optional stage helpers and instrument the materializer in the
   specified order.
5. [ ] Add clinical-table, ledger-mapping, and file-only cohort details.
6. [ ] Make connection closure explicit and add guarded fallback cleanup.
7. [ ] Add temporary raw and synthetic vocabulary fixtures; update the existing
   OMOP integration test.
8. [ ] Add logging, compatibility, failure, condition, and CLI tests.
9. [ ] Update `README.md`.
10. [ ] Run focused tests, then the full suite:

    ```sh
    Rscript -e 'testthat::test_dir("tests/testthat", filter = "study-logging|run-study|omop-materialization|omop-logging")'
    Rscript tests/testthat.R
    ```
