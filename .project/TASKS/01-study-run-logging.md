# Code Implementation Plan

## Overview

Add a persistent, per-invocation log to `R/run_study.R`. The log will record
study progress, population generation, calibration results, report status,
warnings, messages, and terminal failures while preserving the runner's
existing database, report, and return-value behavior.

A small logging module will manage the log file and its context; the study
runner will explicitly record milestones and handle R conditions. The project
is a standalone R project using `renv`, rather than an R package. Existing
`testthat` integration coverage will verify that the generated study remains
unchanged.

## Assumptions

- Logging is enabled for every invocation of `runStudy()`; no configuration or
  command-line options are added.
- Each invocation gets its own human-readable log, including invocations that
  fail because a database already exists.
- Progress events are written to the log and mirrored to stderr. Existing R
  warnings and messages retain their usual handling.
- The log records milestones and R conditions; it is not a full transcript of
  stdout or subprocess output.
- Configuration parsing, source loading, and output-directory creation happen
  before the logger can be initialized. Failures at those points remain visible
  through the existing R error behavior.
- Log initialization must succeed before opening the database. If a later log
  write fails, report the logging failure once on stderr and allow the study to
  continue.
- Logging must not consume random numbers, change global R options, alter
  population seeds, or deliberately log individual-level data.

## Language and Stack

- **Language:** R; the project's `renv.lock` specifies R 4.6.1.
- **Existing packages:** `stringr`, `digest`, `yaml`, `DBI`, `duckdb`, and
  `testthat`.
- **New packages:** None.
- **Style:** Preserve existing public function names and arguments. Use
  `snake_case` for new helpers, explicit package namespaces, named arguments,
  and the native pipe where a pipe is useful.

## File Layout

```text
R/
├── study_logging.R                  (new)
└── run_study.R                      (modify)

tests/testthat/
├── helper-load.R                    (modify)
├── test-run-study.R                 (modify)
└── test-study-logging.R             (new)

README.md                            (modify)
```

No YAML schema, database schema, or lockfile changes are required.

## Log Contract

### Location and collision handling

Create one directory per invocation beneath the configured output directory:

```text
<output_directory>/study_logs/<UTC timestamp>_<PID>_<counter>/run.log
```

For example:

```text
output/study_logs/20261208T143021Z_12345_0001/run.log
```

Use the timestamp format `%Y%m%dT%H%M%SZ`, the decimal process ID, and a
four-digit counter from `0001` through `9999`. Use `dir.create()` to reserve
the invocation directory. If the candidate already exists, increment the
counter and retry; if directory creation fails for another reason or the
counter is exhausted, stop before opening the database. The run name is
recorded inside the log rather than used as a path component.

This preserves logs across reruns and database overwrite attempts. Print the
chosen log path to stderr at startup.

### Format

Write UTF-8 text with one event per line. Use a UTC timestamp, level, event
name, stage, run ID, and event-specific fields. Quote and escape character
values, including embedded newlines, so a condition cannot create ambiguous
extra log records. Use `encodeString()` for character-value escaping; render
numeric fields with a decimal point and logical fields as `TRUE` or `FALSE`.

Example:

```text
2026-12-08T14:30:21Z INFO event=run_started stage=setup run_id="integration" log_version=1
2026-12-08T14:30:22Z INFO event=population_started stage=population_generation population_id="integration_train_1" split="train" replicate_id=1 n_requested=60 seed=20261131 event_seed=20361131
2026-12-08T14:30:24Z INFO event=population_completed stage=population_persistence population_id="integration_train_1" n_generated=60 elapsed_seconds=2.1
2026-12-08T14:30:30Z INFO event=run_completed stage=complete elapsed_seconds=9.0
```

Flush after each event so progress is available during a long run. A missing
terminal event means the log alone does not establish that the run completed;
abrupt process termination or a logging failure can prevent the final write.

### Events and fields

| Event | Information |
|---|---|
| `run_started` | Run ID, normalized configuration path, active profile, database path, process ID, log format version |
| `study_plan` | Pilot, training and shared-test sizes; replicate count; base seed |
| `database_opened`, `metadata_written` | Database path; configuration hash once written to metadata |
| `population_started` | Population ID, split, replicate ID, requested size, population seed, event seed, whether the event ledger will be written |
| `population_completed` | Population ID, generated size, elapsed seconds |
| `calibration_completed` | Passing and failing target counts and `stop_on_failed_calibration` |
| `calibration_target_failed` | One event per failed target, identifying the metric |
| `report_started`, `report_completed`, `report_skipped` | Report path where applicable; skip reason |
| `analysis_views_completed` | Confirmation that validation and view creation completed |
| `database_closed` | Confirmation that the database connection closed successfully |
| `run_completed`, `run_failed`, `run_aborted` | Terminal status, elapsed time, and error class/message for failures |
| `condition` | R warning or message text and the current stage/population context |

Do not deliberately write individual records, full configuration text, or
complete truth tables to the log. Calibration metric values remain available in
the existing diagnostics table.

## Module Specs

### `R/study_logging.R` — New

**Responsibility:** Create and close a per-run log, format events, track the
current stage, and handle logging failures. The module contains internal
helpers for this standalone project; it does not define package exports.

**Logger data structure:** A mutable `environment` with `path` (`character`),
`connection` (open text connection), `run_id` (`character`), `stage`
(`character`), `context` (named `list` of scalar fields), `start_elapsed`
(`numeric`), `active` (`logical`), and `logging_failure_reported` (`logical`).

#### `create_study_logger(output_directory, run_id, configuration_path, database_path, active_profile)`

- **Purpose:** Reserve and initialize a log before database work begins.
- **Args:** Each argument is a scalar `character`. They specify the existing
  output directory, run ID, normalized configuration path, database path, and
  active profile, respectively.
- **Returns:** A logger `environment` as described above.
- **Errors:** Stops with a clear error if it cannot reserve a log directory,
  open the log, or write and flush the initial event.
- **Pseudocode:**
  1. Ensure `<output_directory>/study_logs` exists and is a directory.
  2. Reserve a timestamp/PID/counter directory using `dir.create()`; retry
     candidates that already exist.
  3. Open `run.log` for UTF-8 text output and create the logger environment.
  4. Write and flush `run_started` with `log_version = 1`, including the
     supplied configuration and run details and the current process ID.
  5. Announce the log path on stderr and return the logger.
  6. If initialization fails, close any opened connection before propagating
     the error.

#### `set_study_log_context(logger, stage, fields = list())`

- **Purpose:** Set the context attached to subsequent log events.
- **Args:** `logger` is a logger `environment` or `NULL`; `stage` is a scalar
  `character`; `fields` is a named `list` of scalar context fields.
- **Returns:** Invisible `NULL`.
- **Errors:** None for valid internal inputs.
- **Behavior:** Replace the current stage and context. A `NULL` logger is a
  no-op, allowing the existing population helper to be called independently.

#### `log_study_event(logger, level, event, fields = list(), console = TRUE, required = FALSE)`

- **Purpose:** Format and emit a single event.
- **Args:** `logger` is a logger `environment` or `NULL`; `level` and `event`
  are scalar `character` values; `fields` is a named `list` of scalar fields;
  `console` and `required` are scalar `logical` values.
- **Returns:** Invisible `NULL`.
- **Errors:** A file write or flush failure is propagated only when
  `required = TRUE`; otherwise it is reported directly to stderr once.
- **Pseudocode:**
  1. Return immediately for a `NULL` logger. Format the UTC timestamp, run ID,
     current context, and event fields as one escaped line.
  2. Write and flush the line when the file logger is active.
  3. Mirror explicit progress events directly to stderr when `console = TRUE`;
     do not signal an R message for these events.
  4. For the required initial event, propagate a write failure.
  5. For later write or flush failures, disable further file writes and emit one
     direct stderr diagnostic. Continue mirroring explicit progress.
- **Condition safety:** Catch warnings and errors originating from the logger
  itself so logging cannot recursively invoke the runner's condition handlers
  or replace an existing study error.

#### `close_study_logger(logger)`

- **Purpose:** Release the log connection safely.
- **Argument:** `logger` is a logger `environment` or `NULL`.
- **Returns:** Invisible `NULL`.
- **Errors:** None propagated during cleanup.
- **Behavior:** Close the connection if present. Report close failures
  directly to stderr without masking an existing study error or interrupt.

**Dependencies:** Base R; no additional package dependencies.

### `R/run_study.R` — Modify

**Responsibility:** Initialize logging after configuration and output-directory
setup, then instrument the existing study sequence.

#### `sourceSimulationFiles()`

- **Purpose:** Source the scripts needed by command-line execution.
- **Args:** None.
- **Returns:** Its existing invisible loop result.
- **Change:** Add `study_logging.R` to the files sourced for command-line
  execution.

#### `runStudy(configurationPath = "configuration.yaml")`

- **Purpose:** Run a configured study and record its lifecycle.
- **Argument:** `configurationPath` is a scalar `character` path.
- **Returns:** The existing database path as an invisible scalar `character`.
- **Errors:** Preserve configuration, database, generation, validation,
  calibration, and report errors. Also stop if the log cannot be initialized.
- **Pseudocode:**
  1. Read and validate configuration using the existing `readConfiguration()`.
  2. Create and verify the configured output directory.
  3. Initialize the logger before opening or modifying the database.
  4. Register cleanup that writes `run_aborted` if no other terminal event was
     attempted, then closes the log. Cleanup must not mask an existing error
     or interrupt.
  5. Execute `run_study_body()` under calling handlers that record warnings and
     messages reaching the runner without muffling them, and an outer error
     handler that records the original error's class and message, marks the
     terminal event as attempted, and re-signals the original condition.
  6. After the body has successfully closed the database, attempt
     `run_completed` with total elapsed time and mark the terminal event as
     attempted.
  7. Return the existing database path invisibly.

Warnings promoted to errors by `options(warn = 2)` must retain that behavior.
A report error recovered by the existing Cairo-specific handler must not be
recorded as a fatal run error. Warnings or messages muffled by a more local
handler need not reach the runner's handlers.

#### `run_study_body(configuration, configuration_path, logger)` — internal

- **Purpose:** Execute the existing study workflow with milestone logging.
- **Args:** `configuration` is the validated configuration `list`;
  `configuration_path` is a scalar `character`; `logger` is a logger
  `environment`.
- **Returns:** The database path as a scalar `character`.
- **Errors:** Propagates study and database errors to `runStudy()`.
- **Pseudocode:**
  1. Obtain the active profile and population plan; record the plan.
  2. Open the database using the current overwrite setting. Register fallback
     closure immediately.
  3. Write existing run metadata and log the same configuration hash supplied
     to `writeRunMetadata()`.
  4. Generate, validate, and persist the pilot in the existing order. Set the
     log context before generation, validation, and persistence. Record that
     the pilot event ledger is skipped.
  5. Evaluate and write calibration metrics. Record pass/fail counts and each
     failed metric name.
  6. Handle the diagnostics report in its existing position: record completion
     if rendering succeeds; retain the Cairo-specific warning and record a
     skipped report; propagate other report errors. Record a skipped report
     when reporting is disabled.
  7. Apply the existing calibration-stop policy **after** report handling.
  8. Process training populations and the shared test population in plan order.
  9. Create analysis views, explicitly close the database, and return its
     path. Emit the close event only after closure succeeds.
  10. On an earlier error, attempt database closure during cleanup. If cleanup
      itself fails, report that failure without replacing the original study
      error or changing the stage recorded for it.

Use elapsed time from `proc.time()[["elapsed"]]` for durations. Do not change
the generation order, seeds, stored rows, or calibration decisions.

#### `writeStudyPopulation(..., configuration, logger = NULL)`

- **Purpose:** Generate, validate, and persist one non-pilot population with
  optional milestone logging.
- **Args:** Existing arguments remain unchanged: `connection` is a DBI
  connection; `runId`, `populationId`, and `split` are scalar `character`;
  `replicateId`, `n`, `seed`, and `eventSeed` are scalar numeric values;
  `configuration` is a validated configuration `list`. The new final
  `logger` argument is a logger `environment` or `NULL`.
- **Returns:** The existing `writePopulation()` result and its visibility.
- **Errors:** Preserve generation, validation, and persistence errors.
- **Pseudocode:**
  1. Set population context and emit a start event containing the plan values.
  2. Set the appropriate context before generation, validation, and
     persistence, preserving the existing operations and their order.
  3. Capture the existing `writePopulation()` return value and visibility.
  4. Emit a completion event with the actual row count from `population$core`
     and elapsed time, then return the captured result with its visibility.
  5. When `logger = NULL`, retain the current behavior without logging.

**Dependencies:** `study_logging.R` and the existing simulation modules loaded
by `sourceSimulationFiles()`.

### `tests/testthat/helper-load.R` — Modify

Source `study_logging.R` before `run_study.R`, matching the command-line
dependency order.

### `tests/testthat/test-study-logging.R` — New

Add focused tests for the logger's file, condition, and reproducibility
contract. Use temporary output directories and clean them up in test cleanup.

### `tests/testthat/test-run-study.R` — Modify

Extend the existing small shared-test integration test and add targeted
failure-path tests as described below. Keep its existing database-content and
deterministic-generation assertions.

### `README.md` — Modify

Extend the **Run** section to document:

- The per-invocation log location and startup path announcement.
- The recorded milestones, warnings, errors, calibration summary, and terminal
  status.
- That logs are retained across reruns and overwrite attempts.
- That failures before logger initialization may have no log, and that an
  absent completion event requires inspection of the run and its outputs.

## Data Flow

```text
configuration.yaml
  → readConfiguration(): validated configuration and normalized path
  → runStudy(): output directory and per-invocation logger
  → run_study_body(): study plan, database writes, calibration and report
      → study_logging.R: timestamped progress and condition records in run.log
      → DuckDB: existing study tables, metadata and analysis views
  → runStudy(): terminal log event and existing invisible database-path result
```

## Verification Plan

### Logger-focused tests: `test-study-logging.R`

1. Create two loggers in one output directory and verify separate paths and
   intact contents.
2. Verify timestamp, level, event, context, escaping, and one-record-per-line
   formatting.
3. Verify that a log is readable after an event is flushed and after closure.
4. Exercise initialization failure and a simulated later write failure; verify
   the latter reports once and does not replace a study condition.
5. Verify logger operations leave `.Random.seed`, RNG settings, and global
   options unchanged.

### Runner tests: `test-run-study.R`

Extend the existing small shared-test integration test to verify:

1. Pilot, both training replicates, shared test, calibration, view creation,
   database close, and completion events are present and ordered.
2. Population IDs, sizes, seeds, and event-ledger flags agree with the
   existing study plan.
3. Existing database-content and deterministic-generation assertions still
   pass.
4. An existing database with overwrite disabled is untouched, produces a
   failed invocation log, and does not produce `run_completed`.
5. An injected generation or persistence error is logged with its stage and
   population; the original error is propagated and the database connection
   is closed.
6. A forced calibration failure is logged both when the run continues and when
   `stop_on_failed_calibration` aborts it.
7. A simulated Cairo report error remains a warning and produces
   `report_skipped`, rather than a fatal error.
8. Warnings and messages reaching the runner remain observable to callers and
   appear in the log; a warning promoted to an error still aborts.
9. Sourcing the runner still does not start a study.

Add a small command-line smoke test using a temporary configuration and output
directory. Verify successful `Rscript R/run_study.R ...` execution, then rerun
with overwrite disabled and verify a nonzero exit and a separate failure log.

## Execution Checklist

1. [ ] Implement logger creation, formatting, context, flushing, and cleanup in
   `R/study_logging.R`.
2. [ ] Add logger-focused tests for unique paths, formatting, resource cleanup,
   failure handling, and RNG preservation.
3. [ ] Source the logger from the runner and test helper.
4. [ ] Extract the existing study sequence into `run_study_body()` while
   preserving operation order and database cleanup.
5. [ ] Add the `runStudy()` lifecycle and condition handlers.
6. [ ] Instrument pilot, calibration, report, training, shared-test, and
   view-creation stages.
7. [ ] Add the optional logger to `writeStudyPopulation()` and preserve its
   existing return behavior.
8. [ ] Extend integration and CLI tests for successful, failed, and
   recoverable-warning paths.
9. [ ] Document log location, contents, and lifecycle in `README.md`.
10. [ ] Run `Rscript tests/testthat.R` from the project root and investigate any
    failures or skips relevant to the changed runner.
