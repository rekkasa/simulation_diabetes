# Code Implementation Plan

## Overview

Make study progress easier to read in the terminal by giving console output its
own compact formatter. Normal progress events should generally fit on one line
of approximately 100 display columns; longer errors and details may use
indented continuation lines.

The existing `run.log` remains the complete record: it retains its current UTC
timestamp, field names, escaping, and one-event-per-line format.

## Decisions and Assumptions

- **Terminal format:** UTC time, level, event name, and a small set of
  event-specific fields.
- **Width:** Target 100 display columns, measured using character display
  width. An indivisible long value, such as a path or identifier, may exceed
  the target rather than being truncated.
- **Run context:** Announce the run ID and log path once at startup instead of
  repeating them on every progress event.
- **Errors:** Include the stage, available population context, and error or
  abort details. Wrap longer messages over indented lines.
- **Saved log:** Keep the existing format and `log_version = 1`; existing
  consumers and tests can continue to parse one event per line.
- **Configuration:** Use this format by default without adding a configuration
  option.
- **R conditions:** Preserve the existing handling of warnings and messages.
  Events currently logged with `console = FALSE` remain absent from the
  logger's terminal output.

Example terminal output:

```text
Study run: primary_dgp_rmse_study_shared_test
Study log: output/study_logs/20261208T101200Z_12345_0001/run.log
10:12:36Z INFO population_completed split=train replicate_id=43 n_generated=500 elapsed=0.79s
```

## Language and Stack

- **Language:** R; the project lockfile specifies R 4.6.1.
- **Existing packages:** `stringr` for string handling and `testthat` for tests.
  Both are already present in `renv.lock`.
- **Style:** Use `snake_case` for new helpers, explicit package namespaces,
  named arguments, and the native pipe when useful. Preserve existing function
  and argument names where they are already used.
- **New packages:** None.

## File Layout

```text
R/
└── study_logging.R                  modify

tests/testthat/
├── test-study-logging.R             modify
└── test-run-study.R                 modify

README.md                            modify
```

## Console Format Contract

### Header and values

Each event starts with:

```text
<HH:MM:SSZ> <LEVEL> <event>
```

For example:

```text
10:12:36Z INFO population_completed
```

The console and file representations of an event use the **same captured
timestamp**. The file continues to include the full UTC date and time.

Render simple character values without quotes when they contain only letters,
numbers, `_`, `.`, `:`, `/`, or `-`. Quote and escape values containing
whitespace, quotes, backslashes, or control characters. Embedded newlines must
not create unlabelled terminal lines.

Use the existing file-value formatting rules for numeric and logical values.
For `elapsed_seconds`, display `elapsed=<value>s` when the value is a finite
number; display missing or non-finite values without appending `s`.

### Event-specific fields

Select fields in the order shown. Omit a selected field if it is absent; display
`NA` if the field is present with a missing value.

| Event | Console fields |
|---|---|
| `study_plan` | `pilot_n`, `train_n`, `test_n`, `replicates` |
| `database_opened` | `database_path` |
| `metadata_written` | Event name only |
| `population_started` | `split`, `replicate_id`, `n_requested` |
| `population_completed` | `split`, `replicate_id`, `n_generated`, `elapsed_seconds` |
| `calibration_completed` | `passing_targets`, `failing_targets` |
| `calibration_target_failed` | `metric_name` |
| `report_started`, `report_completed` | `report_path` |
| `report_skipped` | `reason` |
| `analysis_views_completed`, `database_closed` | Event name only |
| `run_completed` | `elapsed_seconds` |
| `run_failed` | `stage`, `split`, `replicate_id`, `population_id`, `error_class`, `error_message`, `elapsed_seconds` |
| `run_aborted` | `stage`, `split`, `replicate_id`, `population_id`, `reason`, `elapsed_seconds` |
| `condition`, if explicitly sent to the console | `stage`, `condition_class`, `condition_message` |

The runner currently records `condition` events and the initial `run_started`
event with `console = FALSE`; that behavior remains in force.

For an unrecognized event, show its stage and explicitly supplied event fields
in their supplied order. This gives future events a useful default without
repeating the full logger context.

### Wrapping

1. Add complete fields to the current line while they fit within 100 display
   columns.
2. Start a continuation line with two spaces when the next field does not fit.
3. For long free-text values such as error messages and reasons, wrap at
   whitespace while preserving the message content.
4. Keep paths, identifiers, and other indivisible tokens together. If a single
   token exceeds the available width on a continuation line, allow that line
   to exceed 100 columns.
5. Apply the same width target to the startup announcements and direct logger
   diagnostics. A long log path remains intact and copyable.

## Module Specifications

### `R/study_logging.R` — Modify

**Responsibility:** Continue managing the per-run file log, and format console
summaries independently from saved records.

All functions in this standalone project remain internal helpers.

#### `format_study_log_line(logger, level, event, fields, timestamp = Sys.time())`

- **Arguments:**
  - `logger`: logger environment containing `run_id`, `stage`, and `context`.
  - `level`, `event`: scalar `character`.
  - `fields`: named `list` of event-specific values.
  - `timestamp`: scalar `POSIXct`; defaults to the current time.
- **Returns:** One `character` string representing the existing file record.
- **Change:** Accept a timestamp supplied by the caller instead of obtaining a
  separate timestamp internally.
- **Compatibility:** Preserve field order, quoting, escaping, numeric formatting,
  and context precedence. Event fields continue to override context fields
  with the same name.

#### `select_study_console_fields(event, stage, context, fields)`

- **Arguments:**
  - `event`, `stage`: scalar `character`.
  - `context`, `fields`: named `list` values.
- **Returns:** An ordered named `list` of raw values to show in the console.
- **Behavior:**
  1. Merge context and event fields using the same precedence as the file
     formatter.
  2. Select the fields for the event from the contract above.
  3. Use the logger's current stage for the `stage` field.
  4. For unknown events, return the stage followed by explicitly supplied event
     fields.

#### `format_study_console_value(value)`

- **Argument:** An R value from a selected field.
- **Returns:** A scalar `character` representation suitable for the console.
- **Behavior:** Apply the console quoting rules and reuse the existing value
  formatting for non-character values. Escape control characters, including
  newlines.
- **Special case:** The caller supplies the `elapsed` label and seconds suffix
  for finite `elapsed_seconds` values.

#### `wrap_study_console_tokens(header, tokens, width = 100L)`

- **Arguments:**
  - `header`: scalar `character`, such as the timestamp, level, and event.
  - `tokens`: ordered `list` of formatted fields. Each token identifies its
    text and whether it is free text that can wrap at whitespace.
  - `width`: positive scalar `integer` target display width.
- **Returns:** A `character` vector containing the header line and any indented
  continuation lines.
- **Pseudocode:**
  1. Start the first line with `header`.
  2. For each token, append it if it fits.
  3. Otherwise, start a line with two spaces and place the token there.
  4. If a free-text token is still too long, split it at whitespace across
     continuation lines.
  5. If an indivisible token is too long on an empty continuation line, keep it
     intact.
  6. Return all lines in order.

#### `format_study_console_event(logger, level, event, fields, timestamp, width = 100L)`

- **Arguments:** The logger, event inputs, captured `POSIXct` timestamp, and
  target width.
- **Returns:** A `character` vector of one or more terminal lines.
- **Pseudocode:**
  1. Format the timestamp as UTC `%H:%M:%SZ` and construct the header.
  2. Select fields using `select_study_console_fields()`.
  3. Format selected values and mark free-text fields as wrappable.
  4. Rename `elapsed_seconds` to `elapsed` for display.
  5. Return the result of `wrap_study_console_tokens()`.

#### Startup announcements and diagnostics

Add small internal formatting helpers as needed to:

- Print `Study run: <run ID>` and `Study log: <path>` after successful logger
  initialization.
- Move a long announcement value to an indented continuation line while
  retaining the complete value.
- Wrap direct logger write/close diagnostics at the same target width.
- Keep diagnostic formatting failure-safe: if wrapping fails, fall back to the
  existing direct diagnostic rather than masking the original study or logging
  error.

#### `log_study_event(logger, level, event, fields = list(), console = TRUE, required = FALSE)`

Keep the existing interface.

1. Capture the timestamp once inside the existing protected formatting path.
2. Format, write, and flush the full file record as today.
3. When `console = TRUE`, format and write the compact console event to stderr.
4. Protect console formatting separately. A console-formatting failure must not
   deactivate an otherwise working file logger or replace a study error; emit a
   short fallback diagnostic instead.
5. Preserve existing required-initial-write and later-file-write failure
   behavior, including the once-only failure diagnostic.
6. Continue writing eligible console progress after later file logging has been
   disabled.

### `tests/testthat/test-study-logging.R` — Modify

Add focused tests for the new behavior:

1. **Representative progress:** With a fixed timestamp and the example
   population context, assert the compact event contains the expected fields,
   excludes repeated run/population IDs, and fits within 100 display columns.
2. **Field selection:** Cover population start, calibration, report skip,
   completion, failure, and an unknown event. Verify explicit event fields
   override matching context values.
3. **Wrapping and escaping:** Cover a long error message, embedded newline,
   Unicode display width, and a long indivisible identifier or path. Assert
   that message content is retained and ordinary wrapped lines meet the target.
4. **Saved-file compatibility:** Capture terminal output while checking that
   `run.log` still contains the complete escaped record on one line with the
   original field names.
5. **Console suppression:** Verify `console = FALSE` writes the event to the
   file without emitting its summary.
6. **Failure handling:** Verify a later file-write failure is reported once and
   subsequent eligible summaries still appear. Simulate a console formatter
   failure and verify the file logger remains active.
7. **Reproducibility:** Extend the existing RNG and global-options test to
   exercise console formatting as well as file logging.

Use fixed timestamps for formatter tests so they do not depend on the clock.

### `tests/testthat/test-run-study.R` — Modify

Extend the existing command-line success/failure test to check that:

- Successful execution emits compact population progress and completion
  summaries.
- A failed invocation emits a readable `run_failed` summary with its stage and
  error.
- The corresponding saved logs still contain their full existing records and
  terminal events.

Keep the existing database-content, lifecycle, and error-propagation assertions.

### `README.md` — Modify

Update the Run section to explain:

- The terminal displays compact progress summaries, with long details wrapped
  where possible.
- The startup announcement gives the run ID and full log path.
- `run.log` contains the complete per-event details, including identifiers and
  seeds.
- The approximately 100-column target can be exceeded by an indivisible long
  path or identifier.

## Data Flow

```text
run_study.R
  → log_study_event(logger, event, fields)
      → capture one UTC timestamp
      → full escaped record → run.log
      → selected compact fields → wrapped stderr summary
```

The runner continues supplying the same event names and fields; the logger
chooses the terminal presentation.

## Execution Checklist

1. [ ] Add timestamp injection to the existing file formatter and preserve its
   record format.
2. [ ] Implement event-specific console field selection and value formatting.
3. [ ] Implement display-width-aware wrapping and startup announcements.
4. [ ] Wire compact formatting into `log_study_event()` with an independent,
   failure-safe console path.
5. [ ] Apply safe wrapping to direct logger diagnostics.
6. [ ] Add focused logger tests for selection, width, escaping, file
   compatibility, suppression, and failure handling.
7. [ ] Extend the existing command-line runner test for success and failure
   summaries.
8. [ ] Update the README's logging description.
9. [ ] Run `Rscript tests/testthat.R` from the project root and investigate
   relevant failures or skips.
