# Code Implementation Plan

## Overview

Remove the fixed training size, shared-test size, and replicate-count defaults
from the RMSE runner. Resolve these values from the generation configuration
stored in the materialized CDM database, then validate them against population
metadata and treatment cohorts before starting any learners.

This is a standalone R project using DuckDB, DBI, `yaml`, `digest`, and
`testthat`. The implementation reuses the project's existing configuration and
population-plan validation.

## Design Decisions

1. **The database snapshot is authoritative.** The runner uses
   `metadata.run.configuration_yaml` from the supplied CDM. It does not read
   the current YAML file from disk or require an additional CLI argument.
2. **All three assumptions become dynamic:** training size, test size, and
   training replicate IDs. The pilot size remains part of generation and
   calibration and is not an RMSE input.
3. **Existing R arguments remain available:**
   - `replicateIds = NULL` means all configured training replicates.
   - An explicit `replicateIds` value selects a subset, preserving the
     caller's order.
   - `expectedTrainN` and `expectedTestN` default to `NULL`. If explicitly
     supplied, they are assertions and must match the saved configuration.
4. **No silent fallback.** A database without a valid saved configuration,
   supported metadata, or a complete population plan fails with an actionable
   error. This deliberately tightens the current preflight, which permits some
   custom databases without `metadata.run`.
5. **Current schema contract remains in force.** Reuse the existing validation
   of schema version 2, layout `shared_test_v1`, simulator version `0.2.0`,
   configuration hash, run ID, seeds, and all planned populations.
6. **Resume remains strict.** New manifests use version 3 and include the newly
   relevant helper source files and package versions. Existing version-2 studies
   cannot resume with the changed source; they can be resumed with their original
   source or rerun into a new output directory.
7. **Preserve the user's edited configuration.** No changes are needed to
   `configuration_rmse_study.yaml`, the database schema, or `renv.lock`.

## Language and Stack

- **Language:** R; `renv.lock` specifies R 4.6.1.
- **Existing packages:** `DBI`, `duckdb`, `yaml`, `digest`, `tibble`, `withr`,
  and `testthat`.
- **New packages:** None.
- **Style:** Preserve existing function and argument names for compatibility.
  Use `snake_case` for new helpers, explicit package namespaces, named arguments,
  and the native pipe where useful.

## File Layout

```text
R/
├── duckdb_storage.R                     modify
└── run_rmse_study.R                     modify

tests/testthat/
├── test-storage.R                       modify
└── test-rmse-configuration.R           new

README.md                                modify
```

## Module Specifications

### `R/duckdb_storage.R` — Modify

**Responsibility:** Validate simulator run metadata and expose the validated
configuration and population plan to callers.

#### `validateStudyPopulationMetadata(connection)`

**Existing argument:**

- `connection` (`DBIConnection`): An open connection to the raw or materialized
  database.

**Return value:** Keep the existing invisible named list and add two fields:

| Field | Type | Meaning |
|---|---|---|
| `run` | `data.frame` | Validated single `metadata.run` row. |
| `populations` | `data.frame` | Validated metadata rows in population-plan order. |
| `configuration` | `list` | Parsed, validated configuration snapshot. |
| `plan` | `tibble` | Validated plan returned by `getStudyPopulationPlan()`. |

Existing callers access `run` and `populations` by name, so adding fields
preserves those uses.

**Changes:**

1. Continue to validate the saved YAML, active profile, schema/layout/version
   markers, configuration hash, run ID, base seed, population IDs, splits,
   replicate IDs, seeds, and requested/generated sizes.
2. Return the `configuration` and `plan` already computed by the function; do
   not parse the YAML a second time in the RMSE runner.
3. Preserve the existing hash algorithm: `digest::digest()` on the saved
   configuration string, with the project's existing serialization behavior.
4. Improve errors for missing metadata and size mismatches:
   - Identify a missing `metadata.run.configuration_yaml` or
     `configuration_sha256`.
   - For a requested/generated size mismatch, include split, replicate ID,
     expected size, and actual value.
   - Retain the existing `Invalid study population metadata:` prefix so current
     callers and tests continue to recognize these failures.

**Example error:**

```text
Invalid study population metadata: train replicate 3 has n_generated 497;
the saved study plan expects 500.
```

**Dependencies:** Existing functions in `R/configuration.R`; existing packages
only.

### `R/run_rmse_study.R` — Modify

**Responsibility:** Resolve RMSE inputs from the CDM, validate the selected
cohorts, and pass the resolved values to the existing coordinator and workers.

#### New internal helper: `resolve_rmse_source_directory(source_directory = NULL)`

**Arguments:**

- `source_directory` (`character[1]` or `NULL`): Explicit directory containing
  the simulation R scripts. `NULL` retains the current working-directory
  discovery behavior.

**Returns:** `character[1]`, normalized absolute source-directory path.

**Errors:** Missing or invalid path, or any required source file is absent.

**Pseudocode:**

1. If no directory was supplied, search the existing `simulation/R` and `R`
   candidates under the working directory.
2. Validate and normalize the selected path.
3. Require these files:
   - `run_rmse_study.R`
   - `omop_evaluation.R`
   - `rmse_parallel_worker.R`
   - `configuration.R`
   - `duckdb_storage.R`
4. Return the directory.

This resolution must happen **before preflight**, because preflight now needs
the metadata helpers.

#### New internal helper: `load_rmse_metadata_helpers(source_directory)`

**Arguments:**

- `source_directory` (`character[1]`): Validated source directory.

**Returns:** An `environment` containing the configuration and
metadata-validation functions.

**Pseudocode:**

1. Create a private environment with `baseenv()` as its parent.
2. Source `configuration.R`, then `duckdb_storage.R`, into that environment.
3. Return the environment.

Using a private environment prevents the standalone runner from depending on
functions already sourced into the caller's global environment.

#### Modify `preflightRmseStudy()`

**Interface:**

```text
preflightRmseStudy(
  cdmDatabasePath,
  replicateIds = NULL,
  expectedTrainN = NULL,
  expectedTestN = NULL,
  sourceDirectory = NULL
)
```

**Arguments:**

- `cdmDatabasePath` (`character[1]`): Existing materialized DuckDB path.
- `replicateIds` (`numeric` vector or `NULL`): Requested subset, or all
  configured training replicates.
- `expectedTrainN`, `expectedTestN` (`numeric[1]` or `NULL`): Optional
  expected-size assertions.
- `sourceDirectory` (`character[1]` or `NULL`): Directory used to load the
  existing metadata helpers.

**Returns:** A named `list`:

| Field | Type | Meaning |
|---|---|---|
| `populations` | `data.frame` | Shared test followed by selected train metadata, in requested order. |
| `configurationHash` | `character[1]` | Validated saved configuration hash; retains the existing field name. |
| `active_profile` | `character[1]` | Profile named by the saved configuration. |
| `configured_replicate_count` | `integer[1]` | Total training replicates in the saved plan. |
| `replicate_ids` | `integer` vector | Resolved selected replicate IDs. |
| `expected_train_n` | `integer[1]` | Training size from the saved profile. |
| `expected_test_n` | `integer[1]` | Test size from the saved profile. |

**Pseudocode:**

1. Resolve the source directory and load the metadata helpers.
2. Open the CDM read-only; guarantee disconnection on success or error.
3. Call `validateStudyPopulationMetadata()` once. Use its returned
   configuration, plan, run metadata, and population metadata.
4. Read the active profile and derive the configured sizes and planned training
   IDs.
5. Resolve optional arguments:
   - For `NULL` replicate IDs, select every planned training ID.
   - Otherwise require a nonempty vector of unique, finite, positive whole
     numbers within the planned IDs.
   - For each non-`NULL` size assertion, require one positive whole number equal
     to the corresponding saved profile value.
6. Select exactly one shared-test row followed by the selected train rows.
7. For each selected population, retain the existing checks that treatment
   cohort IDs 1001 and 1002 contain:
   - the expected number of rows;
   - non-null, unique subject IDs; and
   - no overlap between training and shared-test subjects.
8. Check that the expected cohort table exists before querying it. Report table
   names and expected/actual counts in failures.
9. Return the resolved plan and selected metadata.

The full saved population plan is validated even when an R caller requests a
replicate subset. Only selected cohort tables need the RMSE cohort checks.

#### Modify `runRmseStudy()`

Keep the existing argument names and order. Change these defaults:

```text
replicateIds   = NULL
expectedTrainN = NULL
expectedTestN  = NULL
```

Other existing defaults, including the learner seed, worker count, and threads
per worker, remain unchanged.

**Pseudocode for the changed startup sequence:**

1. Validate the database path, output-directory rules, resume flags,
   worker/thread values, and basic seed form.
2. Resolve and verify the source directory.
3. Call `preflightRmseStudy()` with the optional arguments and resolved source
   directory.
4. Replace local replicate IDs and expected sizes with the resolved values
   returned by preflight.
5. Apply the existing learner-seed range check using the resolved replicate IDs.
6. Print a concise startup message to stderr with:
   - active profile;
   - selected and configured replicate counts;
   - expected training and test sizes; and
   - configuration hash.
7. Continue with the existing manifest, checkpoint, worker, result-validation,
   and evaluation flow using the resolved values.

Example startup message:

```text
RMSE study: profile=rmse_study; training replicates=50/50;
train_n=500; test_n=100000; configuration_sha256=<hash>
```

Preflight still runs before a new output directory is created.

#### Manifest and Worker Wiring

1. Keep a **worker source list** containing the existing three worker-required
   scripts.
2. Build the manifest source list from those files plus `configuration.R` and
   `duckdb_storage.R`.
3. Continue passing only the worker source list to PSOCK workers.
4. Add `yaml` and `tibble` to the package-version list tracked by the manifest.
5. Set the manifest version to `3L`.
6. Persist the resolved replicate IDs, sizes, configuration hash, active
   profile, and configured replicate count in the manifest and
   reproducibility metadata.
7. Preserve the existing result CSV schema, worker size checks, seed derivation,
   and manifest comparison behavior.

#### `runRmseStudyCli()`

No new CLI options are required. The existing command continues to call
`runRmseStudy()` without size arguments, causing the defaults to be resolved
from the database.

Update usage/help text only if needed to clarify that the database supplies the
population plan.

### `tests/testthat/test-storage.R` — Modify

Add focused assertions that a valid `validateStudyPopulationMetadata()` result
includes:

- the parsed saved configuration;
- the plan corresponding to its active profile; and
- the existing `run` and `populations` fields.

Add checks for the improved size-mismatch errors while retaining the existing
malformed YAML, missing metadata, and unsupported-layout tests.

### `tests/testthat/test-rmse-configuration.R` — New

**Responsibility:** Verify database-backed RMSE resolution and preflight without
fitting learners.

Create a temporary, minimal DuckDB fixture using the existing configuration and
metadata-writing helpers:

- A complete saved schema-v2 configuration and population plan, including pilot
  metadata.
- `metadata.run` and `metadata.population`.
- `results.cohort_test_shared` and the required
  `results.cohort_train_<id>` tables.
- Disjoint synthetic subject IDs and treatment cohort IDs 1001/1002.

No OMOP vocabulary or real learner fit is needed for these tests.

**Required cases:**

1. A saved profile with `train_n = 500` resolves to 500 rather than 5,000;
   verify a different test size and replicate count are also resolved.
2. A second fixture with different sizes and replicate count resolves
   independently. Verify that a non-default active profile is honored.
3. `replicateIds = NULL` selects all planned train replicates; an explicit
   subset preserves order.
4. Explicit matching size assertions pass. Mismatching sizes, duplicate IDs,
   invalid IDs, and IDs outside the plan fail clearly.
5. Missing or malformed saved YAML, a bad configuration hash, missing/duplicate
   population metadata, and mismatched requested/generated sizes fail.
6. Missing cohort tables, incorrect treatment counts, null/duplicate subjects,
   and train/test overlap fail. Outcome rows outside cohort IDs 1001/1002 do
   not inflate treatment counts.
7. A CLI/coordinator test uses the real preflight and stops after writing a
   manifest, with learner settings stubbed. Inspect the manifest to confirm that
   resolved sizes, IDs, hash, helper-source hashes, and `yaml`/`tibble` package
   records reached it.
8. Exercise resume with a valid completed fixture checkpoint under the new
   manifest. Verify a version-2 or otherwise mismatched manifest is rejected
   before dispatch.
9. Confirm a preflight failure occurs before creation of a new output directory.

Source the runner in an isolated test environment so its CLI entry point does
not execute during test setup.

### `README.md` — Modify

Update the RMSE section to:

1. Explain that generation reads the YAML and embeds its snapshot in the raw
   database; materialization copies that snapshot into the CDM.
2. Explain that analysis derives sizes and replicate count from the CDM snapshot
   and prints them at startup.
3. Replace fixed statements such as “50 replicates of 5,000” with descriptions
   based on the active saved profile.
4. Show the existing CLI command without population-size flags.
5. Explain that changing the YAML requires generating and materializing a new
   database to obtain different populations; use fresh paths under the existing
   overwrite rules.
6. Document explicit R-function subset/size-assertion behavior.
7. Document the schema-v2 metadata requirement and version-2 manifest resume
   incompatibility.

## Data Flow

```text
Saved configuration YAML + hash in CDM metadata.run
                         │
                         ▼
validateStudyPopulationMetadata()
  → validated configuration, full population plan, metadata
                         │
                         ▼
preflightRmseStudy()
  → resolved IDs and sizes + selected, validated cohorts
                         │
                         ▼
runRmseStudy()
  → startup summary + manifest/reproducibility metadata
  → workers receive resolved sizes and selected populations
  → existing results.csv schema and checks
```

## Execution Checklist

1. [ ] Extend `validateStudyPopulationMetadata()` to return the parsed
   configuration and plan.
2. [ ] Improve its missing-metadata and expected/actual size errors without
   weakening existing checks.
3. [ ] Add source-directory resolution and private metadata-helper loading to
   the RMSE runner.
4. [ ] Update `preflightRmseStudy()` to resolve defaults from the validated
   snapshot and enforce subset/assertion semantics.
5. [ ] Move source resolution before preflight in `runRmseStudy()` and pass
   resolved values through the existing pipeline.
6. [ ] Add the startup summary and update roxygen comments for changed
   arguments and return fields.
7. [ ] Update manifest version, source hashes, package records, and
   reproducibility metadata.
8. [ ] Add storage, preflight, CLI-to-manifest, and resume tests using temporary
   DuckDB fixtures.
9. [ ] Update the README and verify that the user-edited YAML remains untouched.
10. [ ] Run `Rscript tests/testthat.R` from the project root.
11. [ ] If a suitable materialized fixture and extraction dependencies are
    available, run the existing read-only extraction integration test with
    `RMSE_INTEGRATION_CDM` set; report explicitly if it is skipped.
