omop_log_directories <- function(cdm_path) {
	directory <- file.path(dirname(cdm_path), "omop_materialization_logs")
	if (!dir.exists(paths = directory)) {
		return(character())
	}
	list.dirs(path = directory, recursive = FALSE, full.names = TRUE)
}

omop_log_path <- function(cdm_path, previous = character()) {
	directories <- setdiff(omop_log_directories(cdm_path), previous)
	testthat::expect_length(directories, 1L)
	file.path(directories[[1]], "run.log")
}

omop_log_events <- function(path, event) {
	lines <- readLines(con = path, warn = FALSE)
	lines[grepl(paste0("event=", event), lines, fixed = TRUE)]
}

omop_stage_records <- function(path, event = "stage_started") {
	records <- omop_log_events(path = path, event = event)
	unname(sub(
		pattern = ".* stage=([^ ]+).*",
		replacement = "\\1",
		x = records
	))
}

omop_test_destination <- function() {
	directory <- tempfile(pattern = "omop-cdm-")
	dir.create(path = directory, recursive = TRUE)
	file.path(directory, "study_omop.duckdb")
}

create_omop_logging_fixture <- function() {
	raw <- create_omop_raw_fixture()
	vocabulary <- create_omop_vocabulary_fixture()
	cdm_path <- omop_test_destination()
	list(
		raw = raw,
		vocabulary = vocabulary,
		cdm_path = cdm_path,
		cleanup = c(dirname(raw), vocabulary$directory, dirname(cdm_path))
	)
}

cleanup_omop_logging_fixture <- function(fixture) {
	unlink(x = fixture$cleanup, recursive = TRUE)
}

clone_omop_function <- function(fn, overrides) {
	environment_copy <- new.env(parent = environment(fn))
	for (name in names(overrides)) {
		assign(x = name, value = overrides[[name]], envir = environment_copy)
	}
	result <- fn
	environment(result) <- environment_copy
	result
}

create_omop_sentinel <- function(path) {
	connection <- DBI::dbConnect(drv = duckdb::duckdb(), dbdir = path)
	DBI::dbExecute(conn = connection, statement = "CREATE TABLE sentinel (id INTEGER)")
	DBI::dbDisconnect(conn = connection, shutdown = TRUE)
}

expect_omop_sentinel <- function(path) {
	connection <- DBI::dbConnect(drv = duckdb::duckdb(), dbdir = path)
	on.exit(DBI::dbDisconnect(conn = connection, shutdown = TRUE), add = TRUE)
	testthat::expect_true(DBI::dbExistsTable(conn = connection, name = "sentinel"))
}

testthat::test_that("OMOP loggers reserve unique logs and announce their paths", {
	testthat::skip_if_not_installed("duckdb")
	testthat::skip_if_not_installed("yaml")
	raw <- create_omop_raw_fixture()
	vocabulary <- create_omop_vocabulary_fixture()
	cdm_path <- omop_test_destination()
	on.exit(
		unlink(
			x = c(dirname(raw), vocabulary$directory, dirname(cdm_path)),
			recursive = TRUE
		),
		add = TRUE
	)
	messages <- capture.output(
		{
			logger_one <- create_omop_logger(
				raw_database_path = raw,
				cdm_database_path = cdm_path,
				mapping_path = vocabulary$mapping_path,
				overwrite = FALSE
			)
			logger_two <- create_omop_logger(
				raw_database_path = raw,
				cdm_database_path = cdm_path,
				mapping_path = vocabulary$mapping_path,
				overwrite = FALSE
			)
		},
		type = "message"
	)
	testthat::expect_false(identical(logger_one$path, logger_two$path))
	testthat::expect_true(dir.exists(paths = dirname(logger_one$path)))
	testthat::expect_true(dir.exists(paths = dirname(logger_two$path)))
	testthat::expect_match(
		basename(dirname(logger_one$path)),
		"^[0-9]{8}T[0-9]{6}Z_[0-9]+_[0-9]{4}$"
	)
	testthat::expect_true(any(grepl(
		"OMOP materialization run: study_omop.duckdb",
		messages,
		fixed = TRUE
	)))
	testthat::expect_true(any(grepl(
		"OMOP materialization log:",
		messages,
		fixed = TRUE
	)))
	for (logger in list(logger_one, logger_two)) {
		started <- omop_log_events(path = logger$path, event = "run_started")
		testthat::expect_length(started, 1L)
		testthat::expect_match(started, "run_id=\"study_omop.duckdb\"")
		testthat::expect_match(started, "raw_database_path=")
		testthat::expect_match(started, "cdm_database_path=")
		testthat::expect_match(started, "mapping_path=")
		testthat::expect_match(started, "overwrite=FALSE")
		testthat::expect_match(started, "process_id=[0-9]+")
		testthat::expect_match(started, "log_version=1")
	}
	close_study_logger(logger = logger_one)
	close_study_logger(logger = logger_two)
	missing_parent <- tempfile(pattern = "missing-parent-")
	testthat::expect_error(
		create_omop_logger(
			raw_database_path = raw,
			cdm_database_path = file.path(missing_parent, "nested", "study_omop.duckdb"),
			mapping_path = vocabulary$mapping_path,
			overwrite = FALSE
		),
		"destination directory does not exist"
	)
	testthat::expect_false(dir.exists(paths = missing_parent))
})

testthat::test_that("successful materialization records ordered stages and completion", {
	testthat::skip_if_not_installed("duckdb")
	testthat::skip_if_not_installed("yaml")
	fixture <- create_omop_logging_fixture()
	on.exit(cleanup_omop_logging_fixture(fixture = fixture), add = TRUE)
	previous_logs <- omop_log_directories(cdm_path = fixture$cdm_path)
	result <- runOmopMaterialization(
		rawDatabasePath = fixture$raw,
		cdmDatabasePath = fixture$cdm_path,
		mappingPath = fixture$vocabulary$mapping_path,
		overwrite = FALSE
	)
	testthat::expect_identical(result, fixture$cdm_path)
	log_path <- omop_log_path(
		cdm_path = fixture$cdm_path,
		previous = previous_logs
	)
	expected_stages <- c(
		"mapping",
		"raw_open",
		"raw_metadata_validation",
		"raw_data_validation",
		"raw_data_loading",
		"destination_open",
		"metadata_copy",
		"vocabulary",
		"person_map",
		"clinical_tables",
		"cohorts",
		"truth",
		"output_validation",
		"database_close"
	)
	testthat::expect_identical(omop_stage_records(path = log_path), expected_stages)
	testthat::expect_identical(
		omop_stage_records(path = log_path, event = "stage_completed"),
		expected_stages
	)
	completed <- omop_log_events(path = log_path, event = "run_completed")
	testthat::expect_length(completed, 1L)
	testthat::expect_match(completed, "elapsed_seconds=[0-9.]+")
	testthat::expect_length(omop_log_events(path = log_path, event = "run_failed"), 0L)
	testthat::expect_length(omop_log_events(path = log_path, event = "run_aborted"), 0L)
	metadata_completion <- omop_log_events(
		path = log_path,
		event = "stage_completed"
	)
	metadata_completion <- metadata_completion[grepl(
		"stage=raw_metadata_validation",
		metadata_completion,
		fixed = TRUE
	)]
	testthat::expect_match(metadata_completion, "source_run_id=\"fixture\"")
	testthat::expect_match(metadata_completion, "configuration_sha256=")
	testthat::expect_match(metadata_completion, "n_populations=4")
	loading_completion <- omop_log_events(
		path = log_path,
		event = "stage_completed"
	)
	loading_completion <- loading_completion[grepl(
		"stage=raw_data_loading",
		loading_completion,
		fixed = TRUE
	)]
	testthat::expect_match(loading_completion, "n_people=150")
	testthat::expect_match(loading_completion, "n_events=[0-9]+")
	testthat::expect_match(loading_completion, "n_truth=150")
	expected_concepts <- length(getMappingConceptIds(
		mapping = readOmopMapping(path = fixture$vocabulary$mapping_path)
	))
	vocabulary_completion <- omop_log_events(
		path = log_path,
		event = "stage_completed"
	)
	vocabulary_completion <- vocabulary_completion[grepl(
		"stage=vocabulary",
		vocabulary_completion,
		fixed = TRUE
	)]
	testthat::expect_match(vocabulary_completion, "subset_version=1")
	testthat::expect_match(
		vocabulary_completion,
		paste0("n_concepts=", expected_concepts)
	)
	testthat::expect_match(vocabulary_completion, "vocabulary_directory=")
	cdm_connection <- DBI::dbConnect(
		drv = duckdb::duckdb(),
		dbdir = fixture$cdm_path,
		read_only = TRUE
	)
	on.exit(DBI::dbDisconnect(conn = cdm_connection, shutdown = TRUE), add = TRUE)
	table_counts <- c(
		person = "cdm.person",
		observation_period = "cdm.observation_period",
		visit_occurrence = "cdm.visit_occurrence",
		condition_occurrence = "cdm.condition_occurrence",
		measurement = "cdm.measurement",
		drug_exposure = "cdm.drug_exposure",
		procedure_occurrence = "cdm.procedure_occurrence"
	)
	for (table in names(table_counts)) {
		expected_count <- DBI::dbGetQuery(
			conn = cdm_connection,
			statement = paste("SELECT COUNT(*) AS n FROM", table_counts[[table]])
		)$n[[1]]
		records <- omop_log_events(path = log_path, event = "clinical_table_written")
		record <- records[grepl(
			paste0("table=\"", table, "\""),
			records,
			fixed = TRUE
		)]
		testthat::expect_length(record, 1L)
		testthat::expect_match(
			record,
			paste0("n_rows=", expected_count)
		)
	}
	cohort_count <- DBI::dbGetQuery(
		conn = cdm_connection,
		statement = "SELECT COUNT(*) AS n FROM results.cohort"
	)$n[[1]]
	cohort_completion <- omop_log_events(
		path = log_path,
		event = "stage_completed"
	)
	cohort_completion <- cohort_completion[grepl(
		"stage=cohorts",
		cohort_completion,
		fixed = TRUE
	)]
	testthat::expect_match(cohort_completion, paste0("n_rows=", cohort_count))
	truth_count <- DBI::dbGetQuery(
		conn = cdm_connection,
		statement = "SELECT COUNT(*) AS n FROM truth.person_truth"
	)$n[[1]]
	truth_completion <- omop_log_events(
		path = log_path,
		event = "stage_completed"
	)
	truth_completion <- truth_completion[grepl(
		"stage=truth",
		truth_completion,
		fixed = TRUE
	)]
	testthat::expect_match(truth_completion, paste0("n_rows=", truth_count))
})

testthat::test_that("console summaries stay compact while file records stay complete", {
	testthat::skip_if_not_installed("duckdb")
	testthat::skip_if_not_installed("yaml")
	fixture <- create_omop_logging_fixture()
	on.exit(cleanup_omop_logging_fixture(fixture = fixture), add = TRUE)
	previous_logs <- omop_log_directories(cdm_path = fixture$cdm_path)
	console <- capture.output(
		runOmopMaterialization(
			rawDatabasePath = fixture$raw,
			cdmDatabasePath = fixture$cdm_path,
			mappingPath = fixture$vocabulary$mapping_path,
			overwrite = FALSE
		),
		type = "message"
	)
	log_path <- omop_log_path(
		cdm_path = fixture$cdm_path,
		previous = previous_logs
	)
	event_lines <- console[grepl(
		"^[0-9]{2}:[0-9]{2}:[0-9]{2}Z ",
		console
	)]
	testthat::expect_gt(length(event_lines), 0L)
	testthat::expect_lte(max(nchar(event_lines, type = "width")), 100L)
	testthat::expect_true(any(grepl(
		"stage_started stage=raw_data_validation",
		event_lines,
		fixed = TRUE
	)))
	testthat::expect_true(any(grepl(
		"stage_completed stage=raw_data_loading n_people=150",
		event_lines,
		fixed = TRUE
	)))
	testthat::expect_true(any(grepl(
		"clinical_table_written table=person n_rows=150",
		event_lines,
		fixed = TRUE
	)))
	testthat::expect_true(any(grepl(
		"clinical_table_written table=measurement",
		event_lines,
		fixed = TRUE
	)))
	testthat::expect_true(any(grepl(
		"ledger_mapping_completed",
		event_lines,
		fixed = TRUE
	)))
	testthat::expect_false(any(grepl("cohort_table_written", event_lines, fixed = TRUE)))
	testthat::expect_false(any(grepl("source_run_id", event_lines, fixed = TRUE)))
	testthat::expect_false(any(grepl(
		"stage_started stage=mapping",
		event_lines,
		fixed = TRUE
	)))
	file_lines <- readLines(con = log_path, warn = FALSE)
	testthat::expect_true(any(grepl(
		"event=cohort_table_written stage=cohorts",
		file_lines,
		fixed = TRUE
	)))
	for (table in c(
		"cohort",
		"cohort_test_shared",
		"cohort_train_1",
		"cohort_train_2",
		"cohort_definition"
	)) {
		testthat::expect_true(any(grepl(
			paste0("table=\"", table, "\""),
			file_lines,
			fixed = TRUE
		)))
	}
	testthat::expect_true(any(grepl("source_run_id=\"fixture\"", file_lines, fixed = TRUE)))
	testthat::expect_true(any(grepl("configuration_sha256=", file_lines, fixed = TRUE)))
	testthat::expect_true(any(grepl("subset_version=1", file_lines, fixed = TRUE)))
	testthat::expect_true(any(grepl("component=\"ledger_mapping\"", file_lines, fixed = TRUE)))
})

testthat::test_that("logging does not change CDM output or the raw database", {
	testthat::skip_if_not_installed("duckdb")
	testthat::skip_if_not_installed("yaml")
	fixture <- create_omop_logging_fixture()
	on.exit(cleanup_omop_logging_fixture(fixture = fixture), add = TRUE)
	direct_path <- omop_test_destination()
	on.exit(unlink(x = dirname(direct_path), recursive = TRUE), add = TRUE)
	raw_before <- digest::digest(object = fixture$raw, file = TRUE, algo = "sha256")
	runOmopMaterialization(
		rawDatabasePath = fixture$raw,
		cdmDatabasePath = fixture$cdm_path,
		mappingPath = fixture$vocabulary$mapping_path,
		overwrite = FALSE
	)
	isolated <- new.env(parent = baseenv())
	for (file in c(
		"configuration.R", "duckdb_storage.R", "omop_mapping.R",
		"omop_vocabulary.R", "omop_cdm.R", "omop_validation.R"
	)) {
		sys.source(file = file.path(simulationRoot, "R", file), envir = isolated)
	}
	testthat::expect_false(exists(
		x = "log_study_event",
		envir = isolated,
		inherits = TRUE
	))
	isolated$materializeOmopCdm(
		rawDatabasePath = fixture$raw,
		cdmDatabasePath = direct_path,
		mappingPath = fixture$vocabulary$mapping_path,
		overwrite = FALSE
	)
	raw_after <- digest::digest(object = fixture$raw, file = TRUE, algo = "sha256")
	testthat::expect_identical(raw_after, raw_before)
	logged_connection <- DBI::dbConnect(
		drv = duckdb::duckdb(),
		dbdir = fixture$cdm_path,
		read_only = TRUE
	)
	on.exit(DBI::dbDisconnect(conn = logged_connection, shutdown = TRUE), add = TRUE)
	direct_connection <- DBI::dbConnect(
		drv = duckdb::duckdb(),
		dbdir = direct_path,
		read_only = TRUE
	)
	on.exit(DBI::dbDisconnect(conn = direct_connection, shutdown = TRUE), add = TRUE)
	queries <- c(
		"SELECT * FROM cdm.person ORDER BY person_id",
		"SELECT * FROM cdm.observation_period ORDER BY observation_period_id",
		"SELECT * FROM cdm.visit_occurrence ORDER BY visit_occurrence_id",
		"SELECT * FROM cdm.condition_occurrence ORDER BY condition_occurrence_id",
		"SELECT * FROM cdm.measurement ORDER BY measurement_id",
		"SELECT * FROM cdm.drug_exposure ORDER BY drug_exposure_id",
		"SELECT * FROM cdm.procedure_occurrence ORDER BY procedure_occurrence_id",
		"SELECT * FROM truth.person_truth ORDER BY person_id",
		"SELECT * FROM results.cohort ORDER BY cohort_definition_id, subject_id, cohort_start_date"
	)
	for (statement in queries) {
		testthat::expect_equal(
			DBI::dbGetQuery(conn = logged_connection, statement = statement),
			DBI::dbGetQuery(conn = direct_connection, statement = statement),
			ignore_attr = TRUE
		)
	}
})

testthat::test_that("overwrite refusal records a destination_open failure", {
	testthat::skip_if_not_installed("duckdb")
	testthat::skip_if_not_installed("yaml")
	fixture <- create_omop_logging_fixture()
	on.exit(cleanup_omop_logging_fixture(fixture = fixture), add = TRUE)
	create_omop_sentinel(path = fixture$cdm_path)
	previous_logs <- omop_log_directories(cdm_path = fixture$cdm_path)
	testthat::expect_error(
		runOmopMaterialization(
			rawDatabasePath = fixture$raw,
			cdmDatabasePath = fixture$cdm_path,
			mappingPath = fixture$vocabulary$mapping_path,
			overwrite = FALSE
		),
		"OMOP database already exists"
	)
	log_path <- omop_log_path(
		cdm_path = fixture$cdm_path,
		previous = previous_logs
	)
	failed <- omop_log_events(path = log_path, event = "run_failed")
	testthat::expect_length(failed, 1L)
	testthat::expect_match(failed, "stage=destination_open")
	testthat::expect_match(failed, "error_message=\"OMOP database already exists")
	testthat::expect_length(omop_log_events(path = log_path, event = "run_completed"), 0L)
	completed <- omop_log_events(path = log_path, event = "stage_completed")
	testthat::expect_length(
		completed[grepl("stage=destination_open", completed, fixed = TRUE)],
		0L
	)
	expect_omop_sentinel(path = fixture$cdm_path)
})

testthat::test_that("invalid raw data cannot overwrite the destination", {
	testthat::skip_if_not_installed("duckdb")
	testthat::skip_if_not_installed("yaml")
	fixture <- create_omop_logging_fixture()
	on.exit(cleanup_omop_logging_fixture(fixture = fixture), add = TRUE)
	raw_connection <- DBI::dbConnect(
		drv = duckdb::duckdb(),
		dbdir = fixture$raw,
		read_only = FALSE
	)
	DBI::dbExecute(
		conn = raw_connection,
		statement = paste(
			"DELETE FROM analysis.core",
			"WHERE population_id = 'fixture_train_1' AND person_id = 1"
		)
	)
	DBI::dbDisconnect(conn = raw_connection, shutdown = TRUE)
	create_omop_sentinel(path = fixture$cdm_path)
	previous_logs <- omop_log_directories(cdm_path = fixture$cdm_path)
	testthat::expect_error(
		runOmopMaterialization(
			rawDatabasePath = fixture$raw,
			cdmDatabasePath = fixture$cdm_path,
			mappingPath = fixture$vocabulary$mapping_path,
			overwrite = TRUE
		),
		"Invalid raw population counts or keys"
	)
	log_path <- omop_log_path(
		cdm_path = fixture$cdm_path,
		previous = previous_logs
	)
	failed <- omop_log_events(path = log_path, event = "run_failed")
	testthat::expect_length(failed, 1L)
	testthat::expect_match(failed, "stage=raw_data_validation")
	testthat::expect_length(omop_log_events(path = log_path, event = "run_completed"), 0L)
	expect_omop_sentinel(path = fixture$cdm_path)
})

testthat::test_that("injected vocabulary and clinical failures report stage and component", {
	testthat::skip_if_not_installed("duckdb")
	testthat::skip_if_not_installed("yaml")
	fixture <- create_omop_logging_fixture()
	on.exit(cleanup_omop_logging_fixture(fixture = fixture), add = TRUE)
	closed_labels <- character()
	track_close <- function(connection, label) {
		closed_labels <<- c(closed_labels, label)
		closeOmopDatabase(connection = connection)
		invisible(TRUE)
	}
	vocabulary_materialize <- clone_omop_function(
		fn = materializeOmopCdm,
		overrides = list(
			writeVocabularySubset = function(...) {
				stop("injected vocabulary failure", call. = FALSE)
			},
			close_omop_connection_quietly = track_close
		)
	)
	vocabulary_runner <- clone_omop_function(
		fn = runOmopMaterialization,
		overrides = list(materializeOmopCdm = vocabulary_materialize)
	)
	previous_logs <- omop_log_directories(cdm_path = fixture$cdm_path)
	testthat::expect_error(
		vocabulary_runner(
			rawDatabasePath = fixture$raw,
			cdmDatabasePath = fixture$cdm_path,
			mappingPath = fixture$vocabulary$mapping_path,
			overwrite = FALSE
		),
		"injected vocabulary failure"
	)
	vocabulary_log <- omop_log_path(
		cdm_path = fixture$cdm_path,
		previous = previous_logs
	)
	failed <- omop_log_events(path = vocabulary_log, event = "run_failed")
	testthat::expect_length(failed, 1L)
	testthat::expect_match(failed, "stage=vocabulary")
	testthat::expect_match(failed, "error_class=\"simpleError\"")
	testthat::expect_match(failed, "error_message=\"injected vocabulary failure\"")
	testthat::expect_length(omop_log_events(path = vocabulary_log, event = "run_completed"), 0L)
	testthat::expect_identical(closed_labels, c("CDM", "raw"))
	unlink(x = dirname(fixture$cdm_path), recursive = TRUE)
	dir.create(path = dirname(fixture$cdm_path), recursive = TRUE)
	closed_labels <- character()
	clinical_tables <- clone_omop_function(
		fn = writeCdmClinicalTables,
		overrides = list(
			mapLedgerConceptIds = function(events, mapping) {
				stop("injected clinical failure", call. = FALSE)
			}
		)
	)
	clinical_materialize <- clone_omop_function(
		fn = materializeOmopCdm,
		overrides = list(
			writeCdmClinicalTables = clinical_tables,
			close_omop_connection_quietly = track_close
		)
	)
	clinical_runner <- clone_omop_function(
		fn = runOmopMaterialization,
		overrides = list(materializeOmopCdm = clinical_materialize)
	)
	previous_logs <- omop_log_directories(cdm_path = fixture$cdm_path)
	testthat::expect_error(
		clinical_runner(
			rawDatabasePath = fixture$raw,
			cdmDatabasePath = fixture$cdm_path,
			mappingPath = fixture$vocabulary$mapping_path,
			overwrite = FALSE
		),
		"injected clinical failure"
	)
	clinical_log <- omop_log_path(
		cdm_path = fixture$cdm_path,
		previous = previous_logs
	)
	failed <- omop_log_events(path = clinical_log, event = "run_failed")
	testthat::expect_length(failed, 1L)
	testthat::expect_match(failed, "stage=clinical_tables")
	testthat::expect_match(failed, "component=\"ledger_mapping\"")
	testthat::expect_match(failed, "error_message=\"injected clinical failure\"")
	testthat::expect_length(omop_log_events(path = clinical_log, event = "run_completed"), 0L)
	testthat::expect_identical(closed_labels, c("CDM", "raw"))
})

testthat::test_that("database closure failures preserve the original error and clean up", {
	testthat::skip_if_not_installed("duckdb")
	testthat::skip_if_not_installed("yaml")
	fixture <- create_omop_logging_fixture()
	on.exit(cleanup_omop_logging_fixture(fixture = fixture), add = TRUE)
	close_calls <- 0L
	closing_materialize <- clone_omop_function(
		fn = materializeOmopCdm,
		overrides = list(
			closeOmopDatabase = function(connection) {
				close_calls <<- close_calls + 1L
				if (close_calls == 1L) {
					stop("injected close failure", call. = FALSE)
				}
				DBI::dbDisconnect(conn = connection, shutdown = TRUE)
			}
		)
	)
	closing_runner <- clone_omop_function(
		fn = runOmopMaterialization,
		overrides = list(materializeOmopCdm = closing_materialize)
	)
	previous_logs <- omop_log_directories(cdm_path = fixture$cdm_path)
	testthat::expect_error(
		closing_runner(
			rawDatabasePath = fixture$raw,
			cdmDatabasePath = fixture$cdm_path,
			mappingPath = fixture$vocabulary$mapping_path,
			overwrite = FALSE
		),
		"injected close failure"
	)
	testthat::expect_identical(close_calls, 1L)
	log_path <- omop_log_path(
		cdm_path = fixture$cdm_path,
		previous = previous_logs
	)
	failed <- omop_log_events(path = log_path, event = "run_failed")
	testthat::expect_length(failed, 1L)
	testthat::expect_match(failed, "stage=database_close")
	testthat::expect_match(failed, "error_message=\"injected close failure\"")
	testthat::expect_length(omop_log_events(path = log_path, event = "run_completed"), 0L)
	completed <- omop_log_events(path = log_path, event = "stage_completed")
	testthat::expect_length(
		completed[grepl("stage=database_close", completed, fixed = TRUE)],
		0L
	)
	cdm_connection <- DBI::dbConnect(
		drv = duckdb::duckdb(),
		dbdir = fixture$cdm_path,
		read_only = TRUE
	)
	on.exit(DBI::dbDisconnect(conn = cdm_connection, shutdown = TRUE), add = TRUE)
	testthat::expect_equal(
		DBI::dbGetQuery(
			conn = cdm_connection,
			statement = "SELECT COUNT(*) AS n FROM truth.person_truth"
		)$n[[1]],
		150L
	)
})

testthat::test_that("warnings and messages are logged and remain observable", {
	testthat::skip_if_not_installed("duckdb")
	testthat::skip_if_not_installed("yaml")
	raw <- file.path(tempdir(), "unused-raw.duckdb")
	cdm_path <- omop_test_destination()
	on.exit(unlink(x = dirname(cdm_path), recursive = TRUE), add = TRUE)
	mock_materialize <- function(...) {
		warning("observable warning", call. = FALSE)
		message("observable message")
		invisible(NULL)
	}
	mock_runner <- clone_omop_function(
		fn = runOmopMaterialization,
		overrides = list(materializeOmopCdm = mock_materialize)
	)
	observed_warnings <- character()
	observed_messages <- character()
	previous_logs <- omop_log_directories(cdm_path = cdm_path)
	withCallingHandlers(
		mock_runner(
			rawDatabasePath = raw,
			cdmDatabasePath = cdm_path,
			mappingPath = "mapping.yaml",
			overwrite = FALSE
		),
		warning = function(warning) {
			observed_warnings <<- c(observed_warnings, conditionMessage(warning))
			invokeRestart("muffleWarning")
		},
		message = function(message) {
			observed_messages <<- c(
				observed_messages,
				sub("\n$", "", conditionMessage(message))
			)
			invokeRestart("muffleMessage")
		}
	)
	testthat::expect_true("observable warning" %in% observed_warnings)
	testthat::expect_true("observable message" %in% observed_messages)
	log_path <- omop_log_path(cdm_path = cdm_path, previous = previous_logs)
	conditions <- omop_log_events(path = log_path, event = "condition")
	testthat::expect_true(any(grepl(
		"WARN event=condition",
		conditions,
		fixed = TRUE
	)))
	testthat::expect_true(any(grepl(
		"condition_message=\"observable warning\"",
		conditions,
		fixed = TRUE
	)))
	testthat::expect_true(any(grepl(
		"condition_message=\"observable message",
		conditions,
		fixed = TRUE
	)))
	testthat::expect_length(omop_log_events(path = log_path, event = "run_completed"), 1L)
	old_options <- options(warn = 2)
	on.exit(options(old_options), add = TRUE)
	previous_logs <- omop_log_directories(cdm_path = cdm_path)
	testthat::expect_error(
		mock_runner(
			rawDatabasePath = raw,
			cdmDatabasePath = cdm_path,
			mappingPath = "mapping.yaml",
			overwrite = FALSE
		),
		"observable warning"
	)
	options(old_options)
	log_path <- omop_log_path(cdm_path = cdm_path, previous = previous_logs)
	testthat::expect_length(omop_log_events(path = log_path, event = "run_failed"), 1L)
	testthat::expect_length(omop_log_events(path = log_path, event = "run_completed"), 0L)
})

testthat::test_that("interrupted invocations record the run_aborted fallback", {
	testthat::skip_if_not_installed("duckdb")
	testthat::skip_if_not_installed("yaml")
	raw <- file.path(tempdir(), "unused-raw.duckdb")
	cdm_path <- omop_test_destination()
	on.exit(unlink(x = dirname(cdm_path), recursive = TRUE), add = TRUE)
	mock_materialize <- function(...) {
		stop(structure(
			class = c("interrupt", "condition"),
			list(message = "simulated interruption", call = NULL)
		))
	}
	mock_runner <- clone_omop_function(
		fn = runOmopMaterialization,
		overrides = list(materializeOmopCdm = mock_materialize)
	)
	previous_logs <- omop_log_directories(cdm_path = cdm_path)
	observed <- tryCatch(
		expr = mock_runner(
			rawDatabasePath = raw,
			cdmDatabasePath = cdm_path,
			mappingPath = "mapping.yaml",
			overwrite = FALSE
		),
		condition = function(condition) condition
	)
	testthat::expect_s3_class(observed, "interrupt")
	log_path <- omop_log_path(cdm_path = cdm_path, previous = previous_logs)
	aborted <- omop_log_events(path = log_path, event = "run_aborted")
	testthat::expect_length(aborted, 1L)
	testthat::expect_match(
		aborted,
		"reason=\"Run terminated before a terminal event was recorded.\""
	)
	testthat::expect_match(aborted, "elapsed_seconds=[0-9.]+")
	testthat::expect_length(omop_log_events(path = log_path, event = "run_completed"), 0L)
	testthat::expect_length(omop_log_events(path = log_path, event = "run_failed"), 0L)
})

testthat::test_that("logger initialization failure prevents materialization", {
	testthat::skip_if_not_installed("duckdb")
	testthat::skip_if_not_installed("yaml")
	called <- FALSE
	mock_materialize <- function(...) {
		called <<- TRUE
		stop("materialization should not run", call. = FALSE)
	}
	mock_runner <- clone_omop_function(
		fn = runOmopMaterialization,
		overrides = list(materializeOmopCdm = mock_materialize)
	)
	missing_parent <- tempfile(pattern = "missing-parent-")
	on.exit(unlink(x = missing_parent, recursive = TRUE), add = TRUE)
	testthat::expect_error(
		mock_runner(
			rawDatabasePath = file.path(tempdir(), "unused-raw.duckdb"),
			cdmDatabasePath = file.path(missing_parent, "nested", "study_omop.duckdb"),
			mappingPath = "mapping.yaml",
			overwrite = FALSE
		),
		"destination directory does not exist"
	)
	testthat::expect_false(called)
	testthat::expect_false(dir.exists(paths = missing_parent))
})

testthat::test_that("log write failures are reported once and do not mask errors", {
	testthat::skip_if_not_installed("duckdb")
	testthat::skip_if_not_installed("yaml")
	raw <- file.path(tempdir(), "unused-raw.duckdb")
	cdm_path <- omop_test_destination()
	on.exit(unlink(x = dirname(cdm_path), recursive = TRUE), add = TRUE)
	logger <- create_omop_logger(
		raw_database_path = raw,
		cdm_database_path = cdm_path,
		mapping_path = "mapping.yaml",
		overwrite = FALSE
	)
	original_connection <- logger$connection
	logger$connection <- file(description = logger$path, open = "r")
	close(con = original_connection)
	on.exit(close_study_logger(logger = logger), add = TRUE)
	mock_materialize <- function(...) {
		stop("injected materialization failure", call. = FALSE)
	}
	mock_runner <- clone_omop_function(
		fn = runOmopMaterialization,
		overrides = list(
			create_omop_logger = function(...) logger,
			materializeOmopCdm = mock_materialize
		)
	)
	messages <- capture.output(
		observed <- tryCatch(
			expr = mock_runner(
				rawDatabasePath = raw,
				cdmDatabasePath = cdm_path,
				mappingPath = "mapping.yaml",
				overwrite = FALSE
			),
			error = function(error) conditionMessage(error)
		),
		type = "message"
	)
	testthat::expect_identical(observed, "injected materialization failure")
	testthat::expect_length(
		grep(
			"OMOP materialization log write failed",
			messages,
			fixed = TRUE
		),
		1L
	)
})

testthat::test_that("sourcing the OMOP runner does not execute the CLI", {
	target <- new.env(parent = globalenv())
	testthat::expect_error(
		source(
			file = file.path(simulationRoot, "R", "run_omop_materialization.R"),
			local = target
		),
		NA
	)
	testthat::expect_true(is.function(target$runOmopMaterialization))
	testthat::expect_true(is.function(target$sourceOmopMaterializationFiles))
})

testthat::test_that("command-line invocations write separate success and failure logs", {
	testthat::skip_if_not_installed("duckdb")
	testthat::skip_if_not_installed("yaml")
	testthat::skip_on_os("windows")
	rscript <- file.path(R.home("bin"), "Rscript")
	testthat::skip_if_not(file.exists(rscript))
	fixture <- create_omop_logging_fixture()
	on.exit(cleanup_omop_logging_fixture(fixture = fixture), add = TRUE)
	library_paths <- paste(.libPaths(), collapse = .Platform$path.sep)
	old_directory <- setwd(simulationRoot)
	on.exit(setwd(old_directory), add = TRUE)
	run_cli <- function() {
		output <- suppressWarnings(system2(
			command = rscript,
			args = c(
				"--vanilla",
				"R/run_omop_materialization.R",
				fixture$raw,
				fixture$cdm_path,
				fixture$vocabulary$mapping_path
			),
			env = paste0("R_LIBS=", library_paths),
			stdout = TRUE,
			stderr = TRUE
		))
		status <- attr(x = output, "status")
		if (is.null(status)) {
			status <- 0L
		}
		list(output = output, status = status)
	}
	success <- run_cli()
	testthat::expect_identical(success$status, 0L)
	testthat::expect_true(any(grepl(
		"OMOP materialization run: study_omop.duckdb",
		success$output,
		fixed = TRUE
	)))
	directories <- omop_log_directories(cdm_path = fixture$cdm_path)
	testthat::expect_length(directories, 1L)
	success_log <- file.path(directories[[1]], "run.log")
	testthat::expect_length(omop_log_events(path = success_log, event = "run_completed"), 1L)
	failure <- run_cli()
	testthat::expect_false(identical(failure$status, 0L))
	testthat::expect_true(any(grepl(
		"OMOP database already exists",
		failure$output,
		fixed = TRUE
	)))
	directories <- omop_log_directories(cdm_path = fixture$cdm_path)
	testthat::expect_length(directories, 2L)
	failure_logs <- vapply(
		X = directories,
		FUN = function(directory) file.path(directory, "run.log"),
		FUN.VALUE = character(1),
		USE.NAMES = FALSE
	)
	failure_logs <- setdiff(failure_logs, success_log)
	testthat::expect_length(failure_logs, 1L)
	testthat::expect_length(
		omop_log_events(path = failure_logs[[1]], event = "run_failed"),
		1L
	)
	testthat::expect_length(
		omop_log_events(path = failure_logs[[1]], event = "run_completed"),
		0L
	)
})
