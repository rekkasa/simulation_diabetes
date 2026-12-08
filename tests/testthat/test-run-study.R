study_log_paths <- function(directory) {
	list.files(
		path = file.path(directory, "study_logs"),
		pattern = "^run\\.log$",
		recursive = TRUE,
		full.names = TRUE
	)
}

read_study_log <- function(path) {
	lines <- readLines(con = path, warn = FALSE)
	events <- stringr::str_match(
		string = lines,
		pattern = " event=([^ ]+)"
	)[, 2]
	list(lines = lines, events = events)
}

study_log_field <- function(lines, field) {
	values <- stringr::str_match(
		string = lines,
		pattern = paste0(" ", field, "=(\"[^\"]*\"|[^ ]+)")
	)[, 2]
	values <- sub(pattern = "^\"", replacement = "", x = values)
	sub(pattern = "\"$", replacement = "", x = values)
}

write_study_configuration <- function(
	directory,
	name = "integration",
	overwrite = FALSE,
	stop_on_failed_calibration = FALSE,
	report_enabled = FALSE,
	pilot_n = 20L,
	train_n = 20L,
	test_n = 20L,
	replicates = 1L,
	calibrate_age_mean = NULL,
	copy_report_template = FALSE
) {
	configuration <- readConfiguration(path = configurationPath)
	configuration$configurationPath <- NULL
	configuration$run$output_directory <- directory
	configuration$run$name <- name
	configuration$run$overwrite_existing_database <- overwrite
	configuration$run$stop_on_failed_calibration <- stop_on_failed_calibration
	configuration$database$file_name <- paste0(name, ".duckdb")
	configuration$report$enabled <- report_enabled
	configuration$profiles$prototype$pilot_n <- pilot_n
	configuration$profiles$prototype$train_n <- train_n
	configuration$profiles$prototype$test_n <- test_n
	configuration$profiles$prototype$replicates <- replicates
	if (!is.null(calibrate_age_mean)) {
		configuration$calibration_targets$age_mean$lower <- calibrate_age_mean[1]
		configuration$calibration_targets$age_mean$upper <- calibrate_age_mean[2]
	}
	if (copy_report_template) {
		reportDirectory <- file.path(directory, "report")
		dir.create(path = reportDirectory, showWarnings = FALSE)
		file.copy(
			from = file.path(simulationRoot, "report", "diagnostics.qmd"),
			to = file.path(reportDirectory, "diagnostics.qmd"),
			overwrite = TRUE
		)
		configuration$report$template <- "report/diagnostics.qmd"
	}
	path <- file.path(directory, "configuration.yaml")
	yaml::write_yaml(x = configuration, file = path)
	list(path = path, configuration = configuration)
}

run_command_line <- function(arguments) {
	output <- suppressWarnings(system2(
		command = file.path(R.home("bin"), "Rscript"),
		args = vapply(
			X = arguments,
			FUN = shQuote,
			FUN.VALUE = character(1)
		),
		stdout = TRUE,
		stderr = TRUE
	))
	status <- attr(x = output, "status")
	if (is.null(status)) {
		status <- 0L
	}
	list(output = output, status = status)
}

testthat::test_that("runner writes a validated shared-test study", {
	testthat::skip_if_not_installed(pkg = "duckdb")
	configuration <- readConfiguration(path = configurationPath)
	directory <- tempfile(pattern = "shared-study-")
	dir.create(path = directory)
	on.exit(unlink(x = directory, recursive = TRUE), add = TRUE)
	configuration$configurationPath <- NULL
	configuration$run$output_directory <- directory
	configuration$run$name <- "integration"
	configuration$database$file_name <- "study.duckdb"
	configuration$report$enabled <- FALSE
	configuration$profiles$prototype$pilot_n <- 200L
	configuration$profiles$prototype$train_n <- 60L
	configuration$profiles$prototype$test_n <- 80L
	configuration$profiles$prototype$replicates <- 2L
	path <- file.path(directory, "configuration.yaml")
	yaml::write_yaml(x = configuration, file = path)
	database_path <- runStudy(configurationPath = path)
	connection <- DBI::dbConnect(
		drv = duckdb::duckdb(),
		dbdir = database_path,
		read_only = TRUE
	)
	on.exit(DBI::dbDisconnect(conn = connection, shutdown = TRUE), add = TRUE)
	metadata <- validateStudyPopulationMetadata(connection = connection)
	plan <- getStudyPopulationPlan(configuration = configuration)
	testthat::expect_equal(metadata$populations$population_id, plan$population_id)
	testthat::expect_equal(metadata$populations$seed, plan$seed)
	testthat::expect_equal(metadata$run$configuration_schema_version, 2L)
	testthat::expect_equal(metadata$run$population_layout, "shared_test_v1")
	testthat::expect_equal(metadata$run$simulator_version, "0.2.0")
	counts <- DBI::dbGetQuery(
		conn = connection,
		statement = paste(
			"SELECT population_id, count(*) AS n FROM analysis.core_dataset",
			"GROUP BY population_id ORDER BY population_id"
		)
	)
	testthat::expect_equal(
		counts$n[match(plan$population_id, counts$population_id)],
		plan$n_requested
	)
	for (index in seq_len(nrow(plan))) {
		generated <- generatePopulation(
			n = plan$n_requested[index],
			configuration = configuration,
			seed = plan$seed[index]
		)
		stored <- DBI::dbGetQuery(
			conn = connection,
			statement = paste(
				"SELECT age FROM analysis.core WHERE population_id = ?",
				"ORDER BY person_id"
			),
			params = list(plan$population_id[index])
		)
		testthat::expect_equal(stored$age, generated$core$age)
		if (plan$split[index] != "pilot") {
			ledger <- buildEventLedger(
				population = generated,
				populationId = plan$population_id[index],
				eventSeed = plan$event_seed[index],
				indexDate = configuration$omop$index_date
			)
			ledger <- ledger[order(ledger$person_id, ledger$event_key), ]
			stored_ledger <- DBI::dbGetQuery(
				conn = connection,
				statement = paste(
					"SELECT event_key, start_date FROM analysis.event_ledger",
					"WHERE population_id = ? ORDER BY person_id, event_key"
				),
				params = list(plan$population_id[index])
			)
			testthat::expect_equal(stored_ledger$event_key, ledger$event_key)
			testthat::expect_equal(stored_ledger$start_date, ledger$start_date)
		}
	}
	pilot_events <- DBI::dbGetQuery(
		conn = connection,
		statement = paste(
			"SELECT count(*) AS n FROM analysis.event_ledger",
			"WHERE population_id = ?"
		),
		params = list(plan$population_id[1])
	)
	testthat::expect_equal(pilot_events$n, 0)

	log_paths <- study_log_paths(directory)
	testthat::expect_length(log_paths, 1L)
	log <- read_study_log(log_paths[1])
	testthat::expect_false(anyNA(log$events))
	testthat::expect_identical(log$events[1], "run_started")
	testthat::expect_identical(log$events[length(log$events)], "run_completed")
	key_events <- c(
		"run_started", "study_plan", "database_opened", "metadata_written",
		"calibration_completed", "report_skipped", "analysis_views_completed",
		"database_closed", "run_completed"
	)
	key_positions <- match(key_events, log$events)
	testthat::expect_false(anyNA(key_positions))
	testthat::expect_true(all(diff(key_positions) > 0))
	started_lines <- log$lines[log$events == "population_started"]
	completed_lines <- log$lines[log$events == "population_completed"]
	testthat::expect_length(started_lines, nrow(plan))
	testthat::expect_length(completed_lines, nrow(plan))
	testthat::expect_identical(
		study_log_field(started_lines, "population_id"),
		plan$population_id
	)
	testthat::expect_equal(
		as.numeric(study_log_field(started_lines, "n_requested")),
		plan$n_requested
	)
	testthat::expect_equal(
		as.numeric(study_log_field(started_lines, "seed")),
		plan$seed
	)
	testthat::expect_equal(
		as.numeric(study_log_field(started_lines, "event_seed")),
		plan$event_seed
	)
	testthat::expect_identical(
		study_log_field(started_lines, "write_event_ledger"),
		as.character(plan$split != "pilot")
	)
	testthat::expect_identical(
		study_log_field(completed_lines, "population_id"),
		plan$population_id
	)
	testthat::expect_equal(
		as.numeric(study_log_field(completed_lines, "n_generated")),
		plan$n_requested
	)
})

testthat::test_that("overwrite refusal retains the database and logs the failure", {
	testthat::skip_if_not_installed(pkg = "duckdb")
	directory <- tempfile(pattern = "overwrite-study-")
	dir.create(path = directory)
	on.exit(unlink(x = directory, recursive = TRUE), add = TRUE)
	configuration <- write_study_configuration(directory, name = "overwrite")
	database_path <- runStudy(configurationPath = configuration$path)
	checksum <- digest::digest(file = database_path, algo = "sha256")
	testthat::expect_error(
		runStudy(configurationPath = configuration$path),
		"Database already exists"
	)
	testthat::expect_identical(
		digest::digest(file = database_path, algo = "sha256"),
		checksum
	)
	log_paths <- study_log_paths(directory)
	testthat::expect_length(log_paths, 2L)
	completed <- vapply(
		X = log_paths,
		FUN = function(path) "run_completed" %in% read_study_log(path)$events,
		FUN.VALUE = logical(1)
	)
	testthat::expect_equal(sum(completed), 1L)
	failure_log <- read_study_log(log_paths[!completed][1])
	testthat::expect_true("run_failed" %in% failure_log$events)
	testthat::expect_false("run_completed" %in% failure_log$events)
	failed_line <- failure_log$lines[failure_log$events == "run_failed"]
	testthat::expect_length(failed_line, 1L)
	testthat::expect_match(failed_line, "stage=database")
	testthat::expect_match(failed_line, "Database already exists")
})

testthat::test_that("generation errors log their stage and close the database", {
	testthat::skip_if_not_installed(pkg = "duckdb")
	directory <- tempfile(pattern = "generation-failure-")
	dir.create(path = directory)
	on.exit(unlink(x = directory, recursive = TRUE), add = TRUE)
	configuration <- write_study_configuration(
		directory,
		name = "generation_failure"
	)
	target <- environment(runStudy)
	original_generate <- get(x = "generatePopulation", envir = target)
	original_close <- get(x = "closeSimulationDatabase", envir = target)
	close_calls <- new.env(parent = emptyenv())
	close_calls$count <- 0L
	assign(
		x = "generatePopulation",
		value = function(...) stop("injected generation failure"),
		envir = target
	)
	assign(
		x = "closeSimulationDatabase",
		value = function(connection) {
			close_calls$count <- close_calls$count + 1L
			original_close(connection = connection)
		},
		envir = target
	)
	on.exit(
		{
			assign(x = "generatePopulation", value = original_generate, envir = target)
			assign(x = "closeSimulationDatabase", value = original_close, envir = target)
		},
		add = TRUE
	)
	testthat::expect_error(
		runStudy(configurationPath = configuration$path),
		"injected generation failure"
	)
	testthat::expect_gte(close_calls$count, 1L)
	log_paths <- study_log_paths(directory)
	testthat::expect_length(log_paths, 1L)
	log <- read_study_log(log_paths[1])
	failed_line <- log$lines[log$events == "run_failed"]
	testthat::expect_length(failed_line, 1L)
	testthat::expect_match(failed_line, "stage=population_generation")
	testthat::expect_match(
		failed_line,
		"population_id=\"generation_failure_pilot_0\""
	)
	testthat::expect_match(failed_line, "injected generation failure")
	testthat::expect_false("run_completed" %in% log$events)
	testthat::expect_false("database_closed" %in% log$events)
})

testthat::test_that("calibration failures are logged when the run continues", {
	testthat::skip_if_not_installed(pkg = "duckdb")
	directory <- tempfile(pattern = "calibration-continue-")
	dir.create(path = directory)
	on.exit(unlink(x = directory, recursive = TRUE), add = TRUE)
	configuration <- write_study_configuration(
		directory,
		name = "calibration_continue",
		calibrate_age_mean = c(1000, 2000)
	)
	database_path <- runStudy(configurationPath = configuration$path)
	testthat::expect_true(file.exists(database_path))
	log <- read_study_log(study_log_paths(directory)[1])
	completed_line <- log$lines[log$events == "calibration_completed"]
	testthat::expect_length(completed_line, 1L)
	testthat::expect_match(completed_line, "stop_on_failed_calibration=FALSE")
	testthat::expect_gte(
		as.numeric(study_log_field(completed_line, "failing_targets")),
		1
	)
	failed_lines <- log$lines[log$events == "calibration_target_failed"]
	testthat::expect_true("age_mean" %in% study_log_field(failed_lines, "metric_name"))
	testthat::expect_true("run_completed" %in% log$events)
})

testthat::test_that("calibration stop policy aborts the run after logging failures", {
	testthat::skip_if_not_installed(pkg = "duckdb")
	directory <- tempfile(pattern = "calibration-stop-")
	dir.create(path = directory)
	on.exit(unlink(x = directory, recursive = TRUE), add = TRUE)
	configuration <- write_study_configuration(
		directory,
		name = "calibration_stop",
		stop_on_failed_calibration = TRUE,
		calibrate_age_mean = c(1000, 2000)
	)
	testthat::expect_error(
		runStudy(configurationPath = configuration$path),
		"failed mandatory calibration targets"
	)
	log <- read_study_log(study_log_paths(directory)[1])
	testthat::expect_true("calibration_target_failed" %in% log$events)
	failed_line <- log$lines[log$events == "run_failed"]
	testthat::expect_length(failed_line, 1L)
	testthat::expect_match(failed_line, "stage=calibration")
	testthat::expect_false("run_completed" %in% log$events)
	started_lines <- log$lines[log$events == "population_started"]
	testthat::expect_length(started_lines, 1L)
})

testthat::test_that("Cairo report errors remain warnings and log a skipped report", {
	testthat::skip_if_not_installed(pkg = "duckdb")
	directory <- tempfile(pattern = "cairo-report-")
	dir.create(path = directory)
	on.exit(unlink(x = directory, recursive = TRUE), add = TRUE)
	configuration <- write_study_configuration(
		directory,
		name = "cairo_report",
		report_enabled = TRUE,
		copy_report_template = TRUE
	)
	target <- environment(runStudy)
	original_report <- get(x = "createDiagnosticsReport", envir = target)
	assign(
		x = "createDiagnosticsReport",
		value = function(...) {
			stop("svg: Cairo-based devices are not available")
		},
		envir = target
	)
	on.exit(
		assign(x = "createDiagnosticsReport", value = original_report, envir = target),
		add = TRUE
	)
	database_path <- NULL
	testthat::expect_warning(
		database_path <- runStudy(configurationPath = configuration$path),
		"no usable graphics device"
	)
	testthat::expect_true(file.exists(database_path))
	log <- read_study_log(study_log_paths(directory)[1])
	testthat::expect_true(
		all(c("report_started", "report_skipped", "run_completed") %in% log$events)
	)
	skipped_line <- log$lines[log$events == "report_skipped"]
	testthat::expect_match(skipped_line, "reason=\"graphics_device_unavailable\"")
	testthat::expect_false("run_failed" %in% log$events)
})

testthat::test_that("runner warnings and messages remain observable and are logged", {
	testthat::skip_if_not_installed(pkg = "duckdb")
	directory <- tempfile(pattern = "condition-study-")
	dir.create(path = directory)
	on.exit(unlink(x = directory, recursive = TRUE), add = TRUE)
	configuration <- write_study_configuration(directory, name = "conditions")
	target <- environment(runStudy)
	original_generate <- get(x = "generatePopulation", envir = target)
	delivered <- new.env(parent = emptyenv())
	delivered$done <- FALSE
	assign(
		x = "generatePopulation",
		value = function(...) {
			if (!delivered$done) {
				delivered$done <- TRUE
				warning("injected warning")
				message("injected message")
			}
			original_generate(...)
		},
		envir = target
	)
	on.exit(
		assign(x = "generatePopulation", value = original_generate, envir = target),
		add = TRUE
	)
	testthat::expect_warning(
		testthat::expect_message(
			runStudy(configurationPath = configuration$path),
			"injected message"
		),
		"injected warning"
	)
	log <- read_study_log(study_log_paths(directory)[1])
	condition_lines <- log$lines[log$events == "condition"]
	testthat::expect_true(
		any(grepl("injected warning", condition_lines, fixed = TRUE))
	)
	testthat::expect_true(
		any(grepl("injected message", condition_lines, fixed = TRUE))
	)
	testthat::expect_true("run_completed" %in% log$events)
})

testthat::test_that("warnings promoted to errors still abort the run", {
	testthat::skip_if_not_installed(pkg = "duckdb")
	directory <- tempfile(pattern = "promoted-warning-")
	dir.create(path = directory)
	on.exit(unlink(x = directory, recursive = TRUE), add = TRUE)
	configuration <- write_study_configuration(directory, name = "promoted_warning")
	target <- environment(runStudy)
	original_generate <- get(x = "generatePopulation", envir = target)
	assign(
		x = "generatePopulation",
		value = function(...) warning("promoted warning"),
		envir = target
	)
	old_options <- options(warn = 2)
	on.exit(
		{
			options(old_options)
			assign(x = "generatePopulation", value = original_generate, envir = target)
		},
		add = TRUE
	)
	testthat::expect_error(
		runStudy(configurationPath = configuration$path),
		"promoted warning"
	)
	log <- read_study_log(study_log_paths(directory)[1])
	testthat::expect_true(
		any(grepl("promoted warning", log$lines[log$events == "condition"], fixed = TRUE))
	)
	failed_line <- log$lines[log$events == "run_failed"]
	testthat::expect_length(failed_line, 1L)
	testthat::expect_match(failed_line, "promoted warning")
	testthat::expect_false("run_completed" %in% log$events)
})

testthat::test_that("command-line runner logs success and failure separately", {
	testthat::skip_if_not_installed(pkg = "duckdb")
	directory <- tempfile(pattern = "cli-study-")
	dir.create(path = directory)
	on.exit(unlink(x = directory, recursive = TRUE), add = TRUE)
	configuration <- write_study_configuration(
		directory,
		name = "cli",
		pilot_n = 20L,
		train_n = 10L,
		test_n = 10L,
		replicates = 1L
	)
	working_directory <- getwd()
	setwd(simulationRoot)
	on.exit(setwd(working_directory), add = TRUE)
	runner <- file.path(simulationRoot, "R", "run_study.R")
	success <- run_command_line(c(runner, configuration$path))
	testthat::expect_identical(success$status, 0L)
	testthat::expect_true(any(grepl(
		"Study run: cli",
		success$output,
		fixed = TRUE
	)))
	testthat::expect_true(any(grepl(
		"INFO population_completed",
		success$output,
		fixed = TRUE
	)))
	testthat::expect_true(file.exists(file.path(directory, "cli.duckdb")))
	log_paths <- study_log_paths(directory)
	testthat::expect_length(log_paths, 1L)
	testthat::expect_true("run_completed" %in% read_study_log(log_paths[1])$events)
	failure <- run_command_line(c(runner, configuration$path))
	testthat::expect_gt(failure$status, 0L)
	testthat::expect_true(any(grepl(
		"ERROR run_failed",
		failure$output,
		fixed = TRUE
	)))
	testthat::expect_true(any(grepl(
		"stage=database",
		failure$output,
		fixed = TRUE
	)))
	log_paths <- study_log_paths(directory)
	testthat::expect_length(log_paths, 2L)
	completed <- vapply(
		X = log_paths,
		FUN = function(path) "run_completed" %in% read_study_log(path)$events,
		FUN.VALUE = logical(1)
	)
	testthat::expect_equal(sum(completed), 1L)
	failure_log <- read_study_log(log_paths[!completed][1])
	testthat::expect_true("run_failed" %in% failure_log$events)
	testthat::expect_false("run_completed" %in% failure_log$events)
})

testthat::test_that("sourcing the runner does not start a study", {
	runner <- file.path(simulationRoot, "R", "run_study.R")
	environment <- new.env(parent = globalenv())
	testthat::expect_no_error(source(file = runner, local = environment))
	testthat::expect_true(is.function(environment$runStudy))
})
