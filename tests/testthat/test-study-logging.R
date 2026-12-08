create_logger_test_directory <- function() {
	directory <- tempfile(pattern = "study-logging-")
	dir.create(path = directory)
	directory
}

create_test_logger <- function(directory, run_id = "test_run") {
	create_study_logger(
		output_directory = directory,
		run_id = run_id,
		configuration_path = file.path(directory, "configuration.yaml"),
		database_path = file.path(directory, "study.duckdb"),
		active_profile = "prototype"
	)
}

testthat::test_that("each invocation reserves a separate log", {
	directory <- create_logger_test_directory()
	on.exit(unlink(x = directory, recursive = TRUE), add = TRUE)
	logger_one <- create_test_logger(directory, run_id = "first")
	log_study_event(
		logger = logger_one,
		level = "INFO",
		event = "first_event",
		console = FALSE
	)
	logger_two <- create_test_logger(directory, run_id = "second")
	log_study_event(
		logger = logger_two,
		level = "INFO",
		event = "second_event",
		console = FALSE
	)
	close_study_logger(logger = logger_one)
	close_study_logger(logger = logger_two)
	testthat::expect_false(identical(logger_one$path, logger_two$path))
	testthat::expect_true(dir.exists(paths = dirname(logger_one$path)))
	testthat::expect_true(dir.exists(paths = dirname(logger_two$path)))
	first_lines <- readLines(con = logger_one$path, warn = FALSE)
	second_lines <- readLines(con = logger_two$path, warn = FALSE)
	testthat::expect_true(any(grepl("first_event", first_lines, fixed = TRUE)))
	testthat::expect_false(any(grepl("second_event", first_lines, fixed = TRUE)))
	testthat::expect_true(any(grepl("second_event", second_lines, fixed = TRUE)))
	testthat::expect_false(any(grepl("first_event", second_lines, fixed = TRUE)))
})

testthat::test_that("events are formatted as one escaped record per line", {
	directory <- create_logger_test_directory()
	on.exit(unlink(x = directory, recursive = TRUE), add = TRUE)
	logger <- create_test_logger(directory)
	set_study_log_context(
		logger = logger,
		stage = "custom_stage",
		fields = list(population_id = "population_1", replicate_id = 2L)
	)
	log_study_event(
		logger = logger,
		level = "WARN",
		event = "sample_event",
		fields = list(
			text = "line1\nline2",
			number = 2.5,
			flag = TRUE,
			count = 7L
		),
		console = FALSE
	)
	close_study_logger(logger = logger)
	lines <- readLines(con = logger$path, warn = FALSE)
	testthat::expect_length(lines, 2L)
	testthat::expect_match(
		lines[2],
		paste0(
			"^[0-9]{4}-[0-9]{2}-[0-9]{2}T[0-9]{2}:[0-9]{2}:[0-9]{2}Z",
			" WARN event=sample_event stage=custom_stage",
			" run_id=\"test_run\" population_id=\"population_1\"",
			" replicate_id=2 text=\"line1\\\\nline2\"",
			" number=2.5 flag=TRUE count=7$"
		)
	)
})

testthat::test_that("log records are readable after flushing and closure", {
	directory <- create_logger_test_directory()
	on.exit(unlink(x = directory, recursive = TRUE), add = TRUE)
	logger <- create_test_logger(directory)
	log_study_event(
		logger = logger,
		level = "INFO",
		event = "flushed_event",
		console = FALSE
	)
	flushed_lines <- readLines(con = logger$path, warn = FALSE)
	testthat::expect_true(any(grepl("flushed_event", flushed_lines, fixed = TRUE)))
	close_study_logger(logger = logger)
	closed_lines <- readLines(con = logger$path, warn = FALSE)
	testthat::expect_identical(closed_lines, flushed_lines)
})

testthat::test_that("logger initialization fails clearly when the log cannot be created", {
	directory <- create_logger_test_directory()
	on.exit(unlink(x = directory, recursive = TRUE), add = TRUE)
	writeLines(text = "not a directory", con = file.path(directory, "study_logs"))
	testthat::expect_error(
		create_test_logger(directory),
		"Could not create the study log directory"
	)
})

testthat::test_that("later log write failures are reported once and do not mask conditions", {
	directory <- create_logger_test_directory()
	on.exit(unlink(x = directory, recursive = TRUE), add = TRUE)
	logger <- create_test_logger(directory)
	original_connection <- logger$connection
	logger$connection <- file(description = logger$path, open = "r")
	close(con = original_connection)
	messages <- capture.output(
		{
			log_study_event(
				logger = logger,
				level = "INFO",
				event = "first_failed_event",
				console = FALSE
			)
			log_study_event(
				logger = logger,
				level = "INFO",
				event = "second_failed_event",
				console = FALSE
			)
		},
		type = "message"
	)
	testthat::expect_length(
		grep("Study log write failed", messages, fixed = TRUE),
		1L
	)
	lines <- readLines(con = logger$path, warn = FALSE)
	testthat::expect_false(any(grepl("first_failed_event", lines, fixed = TRUE)))
	testthat::expect_false(any(grepl("second_failed_event", lines, fixed = TRUE)))
	observed <- tryCatch(
		expr = {
			log_study_event(
				logger = logger,
				level = "INFO",
				event = "third_failed_event",
				console = FALSE
			)
			stop("original study error")
		},
		error = function(error) conditionMessage(error)
	)
	testthat::expect_identical(observed, "original study error")
	close_study_logger(logger = logger)
})

testthat::test_that("logger operations preserve RNG state and global options", {
	directory <- create_logger_test_directory()
	on.exit(unlink(x = directory, recursive = TRUE), add = TRUE)
	set.seed(20261208)
	seed_before <- .Random.seed
	rng_before <- RNGkind()
	options_before <- options()
	logger <- create_test_logger(directory)
	set_study_log_context(
		logger = logger,
		stage = "reproducibility",
		fields = list(population_id = "population_1")
	)
	log_study_event(
		logger = logger,
		level = "INFO",
		event = "reproducibility_event",
		fields = list(number = 1.5),
		console = FALSE
	)
	close_study_logger(logger = logger)
	testthat::expect_identical(.Random.seed, seed_before)
	testthat::expect_identical(RNGkind(), rng_before)
	testthat::expect_identical(options(), options_before)
})
