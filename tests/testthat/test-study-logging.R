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

format_console_timestamp <- function() {
	as.POSIXct("2026-12-08 10:12:36", tz = "UTC")
}

create_console_logger <- function() {
	logger <- new.env(parent = emptyenv())
	logger$run_id <- "test_run"
	logger$stage <- "population_persistence"
	logger$context <- list(
		population_id = "population_1",
		split = "train",
		replicate_id = 43L
	)
	logger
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
		console = TRUE
	)
	close_study_logger(logger = logger)
	testthat::expect_identical(.Random.seed, seed_before)
	testthat::expect_identical(RNGkind(), rng_before)
	testthat::expect_identical(options(), options_before)
})

testthat::test_that(
	"compact summaries keep key population fields within width",
	{
	logger <- create_console_logger()
	lines <- format_study_console_event(
		logger = logger,
		level = "INFO",
		event = "population_completed",
		fields = list(
			population_id = "primary_dgp_rmse_study_shared_test_train_43",
			n_generated = 500L,
			elapsed_seconds = 0.79
		),
		timestamp = format_console_timestamp()
	)
	testthat::expect_length(lines, 1L)
	testthat::expect_identical(
		lines,
		paste0(
			"10:12:36Z INFO population_completed split=train",
			" replicate_id=43 n_generated=500 elapsed=0.79s"
		)
	)
	testthat::expect_lte(nchar(lines, type = "width"), 100L)
	testthat::expect_false(grepl("population_id", lines, fixed = TRUE))
})

testthat::test_that(
	"console fields prefer event values and handle unknown events",
	{
	logger <- create_console_logger()
	lines <- format_study_console_event(
		logger = logger,
		level = "INFO",
		event = "population_started",
		fields = list(split = "test", replicate_id = 2L, n_requested = 80L),
		timestamp = format_console_timestamp()
	)
	summary <- paste(lines, collapse = " ")
	testthat::expect_match(summary, "split=test", fixed = TRUE)
	testthat::expect_match(summary, "replicate_id=2", fixed = TRUE)
	testthat::expect_match(summary, "n_requested=80", fixed = TRUE)
	testthat::expect_false(grepl("population_1", summary, fixed = TRUE))

	unknown <- format_study_console_event(
		logger = logger,
		level = "WARN",
		event = "custom_event",
		fields = list(detail = "value"),
		timestamp = format_console_timestamp()
	)
	testthat::expect_identical(
		unknown,
		paste0(
			"10:12:36Z WARN custom_event",
			" stage=population_persistence detail=value"
		)
	)
})

testthat::test_that(
	"console summaries wrap long text and escape control characters",
	{
	logger <- create_console_logger()
	lines <- format_study_console_event(
		logger = logger,
		level = "ERROR",
		event = "run_failed",
		fields = list(
			error_class = "simpleError",
			error_message = paste(
				"Database already exists at",
				"output/a_very_long_database_file_name.duckdb and",
				"cannot be overwritten safely"
			),
			elapsed_seconds = 12.3
		),
		timestamp = format_console_timestamp()
	)
	testthat::expect_gt(length(lines), 1L)
	testthat::expect_true(any(grepl(
		"overwritten safely",
		lines,
		fixed = TRUE
	)))
	testthat::expect_lte(max(nchar(lines, type = "width")), 100L)

	long_id <- paste(rep("x", 120L), collapse = "")
	token_lines <- format_study_console_event(
		logger = logger,
		level = "ERROR",
		event = "run_failed",
		fields = list(
			error_class = "simpleError",
			error_message = long_id,
			elapsed_seconds = 1
		),
		timestamp = format_console_timestamp()
	)
	testthat::expect_true(any(grepl(long_id, token_lines, fixed = TRUE)))
	testthat::expect_true(any(nchar(token_lines, type = "width") > 100L))

	testthat::expect_identical(
		format_study_console_value("line1\nline2"),
		"\"line1\\nline2\""
	)
	testthat::expect_identical(
		nchar(format_study_console_value("漢字"), type = "width"),
		6L
	)
})

testthat::test_that("console summaries do not change complete file records", {
	directory <- create_logger_test_directory()
	on.exit(unlink(x = directory, recursive = TRUE), add = TRUE)
	logger <- create_test_logger(directory)
	set_study_log_context(
		logger = logger,
		stage = "population_persistence",
		fields = list(
			population_id = "population_1",
			split = "train",
			replicate_id = 2L
		)
	)
	console <- capture.output(
		{
			log_study_event(
				logger = logger,
				level = "INFO",
				event = "population_completed",
				fields = list(
					n_generated = 60L,
					elapsed_seconds = 2.1
				)
			)
			log_study_event(
				logger = logger,
				level = "INFO",
				event = "hidden_event",
				console = FALSE
			)
		},
		type = "message"
	)
	close_study_logger(logger = logger)
	testthat::expect_true(any(grepl(
		paste0(
			"population_completed split=train replicate_id=2",
			" n_generated=60 elapsed=2.1s"
		),
		console,
		fixed = TRUE
	)))
	testthat::expect_false(any(grepl("hidden_event", console, fixed = TRUE)))
	testthat::expect_false(any(grepl("population_id", console, fixed = TRUE)))
	lines <- readLines(con = logger$path, warn = FALSE)
	record <- lines[grepl("event=population_completed", lines, fixed = TRUE)]
	testthat::expect_length(record, 1L)
	testthat::expect_match(record, "population_id=\"population_1\"")
	testthat::expect_match(record, "n_generated=60")
	testthat::expect_match(record, "elapsed_seconds=2.1")
	testthat::expect_true(any(grepl("event=hidden_event", lines, fixed = TRUE)))
})

testthat::test_that(
	"console progress continues after file logging fails once",
	{
	directory <- create_logger_test_directory()
	on.exit(unlink(x = directory, recursive = TRUE), add = TRUE)
	logger <- create_test_logger(directory)
	original_connection <- logger$connection
	logger$connection <- file(description = logger$path, open = "r")
	close(con = original_connection)
	set_study_log_context(
		logger = logger,
		stage = "population_persistence",
		fields = list(split = "train", replicate_id = 1L)
	)
	messages <- capture.output(
		{
			log_study_event(
				logger = logger,
				level = "INFO",
				event = "population_completed",
				fields = list(
					n_generated = 10L,
					elapsed_seconds = 0.5
				)
			)
			log_study_event(
				logger = logger,
				level = "INFO",
				event = "run_completed",
				fields = list(elapsed_seconds = 1.5)
			)
		},
		type = "message"
	)
	testthat::expect_length(
		grep("Study log write failed", messages, fixed = TRUE),
		1L
	)
	testthat::expect_true(any(grepl(
		"population_completed",
		messages,
		fixed = TRUE
	)))
	testthat::expect_true(any(grepl("elapsed=0.5s", messages, fixed = TRUE)))
	testthat::expect_true(any(grepl("run_completed", messages, fixed = TRUE)))
	testthat::expect_true(any(grepl("elapsed=1.5s", messages, fixed = TRUE)))
	close_study_logger(logger = logger)
})

testthat::test_that("console formatter failures leave file logging active", {
	directory <- create_logger_test_directory()
	on.exit(unlink(x = directory, recursive = TRUE), add = TRUE)
	logger <- create_test_logger(directory)
	target <- environment(log_study_event)
	original_format <- get(x = "format_study_console_event", envir = target)
	assign(
		x = "format_study_console_event",
		value = function(...) stop("injected console failure"),
		envir = target
	)
	on.exit(
		assign(
			x = "format_study_console_event",
			value = original_format,
			envir = target
		),
		add = TRUE
	)
	messages <- capture.output(
		log_study_event(
			logger = logger,
			level = "INFO",
			event = "console_failure_event"
		),
		type = "message"
	)
	testthat::expect_true(any(grepl(
		"console formatting failed",
		messages,
		fixed = TRUE
	)))
	testthat::expect_true(isTRUE(logger$active))
	close_study_logger(logger = logger)
	lines <- readLines(con = logger$path, warn = FALSE)
	testthat::expect_true(any(grepl(
		"event=console_failure_event",
		lines,
		fixed = TRUE
	)))
})
