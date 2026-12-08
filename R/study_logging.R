# Study logging ---------------------------------------------------------------

format_study_log_value <- function(value) {
	if (length(value) == 0L) {
		return("NA")
	}
	if (is.character(value)) {
		formatted <- vapply(
			X = value,
			FUN = function(element) {
				if (is.na(element)) {
					"NA"
				} else {
					encodeString(x = element, quote = "\"")
				}
			},
			FUN.VALUE = character(1),
			USE.NAMES = FALSE
		)
		return(paste(formatted, collapse = ","))
	}
	if (is.logical(value)) {
		formatted <- ifelse(
			test = is.na(value),
			yes = "NA",
			no = ifelse(test = value, yes = "TRUE", no = "FALSE")
		)
		return(paste(formatted, collapse = ","))
	}
	if (is.numeric(value)) {
		formatted <- vapply(
			X = value,
			FUN = function(element) {
				if (is.na(element)) {
					"NA"
				} else {
					format(
						x = element,
						digits = 7,
						scientific = FALSE,
						trim = TRUE,
						decimal.mark = "."
					)
				}
			},
			FUN.VALUE = character(1),
			USE.NAMES = FALSE
		)
		return(paste(formatted, collapse = ","))
	}
	encodeString(x = as.character(value), quote = "\"")
}

format_study_log_line <- function(
	logger,
	level,
	event,
	fields,
	timestamp = Sys.time()
) {
	combined <- logger$context
	if (length(fields) > 0L) {
		combined[names(fields)] <- fields
	}
	fieldText <- if (length(combined) == 0L) {
		character()
	} else {
		paste0(
			names(combined),
			"=",
			vapply(
				X = combined,
				FUN = format_study_log_value,
				FUN.VALUE = character(1),
				USE.NAMES = FALSE
			)
		)
	}
	paste(
		c(
			format(x = timestamp, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
			as.character(level),
			paste0("event=", event),
			paste0("stage=", logger$stage),
			paste0("run_id=", format_study_log_value(logger$run_id)),
			fieldText
		),
		collapse = " "
	)
}

display_width <- function(text) {
	nchar(x = text, type = "width")
}

study_console_event_fields <- function(event) {
	switch(
		EXPR = event,
		study_plan = c("pilot_n", "train_n", "test_n", "replicates"),
		database_opened = c("database_path"),
		metadata_written = character(),
		population_started = c("split", "replicate_id", "n_requested"),
		population_completed = c(
			"split",
			"replicate_id",
			"n_generated",
			"elapsed_seconds"
		),
		calibration_completed = c("passing_targets", "failing_targets"),
		calibration_target_failed = c("metric_name"),
		report_started = c("report_path"),
		report_completed = c("report_path"),
		report_skipped = c("reason"),
		analysis_views_completed = character(),
		database_closed = character(),
		stage_started = c("stage"),
		stage_completed = c(
			"stage",
			"n_people",
			"n_events",
			"n_truth",
			"n_concepts",
			"n_rows",
			"elapsed_seconds"
		),
		clinical_table_written = c("table", "n_rows"),
		ledger_mapping_started = c("n_events"),
		ledger_mapping_completed = c("n_events", "elapsed_seconds"),
		run_completed = c("elapsed_seconds"),
		run_failed = c(
			"stage",
			"component",
			"split",
			"replicate_id",
			"population_id",
			"error_class",
			"error_message",
			"elapsed_seconds"
		),
		run_aborted = c(
			"stage",
			"component",
			"split",
			"replicate_id",
			"population_id",
			"reason",
			"elapsed_seconds"
		),
		condition = c("stage", "condition_class", "condition_message")
	)
}

select_study_console_fields <- function(event, stage, context, fields) {
	selected <- study_console_event_fields(event = event)
	if (is.null(selected)) {
		values <- fields
		if (!("stage" %in% names(values))) {
			values <- c(list(stage = stage), values)
		}
		return(values)
	}
	merged <- context
	if (is.null(merged)) {
		merged <- list()
	}
	if (length(fields) > 0L) {
		merged[names(fields)] <- fields
	}
	result <- list()
	for (name in selected) {
		if (identical(name, "stage")) {
			result[["stage"]] <- stage
		} else if (name %in% names(merged)) {
			result[[name]] <- merged[[name]]
		}
	}
	result
}

format_study_console_value <- function(value) {
	if (length(value) == 0L) {
		return("NA")
	}
	if (length(value) > 1L) {
		return(paste(
			vapply(
				X = value,
				FUN = format_study_console_value,
				FUN.VALUE = character(1),
				USE.NAMES = FALSE
			),
			collapse = ","
		))
	}
	if (is.character(value)) {
		if (is.na(value)) {
			return("NA")
		}
		if (stringr::str_detect(
			string = value,
			pattern = "^[A-Za-z0-9_.:/-]+$"
		)) {
			return(value)
		}
		return(encodeString(x = value, quote = "\""))
	}
	if (is.logical(value)) {
		if (is.na(value)) {
			return("NA")
		}
		if (value) {
			return("TRUE")
		}
		return("FALSE")
	}
	if (is.numeric(value)) {
		if (is.na(value)) {
			return("NA")
		}
		return(format(
			x = value,
			digits = 7,
			scientific = FALSE,
			trim = TRUE,
			decimal.mark = "."
		))
	}
	format_study_log_value(value = value)
}

is_finite_study_number <- function(value) {
	is.numeric(value) && length(value) == 1L && is.finite(value)
}

wrap_study_console_text <- function(text, width) {
	words <- strsplit(x = text, split = "[[:space:]]+")[[1]]
	if (length(words) == 0L) {
		return(text)
	}
	lines <- character()
	current <- words[1]
	for (word in words[-1]) {
		candidate <- paste(current, word)
		if (display_width(text = candidate) <= width) {
			current <- candidate
		} else {
			lines <- c(lines, current)
			current <- word
		}
	}
	c(lines, current)
}

wrap_study_console_tokens <- function(header, tokens, width = 100L) {
	lines <- character()
	current <- header
	for (token in tokens) {
		text <- token$text
		if (length(text) == 0L || is.na(text)) {
			text <- "NA"
		}
		text <- as.character(text)
		if (!nzchar(current)) {
			current <- "  "
		}
		separator <- if (identical(current, "  ")) "" else " "
		candidate <- paste0(current, separator, text)
		if (display_width(text = candidate) <= width) {
			current <- candidate
			next
		}
		if (!identical(current, "  ")) {
			lines <- c(lines, current)
		}
		content_width <- max(width - 2L, 1L)
		if (isTRUE(token$wrappable) &&
			display_width(text = text) > content_width) {
			chunks <- wrap_study_console_text(
				text = text,
				width = content_width
			)
			lines <- c(lines, paste0("  ", chunks))
			current <- ""
		} else {
			current <- paste0("  ", text)
		}
	}
	if (nzchar(current) && !identical(current, "  ")) {
		lines <- c(lines, current)
	}
	lines
}

format_study_console_event <- function(
	logger,
	level,
	event,
	fields,
	timestamp,
	width = 100L
) {
	header <- paste0(
		format(x = timestamp, format = "%H:%M:%SZ", tz = "UTC"),
		" ",
		as.character(level),
		" ",
		event
	)
	selected <- select_study_console_fields(
		event = event,
		stage = logger$stage,
		context = logger$context,
		fields = fields
	)
	tokens <- list()
	for (name in names(selected)) {
		value <- selected[[name]]
		label <- name
		suffix <- ""
		if (identical(name, "elapsed_seconds")) {
			label <- "elapsed"
			if (is_finite_study_number(value = value)) {
				suffix <- "s"
			}
		}
		tokens <- c(
			tokens,
			list(list(
				text = paste0(
					label,
					"=",
					format_study_console_value(value = value),
					suffix
				),
				wrappable = name %in% c(
					"error_message",
					"reason",
					"condition_message"
				)
			))
		)
	}
	wrap_study_console_tokens(
		header = header,
		tokens = tokens,
		width = width
	)
}

write_study_console_event <- function(
	logger,
	level,
	event,
	fields,
	timestamp,
	width = 100L
) {
	lines <- tryCatch(
		expr = withCallingHandlers(
			format_study_console_event(
				logger = logger,
				level = level,
				event = event,
				fields = fields,
				timestamp = timestamp,
				width = width
			),
			warning = function(warning) invokeRestart("muffleWarning"),
			message = function(message) invokeRestart("muffleMessage")
		),
		error = function(error) error
	)
	if (inherits(lines, "error")) {
		write_study_log_stderr(
			paste0(
				get_invocation_label(logger = logger, capitalize = TRUE),
				" log console formatting failed: ",
				conditionMessage(lines),
				"\n"
			)
		)
		return(invisible(NULL))
	}
	write_study_log_stderr(paste0(paste(lines, collapse = "\n"), "\n"))
	invisible(NULL)
}

write_study_console_announcement <- function(label, value, width = 100L) {
	lines <- tryCatch(
		expr = withCallingHandlers(
			wrap_study_console_tokens(
				header = paste0(label, ":"),
				tokens = list(list(text = value, wrappable = FALSE)),
				width = width
			),
			warning = function(warning) invokeRestart("muffleWarning"),
			message = function(message) invokeRestart("muffleMessage")
		),
		error = function(error) error
	)
	if (inherits(lines, "error")) {
		write_study_log_stderr(paste0(label, ": ", value, "\n"))
		return(invisible(NULL))
	}
	write_study_log_stderr(paste0(paste(lines, collapse = "\n"), "\n"))
	invisible(NULL)
}

write_study_console_diagnostic <- function(text, width = 100L) {
	lines <- tryCatch(
		expr = withCallingHandlers(
			wrap_study_console_text(text = text, width = width),
			warning = function(warning) invokeRestart("muffleWarning"),
			message = function(message) invokeRestart("muffleMessage")
		),
		error = function(error) error
	)
	if (inherits(lines, "error")) {
		write_study_log_stderr(paste0(text, "\n"))
		return(invisible(NULL))
	}
	write_study_log_stderr(paste0(paste(lines, collapse = "\n"), "\n"))
	invisible(NULL)
}

get_invocation_label <- function(logger, capitalize = FALSE) {
	label <- logger$label
	if (is.null(label) || !is.character(label) || length(label) != 1L ||
		is.na(label) || !nzchar(label)) {
		label <- "study"
	}
	if (isTRUE(capitalize)) {
		label <- paste0(
			toupper(substring(text = label, first = 1L, last = 1L)),
			substring(text = label, first = 2L)
		)
	}
	label
}

handle_study_log_failure <- function(logger, event, message, required) {
	logger$active <- FALSE
	if (isTRUE(required)) {
		stop(
			"Failed to write ", get_invocation_label(logger = logger),
			" log event '", event, "': ", message,
			call. = FALSE
		)
	}
	if (!isTRUE(logger$logging_failure_reported)) {
		logger$logging_failure_reported <- TRUE
		write_study_console_diagnostic(
			paste0(
				get_invocation_label(logger = logger, capitalize = TRUE),
				" log write failed; continuing without file logging: ",
				message
			)
		)
	}
	invisible(NULL)
}

write_study_log_stderr <- function(text) {
	tryCatch(
		expr = withCallingHandlers(
			cat(text, sep = "", file = stderr()),
			warning = function(warning) invokeRestart("muffleWarning"),
			message = function(message) invokeRestart("muffleMessage")
		),
		error = function(error) NULL
	)
	invisible(NULL)
}

create_invocation_logger <- function(
	output_directory,
	run_id,
	log_subdirectory,
	start_fields,
	label,
	create_parent = TRUE
) {
	logsDirectory <- file.path(output_directory, log_subdirectory)
	if (!dir.exists(paths = logsDirectory)) {
		dir.create(
			path = logsDirectory,
			recursive = isTRUE(create_parent),
			showWarnings = FALSE
		)
	}
	if (!dir.exists(paths = logsDirectory)) {
		stop(
			"Could not create the ", label, " log directory: ", logsDirectory,
			call. = FALSE
		)
	}
	timestamp <- format(Sys.time(), format = "%Y%m%dT%H%M%SZ", tz = "UTC")
	processId <- Sys.getpid()
	invocationDirectory <- NULL
	for (counter in seq_len(9999L)) {
		candidate <- file.path(
			logsDirectory,
			sprintf(fmt = "%s_%d_%04d", timestamp, processId, counter)
		)
		if (dir.create(path = candidate, showWarnings = FALSE)) {
			invocationDirectory <- candidate
			break
		}
		if (!dir.exists(paths = candidate)) {
			stop(
				"Could not reserve a ", label, " log directory: ", candidate,
				call. = FALSE
			)
		}
	}
	if (is.null(invocationDirectory)) {
		stop(
			"Could not reserve a ", label,
			" log directory: log counter exhausted.",
			call. = FALSE
		)
	}
	path <- file.path(invocationDirectory, "run.log")
	connection <- NULL
	logger <- NULL
	tryCatch(
		expr = {
			connection <- file(
				description = path,
				open = "wt",
				encoding = "UTF-8"
			)
			logger <- new.env(parent = emptyenv())
			logger$path <- path
			logger$connection <- connection
			logger$run_id <- run_id
			logger$stage <- "setup"
			logger$context <- list()
			logger$start_elapsed <- proc.time()[["elapsed"]]
			logger$active <- TRUE
			logger$logging_failure_reported <- FALSE
			logger$label <- label
			fields <- start_fields
			fields$process_id <- processId
			fields$log_version <- 1L
			log_study_event(
				logger = logger,
				level = "INFO",
				event = "run_started",
				fields = fields,
				console = FALSE,
				required = TRUE
			)
		},
		error = function(error) {
			if (!is.null(connection)) {
				try(close(con = connection), silent = TRUE)
			}
			stop(
				"Could not initialize the ", label, " log at ", path, ": ",
				conditionMessage(error),
				call. = FALSE
			)
		}
	)
	logger
}

create_study_logger <- function(
	output_directory,
	run_id,
	configuration_path,
	database_path,
	active_profile
) {
	logger <- create_invocation_logger(
		output_directory = output_directory,
		run_id = run_id,
		log_subdirectory = "study_logs",
		start_fields = list(
			configuration_path = configuration_path,
			active_profile = active_profile,
			database_path = database_path
		),
		label = "study",
		create_parent = TRUE
	)
	write_study_console_announcement(label = "Study run", value = run_id)
	write_study_console_announcement(label = "Study log", value = logger$path)
	logger
}

create_omop_logger <- function(
	raw_database_path,
	cdm_database_path,
	mapping_path,
	overwrite
) {
	parentDirectory <- dirname(cdm_database_path)
	if (!dir.exists(paths = parentDirectory)) {
		stop(
			"OMOP materialization destination directory does not exist: ",
			parentDirectory,
			call. = FALSE
		)
	}
	logger <- create_invocation_logger(
		output_directory = parentDirectory,
		run_id = basename(cdm_database_path),
		log_subdirectory = "omop_materialization_logs",
		start_fields = list(
			raw_database_path = raw_database_path,
			cdm_database_path = cdm_database_path,
			mapping_path = mapping_path,
			overwrite = overwrite
		),
		label = "OMOP materialization",
		create_parent = FALSE
	)
	write_study_console_announcement(
		label = "OMOP materialization run",
		value = basename(cdm_database_path)
	)
	write_study_console_announcement(
		label = "OMOP materialization log",
		value = logger$path
	)
	logger
}

set_study_log_context <- function(logger, stage, fields = list()) {
	if (is.null(logger)) {
		return(invisible(NULL))
	}
	logger$stage <- stage
	logger$context <- fields
	invisible(NULL)
}

log_study_event <- function(
	logger,
	level,
	event,
	fields = list(),
	console = TRUE,
	required = FALSE
) {
	if (is.null(logger)) {
		return(invisible(NULL))
	}
	timestamp <- Sys.time()
	formatted <- tryCatch(
		expr = withCallingHandlers(
			format_study_log_line(
				logger = logger,
				level = level,
				event = event,
				fields = fields,
				timestamp = timestamp
			),
			warning = function(warning) invokeRestart("muffleWarning"),
			message = function(message) invokeRestart("muffleMessage")
		),
		error = function(error) error
	)
	if (inherits(formatted, "error")) {
		handle_study_log_failure(
			logger = logger,
			event = event,
			message = conditionMessage(formatted),
			required = required
		)
		return(invisible(NULL))
	}
	if (isTRUE(logger$active)) {
		failure <- tryCatch(
			expr = withCallingHandlers(
				{
					writeLines(
						text = formatted,
						con = logger$connection,
						sep = "\n"
					)
					flush(con = logger$connection)
					NULL
				},
				warning = function(warning) invokeRestart("muffleWarning"),
				message = function(message) invokeRestart("muffleMessage")
			),
			error = function(error) error
		)
		if (inherits(failure, "error")) {
			handle_study_log_failure(
				logger = logger,
				event = event,
				message = conditionMessage(failure),
				required = required
			)
		}
	}
	if (isTRUE(console)) {
		write_study_console_event(
			logger = logger,
			level = level,
			event = event,
			fields = fields,
			timestamp = timestamp
		)
	}
	invisible(NULL)
}

close_study_logger <- function(logger) {
	if (is.null(logger)) {
		return(invisible(NULL))
	}
	connection <- logger$connection
	logger$active <- FALSE
	logger$connection <- NULL
	if (is.null(connection)) {
		return(invisible(NULL))
	}
	failure <- tryCatch(
		expr = withCallingHandlers(
			{
				if (isOpen(con = connection)) {
					close(con = connection)
				}
				NULL
			},
			warning = function(warning) invokeRestart("muffleWarning"),
			message = function(message) invokeRestart("muffleMessage")
		),
		error = function(error) error
	)
	if (inherits(failure, "error")) {
		write_study_console_diagnostic(
			paste0(
				"Failed to close the ", get_invocation_label(logger = logger),
				" log: ",
				conditionMessage(failure)
			)
		)
	}
	invisible(NULL)
}
