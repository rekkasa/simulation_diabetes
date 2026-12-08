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

format_study_log_line <- function(logger, level, event, fields) {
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
			format(Sys.time(), format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
			as.character(level),
			paste0("event=", event),
			paste0("stage=", logger$stage),
			paste0("run_id=", format_study_log_value(logger$run_id)),
			fieldText
		),
		collapse = " "
	)
}

handle_study_log_failure <- function(logger, event, message, required) {
	logger$active <- FALSE
	if (isTRUE(required)) {
		stop(
			"Failed to write study log event '", event, "': ", message,
			call. = FALSE
		)
	}
	if (!isTRUE(logger$logging_failure_reported)) {
		logger$logging_failure_reported <- TRUE
		write_study_log_stderr(
			paste0(
				"Study log write failed; continuing without file logging: ",
				message,
				"\n"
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

create_study_logger <- function(
	output_directory,
	run_id,
	configuration_path,
	database_path,
	active_profile
) {
	logsDirectory <- file.path(output_directory, "study_logs")
	if (!dir.exists(paths = logsDirectory)) {
		dir.create(
			path = logsDirectory,
			recursive = TRUE,
			showWarnings = FALSE
		)
	}
	if (!dir.exists(paths = logsDirectory)) {
		stop(
			"Could not create the study log directory: ", logsDirectory,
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
				"Could not reserve a study log directory: ", candidate,
				call. = FALSE
			)
		}
	}
	if (is.null(invocationDirectory)) {
		stop(
			"Could not reserve a study log directory: log counter exhausted.",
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
			log_study_event(
				logger = logger,
				level = "INFO",
				event = "run_started",
				fields = list(
					configuration_path = configuration_path,
					active_profile = active_profile,
					database_path = database_path,
					process_id = processId,
					log_version = 1L
				),
				console = FALSE,
				required = TRUE
			)
		},
		error = function(error) {
			if (!is.null(connection)) {
				try(close(con = connection), silent = TRUE)
			}
			stop(
				"Could not initialize the study log at ", path, ": ",
				conditionMessage(error),
				call. = FALSE
			)
		}
	)
	write_study_log_stderr(
		paste0("Study log: ", path, "\n")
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
	formatted <- tryCatch(
		expr = withCallingHandlers(
			format_study_log_line(
				logger = logger,
				level = level,
				event = event,
				fields = fields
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
		write_study_log_stderr(paste0(formatted, "\n"))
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
		write_study_log_stderr(
			paste0(
				"Failed to close the study log: ",
				conditionMessage(failure),
				"\n"
			)
		)
	}
	invisible(NULL)
}
