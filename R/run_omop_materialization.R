# OMOP materialization runner -------------------------------------------------

sourceOmopMaterializationFiles <- function() {
	for (file in c(
		"study_logging.R", "configuration.R", "duckdb_storage.R", "omop_mapping.R",
		"omop_vocabulary.R", "omop_cdm.R", "omop_validation.R"
	)) {
		source(file.path("R", file))
	}
}

runOmopMaterialization <- function(
	rawDatabasePath,
	cdmDatabasePath,
	mappingPath = "mapping.yaml",
	overwrite = FALSE
) {
	logger <- create_omop_logger(
		raw_database_path = rawDatabasePath,
		cdm_database_path = cdmDatabasePath,
		mapping_path = mappingPath,
		overwrite = overwrite
	)
	terminal_event_attempted <- FALSE
	on.exit(
		expr = {
			if (!isTRUE(terminal_event_attempted)) {
				log_study_event(
					logger = logger,
					level = "ERROR",
					event = "run_aborted",
					fields = list(
						reason = "Run terminated before a terminal event was recorded.",
						elapsed_seconds = proc.time()[["elapsed"]] - logger$start_elapsed
					)
				)
			}
			close_study_logger(logger = logger)
		},
		add = TRUE
	)
	tryCatch(
		expr = withCallingHandlers(
			materializeOmopCdm(
				rawDatabasePath = rawDatabasePath,
				cdmDatabasePath = cdmDatabasePath,
				mappingPath = mappingPath,
				overwrite = overwrite,
				logger = logger
			),
			warning = function(warning) {
				log_study_event(
					logger = logger,
					level = "WARN",
					event = "condition",
					fields = list(
						condition_class = class(warning)[1],
						condition_message = conditionMessage(warning)
					),
					console = FALSE
				)
			},
			message = function(message) {
				log_study_event(
					logger = logger,
					level = "INFO",
					event = "condition",
					fields = list(
						condition_class = class(message)[1],
						condition_message = conditionMessage(message)
					),
					console = FALSE
				)
			}
		),
		error = function(error) {
			terminal_event_attempted <<- TRUE
			log_study_event(
				logger = logger,
				level = "ERROR",
				event = "run_failed",
				fields = list(
					error_class = class(error)[1],
					error_message = conditionMessage(error),
					elapsed_seconds = proc.time()[["elapsed"]] - logger$start_elapsed
				)
			)
			stop(error)
		}
	)
	terminal_event_attempted <- TRUE
	set_study_log_context(logger = logger, stage = "complete")
	log_study_event(
		logger = logger,
		level = "INFO",
		event = "run_completed",
		fields = list(
			elapsed_seconds = proc.time()[["elapsed"]] - logger$start_elapsed
		)
	)
	invisible(cdmDatabasePath)
}

if (sys.nframe() == 0L && !interactive()) {
	sourceOmopMaterializationFiles()
	arguments <- commandArgs(trailingOnly = TRUE)
	if (length(arguments) < 2L || length(arguments) > 3L) {
		stop(
			"Usage: Rscript R/run_omop_materialization.R <raw.duckdb> <cdm.duckdb> [mapping.yaml]",
			call. = FALSE
		)
	}
	runOmopMaterialization(
		rawDatabasePath = arguments[[1]],
		cdmDatabasePath = arguments[[2]],
		mappingPath = if (length(arguments) == 3L) arguments[[3]] else "mapping.yaml",
		overwrite = FALSE
	)
}
