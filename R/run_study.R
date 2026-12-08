# Study runner ----------------------------------------------------------------

sourceSimulationFiles <- function() {
	for (file in c(
		"study_logging.R", "configuration.R", "random_draws.R", "generate_baseline.R",
		"generate_truth.R", "event_ledger.R", "validation.R", "duckdb_storage.R", "calibration.R",
		"diagnostics_report.R"
	)) {
		source(file.path("R", file))
	}
}

runStudy <- function(configurationPath = "configuration.yaml") {
	configuration <- readConfiguration(path = configurationPath)
	directory <- configuration$run$output_directory
	dir.create(path = directory, recursive = TRUE, showWarnings = FALSE)
	if (!dir.exists(paths = directory)) {
		stop("Could not create the output directory: ", directory, call. = FALSE)
	}
	databasePath <- file.path(directory, configuration$database$file_name)
	logger <- create_study_logger(
		output_directory = directory,
		run_id = configuration$run$name,
		configuration_path = configuration$configurationPath,
		database_path = databasePath,
		active_profile = configuration$active_profile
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
			run_study_body(
				configuration = configuration,
				configuration_path = configurationPath,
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
	invisible(databasePath)
}

run_study_body <- function(configuration, configuration_path, logger) {
	profile <- getActiveProfile(configuration = configuration)
	plan <- getStudyPopulationPlan(configuration = configuration)
	set_study_log_context(logger = logger, stage = "study_plan")
	log_study_event(
		logger = logger,
		level = "INFO",
		event = "study_plan",
		fields = list(
			pilot_n = profile$pilot_n,
			train_n = profile$train_n,
			test_n = profile$test_n,
			replicates = profile$replicates,
			base_seed = configuration$run$base_seed
		)
	)
	directory <- configuration$run$output_directory
	databasePath <- file.path(directory, configuration$database$file_name)
	connection <- NULL
	on.exit(
		expr = {
			if (!is.null(connection)) {
				failure <- tryCatch(
					expr = withCallingHandlers(
						{
							closeSimulationDatabase(connection = connection)
							NULL
						},
						warning = function(warning) invokeRestart("muffleWarning"),
						message = function(message) invokeRestart("muffleMessage")
					),
					error = function(error) error
				)
				if (inherits(failure, "error")) {
					tryCatch(
						expr = {
							cat(
								"Failed to close the simulation database during cleanup: ",
								conditionMessage(failure),
								"\n",
								sep = "",
								file = stderr()
							)
						},
						error = function(error) NULL
					)
				}
			}
		},
		add = TRUE
	)
	set_study_log_context(logger = logger, stage = "database")
	connection <- openSimulationDatabase(
		path = databasePath,
		overwrite = configuration$run$overwrite_existing_database
	)
	log_study_event(
		logger = logger,
		level = "INFO",
		event = "database_opened",
		fields = list(database_path = databasePath)
	)
	runId <- configuration$run$name
	configurationHash <- hashConfiguration(path = configuration_path)
	set_study_log_context(logger = logger, stage = "metadata")
	writeRunMetadata(
		connection = connection,
		runId = runId,
		configuration = configuration,
		configurationText = readConfigurationText(path = configuration_path),
		configurationHash = configurationHash
	)
	log_study_event(
		logger = logger,
		level = "INFO",
		event = "metadata_written",
		fields = list(configuration_hash = configurationHash)
	)

	pilotId <- plan$population_id[1]
	pilotContext <- list(
		population_id = pilotId,
		split = plan$split[1],
		replicate_id = plan$replicate_id[1]
	)
	set_study_log_context(
		logger = logger,
		stage = "population_generation",
		fields = pilotContext
	)
	log_study_event(
		logger = logger,
		level = "INFO",
		event = "population_started",
		fields = list(
			population_id = pilotId,
			split = plan$split[1],
			replicate_id = plan$replicate_id[1],
			n_requested = plan$n_requested[1],
			seed = plan$seed[1],
			event_seed = plan$event_seed[1],
			write_event_ledger = FALSE
		)
	)
	pilotStarted <- proc.time()[["elapsed"]]
	pilot <- generatePopulation(
		n = profile$pilot_n,
		configuration = configuration,
		seed = plan$seed[1]
	)
	set_study_log_context(
		logger = logger,
		stage = "population_validation",
		fields = pilotContext
	)
	validatePopulation(population = pilot, configuration = configuration)
	set_study_log_context(
		logger = logger,
		stage = "population_persistence",
		fields = pilotContext
	)
	writePopulationMetadata(
		connection = connection,
		runId = runId,
		populationId = pilotId,
		split = "pilot",
		replicateId = 0,
		seed = plan$seed[1],
		nRequested = profile$pilot_n,
		nGenerated = nrow(pilot$core)
	)
	pilot$priorHhfEventTimes <- NULL
	writePopulation(
		connection = connection,
		population = pilot,
		populationId = pilotId,
		storeDiagnostics = "pilot" %in% configuration$run$store_internal_diagnostics_for,
		eventSeed = plan$event_seed[1],
		indexDate = configuration$omop$index_date,
		writeEventLedger = FALSE
	)
	log_study_event(
		logger = logger,
		level = "INFO",
		event = "population_completed",
		fields = list(
			population_id = pilotId,
			n_generated = nrow(pilot$core),
			elapsed_seconds = proc.time()[["elapsed"]] - pilotStarted
		)
	)

	set_study_log_context(
		logger = logger,
		stage = "calibration",
		fields = list(population_id = pilotId)
	)
	metrics <- evaluateCalibration(
		populationId = pilotId,
		population = pilot,
		configuration = configuration
	)
	writeCalibrationMetrics(connection = connection, metrics = metrics)
	log_study_event(
		logger = logger,
		level = "INFO",
		event = "calibration_completed",
		fields = list(
			passing_targets = sum(metrics$passes_target),
			failing_targets = sum(!metrics$passes_target),
			stop_on_failed_calibration = isTRUE(
				configuration$run$stop_on_failed_calibration
			)
		)
	)
	for (metricName in metrics$metric_name[!metrics$passes_target]) {
		log_study_event(
			logger = logger,
			level = "WARN",
			event = "calibration_target_failed",
			fields = list(metric_name = metricName)
		)
	}
	set_study_log_context(
		logger = logger,
		stage = "report",
		fields = list(population_id = pilotId)
	)
	if (isTRUE(configuration$report$enabled)) {
		reportPath <- file.path(
			directory,
			paste(runId, configuration$report$output_file_suffix, sep = "_")
		)
		log_study_event(
			logger = logger,
			level = "INFO",
			event = "report_started",
			fields = list(report_path = reportPath)
		)
		reportSkipped <- FALSE
		tryCatch(
			expr = createDiagnosticsReport(
				connection = connection,
				populationId = pilotId,
				outputPath = reportPath,
				configuration = configuration
			),
			error = function(error) {
				if (!stringr::str_detect(
					string = conditionMessage(error),
					pattern = "svg: Cairo-based devices are not available"
				)) {
					stop(error)
				}
				warning(
					"Pilot diagnostics report skipped: no usable graphics device. ",
					"Install Cairo support for R to render the report.",
					call. = FALSE
				)
				reportSkipped <<- TRUE
			}
		)
		if (reportSkipped) {
			log_study_event(
				logger = logger,
				level = "WARN",
				event = "report_skipped",
				fields = list(
					report_path = reportPath,
					reason = "graphics_device_unavailable"
				),
				console = FALSE
			)
		} else {
			log_study_event(
				logger = logger,
				level = "INFO",
				event = "report_completed",
				fields = list(report_path = reportPath)
			)
		}
	} else {
		log_study_event(
			logger = logger,
			level = "INFO",
			event = "report_skipped",
			fields = list(reason = "report_disabled")
		)
	}
	if (configuration$run$stop_on_failed_calibration && !calibrationPasses(metrics)) {
		set_study_log_context(
			logger = logger,
			stage = "calibration",
			fields = list(population_id = pilotId)
		)
		stop("Pilot population failed mandatory calibration targets.", call. = FALSE)
	}

	for (index in seq.int(from = 2L, to = nrow(plan))) {
		writeStudyPopulation(
			connection = connection,
			runId = runId,
			populationId = plan$population_id[index],
			split = plan$split[index],
			replicateId = plan$replicate_id[index],
			n = plan$n_requested[index],
			seed = plan$seed[index],
			eventSeed = plan$event_seed[index],
			configuration = configuration,
			logger = logger
		)
	}
	set_study_log_context(logger = logger, stage = "analysis_views")
	createAnalysisViews(connection = connection)
	log_study_event(
		logger = logger,
		level = "INFO",
		event = "analysis_views_completed"
	)
	set_study_log_context(logger = logger, stage = "database_close")
	closeSimulationDatabase(connection = connection)
	connection <- NULL
	log_study_event(
		logger = logger,
		level = "INFO",
		event = "database_closed"
	)
	databasePath
}

writeStudyPopulation <- function(
	connection,
	runId,
	populationId,
	split,
	replicateId,
	n,
	seed,
	eventSeed,
	configuration,
	logger = NULL
) {
	populationContext <- list(
		population_id = populationId,
		split = split,
		replicate_id = replicateId
	)
	set_study_log_context(
		logger = logger,
		stage = "population_generation",
		fields = populationContext
	)
	log_study_event(
		logger = logger,
		level = "INFO",
		event = "population_started",
		fields = list(
			population_id = populationId,
			split = split,
			replicate_id = replicateId,
			n_requested = n,
			seed = seed,
			event_seed = eventSeed,
			write_event_ledger = TRUE
		)
	)
	started <- proc.time()[["elapsed"]]
	population <- generatePopulation(n = n, configuration = configuration, seed = seed)
	set_study_log_context(
		logger = logger,
		stage = "population_validation",
		fields = populationContext
	)
	validatePopulation(population = population, configuration = configuration)
	set_study_log_context(
		logger = logger,
		stage = "population_persistence",
		fields = populationContext
	)
	writePopulationMetadata(
		connection = connection,
		runId = runId,
		populationId = populationId,
		split = split,
		replicateId = replicateId,
		seed = seed,
		nRequested = n,
		nGenerated = nrow(population$core)
	)
	result <- withVisible(
		writePopulation(
			connection = connection,
			population = population,
			populationId = populationId,
			storeDiagnostics = split %in% configuration$run$store_internal_diagnostics_for,
			eventSeed = eventSeed,
			indexDate = configuration$omop$index_date
		)
	)
	log_study_event(
		logger = logger,
		level = "INFO",
		event = "population_completed",
		fields = list(
			population_id = populationId,
			n_generated = nrow(population$core),
			elapsed_seconds = proc.time()[["elapsed"]] - started
		)
	)
	if (result$visible) {
		result$value
	} else {
		invisible(result$value)
	}
}

if (sys.nframe() == 0L && !interactive()) {
	sourceSimulationFiles()
	arguments <- commandArgs(trailingOnly = TRUE)
	configurationPath <- if (length(arguments) == 0) "configuration.yaml" else arguments[1]
	runStudy(configurationPath = configurationPath)
}
