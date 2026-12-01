# Study runner ----------------------------------------------------------------

sourceSimulationFiles <- function() {
	for (file in c(
		"configuration.R", "random_draws.R", "generate_baseline.R",
		"generate_truth.R", "event_ledger.R", "validation.R", "duckdb_storage.R", "calibration.R",
		"diagnostics_report.R"
	)) {
		source(file.path("R", file))
	}
}

runStudy <- function(configurationPath = "configuration.yaml") {
	configuration <- readConfiguration(path = configurationPath)
	profile <- getActiveProfile(configuration = configuration)
	directory <- configuration$run$output_directory
	dir.create(path = directory, recursive = TRUE, showWarnings = FALSE)
	databasePath <- file.path(directory, configuration$database$file_name)
	connection <- openSimulationDatabase(
		path = databasePath,
		overwrite = configuration$run$overwrite_existing_database
	)
	on.exit(closeSimulationDatabase(connection = connection), add = TRUE)
	runId <- configuration$run$name
	writeRunMetadata(
		connection = connection,
		runId = runId,
		configuration = configuration,
		configurationText = readConfigurationText(path = configurationPath),
		configurationHash = hashConfiguration(path = configurationPath)
	)

	pilotId <- paste(runId, "pilot", "0", sep = "_")
	pilot <- generatePopulation(
		n = profile$pilot_n,
		configuration = configuration,
		seed = configuration$run$base_seed
	)
	validatePopulation(population = pilot, configuration = configuration)
	writePopulationMetadata(
		connection = connection,
		runId = runId,
		populationId = pilotId,
		split = "pilot",
		replicateId = 0,
		seed = configuration$run$base_seed,
		nRequested = profile$pilot_n,
		nGenerated = nrow(pilot$core)
	)
	pilot$priorHhfEventTimes <- NULL
	writePopulation(
		connection = connection,
		population = pilot,
		populationId = pilotId,
		storeDiagnostics = "pilot" %in% configuration$run$store_internal_diagnostics_for,
		eventSeed = configuration$run$base_seed + configuration$omop$event_seed_offset,
		indexDate = configuration$omop$index_date,
		writeEventLedger = FALSE
	)
	metrics <- evaluateCalibration(
		populationId = pilotId,
		population = pilot,
		configuration = configuration
	)
	writeCalibrationMetrics(connection = connection, metrics = metrics)
	if (isTRUE(configuration$report$enabled)) {
		reportPath <- file.path(
			directory,
			paste(runId, configuration$report$output_file_suffix, sep = "_")
		)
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
			}
		)
	}
	if (configuration$run$stop_on_failed_calibration && !calibrationPasses(metrics)) {
		stop("Pilot population failed mandatory calibration targets.", call. = FALSE)
	}

	for (replicateId in seq_len(profile$replicates)) {
		writeStudyPopulation(
			connection = connection,
			runId = runId,
			split = "train",
			replicateId = replicateId,
			n = profile$train_n,
			seed = configuration$run$base_seed + replicateId * 2L - 1L,
			configuration = configuration
		)
		writeStudyPopulation(
			connection = connection,
			runId = runId,
			split = "test",
			replicateId = replicateId,
			n = profile$test_n,
			seed = configuration$run$base_seed + replicateId * 2L,
			configuration = configuration
		)
	}
	createAnalysisViews(connection = connection)
	invisible(databasePath)
}

writeStudyPopulation <- function(
	connection,
	runId,
	split,
	replicateId,
	n,
	seed,
	configuration
) {
	populationId <- paste(runId, split, replicateId, sep = "_")
	population <- generatePopulation(n = n, configuration = configuration, seed = seed)
	validatePopulation(population = population, configuration = configuration)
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
	writePopulation(
		connection = connection,
		population = population,
		populationId = populationId,
		storeDiagnostics = split %in% configuration$run$store_internal_diagnostics_for,
		eventSeed = seed + configuration$omop$event_seed_offset,
		indexDate = configuration$omop$index_date
	)
}

if (identical(environment(), globalenv()) && !interactive()) {
	sourceSimulationFiles()
	arguments <- commandArgs(trailingOnly = TRUE)
	configurationPath <- if (length(arguments) == 0) "configuration.yaml" else arguments[1]
	runStudy(configurationPath = configurationPath)
}
