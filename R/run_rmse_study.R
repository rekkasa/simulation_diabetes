# Shared-test RMSE study --------------------------------------------------------

#' Create the study's extraction and learner settings
#'
#' @return A list containing extraction settings and S, T, and X learner settings.
createRmseSettings <- function() {
	study <- PatientLevelCausalEffect::createPlceStudySettings(
		targetId = 1001L, comparatorId = 1002L, outcomeIds = 1003L,
		removeSubjectsWithPriorOutcome = FALSE, riskWindowEnd = 365L
	)
	covariates <- FeatureExtraction::createCovariateSettings(
		useDemographicsGender = TRUE, useDemographicsAge = TRUE,
		useConditionOccurrenceAnyTimePrior = TRUE, useDrugExposureLongTerm = TRUE,
		useMeasurementValueLongTerm = TRUE, useVisitConceptCountLongTerm = TRUE,
		longTermStartDays = -365, endDays = -1,
		excludedCovariateConceptIds = c(45774751L, 1580747L),
		addDescendantsToExclude = TRUE
	)
	binary <- PatientLevelCausalEffect::createPlpOutcomeModelSettings(
		modelSettings = PatientLevelPrediction::setRidgeRegression()
	)
	meta <- PatientLevelCausalEffect::createLinearRegressionMetaModelSettings(
		lambda = NULL, nfolds = 10L, seed = 1L
	)
	learners <- list(
		S = PatientLevelCausalEffect::createSLearnerSettings(
			outcomeId = 1003L, outcomeModelSettings = binary
		),
		T = PatientLevelCausalEffect::createTLearnerSettings(
			outcomeId = 1003L, targetOutcomeModelSettings = binary,
			comparatorOutcomeModelSettings = binary
		),
		X = PatientLevelCausalEffect::createXLearnerSettings(
			outcomeId = 1003L, targetOutcomeModelSettings = binary,
			comparatorOutcomeModelSettings = binary, weightsModelSettings = binary,
			targetMetaModelSettings = meta, comparatorMetaModelSettings = meta
		)
	)
	list(study = study, covariates = covariates, learners = learners)
}

#' Extract one study cohort without accessing simulator truth
#'
#' @param connectionDetails DatabaseConnector connection details.
#' @param cohortTable Name of the results cohort table.
#' @param settings Settings returned by createRmseSettings().
#' @return A PlceData object which the caller must close.
extractRmseCohort <- function(connectionDetails, cohortTable, settings) {
	PatientLevelCausalEffect::getDbPlceData(
		connectionDetails = connectionDetails, cdmDatabaseSchema = "cdm",
		cohortDatabaseSchema = "results", cohortTable = cohortTable,
		plceStudySettings = settings$study, covariateSettings = settings$covariates
	)
}

#' Evaluate predictions only when every test person is represented exactly once
#'
#' @param predictions Learner predictions containing rowId and plce.
#' @param population Collected shared-test population.
#' @param cdmDatabasePath Materialized CDM database path.
#' @return One row of CATE metrics.
evaluateRmsePredictions <- function(predictions, population, cdmDatabasePath) {
	if (!is.data.frame(population) || nrow(population) == 0L ||
		!"rowId" %in% names(population) || anyNA(population$rowId) ||
		anyDuplicated(population$rowId) || !is.data.frame(predictions) ||
		!all(c("rowId", "plce") %in% names(predictions)) ||
		anyNA(predictions$rowId) || anyDuplicated(predictions$rowId) ||
		nrow(predictions) != nrow(population) ||
		!setequal(predictions$rowId, population$rowId)) {
		stop("Predictions must cover the shared test population exactly once.", call. = FALSE)
	}
	matched <- readPredictionTruth(
		predictions = predictions, population = population, cdmDatabasePath = cdmDatabasePath
	)
	calculateCateMetrics(predictionTruth = matched)
}

#' Validate materialized population metadata and treatment cohort counts
#'
#' @param cdmDatabasePath Materialized CDM database path.
#' @param replicateIds Training replicate identifiers.
#' @param expectedTrainN,expectedTestN Expected generated population sizes.
#' @return Selected population metadata and the configuration hash, if available.
preflightRmseStudy <- function(cdmDatabasePath, replicateIds, expectedTrainN, expectedTestN) {
	connection <- DBI::dbConnect(drv = duckdb::duckdb(), dbdir = cdmDatabasePath, read_only = TRUE)
	on.exit(DBI::dbDisconnect(conn = connection, shutdown = TRUE), add = TRUE)
	populations <- DBI::dbReadTable(
		conn = connection, name = DBI::Id(schema = "metadata", table = "population")
	)
	fields <- c("population_id", "run_id", "split", "replicate_id", "n_requested", "n_generated")
	if (!all(fields %in% names(populations)) || anyNA(populations[fields]) ||
		anyDuplicated(populations$population_id)) {
		stop("Invalid population metadata fields or keys.", call. = FALSE)
	}
	selected <- list()
	for (index in seq_len(length(replicateIds) + 1L)) {
		isTest <- index == 1L
		replicateId <- if (isTest) 0 else replicateIds[index - 1L]
		split <- if (isTest) "test" else "train"
		expectedN <- if (isTest) expectedTestN else expectedTrainN
		matches <- which(populations$split == split & populations$replicate_id == replicateId)
		if (length(matches) != 1L || (isTest && sum(populations$split == "test") != 1L)) {
			stop("Expected exactly one metadata population for ", split, " replicate ",
				replicateId, ".", call. = FALSE)
		}
		population <- populations[matches, , drop = FALSE]
		if (!is.numeric(population$n_requested) || !is.numeric(population$n_generated) ||
			population$n_requested != expectedN || population$n_generated != expectedN) {
			stop("Population size does not match expected size for ", split, " replicate ",
				replicateId, ".", call. = FALSE)
		}
		table <- if (isTest) "cohort_test_shared" else paste0("cohort_train_", replicateId)
		identifier <- DBI::dbQuoteIdentifier(conn = connection, x = DBI::Id(schema = "results", table = table))
		counts <- DBI::dbGetQuery(
			conn = connection,
			statement = paste(
				"SELECT COUNT(*) AS row_count, COUNT(subject_id) AS nonnull_count,",
				"COUNT(DISTINCT subject_id) AS person_count",
				"FROM", identifier, "WHERE cohort_definition_id IN (1001, 1002)"
			)
		)
		if (counts$row_count != expectedN || counts$nonnull_count != expectedN ||
			counts$person_count != expectedN) {
			stop("Treatment cohort size or subject keys do not match metadata: ", table, ".",
				call. = FALSE)
		}
		if (!isTest) {
			overlap <- DBI::dbGetQuery(
				conn = connection,
				statement = paste(
					"SELECT COUNT(*) AS person_count FROM", identifier, "AS train",
					"INNER JOIN results.cohort_test_shared AS test ON train.subject_id = test.subject_id",
					"WHERE train.cohort_definition_id IN (1001, 1002)",
					"AND test.cohort_definition_id IN (1001, 1002)"
				)
			)$person_count[1]
			if (overlap != 0) {
				stop("Training and shared-test treatment cohorts overlap: ", table, ".", call. = FALSE)
			}
		}
		selected[[index]] <- population
	}
	selected <- do.call(what = rbind, args = selected)
	if (length(unique(selected$run_id)) != 1L) {
		stop("Selected populations must belong to one simulator run.", call. = FALSE)
	}
	configurationHash <- NA_character_
	if (DBI::dbExistsTable(conn = connection, name = DBI::Id(schema = "metadata", table = "run"))) {
		run <- DBI::dbReadTable(conn = connection, name = DBI::Id(schema = "metadata", table = "run"))
		if (!"run_id" %in% names(run) || nrow(run) != 1L || is.na(run$run_id) ||
			run$run_id != selected$run_id[1]) {
			stop("Run metadata does not match selected populations.", call. = FALSE)
		}
		if ("population_layout" %in% names(run) &&
			(is.na(run$population_layout) || run$population_layout != "shared_test_v1")) {
			stop("Unsupported population layout.", call. = FALSE)
		}
		if ("configuration_sha256" %in% names(run)) {
			configurationHash <- as.character(run$configuration_sha256[1])
		}
	}
	if (!"seed" %in% names(selected)) {
		selected$seed <- NA_real_
	}
	list(populations = selected, configurationHash = configurationHash)
}

#' Atomically replace a completed results checkpoint
#'
#' @param results Results accumulated so far.
#' @param path Destination CSV path.
#' @return Invisibly returns the destination path.
writeRmseCheckpoint <- function(results, path) {
	temporary <- tempfile(pattern = ".results-", tmpdir = dirname(path), fileext = ".csv")
	on.exit(unlink(temporary), add = TRUE)
	utils::write.csv(x = results, file = temporary, row.names = FALSE)
	if (!file.rename(from = temporary, to = path)) {
		stop("Could not atomically replace results checkpoint: ", path, call. = FALSE)
	}
	invisible(path)
}

#' Record loaded and library-resolved package versions separately
#'
#' @param packages Package names to include in addition to loaded namespaces.
#' @return A data frame of package versions and paths, with NA for unavailable packages.
getRmsePackageVersions <- function(packages = character()) {
	packages <- sort(unique(c(packages, loadedNamespaces())))
	rows <- lapply(X = packages, FUN = function(package) {
		loaded <- package %in% loadedNamespaces()
		namespace <- if (loaded) getNamespace(package) else NULL
		installedPath <- find.package(package = package, lib.loc = .libPaths(), quiet = TRUE)
		if (length(installedPath) == 0L) {
			installedPath <- NA_character_
		}
		installedVersion <- if (is.na(installedPath)) {
			NA_character_
		} else {
			tryCatch(
				expr = as.character(utils::packageVersion(pkg = package, lib.loc = dirname(installedPath))),
				error = function(error) NA_character_
			)
		}
		data.frame(
			package = package,
			loaded_version = if (loaded) as.character(getNamespaceVersion(namespace)) else NA_character_,
			loaded_path = if (!loaded) NA_character_ else if (package == "base") {
				installedPath
			} else {
				getNamespaceInfo(ns = namespace, which = "path")
			},
			installed_version = installedVersion, installed_path = installedPath,
			stringsAsFactors = FALSE
		)
	})
	do.call(what = rbind, args = rows)
}

#' Atomically write the run's reproducibility metadata
#'
#' @param metadata Run metadata, including the actual settings object.
#' @param path Destination RDS path.
#' @return Invisibly returns the destination path.
writeRmseMetadata <- function(metadata, path) {
	temporary <- tempfile(pattern = ".metadata-", tmpdir = dirname(path), fileext = ".rds")
	on.exit(unlink(temporary), add = TRUE)
	saveRDS(object = metadata, file = temporary)
	if (!file.rename(from = temporary, to = path)) {
		stop("Could not atomically replace reproducibility metadata: ", path, call. = FALSE)
	}
	invisible(path)
}

#' Fit and evaluate S, T, and X learners on independent training replicates
#'
#' @param cdmDatabasePath Existing materialized shared-test DuckDB database.
#' @param outputDirectory New directory for model artifacts and results.csv.
#' @param replicateIds Positive training replicate identifiers, defaulting to 1 through 50.
#' @param seed Positive base seed used to derive independent learner seeds.
#' @param expectedTrainN,expectedTestN Expected generated train and shared-test sizes.
#' @return A data frame with one success or failure row per replicate and learner.
runRmseStudy <- function(
	cdmDatabasePath, outputDirectory, replicateIds = seq_len(50L), seed = 1L,
	expectedTrainN = 5000L, expectedTestN = 100000L
) {
	startedAt <- Sys.time()
	if (!is.character(cdmDatabasePath) || length(cdmDatabasePath) != 1L ||
		is.na(cdmDatabasePath) || !file.exists(cdmDatabasePath) || dir.exists(cdmDatabasePath)) {
		stop("cdmDatabasePath must name an existing database file.", call. = FALSE)
	}
	if (!is.numeric(replicateIds) || length(replicateIds) == 0L || anyNA(replicateIds) ||
		any(!is.finite(replicateIds)) || any(replicateIds < 1) ||
		any(replicateIds != floor(replicateIds)) || anyDuplicated(replicateIds) ||
		!is.numeric(seed) || length(seed) != 1L || !is.finite(seed) || seed < 1 ||
		seed != floor(seed) || seed + 3 * max(replicateIds) > .Machine$integer.max) {
		stop("replicateIds and seed must be valid positive integers within the seed range.",
			call. = FALSE)
	}
	replicateIds <- as.integer(replicateIds)
	for (size in list(expectedTrainN, expectedTestN)) {
		if (!is.numeric(size) || length(size) != 1L || !is.finite(size) ||
			size < 1 || size != floor(size) || size > .Machine$integer.max) {
			stop("Expected population sizes must be positive integers.", call. = FALSE)
		}
	}
	withr::local_seed(seed = as.integer(seed))
	if (!is.character(outputDirectory) || length(outputDirectory) != 1L ||
		is.na(outputDirectory) || !nzchar(outputDirectory) || file.exists(outputDirectory) ||
		!dir.exists(dirname(outputDirectory))) {
		stop("outputDirectory must be a new directory in an existing parent.", call. = FALSE)
	}
	metadata <- preflightRmseStudy(
		cdmDatabasePath = cdmDatabasePath, replicateIds = replicateIds,
		expectedTrainN = expectedTrainN, expectedTestN = expectedTestN
	)
	if (!dir.create(path = outputDirectory, showWarnings = FALSE)) {
		stop("Could not create new outputDirectory.", call. = FALSE)
	}
	packageNames <- c(
		"PatientLevelCausalEffect", "PatientLevelPrediction", "FeatureExtraction",
		"DatabaseConnector", "Andromeda", "DBI", "duckdb", "dplyr", "glmnet", "withr"
	)
	metadataPath <- file.path(outputDirectory, "reproducibility.rds")
	packagesAtStart <- getRmsePackageVersions(packages = packageNames)
	reproducibility <- list(
		startedAt = startedAt, endedAt = as.POSIXct(NA, tz = "UTC"), status = "running",
		configurationHash = metadata$configurationHash,
		cdmDatabasePath = normalizePath(path = cdmDatabasePath, mustWork = TRUE),
		replicateIds = replicateIds, seed = seed, expectedTrainN = expectedTrainN,
		expectedTestN = expectedTestN, populationMetadata = metadata$populations,
		settings = NULL, rVersion = R.version.string, platform = R.version$platform,
		rngKind = RNGkind(), libraryPaths = .libPaths(),
		packagesAtStart = packagesAtStart, packages = packagesAtStart
	)
	writeRmseMetadata(metadata = reproducibility, path = metadataPath)
	metadataComplete <- FALSE
	on.exit({
		if (!metadataComplete) {
			reproducibility$endedAt <- Sys.time()
			reproducibility$status <- "aborted"
			tryCatch(
				expr = {
					reproducibility$packages <- getRmsePackageVersions(packages = packageNames)
					writeRmseMetadata(metadata = reproducibility, path = metadataPath)
				},
				error = function(error) {
					message("Could not update reproducibility metadata: ", conditionMessage(error))
				}
			)
		}
	}, add = TRUE)
	settings <- createRmseSettings()
	reproducibility$settings <- settings
	reproducibility$packages <- getRmsePackageVersions(packages = packageNames)
	writeRmseMetadata(metadata = reproducibility, path = metadataPath)
	connectionDetails <- DatabaseConnector::createConnectionDetails(
		dbms = "duckdb", server = normalizePath(path = cdmDatabasePath, mustWork = TRUE)
	)
	testData <- extractRmseCohort(
		connectionDetails = connectionDetails, cohortTable = "cohort_test_shared", settings = settings
	)
	on.exit(Andromeda::close(testData), add = TRUE)
	population <- dplyr::collect(x = testData@population)
	if (nrow(population) != expectedTestN) {
		stop("Extracted shared-test population size does not match metadata.", call. = FALSE)
	}
	testSeed <- metadata$populations$seed[1]
	results <- list()
	runReplicate <- function(replicateId) {
		nTrain <- NA_integer_
		trainData <- tryCatch(
			expr = {
				data <- extractRmseCohort(
					connectionDetails = connectionDetails,
					cohortTable = paste0("cohort_train_", replicateId), settings = settings
				)
				tryCatch(
					expr = {
						nTrain <- nrow(dplyr::collect(x = data@population))
						if (nTrain != expectedTrainN) {
							stop("Extracted training population size does not match metadata.", call. = FALSE)
						}
						data
					},
					error = function(error) {
						Andromeda::close(data)
						stop(error)
					}
				)
			},
			error = function(error) error
		)
		if (!inherits(trainData, "error")) {
			on.exit(Andromeda::close(trainData), add = TRUE)
		}
		rows <- list()
		trainIndex <- which(metadata$populations$split == "train" &
			metadata$populations$replicate_id == replicateId)
		trainSeed <- metadata$populations$seed[trainIndex]
		for (learnerName in c("S", "T", "X")) {
			fitSeed <- as.integer(seed + 3 * (replicateId - 1) + match(learnerName, c("S", "T", "X")))
			stage <- "train_extraction"
			result <- tryCatch(
				expr = {
					if (inherits(trainData, "error")) {
						stop(trainData)
					}
					withr::with_seed(seed = fitSeed, code = {
						stage <- "fit"
						learner <- PatientLevelCausalEffect::createPlceLearner(
							plceSettings = settings$learners[[learnerName]]
						)
						learner$fit(
							data = trainData,
							outputDirectory = file.path(outputDirectory, paste0("replicate_", replicateId), learnerName)
						)
						stage <- "prediction"
						predictions <- learner$predict(data = testData, population = population)
						stage <- "evaluation"
						evaluateRmsePredictions(
							predictions = predictions, population = population, cdmDatabasePath = cdmDatabasePath
						)
					})
				},
				error = function(error) error
			)
			if (inherits(result, "error")) {
				row <- data.frame(
					replicate_id = replicateId, learner = learnerName, seed = fitSeed,
					train_population_seed = trainSeed, test_population_seed = testSeed,
					configuration_sha256 = metadata$configurationHash,
					n_train = nTrain,
					n_test = nrow(population), status = "failed", failure_stage = stage,
					error = conditionMessage(result), person_count = NA_integer_,
					rmse = NA_real_, mae = NA_real_, mean_error = NA_real_, correlation = NA_real_
				)
			} else {
				row <- data.frame(
					replicate_id = replicateId, learner = learnerName, seed = fitSeed,
					train_population_seed = trainSeed, test_population_seed = testSeed,
					configuration_sha256 = metadata$configurationHash,
					n_train = nTrain, n_test = nrow(population),
					status = "success", failure_stage = NA_character_, error = NA_character_, result
				)
			}
			rows[[length(rows) + 1L]] <- row
		}
		rows
	}
	for (replicateId in replicateIds) {
		results <- c(results, runReplicate(replicateId = replicateId))
		writeRmseCheckpoint(
			results = do.call(what = rbind, args = results),
			path = file.path(outputDirectory, "results.csv")
		)
	}
	results <- do.call(what = rbind, args = results)
	reproducibility$endedAt <- Sys.time()
	reproducibility$status <- if (any(results$status != "success")) "completed_with_failures" else "completed"
	reproducibility$packages <- getRmsePackageVersions(packages = packageNames)
	writeRmseMetadata(metadata = reproducibility, path = metadataPath)
	metadataComplete <- TRUE
	results
}

#' Run the command-line interface and report failed learner rows
#'
#' @param arguments Command-line arguments.
#' @return Zero for success and one if any learner failed.
runRmseStudyCli <- function(arguments) {
	if (length(arguments) != 2L) {
		stop("Usage: Rscript R/run_rmse_study.R <cdm.duckdb> <new-output-directory>", call. = FALSE)
	}
	results <- runRmseStudy(cdmDatabasePath = arguments[[1]], outputDirectory = arguments[[2]])
	if (any(results$status != "success")) {
		message(sum(results$status != "success"), " learner runs failed; see results.csv.")
		return(1L)
	}
	0L
}

if (sys.nframe() == 0L && !interactive()) {
	source(file = file.path("R", "omop_evaluation.R"))
	status <- runRmseStudyCli(arguments = commandArgs(trailingOnly = TRUE))
	quit(save = "no", status = status)
}
