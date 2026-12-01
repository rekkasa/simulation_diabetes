# Parallel RMSE worker ---------------------------------------------------------

#' Initialize process-local resources for an RMSE worker
#'
#' @param config List containing cdmDatabasePath, outputDirectory, settings,
#'   metadata (the result of preflightRmseStudy), expectedTrainN, expectedTestN,
#'   seed, workerId, and threadsPerWorker (a positive integer). The coordinator
#'   must source the study and evaluation helpers in each worker and keep state in the
#'   worker process rather than serialize it back to the coordinator.
#' @return Process-local state containing the extracted test data and truth.
initializeRmseWorker <- function(config) {
	threads <- config$threadsPerWorker
	if (!is.numeric(threads) || length(threads) != 1L || is.na(threads) ||
		!is.finite(threads) || threads < 1 || threads != floor(threads) ||
		threads > .Machine$integer.max) {
		stop("threadsPerWorker must be a positive integer.", call. = FALSE)
	}
	connectionDetails <- DatabaseConnector::createDbiConnectionDetails(
		dbms = "duckdb", drv = duckdb::duckdb(), dbdir = config$cdmDatabasePath,
		read_only = TRUE, bigint = "integer64", config = list(threads = as.character(threads))
	)
	testData <- extractRmseCohort(
		connectionDetails = connectionDetails, cohortTable = "cohort_test_shared",
		settings = config$settings
	)
	initialized <- FALSE
	on.exit({
		if (!initialized) {
			Andromeda::close(testData)
		}
	}, add = TRUE)
	population <- dplyr::collect(x = testData@population)
	if (nrow(population) != config$expectedTestN) {
		stop("Extracted shared-test population size does not match metadata.", call. = FALSE)
	}
	if (!"subjectId" %in% names(population) || anyNA(population$subjectId) ||
		anyDuplicated(population$subjectId)) {
		stop("Extracted shared-test population must have unique subject IDs.", call. = FALSE)
	}
	truth <- readTestTruth(population = population, cdmDatabasePath = config$cdmDatabasePath)
	state <- list2env(list(
		config = config, connectionDetails = connectionDetails, testData = testData,
		population = population, truth = truth
	), parent = emptyenv())
	initialized <- TRUE
	state
}

#' Fit and evaluate requested learners for one training replicate
#'
#' @param replicateId Training replicate identifier.
#' @param learnerNames Subset of S, T, and X to execute.
#' @param attempt Positive attempt number used to isolate model artifacts.
#' @param state Process-local state returned by initializeRmseWorker().
#' @return A data frame with one result row per requested learner, including
#'   attempt and worker_id in addition to the serial study result columns.
runRmseReplicate <- function(replicateId, learnerNames, attempt, state) {
	withr::local_preserve_seed()
	config <- state$config
	metadata <- config$metadata
	nTrain <- NA_integer_
	trainData <- tryCatch(
		expr = {
			data <- extractRmseCohort(
				connectionDetails = state$connectionDetails,
				cohortTable = paste0("cohort_train_", replicateId), settings = config$settings
			)
			tryCatch(
				expr = {
					population <- dplyr::collect(x = data@population)
					nTrain <- nrow(population)
					if (nTrain != config$expectedTrainN) {
						stop("Extracted training population size does not match metadata.", call. = FALSE)
					}
					if (!"subjectId" %in% names(population) || anyNA(population$subjectId) ||
						anyDuplicated(population$subjectId)) {
						stop("Extracted training population must have unique subject IDs.", call. = FALSE)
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
	trainIndex <- which(metadata$populations$split == "train" &
		metadata$populations$replicate_id == replicateId)
	trainSeed <- metadata$populations$seed[trainIndex]
	testSeed <- metadata$populations$seed[metadata$populations$split == "test"]
	rows <- lapply(X = learnerNames, FUN = function(learnerName) {
		fitSeed <- as.integer(config$seed + 3 * (replicateId - 1) +
			match(learnerName, c("S", "T", "X")))
		stage <- "train_extraction"
		result <- tryCatch(
			expr = {
				if (inherits(trainData, "error")) {
					stop(trainData)
				}
				withr::with_seed(seed = fitSeed, code = {
					stage <- "fit"
					learner <- PatientLevelCausalEffect::createPlceLearner(
						plceSettings = config$settings$learners[[learnerName]]
					)
					learner$fit(
						data = trainData, outputDirectory = file.path(
							config$outputDirectory, paste0("replicate_", replicateId), learnerName,
							paste0("attempt_", attempt)
						)
					)
					stage <- "prediction"
					predictions <- learner$predict(data = state$testData, population = state$population)
					stage <- "evaluation"
					population <- state$population
					if (!is.data.frame(population) || nrow(population) == 0L ||
						!"rowId" %in% names(population) || anyNA(population$rowId) ||
						anyDuplicated(population$rowId) || !is.data.frame(predictions) ||
						!all(c("rowId", "plce") %in% names(predictions)) ||
						anyNA(predictions$rowId) || anyDuplicated(predictions$rowId) ||
						nrow(predictions) != nrow(population) ||
						!setequal(predictions$rowId, population$rowId)) {
						stop("Predictions must cover the shared test population exactly once.", call. = FALSE)
					}
					matched <- matchPredictionTruth(
						predictions = predictions, truthCache = state$truth
					)
					calculateCateMetrics(predictionTruth = matched)
				})
			},
			error = function(error) error
		)
		if (inherits(result, "error")) {
			errorMessage <- conditionMessage(result)
			result <- data.frame(
				person_count = NA_integer_, rmse = NA_real_, mae = NA_real_,
				mean_error = NA_real_, correlation = NA_real_
			)
			status <- "failed"
			failureStage <- stage
		} else {
			status <- "success"
			failureStage <- NA_character_
			errorMessage <- NA_character_
		}
		data.frame(
			replicate_id = replicateId, learner = learnerName, seed = fitSeed,
			train_population_seed = trainSeed, test_population_seed = testSeed,
			configuration_sha256 = metadata$configurationHash, n_train = nTrain,
			n_test = nrow(state$population), status = status, failure_stage = failureStage,
			error = errorMessage, result, attempt = attempt, worker_id = config$workerId
		)
	})
	do.call(what = rbind, args = rows)
}

#' Close process-local worker resources
#'
#' @param state Process-local state returned by initializeRmseWorker().
#' @return Invisibly returns NULL.
closeRmseWorker <- function(state) {
	if (!is.null(state$testData)) {
		testData <- state$testData
		state$testData <- NULL
		Andromeda::close(testData)
	}
	invisible(NULL)
}
