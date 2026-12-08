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

#' Resolve the directory containing the simulation R scripts
#'
#' @param source_directory Explicit source directory, or NULL to search the
#'   working directory.
#' @return The normalized absolute source directory.
resolve_rmse_source_directory <- function(source_directory = NULL) {
	required <- c(
		"run_rmse_study.R", "omop_evaluation.R", "rmse_parallel_worker.R",
		"configuration.R", "duckdb_storage.R"
	)
	if (is.null(source_directory)) {
		candidates <- c(file.path(getwd(), "simulation", "R"), file.path(getwd(), "R"))
		matches <- candidates[file.exists(file.path(candidates, "run_rmse_study.R"))]
		if (!length(matches)) {
			stop("Specify sourceDirectory containing the simulation R scripts.", call. = FALSE)
		}
		source_directory <- matches[1]
	}
	if (!is.character(source_directory) || length(source_directory) != 1L ||
		is.na(source_directory) || !nzchar(source_directory) ||
		!dir.exists(source_directory)) {
		stop("sourceDirectory must name an existing directory.", call. = FALSE)
	}
	source_directory <- normalizePath(path = source_directory, mustWork = TRUE)
	missing <- required[!file.exists(file.path(source_directory, required))]
	if (length(missing)) {
		stop("sourceDirectory is missing required source files: ",
			paste(missing, collapse = ", "), ".", call. = FALSE)
	}
	source_directory
}

#' Load configuration and metadata helpers in a private environment
#'
#' @param source_directory Validated source directory.
#' @return An environment containing the metadata-validation helpers.
load_rmse_metadata_helpers <- function(source_directory) {
	helpers <- new.env(parent = baseenv())
	sys.source(file = file.path(source_directory, "configuration.R"), envir = helpers)
	sys.source(file = file.path(source_directory, "duckdb_storage.R"), envir = helpers)
	helpers
}

#' Validate materialized population metadata and treatment cohort counts
#'
#' @param cdmDatabasePath Materialized CDM database path.
#' @param replicateIds Training replicate identifiers, or NULL for all.
#' @param expectedTrainN,expectedTestN Optional expected generated sizes.
#' @param sourceDirectory Directory containing the metadata helper scripts.
#' @return Selected population metadata, resolved sizes, and study plan details.
preflightRmseStudy <- function(
	cdmDatabasePath,
	replicateIds = NULL,
	expectedTrainN = NULL,
	expectedTestN = NULL,
	sourceDirectory = NULL
) {
	sourceDirectory <- resolve_rmse_source_directory(source_directory = sourceDirectory)
	helpers <- load_rmse_metadata_helpers(source_directory = sourceDirectory)
	connection <- DBI::dbConnect(drv = duckdb::duckdb(), dbdir = cdmDatabasePath, read_only = TRUE)
	on.exit(DBI::dbDisconnect(conn = connection, shutdown = TRUE), add = TRUE)
	metadata <- helpers$validateStudyPopulationMetadata(connection = connection)
	configuration <- metadata$configuration
	plan <- metadata$plan
	profile <- helpers$getActiveProfile(configuration = configuration)
	configuredTrainN <- as.integer(profile$train_n)
	configuredTestN <- as.integer(profile$test_n)
	plannedIds <- as.integer(plan$replicate_id[plan$split == "train"])
	configuredReplicates <- length(plannedIds)
	if (is.null(replicateIds)) {
		selectedIds <- plannedIds
	} else {
		if (!is.numeric(replicateIds) || length(replicateIds) == 0L ||
			anyNA(replicateIds) || any(!is.finite(replicateIds)) ||
			any(replicateIds < 1) || any(replicateIds != floor(replicateIds))) {
			stop("replicateIds must be a nonempty numeric vector of positive whole numbers.",
				call. = FALSE)
		}
		selectedIds <- as.integer(replicateIds)
		if (anyDuplicated(selectedIds)) {
			stop("replicateIds must not contain duplicates.", call. = FALSE)
		}
		outside <- setdiff(selectedIds, plannedIds)
		if (length(outside)) {
			stop("replicateIds must be within the saved study plan training replicates: ",
				paste(plannedIds, collapse = ", "), ".", call. = FALSE)
		}
	}
	resolve_size <- function(value, configured, name) {
		if (is.null(value)) {
			return(configured)
		}
		if (!is.numeric(value) || length(value) != 1L || is.na(value) ||
			!is.finite(value) || value < 1 || value != floor(value)) {
			stop(name, " must be one positive whole number.", call. = FALSE)
		}
		if (as.numeric(value) != configured) {
			stop(name, " does not match the saved study profile: expected ",
				configured, ".", call. = FALSE)
		}
		as.integer(value)
	}
	expectedTrainN <- resolve_size(expectedTrainN, configuredTrainN, "expectedTrainN")
	expectedTestN <- resolve_size(expectedTestN, configuredTestN, "expectedTestN")
	testRow <- which(plan$split == "test")
	if (length(testRow) != 1L) {
		stop("The saved study plan must contain exactly one shared test population.",
			call. = FALSE)
	}
	trainRows <- which(plan$split == "train")
	selectedPlanRows <- c(testRow, trainRows[match(selectedIds, plan$replicate_id[trainRows])])
	populations <- metadata$populations[selectedPlanRows, , drop = FALSE]
	table_exists <- function(table) {
		count <- DBI::dbGetQuery(
			conn = connection,
			statement = paste(
				"SELECT COUNT(*) AS table_count FROM information_schema.tables",
				"WHERE table_schema = 'results' AND table_name = ?"
			),
			params = list(table)
		)$table_count[1]
		as.numeric(count) > 0
	}
	for (index in seq_len(nrow(populations))) {
		population <- populations[index, , drop = FALSE]
		isTest <- population$split == "test"
		replicateId <- population$replicate_id
		expectedN <- as.numeric(population$n_requested)
		table <- if (isTest) "cohort_test_shared" else paste0("cohort_train_", replicateId)
		if (!table_exists(table = table)) {
			stop("Required results cohort table is missing: results.", table, ".",
				call. = FALSE)
		}
		identifier <- DBI::dbQuoteIdentifier(
			conn = connection, x = DBI::Id(schema = "results", table = table)
		)
		counts <- DBI::dbGetQuery(
			conn = connection,
			statement = paste(
				"SELECT COUNT(*) AS row_count, COUNT(subject_id) AS nonnull_count,",
				"COUNT(DISTINCT subject_id) AS person_count",
				"FROM", identifier, "WHERE cohort_definition_id IN (1001, 1002)"
			)
		)
		if (as.numeric(counts$row_count[1]) != expectedN ||
			as.numeric(counts$nonnull_count[1]) != expectedN ||
			as.numeric(counts$person_count[1]) != expectedN) {
			stop("Treatment cohort counts for results.", table, " do not match metadata: ",
				"expected ", expectedN, " rows, found ", counts$row_count[1],
				" rows, ", counts$nonnull_count[1], " non-null subjects, and ",
				counts$person_count[1], " distinct subjects.", call. = FALSE)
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
			if (as.numeric(overlap) != 0) {
				stop("Training and shared-test treatment cohorts overlap: results.",
					table, " shares ", overlap, " subjects with the shared test.", call. = FALSE)
			}
		}
	}
	list(
		populations = populations,
		configurationHash = as.character(metadata$run$configuration_sha256[1]),
		active_profile = configuration$active_profile,
		configured_replicate_count = as.integer(configuredReplicates),
		replicate_ids = as.integer(selectedIds),
		expected_train_n = as.integer(configuredTrainN),
		expected_test_n = as.integer(configuredTestN)
	)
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

#' Resolve the package installations used by the study
#' @param packages Package names.
#' @return Package names, resolved versions and installation paths.
getRmseResolvedPackages <- function(packages) {
	do.call(what = rbind, args = lapply(X = packages, FUN = function(package) {
		path <- find.package(package = package, lib.loc = .libPaths(), quiet = TRUE)
		if (!length(path)) {
			return(data.frame(package = package, version = NA_character_, path = NA_character_))
		}
		data.frame(package = package,
			version = as.character(utils::packageVersion(pkg = package, lib.loc = dirname(path))),
			path = normalizePath(path = path, mustWork = TRUE))
	}))
}

#' Construct the persisted RMSE results schema
#' @return A zero-row results data frame.
emptyRmseResults <- function() {
	data.frame(replicate_id = integer(), learner = character(), seed = integer(),
		train_population_seed = numeric(), test_population_seed = numeric(),
		configuration_sha256 = character(), n_train = integer(), n_test = integer(),
		status = character(), failure_stage = character(), error = character(),
		person_count = integer(), rmse = numeric(), mae = numeric(), mean_error = numeric(),
		correlation = numeric(), attempt = integer(), worker_id = integer())
}

#' Validate persisted or worker-returned RMSE results
#' @param results Result rows.
#' @param replicateIds Valid replicate identifiers.
#' @param seed Base seed.
#' @param expectedTrainN,expectedTestN Expected population sizes.
#' @param metadata Selected population metadata and simulator configuration hash.
#' @return Invisibly returns NULL.
validateRmseResults <- function(results, replicateIds, seed, expectedTrainN, expectedTestN, metadata) {
	schema <- emptyRmseResults()
	if (!is.data.frame(results) || !identical(names(results), names(schema))) {
		stop("Invalid results schema.", call. = FALSE)
	}
	numericColumns <- names(schema)[vapply(X = schema, FUN = is.numeric, FUN.VALUE = logical(1))]
	characterColumns <- setdiff(names(schema), numericColumns)
	if (!all(vapply(X = results[numericColumns], FUN = is.numeric, FUN.VALUE = logical(1))) ||
		!all(vapply(X = results[characterColumns], FUN = is.character, FUN.VALUE = logical(1)))) {
		stop("Invalid results column types.", call. = FALSE)
	}
	if (!nrow(results)) {
		return(invisible(NULL))
	}
	learners <- c("S", "T", "X")
	keys <- c("replicate_id", "learner", "seed", "status", "attempt", "worker_id", "n_test")
	if (anyNA(results[keys]) || anyDuplicated(results[c("replicate_id", "learner")]) ||
		any(!results$replicate_id %in% replicateIds) || any(!results$learner %in% learners) ||
		any(!results$status %in% c("success", "failed")) ||
		any(!is.finite(results$attempt) | results$attempt < 1 |
			results$attempt != floor(results$attempt)) ||
		any(!is.finite(results$worker_id) | results$worker_id < 1 |
			results$worker_id != floor(results$worker_id)) ||
		any(results$seed != seed + 3 * (results$replicate_id - 1) + match(results$learner, learners)) ||
		any(results$n_test != expectedTestN)) {
		stop("Invalid results keys or provenance.", call. = FALSE)
	}
	success <- results$status == "success"
	metrics <- c("rmse", "mae", "mean_error")
	trainSeeds <- metadata$populations$seed[metadata$populations$split == "train"][
		match(results$replicate_id,
			metadata$populations$replicate_id[metadata$populations$split == "train"])]
	testSeed <- metadata$populations$seed[metadata$populations$split == "test"]
	sameValue <- function(actual, expected) {
		all((is.na(actual) & is.na(expected)) |
			(!is.na(actual) & !is.na(expected) & actual == expected))
	}
	if (!sameValue(results$train_population_seed, trainSeeds) ||
		!sameValue(results$test_population_seed, rep(testSeed, nrow(results))) ||
		!sameValue(results$configuration_sha256, rep(metadata$configurationHash, nrow(results)))) {
		stop("Invalid results population provenance.", call. = FALSE)
	}
	if (anyNA(results$n_train[success]) || any(results$n_train[success] != expectedTrainN) ||
		anyNA(results$person_count[success]) || any(results$person_count[success] != expectedTestN) ||
		any(!is.finite(as.matrix(results[success, metrics, drop = FALSE]))) ||
		any(results$rmse[success] < 0) || any(results$mae[success] < 0) ||
		any(!is.na(results$correlation) & (!is.finite(results$correlation) |
			abs(results$correlation) > 1 + 1e-12)) ||
		any(!is.na(results$failure_stage[success])) || any(!is.na(results$error[success])) ||
		anyNA(results$failure_stage[!success]) || anyNA(results$error[!success]) ||
		any(!nzchar(results$failure_stage[!success])) || any(!nzchar(results$error[!success])) ||
		any(!is.na(results$person_count[!success])) ||
		any(!is.na(as.matrix(results[!success, c(metrics, "correlation"), drop = FALSE])))) {
		stop("Invalid results metrics or failure details.", call. = FALSE)
	}
	invisible(NULL)
}

#' Run a resumable shared-test RMSE study in independent processes
#'
#' @param cdmDatabasePath Existing materialized database.
#' @param outputDirectory New output directory, or an existing study when resuming.
#' @param replicateIds Optional training replicate subset; NULL uses every
#'   training replicate in the saved plan.
#' @param seed Base learner seed.
#' @param expectedTrainN,expectedTestN Optional expected-size assertions that
#'   must match the saved study profile.
#' @param workers Number of persistent PSOCK workers.
#' @param threadsPerWorker Thread limit inherited by each worker.
#' @param resume Resume an existing study.
#' @param retryFailed Retry failed learner rows on resume.
#' @param sourceDirectory Directory containing the coordinator, evaluator,
#'   worker, and helper scripts.
#' @return One result row per completed learner.
runRmseStudy <- function(cdmDatabasePath, outputDirectory, replicateIds = NULL,
	seed = 1L, expectedTrainN = NULL, expectedTestN = NULL, workers = 2L,
	threadsPerWorker = 1L,
	resume = FALSE, retryFailed = FALSE, sourceDirectory = NULL) {
	startedAt <- Sys.time()
	if (!is.character(cdmDatabasePath) || length(cdmDatabasePath) != 1L ||
		is.na(cdmDatabasePath) || !file.exists(cdmDatabasePath) || dir.exists(cdmDatabasePath)) {
		stop("cdmDatabasePath must name an existing database file.", call. = FALSE)
	}
	if (!is.numeric(seed) || length(seed) != 1L || !is.finite(seed) || seed < 1 ||
		seed != floor(seed)) {
		stop("seed must be a valid positive integer.", call. = FALSE)
	}
	for (value in Filter(Negate(is.null), list(expectedTrainN, expectedTestN))) {
		if (!is.numeric(value) || length(value) != 1L || is.na(value) || !is.finite(value) ||
			value < 1 || value != floor(value) || value > .Machine$integer.max) {
			stop("Population sizes must be positive integers.", call. = FALSE)
		}
	}
	for (value in list(workers, threadsPerWorker)) {
		if (!is.numeric(value) || length(value) != 1L || is.na(value) || !is.finite(value) ||
			value < 1 || value != floor(value) || value > .Machine$integer.max) {
			stop("workers and threadsPerWorker must be positive integers.", call. = FALSE)
		}
	}
	if (!is.logical(resume) || length(resume) != 1L || is.na(resume) ||
		!is.logical(retryFailed) || length(retryFailed) != 1L || is.na(retryFailed) ||
		(retryFailed && !resume)) {
		stop("resume and retryFailed must be logical; retryFailed requires resume.", call. = FALSE)
	}
	if (!is.character(outputDirectory) || length(outputDirectory) != 1L ||
		is.na(outputDirectory) || !nzchar(outputDirectory) ||
		(!resume && (file.exists(outputDirectory) || !dir.exists(dirname(outputDirectory)))) ||
		(resume && !dir.exists(outputDirectory))) {
		stop("outputDirectory must be a new directory in an existing parent, or an existing study on resume.",
			call. = FALSE)
	}
	cdmDatabasePath <- normalizePath(path = cdmDatabasePath, mustWork = TRUE)
	sourceDirectory <- resolve_rmse_source_directory(source_directory = sourceDirectory)
	metadata <- preflightRmseStudy(cdmDatabasePath = cdmDatabasePath, replicateIds = replicateIds,
		expectedTrainN = expectedTrainN, expectedTestN = expectedTestN,
		sourceDirectory = sourceDirectory)
	replicateIds <- metadata$replicate_ids
	expectedTrainN <- metadata$expected_train_n
	expectedTestN <- metadata$expected_test_n
	if (seed + 3 * max(replicateIds) > .Machine$integer.max) {
		stop("replicateIds and seed must be valid positive integers within the seed range.", call. = FALSE)
	}
	message(
		"RMSE study: profile=", metadata$active_profile,
		"; training replicates=", length(replicateIds), "/", metadata$configured_replicate_count,
		"; train_n=", expectedTrainN, "; test_n=", expectedTestN,
		"; configuration_sha256=", metadata$configurationHash
	)
	workerSourceFiles <- c(
		"run_rmse_study.R", "omop_evaluation.R", "rmse_parallel_worker.R"
	)
	sourcePaths <- file.path(sourceDirectory, workerSourceFiles)
	manifestSourcePaths <- file.path(
		sourceDirectory, c(workerSourceFiles, "configuration.R", "duckdb_storage.R")
	)
	if (!requireNamespace("digest", quietly = TRUE)) {
		stop("The digest package is required for study integrity hashes.", call. = FALSE)
	}
	if (!resume && !dir.create(path = outputDirectory, showWarnings = FALSE)) {
		stop("Could not create new outputDirectory.", call. = FALSE)
	}
	outputDirectory <- normalizePath(path = outputDirectory, mustWork = TRUE)
	lockPath <- file.path(outputDirectory, ".coordinator-lock")
	if (!dir.create(path = lockPath, showWarnings = FALSE)) {
		stop("Study is locked by another coordinator or a stale lock: ", lockPath, call. = FALSE)
	}
	on.exit(unlink(x = lockPath, recursive = TRUE), add = TRUE)
	saveRDS(object = list(pid = Sys.getpid(), host = Sys.info()[["nodename"]], startedAt = startedAt),
		file = file.path(lockPath, "owner.rds"))
	manifestPath <- file.path(outputDirectory, "manifest.rds")
	checkpointPath <- file.path(outputDirectory, "results.csv")
	packageNames <- c("PatientLevelCausalEffect", "PatientLevelPrediction", "FeatureExtraction",
		"DatabaseConnector", "Andromeda", "DBI", "duckdb", "dplyr", "glmnet", "withr", "digest",
		"yaml", "tibble")
	settings <- withr::with_seed(seed = as.integer(seed), code = createRmseSettings())
	resolvedPackages <- getRmseResolvedPackages(packages = packageNames)
	manifest <- list(version = 3L, cdmDatabasePath = cdmDatabasePath,
		databaseSha256 = digest::digest(file = cdmDatabasePath, algo = "sha256"),
		sourceSha256 = vapply(X = manifestSourcePaths, FUN = function(path) {
			digest::digest(file = path, algo = "sha256")
		}, FUN.VALUE = character(1)), replicateIds = replicateIds, seed = as.integer(seed),
		expectedTrainN = as.integer(expectedTrainN), expectedTestN = as.integer(expectedTestN),
		activeProfile = metadata$active_profile,
		configuredReplicateCount = as.integer(metadata$configured_replicate_count),
		populationMetadata = metadata$populations, configurationHash = metadata$configurationHash,
		rVersion = R.version.string, rngKind = RNGkind(), libraryPaths = .libPaths(), packages = resolvedPackages,
		settings = settings, settingsHash = digest::digest(object = settings, algo = "sha256"))
	if (resume) {
		if (!file.exists(manifestPath) || !identical(readRDS(file = manifestPath), manifest)) {
			stop("Study manifest does not match the current inputs or source files.", call. = FALSE)
		}
	} else {
		writeRmseMetadata(metadata = manifest, path = manifestPath)
		writeRmseCheckpoint(results = emptyRmseResults(), path = checkpointPath)
	}
	if (!file.exists(checkpointPath)) {
		stop("Required results checkpoint is missing.", call. = FALSE)
	}
	schema <- emptyRmseResults()
	classes <- vapply(X = schema, FUN = function(column) {
		if (is.character(column)) "character" else "numeric"
	}, FUN.VALUE = character(1))
	results <- tryCatch(expr = suppressWarnings(utils::read.csv(file = checkpointPath, colClasses = classes,
		stringsAsFactors = FALSE, check.names = FALSE)), error = function(error) {
			stop("Invalid results checkpoint: ", conditionMessage(error), call. = FALSE)
		})
	learners <- c("S", "T", "X")
	validateRmseResults(results = results, replicateIds = replicateIds, seed = seed,
		expectedTrainN = expectedTrainN, expectedTestN = expectedTestN, metadata = metadata)
	metadataPath <- file.path(outputDirectory, "reproducibility.rds")
	if (resume && !file.exists(metadataPath)) {
		stop("Required reproducibility metadata is missing.", call. = FALSE)
	}
	reproducibility <- if (resume) readRDS(file = metadataPath) else list(
		startedAt = startedAt, configurationHash = metadata$configurationHash,
		cdmDatabasePath = cdmDatabasePath, replicateIds = replicateIds, seed = seed,
		expectedTrainN = expectedTrainN, expectedTestN = expectedTestN,
		activeProfile = metadata$active_profile,
		configuredReplicateCount = metadata$configured_replicate_count,
		populationMetadata = metadata$populations, settings = settings, rVersion = R.version.string,
		platform = R.version$platform, rngKind = RNGkind(), libraryPaths = .libPaths(),
		packagesAtStart = resolvedPackages, invocations = list())
	if (!is.list(reproducibility$invocations) || is.null(reproducibility$settings) ||
		!identical(digest::digest(object = reproducibility$settings, algo = "sha256"), manifest$settingsHash)) {
		stop("Invalid reproducibility metadata.", call. = FALSE)
	}
	if (resume && reproducibility$status %in% c("completed", "completed_with_failures") &&
		nrow(results) != length(replicateIds) * length(learners)) {
		stop("Completed study checkpoint is missing expected rows.", call. = FALSE)
	}
	invocation <- length(reproducibility$invocations) + 1L
	reproducibility$invocations[[invocation]] <- list(startedAt = startedAt,
		endedAt = as.POSIXct(NA, tz = "UTC"), status = "running", workers = as.integer(workers),
		threadsPerWorker = as.integer(threadsPerWorker), resume = resume, retryFailed = retryFailed)
	reproducibility$status <- "running"
	reproducibility$endedAt <- as.POSIXct(NA, tz = "UTC")
	writeRmseMetadata(metadata = reproducibility, path = metadataPath)
	complete <- FALSE
	on.exit({
		if (!complete) {
			reproducibility$status <- "aborted"
			reproducibility$endedAt <- Sys.time()
			reproducibility$invocations[[invocation]]$status <- "aborted"
			reproducibility$invocations[[invocation]]$endedAt <- reproducibility$endedAt
			try(writeRmseMetadata(metadata = reproducibility, path = metadataPath), silent = TRUE)
		}
	}, add = TRUE, after = FALSE)
	jobs <- list()
	for (replicateId in replicateIds) {
		rows <- if (is.null(results)) NULL else results[results$replicate_id == replicateId, , drop = FALSE]
		pending <- learners[!learners %in% rows$learner]
		if (retryFailed && !is.null(rows)) {
			pending <- learners[learners %in% c(pending, rows$learner[rows$status == "failed"])]
		}
		if (length(pending)) {
			previous <- if (is.null(rows) || !nrow(rows)) 0 else max(rows$attempt)
			for (learner in pending) {
				parent <- file.path(outputDirectory, paste0("replicate_", replicateId), learner)
				if (dir.exists(parent)) {
					entries <- list.files(path = parent, pattern = "^attempt_[0-9]+$")
					previous <- max(c(previous, as.numeric(sub("^attempt_", "", entries))))
				}
			}
			attempt <- previous + 1L
			for (learner in pending) {
				path <- file.path(outputDirectory, paste0("replicate_", replicateId), learner,
					paste0("attempt_", attempt))
				if (!dir.create(path = path, recursive = TRUE, showWarnings = FALSE)) {
					stop("Could not reserve attempt directory: ", path, call. = FALSE)
				}
			}
			jobs[[length(jobs) + 1L]] <- list(replicateId = replicateId,
				learnerNames = pending, attempt = as.integer(attempt))
		}
	}
	if (length(jobs)) {
		threadNames <- c("OMP_NUM_THREADS", "OPENBLAS_NUM_THREADS", "MKL_NUM_THREADS",
			"VECLIB_MAXIMUM_THREADS", "NUMEXPR_NUM_THREADS")
		oldThreads <- Sys.getenv(x = threadNames, unset = NA_character_)
		on.exit({
			for (index in seq_along(threadNames)) {
				if (is.na(oldThreads[index])) {
					Sys.unsetenv(x = threadNames[index])
				} else {
					do.call(what = Sys.setenv, args = setNames(list(oldThreads[index]), threadNames[index]))
				}
			}
		}, add = TRUE, after = FALSE)
		do.call(what = Sys.setenv, args = as.list(setNames(
			rep(as.character(threadsPerWorker), length(threadNames)), threadNames
		)))
		cluster <- parallel::makePSOCKcluster(names = min(as.integer(workers), length(jobs)))
		# After an error other workers may still be busy, so do not wait for remote cleanup.
		on.exit({
			for (node in cluster) {
				if (complete) {
					try(parallel::stopCluster(cl = structure(list(node), class = class(cluster))),
						silent = TRUE)
				}
				try(close(con = node$con), silent = TRUE)
			}
		}, add = TRUE, after = FALSE)
		config <- list(cdmDatabasePath = cdmDatabasePath, outputDirectory = outputDirectory,
			replicateIds = replicateIds, seed = as.integer(seed), expectedTrainN = as.integer(expectedTrainN),
			expectedTestN = as.integer(expectedTestN), threadsPerWorker = as.integer(threadsPerWorker),
			metadata = metadata, populationMetadata = metadata$populations,
			configurationHash = metadata$configurationHash, sourceDirectory = sourceDirectory)
		resolvePackages <- getRmseResolvedPackages
		environment(resolvePackages) <- baseenv()
		initialize <- function(paths, config, libraryPaths, packageNames, packages, settingsHash, rngKind,
			resolvePackages) {
			.libPaths(new = libraryPaths)
			if (!identical(utils::head(.libPaths(), length(libraryPaths)), libraryPaths)) {
				stop("Worker library path precedence does not match the coordinator.")
			}
			for (path in paths) {
				sys.source(file = path, envir = .GlobalEnv)
			}
			do.call(what = RNGkind, args = as.list(rngKind))
			config$settings <- withr::with_seed(seed = config$seed, code = createRmseSettings())
			if (!identical(resolvePackages(packages = packageNames), packages) ||
				!identical(digest::digest(object = config$settings, algo = "sha256"), settingsHash)) {
				stop("Worker packages or settings do not match the manifest.")
			}
			config$workerId <- Sys.getpid()
			assign(x = ".rmseWorkerState", value = initializeRmseWorker(config = config), envir = .GlobalEnv)
			NULL
		}
		environment(initialize) <- globalenv()
		closeWorker <- function() {
			if (exists(x = ".rmseWorkerState", envir = .GlobalEnv, inherits = FALSE)) {
				closeRmseWorker(state = get(x = ".rmseWorkerState", envir = .GlobalEnv))
			}
			NULL
		}
		environment(closeWorker) <- globalenv()
		on.exit({
			if (complete) {
				try(parallel::clusterCall(cl = cluster, fun = closeWorker), silent = TRUE)
			}
		}, add = TRUE, after = FALSE)
		parallel::clusterCall(cl = cluster, fun = initialize, paths = sourcePaths, config = config,
			libraryPaths = manifest$libraryPaths, packageNames = packageNames,
			packages = resolvedPackages, settingsHash = manifest$settingsHash, rngKind = manifest$rngKind,
			resolvePackages = resolvePackages)
		runJob <- function(job) {
			runRmseReplicate(replicateId = job$replicateId, learnerNames = job$learnerNames,
				attempt = job$attempt, state = get(x = ".rmseWorkerState", envir = .GlobalEnv))
		}
		environment(runJob) <- globalenv()
		for (start in seq.int(from = 1L, to = length(jobs), by = length(cluster))) {
			wave <- jobs[seq.int(from = start, to = min(start + length(cluster) - 1L, length(jobs)))]
			returned <- parallel::clusterMap(cl = cluster[seq_along(wave)], fun = runJob,
				job = wave, SIMPLIFY = FALSE)
			for (index in seq_along(wave)) {
				job <- wave[[index]]
				rows <- returned[[index]]
				if (is.list(rows) && !is.data.frame(rows)) {
					rows <- do.call(what = rbind, args = rows)
				}
				if (!is.data.frame(rows) || nrow(rows) != length(job$learnerNames) ||
					!all(c("replicate_id", "learner", "status") %in% names(rows)) ||
					anyNA(rows[c("replicate_id", "learner", "status")]) ||
					any(rows$replicate_id != job$replicateId) || anyDuplicated(rows$learner) ||
					!setequal(rows$learner, job$learnerNames) ||
					any(!rows$status %in% c("success", "failed"))) {
					stop("Worker returned invalid learner results.", call. = FALSE)
				}
				rows$attempt <- job$attempt
				validateRmseResults(results = rows, replicateIds = replicateIds, seed = seed,
					expectedTrainN = expectedTrainN, expectedTestN = expectedTestN, metadata = metadata)
				if (!is.null(results)) {
					results <- results[!(results$replicate_id == job$replicateId &
						results$learner %in% job$learnerNames), , drop = FALSE]
				}
				results <- rbind(results, rows)
			}
			results <- results[order(match(results$replicate_id, replicateIds),
				match(results$learner, learners)), , drop = FALSE]
			rownames(results) <- NULL
			writeRmseCheckpoint(results = results, path = checkpointPath)
		}
	}
	if (nrow(results) != length(replicateIds) * length(learners)) {
		stop("Study did not produce all expected learner rows.", call. = FALSE)
	}
	reproducibility$endedAt <- Sys.time()
	reproducibility$status <- if (any(results$status != "success")) "completed_with_failures" else "completed"
	reproducibility$invocations[[invocation]]$endedAt <- reproducibility$endedAt
	reproducibility$invocations[[invocation]]$status <- reproducibility$status
	writeRmseMetadata(metadata = reproducibility, path = metadataPath)
	complete <- TRUE
	results
}

#' Run the command-line interface and report failed learner rows
#'
#' @param arguments Command-line arguments.
#' @param sourceDirectory Optional absolute simulation source directory.
#' @return Zero for success and one if any learner failed.
runRmseStudyCli <- function(arguments, sourceDirectory = NULL) {
	if (length(arguments) < 2L) {
		stop("Usage: Rscript run_rmse_study.R <cdm.duckdb> <output> [--workers N] [--threads-per-worker N] [--resume] [--retry-failed]", call. = FALSE)
	}
	options <- list()
	index <- 3L
	while (index <= length(arguments)) {
		option <- arguments[index]
		if (option == "--workers" && index < length(arguments) && is.null(options$workers)) {
			index <- index + 1L
			options$workers <- suppressWarnings(as.numeric(arguments[index]))
		} else if (option == "--threads-per-worker" && index < length(arguments) &&
			is.null(options$threadsPerWorker)) {
			index <- index + 1L
			options$threadsPerWorker <- suppressWarnings(as.numeric(arguments[index]))
		} else if (option == "--resume" && is.null(options$resume)) {
			options$resume <- TRUE
		} else if (option == "--retry-failed" && is.null(options$retryFailed)) {
			options$retryFailed <- TRUE
		} else {
			stop("Unknown, repeated, or incomplete CLI option: ", option, call. = FALSE)
		}
		index <- index + 1L
	}
	if (!is.null(sourceDirectory)) {
		options$sourceDirectory <- sourceDirectory
	}
	results <- do.call(what = runRmseStudy, args = c(list(
		cdmDatabasePath = arguments[[1]], outputDirectory = arguments[[2]]
	), options))
	if (any(results$status != "success")) {
		message(sum(results$status != "success"), " learner runs failed; see results.csv.")
		return(1L)
	}
	0L
}

if (sys.nframe() == 0L && !interactive()) {
	fileArgument <- grep(pattern = "^--file=", x = commandArgs(), value = TRUE)
	sourceDirectory <- if (length(fileArgument)) {
		dirname(normalizePath(path = sub("^--file=", "", fileArgument[1]), mustWork = TRUE))
	} else {
		NULL
	}
	status <- runRmseStudyCli(arguments = commandArgs(trailingOnly = TRUE),
		sourceDirectory = sourceDirectory)
	quit(save = "no", status = status)
}
