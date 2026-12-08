# RMSE database-backed configuration fixtures ---------------------------------

newRmseRunner <- function() {
	runner <- new.env(parent = parent.frame())
	sys.source(
		file = file.path(simulationRoot, "R", "run_rmse_study.R"),
		envir = runner
	)
	runner
}

rmseFixtureConfiguration <- function(trainN, testN, replicates, activeProfile) {
	configuration <- yaml::read_yaml(
		file = file.path(simulationRoot, "configuration_rmse_study.yaml")
	)
	configuration$active_profile <- activeProfile
	configuration$profiles[[activeProfile]] <- list(
		pilot_n = 20L,
		train_n = as.integer(trainN),
		test_n = as.integer(testN),
		replicates = as.integer(replicates)
	)
	configuration$run$name <- paste0("rmse_config_test_", activeProfile)
	configuration
}

writeRmseCohortTable <- function(connection, table, n, offset, noiseRows = 0L) {
	data <- tibble::tibble(
		subject_id = seq.int(from = offset + 1L, length.out = n),
		cohort_definition_id = rep(c(1001L, 1002L), length.out = n)
	)
	if (noiseRows > 0L) {
		data <- rbind(
			data,
			tibble::tibble(
				subject_id = seq.int(from = offset + n + 1L, length.out = noiseRows),
				cohort_definition_id = rep(1003L, noiseRows)
			)
		)
	}
	writeTable(
		connection = connection,
		schema = "results",
		table = table,
		data = data
	)
}

createRmseFixture <- function(
	trainN = 500L,
	testN = 1000L,
	replicates = 3L,
	activeProfile = "rmse_study",
	noiseRows = 4L
) {
	configuration <- rmseFixtureConfiguration(
		trainN = trainN, testN = testN, replicates = replicates,
		activeProfile = activeProfile
	)
	plan <- getStudyPopulationPlan(configuration = configuration)
	configurationText <- yaml::as.yaml(x = configuration)
	configurationHash <- digest::digest(object = configurationText, algo = "sha256")
	path <- tempfile(pattern = "rmse-fixture-", fileext = ".duckdb")
	connection <- DBI::dbConnect(
		drv = duckdb::duckdb(),
		dbdir = path,
		read_only = FALSE
	)
	on.exit({
		if (DBI::dbIsValid(dbObj = connection)) {
			DBI::dbDisconnect(conn = connection, shutdown = TRUE)
		}
	}, add = TRUE)
	DBI::dbExecute(conn = connection, statement = "CREATE SCHEMA metadata")
	DBI::dbExecute(conn = connection, statement = "CREATE SCHEMA results")
	writeRunMetadata(
		connection = connection,
		runId = configuration$run$name,
		configuration = configuration,
		configurationText = configurationText,
		configurationHash = configurationHash
	)
	for (index in seq_len(nrow(plan))) {
		writePopulationMetadata(
			connection = connection,
			runId = plan$run_id[index],
			populationId = plan$population_id[index],
			split = plan$split[index],
			replicateId = plan$replicate_id[index],
			seed = plan$seed[index],
			nRequested = plan$n_requested[index],
			nGenerated = plan$n_requested[index]
		)
	}
	writeRmseCohortTable(
		connection = connection,
		table = "cohort_test_shared",
		n = as.integer(testN),
		offset = 0L,
		noiseRows = as.integer(noiseRows)
	)
	for (replicateId in seq_len(replicates)) {
		writeRmseCohortTable(
			connection = connection,
			table = paste0("cohort_train_", replicateId),
			n = as.integer(trainN),
			offset = as.integer(testN) + (replicateId - 1L) * as.integer(trainN)
		)
	}
	DBI::dbDisconnect(conn = connection, shutdown = TRUE)
	list(
		path = path,
		configuration = configuration,
		plan = plan,
		configurationHash = configurationHash,
		trainN = as.integer(trainN),
		testN = as.integer(testN),
		replicates = as.integer(replicates)
	)
}

mutateRmseFixture <- function(path, statement, params = list()) {
	connection <- DBI::dbConnect(
		drv = duckdb::duckdb(),
		dbdir = path,
		read_only = FALSE
	)
	on.exit(DBI::dbDisconnect(conn = connection, shutdown = TRUE), add = TRUE)
	DBI::dbExecute(conn = connection, statement = statement, params = params)
	invisible(NULL)
}

rmseSourceDirectory <- function() {
	file.path(simulationRoot, "R")
}

rmseCompletedResults <- function(fixture, seed = 1L) {
	learners <- c("S", "T", "X")
	testSeed <- fixture$plan$seed[fixture$plan$split == "test"]
	rows <- list()
	for (replicateId in seq_len(fixture$replicates)) {
		trainSeed <- fixture$plan$seed[
			fixture$plan$split == "train" & fixture$plan$replicate_id == replicateId
		]
		for (index in seq_along(learners)) {
			rows[[length(rows) + 1L]] <- data.frame(
				replicate_id = as.integer(replicateId),
				learner = learners[index],
				seed = as.integer(seed + 3L * (replicateId - 1L) + index),
				train_population_seed = trainSeed,
				test_population_seed = testSeed,
				configuration_sha256 = fixture$configurationHash,
				n_train = fixture$trainN,
				n_test = fixture$testN,
				status = "success",
				failure_stage = NA_character_,
				error = NA_character_,
				person_count = fixture$testN,
				rmse = 1,
				mae = 0.5,
				mean_error = 0,
				correlation = 0.5,
				attempt = 1L,
				worker_id = 1L,
				stringsAsFactors = FALSE
			)
		}
	}
	do.call(what = rbind, args = rows)
}

# Preflight resolution --------------------------------------------------------

testthat::test_that("preflight resolves sizes and replicates from the saved profile", {
	testthat::skip_if_not_installed("duckdb")
	fixture <- createRmseFixture()
	on.exit(unlink(x = fixture$path), add = TRUE)
	runner <- newRmseRunner()
	resolved <- runner$preflightRmseStudy(
		cdmDatabasePath = fixture$path,
		sourceDirectory = rmseSourceDirectory()
	)
	testthat::expect_identical(resolved$expected_train_n, 500L)
	testthat::expect_identical(resolved$expected_test_n, 1000L)
	testthat::expect_identical(resolved$expected_train_n, fixture$trainN)
	testthat::expect_identical(resolved$replicate_ids, seq_len(fixture$replicates))
	testthat::expect_identical(
		resolved$configured_replicate_count,
		fixture$replicates
	)
	testthat::expect_identical(resolved$active_profile, "rmse_study")
	testthat::expect_identical(resolved$configurationHash, fixture$configurationHash)
	testthat::expect_identical(
		resolved$populations$split,
		c("test", rep("train", fixture$replicates))
	)
	testthat::expect_equal(
		resolved$populations$n_requested,
		c(fixture$testN, rep(fixture$trainN, fixture$replicates))
	)
})

testthat::test_that("independent fixtures resolve their own active profiles", {
	testthat::skip_if_not_installed("duckdb")
	first <- createRmseFixture(trainN = 500L, testN = 1000L, replicates = 3L)
	second <- createRmseFixture(
		trainN = 120L, testN = 75L, replicates = 5L,
		activeProfile = "alternate"
	)
	on.exit(unlink(x = first$path), add = TRUE)
	on.exit(unlink(x = second$path), add = TRUE)
	runner <- newRmseRunner()
	resolvedFirst <- runner$preflightRmseStudy(
		cdmDatabasePath = first$path,
		sourceDirectory = rmseSourceDirectory()
	)
	resolvedSecond <- runner$preflightRmseStudy(
		cdmDatabasePath = second$path,
		sourceDirectory = rmseSourceDirectory()
	)
	testthat::expect_identical(resolvedFirst$expected_train_n, 500L)
	testthat::expect_identical(resolvedFirst$expected_test_n, 1000L)
	testthat::expect_identical(resolvedFirst$replicate_ids, 1:3)
	testthat::expect_identical(resolvedSecond$expected_train_n, 120L)
	testthat::expect_identical(resolvedSecond$expected_test_n, 75L)
	testthat::expect_identical(resolvedSecond$replicate_ids, 1:5)
	testthat::expect_identical(resolvedSecond$active_profile, "alternate")
	testthat::expect_identical(
		resolvedSecond$configured_replicate_count,
		5L
	)
})

testthat::test_that("replicate subsets preserve the caller's order", {
	testthat::skip_if_not_installed("duckdb")
	fixture <- createRmseFixture()
	on.exit(unlink(x = fixture$path), add = TRUE)
	runner <- newRmseRunner()
	allIds <- runner$preflightRmseStudy(
		cdmDatabasePath = fixture$path,
		sourceDirectory = rmseSourceDirectory()
	)
	testthat::expect_identical(allIds$replicate_ids, 1:3)
	subset <- runner$preflightRmseStudy(
		cdmDatabasePath = fixture$path,
		replicateIds = c(3, 1),
		sourceDirectory = rmseSourceDirectory()
	)
	testthat::expect_identical(subset$replicate_ids, c(3L, 1L))
	testthat::expect_identical(subset$populations$split, c("test", "train", "train"))
	testthat::expect_identical(subset$populations$replicate_id, c(0L, 3L, 1L))
})

testthat::test_that("explicit size assertions and replicate validation are strict", {
	testthat::skip_if_not_installed("duckdb")
	fixture <- createRmseFixture()
	on.exit(unlink(x = fixture$path), add = TRUE)
	runner <- newRmseRunner()
	matched <- runner$preflightRmseStudy(
		cdmDatabasePath = fixture$path,
		replicateIds = 2L,
		expectedTrainN = 500L,
		expectedTestN = 1000L,
		sourceDirectory = rmseSourceDirectory()
	)
	testthat::expect_identical(matched$expected_train_n, 500L)
	testthat::expect_identical(matched$expected_test_n, 1000L)
	testthat::expect_identical(matched$replicate_ids, 2L)
	testthat::expect_error(
		runner$preflightRmseStudy(
			cdmDatabasePath = fixture$path,
			expectedTrainN = 5000L,
			sourceDirectory = rmseSourceDirectory()
		),
		"expectedTrainN does not match the saved study profile: expected 500"
	)
	testthat::expect_error(
		runner$preflightRmseStudy(
			cdmDatabasePath = fixture$path,
			expectedTestN = 100000L,
			sourceDirectory = rmseSourceDirectory()
		),
		"expectedTestN does not match the saved study profile: expected 1000"
	)
	testthat::expect_error(
		runner$preflightRmseStudy(
			cdmDatabasePath = fixture$path,
			expectedTrainN = 0,
			sourceDirectory = rmseSourceDirectory()
		),
		"expectedTrainN must be one positive whole number"
	)
	testthat::expect_error(
		runner$preflightRmseStudy(
			cdmDatabasePath = fixture$path,
			replicateIds = c(1, 1),
			sourceDirectory = rmseSourceDirectory()
		),
		"replicateIds must not contain duplicates"
	)
	testthat::expect_error(
		runner$preflightRmseStudy(
			cdmDatabasePath = fixture$path,
			replicateIds = numeric(),
			sourceDirectory = rmseSourceDirectory()
		),
		"replicateIds must be a nonempty numeric vector"
	)
	testthat::expect_error(
		runner$preflightRmseStudy(
			cdmDatabasePath = fixture$path,
			replicateIds = c(0, 1),
			sourceDirectory = rmseSourceDirectory()
		),
		"replicateIds must be a nonempty numeric vector"
	)
	testthat::expect_error(
		runner$preflightRmseStudy(
			cdmDatabasePath = fixture$path,
			replicateIds = 1.5,
			sourceDirectory = rmseSourceDirectory()
		),
		"replicateIds must be a nonempty numeric vector"
	)
	testthat::expect_error(
		runner$preflightRmseStudy(
			cdmDatabasePath = fixture$path,
			replicateIds = c(1, 4),
			sourceDirectory = rmseSourceDirectory()
		),
		"replicateIds must be within the saved study plan training replicates: 1, 2, 3"
	)
})

# Saved metadata validation ---------------------------------------------------

testthat::test_that("malformed or inconsistent saved configuration fails", {
	testthat::skip_if_not_installed("duckdb")
	runner <- newRmseRunner()
	malformed <- createRmseFixture()
	on.exit(unlink(x = malformed$path), add = TRUE)
	mutateRmseFixture(
		path = malformed$path,
		statement = "UPDATE metadata.run SET configuration_yaml = '['"
	)
	testthat::expect_error(
		runner$preflightRmseStudy(
			cdmDatabasePath = malformed$path,
			sourceDirectory = rmseSourceDirectory()
		),
		"malformed configuration YAML"
	)
	badHash <- createRmseFixture()
	on.exit(unlink(x = badHash$path), add = TRUE)
	mutateRmseFixture(
		path = badHash$path,
		statement = "UPDATE metadata.run SET configuration_sha256 = 'bad-hash'"
	)
	testthat::expect_error(
		runner$preflightRmseStudy(
			cdmDatabasePath = badHash$path,
			sourceDirectory = rmseSourceDirectory()
		),
		"run does not match stored configuration"
	)
	missingTable <- createRmseFixture()
	on.exit(unlink(x = missingTable$path), add = TRUE)
	mutateRmseFixture(
		path = missingTable$path,
		statement = "DROP TABLE metadata.population"
	)
	testthat::expect_error(
		runner$preflightRmseStudy(
			cdmDatabasePath = missingTable$path,
			sourceDirectory = rmseSourceDirectory()
		),
		"missing or unreadable metadata.population"
	)
})

testthat::test_that("missing, duplicate, and mismatched population rows fail", {
	testthat::skip_if_not_installed("duckdb")
	runner <- newRmseRunner()
	missingTest <- createRmseFixture()
	on.exit(unlink(x = missingTest$path), add = TRUE)
	mutateRmseFixture(
		path = missingTest$path,
		statement = "DELETE FROM metadata.population WHERE split = 'test'"
	)
	testthat::expect_error(
		runner$preflightRmseStudy(
			cdmDatabasePath = missingTest$path,
			sourceDirectory = rmseSourceDirectory()
		),
		"missing, duplicate, or malformed populations"
	)
	duplicate <- createRmseFixture()
	on.exit(unlink(x = duplicate$path), add = TRUE)
	mutateRmseFixture(
		path = duplicate$path,
		statement = paste(
			"UPDATE metadata.population SET population_id = (",
			"SELECT population_id FROM metadata.population WHERE split = 'test')",
			"WHERE split = 'train' AND replicate_id = 1"
		)
	)
	testthat::expect_error(
		runner$preflightRmseStudy(
			cdmDatabasePath = duplicate$path,
			sourceDirectory = rmseSourceDirectory()
		),
		"missing, duplicate, or malformed populations"
	)
	requested <- createRmseFixture()
	on.exit(unlink(x = requested$path), add = TRUE)
	mutateRmseFixture(
		path = requested$path,
		statement = paste(
			"UPDATE metadata.population SET n_requested = 499",
			"WHERE split = 'train' AND replicate_id = 1"
		)
	)
	testthat::expect_error(
		runner$preflightRmseStudy(
			cdmDatabasePath = requested$path,
			sourceDirectory = rmseSourceDirectory()
		),
		paste0(
			"train replicate 1 has n_requested 499;",
			" the saved study plan expects 500"
		)
	)
	generated <- createRmseFixture()
	on.exit(unlink(x = generated$path), add = TRUE)
	mutateRmseFixture(
		path = generated$path,
		statement = paste(
			"UPDATE metadata.population SET n_generated = 497",
			"WHERE split = 'train' AND replicate_id = 3"
		)
	)
	testthat::expect_error(
		runner$preflightRmseStudy(
			cdmDatabasePath = generated$path,
			sourceDirectory = rmseSourceDirectory()
		),
		paste0(
			"train replicate 3 has n_generated 497;",
			" the saved study plan expects 500"
		)
	)
})

# Treatment cohort validation -------------------------------------------------

testthat::test_that("missing cohort tables and bad treatment counts fail", {
	testthat::skip_if_not_installed("duckdb")
	runner <- newRmseRunner()
	missingCohort <- createRmseFixture()
	on.exit(unlink(x = missingCohort$path), add = TRUE)
	mutateRmseFixture(
		path = missingCohort$path,
		statement = "DROP TABLE results.cohort_train_2"
	)
	testthat::expect_error(
		runner$preflightRmseStudy(
			cdmDatabasePath = missingCohort$path,
			sourceDirectory = rmseSourceDirectory()
		),
		"Required results cohort table is missing: results.cohort_train_2"
	)
	short <- createRmseFixture()
	on.exit(unlink(x = short$path), add = TRUE)
	mutateRmseFixture(
		path = short$path,
		statement = paste(
			"DELETE FROM results.cohort_test_shared",
			"WHERE cohort_definition_id = 1001 AND subject_id = 1"
		)
	)
	testthat::expect_error(
		runner$preflightRmseStudy(
			cdmDatabasePath = short$path,
			sourceDirectory = rmseSourceDirectory()
		),
		paste(
			"Treatment cohort counts for results.cohort_test_shared do not match",
			"metadata: expected 1000 rows"
		)
	)
	nullSubject <- createRmseFixture()
	on.exit(unlink(x = nullSubject$path), add = TRUE)
	mutateRmseFixture(
		path = nullSubject$path,
		statement = paste(
			"UPDATE results.cohort_test_shared SET subject_id = NULL",
			"WHERE cohort_definition_id = 1001 AND subject_id = 1"
		)
	)
	testthat::expect_error(
		runner$preflightRmseStudy(
			cdmDatabasePath = nullSubject$path,
			sourceDirectory = rmseSourceDirectory()
		),
		"Treatment cohort counts for results.cohort_test_shared do not match"
	)
	duplicateSubject <- createRmseFixture()
	on.exit(unlink(x = duplicateSubject$path), add = TRUE)
	mutateRmseFixture(
		path = duplicateSubject$path,
		statement = paste(
			"UPDATE results.cohort_test_shared SET subject_id = 1",
			"WHERE cohort_definition_id IN (1001, 1002) AND subject_id = 1000"
		)
	)
	testthat::expect_error(
		runner$preflightRmseStudy(
			cdmDatabasePath = duplicateSubject$path,
			sourceDirectory = rmseSourceDirectory()
		),
		"Treatment cohort counts for results.cohort_test_shared do not match"
	)
})

testthat::test_that("training and shared-test treatment cohorts must not overlap", {
	testthat::skip_if_not_installed("duckdb")
	fixture <- createRmseFixture()
	on.exit(unlink(x = fixture$path), add = TRUE)
	runner <- newRmseRunner()
	noisy <- runner$preflightRmseStudy(
		cdmDatabasePath = fixture$path,
		sourceDirectory = rmseSourceDirectory()
	)
	testthat::expect_identical(noisy$expected_test_n, 1000L)
	mutateRmseFixture(
		path = fixture$path,
		statement = paste(
			"UPDATE results.cohort_train_1 SET subject_id = 1",
			"WHERE subject_id = 1001"
		)
	)
	testthat::expect_error(
		runner$preflightRmseStudy(
			cdmDatabasePath = fixture$path,
			sourceDirectory = rmseSourceDirectory()
		),
		"Training and shared-test treatment cohorts overlap: results.cohort_train_1"
	)
})

# Coordinator manifest and resume ---------------------------------------------

testthat::test_that("the coordinator persists resolved inputs in a version 3 manifest", {
	testthat::skip_if_not_installed("duckdb")
	fixture <- createRmseFixture()
	on.exit(unlink(x = fixture$path), add = TRUE)
	runner <- newRmseRunner()
	runner$createRmseSettings <- function() list(stub = "settings")
	runner$writeRmseCheckpoint <- function(results, path) {
		stop("stop after manifest")
	}
	outputDirectory <- tempfile(pattern = "rmse-study-")
	on.exit(unlink(x = outputDirectory, recursive = TRUE), add = TRUE)
	testthat::expect_error(
		runner$runRmseStudy(
			cdmDatabasePath = fixture$path,
			outputDirectory = outputDirectory,
			workers = 1L,
			sourceDirectory = rmseSourceDirectory()
		),
		"stop after manifest"
	)
	manifest <- readRDS(file = file.path(outputDirectory, "manifest.rds"))
	sourceDirectory <- rmseSourceDirectory()
	sourceFiles <- c(
		"run_rmse_study.R", "omop_evaluation.R", "rmse_parallel_worker.R",
		"configuration.R", "duckdb_storage.R"
	)
	sourcePaths <- file.path(sourceDirectory, sourceFiles)
	testthat::expect_identical(manifest$version, 3L)
	testthat::expect_identical(manifest$replicateIds, 1:3)
	testthat::expect_identical(manifest$expectedTrainN, 500L)
	testthat::expect_identical(manifest$expectedTestN, 1000L)
	testthat::expect_identical(manifest$activeProfile, "rmse_study")
	testthat::expect_identical(manifest$configuredReplicateCount, 3L)
	testthat::expect_identical(manifest$configurationHash, fixture$configurationHash)
	testthat::expect_setequal(names(manifest$sourceSha256), sourcePaths)
	testthat::expect_equal(
		unname(manifest$sourceSha256),
		unname(vapply(
			X = sourcePaths,
			FUN = function(path) digest::digest(file = path, algo = "sha256"),
			FUN.VALUE = character(1)
		))
	)
	testthat::expect_true(all(c("yaml", "tibble") %in% manifest$packages$package))
	testthat::expect_identical(
		manifest$populationMetadata$split,
		c("test", "train", "train", "train")
	)
})

testthat::test_that("resume requires a matching version 3 manifest and completed rows", {
	testthat::skip_if_not_installed("duckdb")
	fixture <- createRmseFixture()
	on.exit(unlink(x = fixture$path), add = TRUE)
	runner <- newRmseRunner()
	runner$createRmseSettings <- function() list(stub = "settings")
	outputDirectory <- tempfile(pattern = "rmse-resume-")
	on.exit(unlink(x = outputDirectory, recursive = TRUE), add = TRUE)
	originalCheckpoint <- runner$writeRmseCheckpoint
	runner$writeRmseCheckpoint <- function(results, path) {
		utils::write.csv(x = results, file = path, row.names = FALSE)
		stop("stop after manifest")
	}
	testthat::expect_error(
		runner$runRmseStudy(
			cdmDatabasePath = fixture$path,
			outputDirectory = outputDirectory,
			workers = 1L,
			sourceDirectory = rmseSourceDirectory()
		),
		"stop after manifest"
	)
	manifest <- readRDS(file = file.path(outputDirectory, "manifest.rds"))
	results <- rmseCompletedResults(fixture = fixture)
	utils::write.csv(
		x = results,
		file = file.path(outputDirectory, "results.csv"),
		row.names = FALSE
	)
	saveRDS(
		object = list(
			startedAt = Sys.time(),
			configurationHash = fixture$configurationHash,
			cdmDatabasePath = normalizePath(fixture$path, mustWork = TRUE),
			replicateIds = manifest$replicateIds,
			seed = 1L,
			expectedTrainN = manifest$expectedTrainN,
			expectedTestN = manifest$expectedTestN,
			activeProfile = manifest$activeProfile,
			configuredReplicateCount = manifest$configuredReplicateCount,
			populationMetadata = manifest$populationMetadata,
			settings = manifest$settings,
			rVersion = R.version.string,
			platform = R.version$platform,
			rngKind = RNGkind(),
			libraryPaths = .libPaths(),
			packagesAtStart = manifest$packages,
			invocations = list(),
			status = "aborted",
			endedAt = Sys.time()
		),
		file = file.path(outputDirectory, "reproducibility.rds")
	)
	runner$writeRmseCheckpoint <- originalCheckpoint
	resumed <- runner$runRmseStudy(
		cdmDatabasePath = fixture$path,
		outputDirectory = outputDirectory,
		workers = 1L,
		resume = TRUE,
		sourceDirectory = rmseSourceDirectory()
	)
	testthat::expect_identical(nrow(resumed), 9L)
	testthat::expect_true(all(resumed$status == "success"))
	reproducibility <- readRDS(file = file.path(outputDirectory, "reproducibility.rds"))
	testthat::expect_identical(reproducibility$status, "completed")
	mismatchedDirectory <- tempfile(pattern = "rmse-mismatch-")
	dir.create(path = mismatchedDirectory)
	on.exit(unlink(x = mismatchedDirectory, recursive = TRUE), add = TRUE)
	mismatchedManifest <- manifest
	mismatchedManifest$version <- 2L
	saveRDS(
		object = mismatchedManifest,
		file = file.path(mismatchedDirectory, "manifest.rds")
	)
	testthat::expect_error(
		runner$runRmseStudy(
			cdmDatabasePath = fixture$path,
			outputDirectory = mismatchedDirectory,
			workers = 1L,
			resume = TRUE,
			sourceDirectory = rmseSourceDirectory()
		),
		"Study manifest does not match the current inputs or source files"
	)
	testthat::expect_length(
		list.files(path = mismatchedDirectory, pattern = "^replicate_"),
		0L
	)
})

testthat::test_that("preflight failure happens before creating a new output directory", {
	testthat::skip_if_not_installed("duckdb")
	fixture <- createRmseFixture()
	on.exit(unlink(x = fixture$path), add = TRUE)
	mutateRmseFixture(
		path = fixture$path,
		statement = "DROP TABLE results.cohort_test_shared"
	)
	runner <- newRmseRunner()
	runner$createRmseSettings <- function() list(stub = "settings")
	outputDirectory <- tempfile(pattern = "rmse-preflight-")
	on.exit(unlink(x = outputDirectory, recursive = TRUE), add = TRUE)
	testthat::expect_error(
		runner$runRmseStudy(
			cdmDatabasePath = fixture$path,
			outputDirectory = outputDirectory,
			workers = 1L,
			sourceDirectory = rmseSourceDirectory()
		),
		"Required results cohort table is missing: results.cohort_test_shared"
	)
	testthat::expect_false(dir.exists(paths = outputDirectory))
})
