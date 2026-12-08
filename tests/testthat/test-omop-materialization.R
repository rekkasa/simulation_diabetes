testthat::test_that("OMOP materialization creates factual split cohorts", {
	testthat::skip_if_not_installed("duckdb")
	configuration <- readConfiguration(path = configurationPath)
	configuration$schema_version <- 2L
	configuration$run$name <- "fixture"
	configuration$run$base_seed <- 47L
	configuration$profiles[[configuration$active_profile]]$replicates <- 2L
	configuration$profiles[[configuration$active_profile]]$train_n <- 50L
	configuration$profiles[[configuration$active_profile]]$test_n <- 50L
	configuration$profiles[[configuration$active_profile]]$pilot_n <- 50L
	rawPath <- tempfile(fileext = ".duckdb")
	cdmPath <- tempfile(fileext = ".duckdb")
	connection <- openSimulationDatabase(path = rawPath, overwrite = FALSE)
	on.exit(
		if (!is.null(connection)) {
			closeSimulationDatabase(connection = connection)
		},
		add = TRUE
	)
	configuration_text <- yaml::as.yaml(x = configuration)
	writeRunMetadata(
		connection = connection,
		runId = "fixture",
		configuration = configuration,
		configurationText = configuration_text,
		configurationHash = digest::digest(
			object = configuration_text,
			algo = "sha256"
		)
	)
	for (index in seq_len(4L)) {
		split <- c("pilot", "train", "train", "test")[[index]]
		replicate_id <- c(0L, 1L, 2L, 0L)[[index]]
		populationId <- if (split == "test") {
			"fixture_test_shared"
		} else {
			paste("fixture", split, replicate_id, sep = "_")
		}
		seed <- c(47L, 48L, 50L, 49L)[[index]]
		population <- generatePopulation(
			n = 50L,
			configuration = configuration,
			seed = seed
		)
		writePopulationMetadata(
			connection = connection,
			runId = "fixture",
			populationId = populationId,
			split = split,
			replicateId = replicate_id,
			seed = seed,
			nRequested = 50L,
			nGenerated = 50L
		)
		writePopulation(
			connection = connection,
			population = population,
			populationId = populationId,
			storeDiagnostics = FALSE,
			eventSeed = seed + configuration$omop$event_seed_offset,
			indexDate = configuration$omop$index_date,
			writeEventLedger = split != "pilot"
		)
	}
	validateRawOmopData(connection = connection)
	corruptions <- c(
		"DELETE FROM analysis.core WHERE population_id = 'fixture_train_1' AND person_id = 1",
		"INSERT INTO analysis.nuisance SELECT * FROM analysis.nuisance LIMIT 1",
		"UPDATE analysis.nuisance SET person_id = 99999 WHERE population_id = 'fixture_train_1' AND person_id = 1",
		"UPDATE analysis.factual SET person_id = 99999 WHERE population_id = 'fixture_train_1' AND person_id = 1",
		"UPDATE truth.effects SET person_id = 99999 WHERE population_id = 'fixture_train_1' AND person_id = 1",
		"UPDATE truth.effects SET population_id = 'orphan' WHERE population_id = 'fixture_train_1' AND person_id = 1",
		"UPDATE analysis.core SET person_id = NULL WHERE population_id = 'fixture_train_1' AND person_id = 1",
		"UPDATE analysis.core SET population_id = NULL WHERE population_id = 'fixture_train_1' AND person_id = 1",
		"UPDATE analysis.event_ledger SET person_id = 99999 WHERE event_key = (SELECT event_key FROM analysis.event_ledger LIMIT 1)",
		"UPDATE analysis.event_ledger SET person_id = NULL WHERE event_key = (SELECT event_key FROM analysis.event_ledger LIMIT 1)",
		"UPDATE analysis.event_ledger SET population_id = 'orphan' WHERE event_key = (SELECT event_key FROM analysis.event_ledger LIMIT 1)",
		"UPDATE analysis.event_ledger SET population_id = 'fixture_pilot_0' WHERE event_key = (SELECT event_key FROM analysis.event_ledger LIMIT 1)"
	)
	for (statement in corruptions) {
		DBI::dbBegin(conn = connection)
		DBI::dbExecute(conn = connection, statement = statement)
		testthat::expect_error(validateRawOmopData(connection = connection), "Invalid|invalid|keys")
		DBI::dbRollback(conn = connection)
	}
	DBI::dbExecute(
		conn = connection,
		statement = paste(
			"UPDATE analysis.factual SET person_id = 99999",
			"WHERE population_id = 'fixture_train_1' AND person_id = 1"
		)
	)
	closeSimulationDatabase(connection = connection)
	connection <- NULL
	vocabulary <- create_omop_vocabulary_fixture()
	on.exit(unlink(x = vocabulary$directory, recursive = TRUE), add = TRUE)
	mappingPath <- vocabulary$mapping_path
	sentinel_path <- tempfile(fileext = ".duckdb")
	sentinel <- DBI::dbConnect(drv = duckdb::duckdb(), dbdir = sentinel_path)
	DBI::dbExecute(conn = sentinel, statement = "CREATE TABLE sentinel (id INTEGER)")
	DBI::dbDisconnect(conn = sentinel, shutdown = TRUE)
	testthat::expect_error(
		materializeOmopCdm(
			rawDatabasePath = rawPath,
			cdmDatabasePath = sentinel_path,
			mappingPath = mappingPath,
			overwrite = TRUE
		),
		"Raw person keys"
	)
	sentinel <- DBI::dbConnect(drv = duckdb::duckdb(), dbdir = sentinel_path)
	testthat::expect_true(DBI::dbExistsTable(conn = sentinel, name = "sentinel"))
	DBI::dbDisconnect(conn = sentinel, shutdown = TRUE)
	connection <- DBI::dbConnect(drv = duckdb::duckdb(), dbdir = rawPath)
	DBI::dbExecute(
		conn = connection,
		statement = paste(
			"UPDATE analysis.factual SET person_id = 1",
			"WHERE population_id = 'fixture_train_1' AND person_id = 99999"
		)
	)
	closeSimulationDatabase(connection = connection)
	connection <- NULL
	materializeOmopCdm(
		rawDatabasePath = rawPath,
		cdmDatabasePath = cdmPath,
		mappingPath = mappingPath,
		overwrite = TRUE
	)
	rawConnection <- DBI::dbConnect(
		drv = duckdb::duckdb(),
		dbdir = rawPath,
		read_only = TRUE
	)
	on.exit(DBI::dbDisconnect(conn = rawConnection, shutdown = TRUE), add = TRUE)
	cdmConnection <- DBI::dbConnect(
		drv = duckdb::duckdb(),
		dbdir = cdmPath,
		read_only = FALSE
	)
	on.exit(DBI::dbDisconnect(conn = cdmConnection, shutdown = TRUE), add = TRUE)
	validateOmopMaterialization(
		connection = cdmConnection,
		raw = readSimulationMaterializationData(connection = rawConnection)
	)
	trainPeople <- DBI::dbGetQuery(
		conn = cdmConnection,
		statement = "SELECT DISTINCT subject_id FROM results.cohort_train_1"
	)$subject_id
	testPeople <- DBI::dbGetQuery(
		conn = cdmConnection,
		statement = "SELECT DISTINCT subject_id FROM results.cohort_test_shared"
	)$subject_id
	testthat::expect_length(intersect(trainPeople, testPeople), 0L)
	testthat::expect_equal(
		DBI::dbGetQuery(
			conn = cdmConnection,
			statement = "SELECT COUNT(*) AS row_count FROM cdm.person"
		)$row_count[[1]],
		150L
	)
	truth <- DBI::dbGetQuery(conn = cdmConnection, statement = "SELECT * FROM truth.person_truth")
	testthat::expect_equal(nrow(truth), 150L)
	testthat::expect_setequal(unique(truth$split), c("train", "test"))
	testthat::expect_false(anyDuplicated(truth[c("person_id", "index_date")]) > 0L)
	testthat::expect_equal(truth$true_cate, truth$p0 - truth$p1, tolerance = 1e-12)
	testthat::expect_true(all(c("true_propensity", "p0", "p1", "true_cate") %in% names(truth)))
	testthat::expect_equal(
		DBI::dbGetQuery(
			conn = cdmConnection,
			statement = "SELECT * FROM metadata.run"
		),
		DBI::dbGetQuery(conn = rawConnection, statement = "SELECT * FROM metadata.run")
	)
	testthat::expect_equal(
		DBI::dbGetQuery(
			conn = cdmConnection,
			statement = "SELECT * FROM metadata.population ORDER BY population_id"
		),
		DBI::dbGetQuery(
			conn = rawConnection,
			statement = "SELECT * FROM metadata.population ORDER BY population_id"
		)
	)
	testthat::expect_true(all(truth$replicate_id[truth$split == "test"] == 0L))
	testthat::expect_equal(
		DBI::dbGetQuery(
			conn = cdmConnection,
			statement = paste(
				"SELECT table_name FROM information_schema.tables",
				"WHERE table_schema = 'results' AND table_name LIKE 'cohort_test_%'"
			)
		)$table_name,
		"cohort_test_shared"
	)
	DBI::dbBegin(conn = cdmConnection)
	subject_id <- testPeople[[1]]
	for (table in c("cohort", "cohort_test_shared")) {
		DBI::dbExecute(
			conn = cdmConnection,
			statement = paste("DELETE FROM results.", table, " WHERE subject_id = ?", sep = ""),
			params = list(subject_id)
		)
	}
	testthat::expect_error(
		validateOmopMaterialization(
			connection = cdmConnection,
			raw = readSimulationMaterializationData(connection = rawConnection)
		),
		"Cohort subjects"
	)
	DBI::dbRollback(conn = cdmConnection)
	DBI::dbExecute(
		conn = cdmConnection,
		statement = "DELETE FROM results.cohort_test_shared"
	)
	testthat::expect_error(
		validateOmopMaterialization(
			connection = cdmConnection,
			raw = readSimulationMaterializationData(connection = rawConnection)
		),
		"Cohort rows"
	)
})

testthat::test_that("legacy metadata is rejected before destination overwrite", {
	testthat::skip_if_not_installed("duckdb")
	raw_path <- tempfile(fileext = ".duckdb")
	cdm_path <- tempfile(fileext = ".duckdb")
	connection <- openSimulationDatabase(path = raw_path, overwrite = FALSE)
	DBI::dbExecute(
		conn = connection,
		statement = "CREATE TABLE metadata.run (run_id VARCHAR)"
	)
	closeSimulationDatabase(connection = connection)
	connection <- DBI::dbConnect(drv = duckdb::duckdb(), dbdir = cdm_path)
	DBI::dbExecute(conn = connection, statement = "CREATE TABLE sentinel (id INTEGER)")
	DBI::dbDisconnect(conn = connection, shutdown = TRUE)
	testthat::expect_error(
		materializeOmopCdm(
			rawDatabasePath = raw_path,
			cdmDatabasePath = cdm_path,
			mappingPath = file.path(simulationRoot, "mapping.yaml"),
			overwrite = TRUE
		)
	)
	connection <- DBI::dbConnect(drv = duckdb::duckdb(), dbdir = cdm_path)
	on.exit(DBI::dbDisconnect(conn = connection, shutdown = TRUE), add = TRUE)
	testthat::expect_true(DBI::dbExistsTable(conn = connection, name = "sentinel"))
})

testthat::test_that("direct materialization validates before opening destination", {
	testthat::skip_if_not_installed("duckdb")
	raw_path <- tempfile(fileext = ".duckdb")
	cdm_path <- tempfile(fileext = ".duckdb")
	connection <- DBI::dbConnect(drv = duckdb::duckdb(), dbdir = raw_path)
	DBI::dbDisconnect(conn = connection, shutdown = TRUE)
	mock_environment <- new.env(parent = environment(materializeOmopCdm))
	mock_environment$validateStudyPopulationMetadata <- function(connection) {
		stop("mock validator rejection", call. = FALSE)
	}
	mock_materialize <- materializeOmopCdm
	environment(mock_materialize) <- mock_environment
	testthat::expect_error(
		mock_materialize(
			rawDatabasePath = raw_path,
			cdmDatabasePath = cdm_path,
			mappingPath = file.path(simulationRoot, "mapping.yaml"),
			overwrite = TRUE
		),
		"mock validator rejection"
	)
	testthat::expect_false(file.exists(cdm_path))
})
