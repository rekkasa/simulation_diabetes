testthat::test_that("OMOP materialization creates factual split cohorts", {
	testthat::skip_if_not_installed("duckdb")
	configuration <- readConfiguration(path = configurationPath)
	rawPath <- tempfile(fileext = ".duckdb")
	cdmPath <- tempfile(fileext = ".duckdb")
	connection <- openSimulationDatabase(path = rawPath, overwrite = FALSE)
	on.exit(
		if (!is.null(connection)) {
			closeSimulationDatabase(connection = connection)
		},
		add = TRUE
	)
	for (split in c("pilot", "train", "test")) {
		populationId <- paste("fixture", split, "1", sep = "_")
		seed <- if (identical(split, "train")) 47L else 48L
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
			replicateId = 1L,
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
			indexDate = configuration$omop$index_date
		)
	}
	closeSimulationDatabase(connection = connection)
	connection <- NULL
	mappingPath <- file.path(simulationRoot, "mapping.yaml")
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
		read_only = TRUE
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
		statement = "SELECT DISTINCT subject_id FROM results.cohort_test_1"
	)$subject_id
	testthat::expect_length(intersect(trainPeople, testPeople), 0L)
	testthat::expect_equal(
		DBI::dbGetQuery(
			conn = cdmConnection,
			statement = "SELECT COUNT(*) AS row_count FROM cdm.person"
		)$row_count[[1]],
		100L
	)
	truth <- DBI::dbGetQuery(conn = cdmConnection, statement = "SELECT * FROM truth.person_truth")
	testthat::expect_equal(nrow(truth), 100L)
	testthat::expect_setequal(unique(truth$split), c("train", "test"))
	testthat::expect_false(anyDuplicated(truth[c("person_id", "index_date")]) > 0L)
	testthat::expect_equal(truth$true_cate, truth$p0 - truth$p1, tolerance = 1e-12)
	testthat::expect_true(all(c("true_propensity", "p0", "p1", "true_cate") %in% names(truth)))
})
