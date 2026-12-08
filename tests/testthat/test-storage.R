testthat::test_that("DuckDB storage separates analysis and truth", {
	testthat::skip_if_not_installed("duckdb")
	configuration <- readConfiguration(path = configurationPath)
	path <- tempfile(fileext = ".duckdb")
	connection <- openSimulationDatabase(path = path, overwrite = FALSE)
	on.exit(closeSimulationDatabase(connection = connection), add = TRUE)
	plan <- getStudyPopulationPlan(configuration = configuration)
	writeRunMetadata(
		connection = connection,
		runId = configuration$run$name,
		configuration = configuration,
		configurationText = readConfigurationText(path = configurationPath),
		configurationHash = hashConfiguration(path = configurationPath)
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
	metadata <- validateStudyPopulationMetadata(connection = connection)
	testthat::expect_equal(nrow(metadata$populations), nrow(plan))
	testthat::expect_equal(nrow(metadata$run), 1L)
	testthat::expect_identical(metadata$configuration$active_profile, configuration$active_profile)
	testthat::expect_equal(metadata$plan, plan)
	DBI::dbBegin(conn = connection)
	configuration$report$template <- "missing/template.qmd"
	stored_yaml <- yaml::as.yaml(x = configuration)
	DBI::dbExecute(
		conn = connection,
		statement = paste(
			"UPDATE metadata.run SET configuration_yaml = ?,",
			"configuration_sha256 = ?"
		),
		params = list(
			stored_yaml,
			digest::digest(object = stored_yaml, algo = "sha256")
		)
	)
	testthat::expect_no_error(validateStudyPopulationMetadata(connection = connection))
	DBI::dbRollback(conn = connection)
	DBI::dbBegin(conn = connection)
	DBI::dbExecute(
		conn = connection,
		statement = "ALTER TABLE metadata.run DROP COLUMN population_layout"
	)
	testthat::expect_error(
		validateStudyPopulationMetadata(connection = connection),
		"missing fields"
	)
	DBI::dbRollback(conn = connection)
	DBI::dbBegin(conn = connection)
	DBI::dbExecute(
		conn = connection,
		statement = "UPDATE metadata.run SET configuration_yaml = '['"
	)
	testthat::expect_error(
		validateStudyPopulationMetadata(connection = connection),
		"malformed configuration YAML"
	)
	DBI::dbRollback(conn = connection)
	DBI::dbBegin(conn = connection)
	DBI::dbExecute(
		conn = connection,
		statement = "ALTER TABLE metadata.run DROP COLUMN configuration_yaml"
	)
	testthat::expect_error(
		validateStudyPopulationMetadata(connection = connection),
		"metadata.run is missing configuration_yaml"
	)
	DBI::dbRollback(conn = connection)
	DBI::dbBegin(conn = connection)
	DBI::dbExecute(
		conn = connection,
		statement = "ALTER TABLE metadata.run DROP COLUMN configuration_sha256"
	)
	testthat::expect_error(
		validateStudyPopulationMetadata(connection = connection),
		"metadata.run is missing configuration_sha256"
	)
	DBI::dbRollback(conn = connection)
	train_n <- plan$n_requested[plan$split == "train" & plan$replicate_id == 1L]
	DBI::dbBegin(conn = connection)
	DBI::dbExecute(
		conn = connection,
		statement = paste(
			"UPDATE metadata.population SET n_generated = ?",
			"WHERE split = 'train' AND replicate_id = 1"
		),
		params = list(train_n - 1)
	)
	testthat::expect_error(
		validateStudyPopulationMetadata(connection = connection),
		paste0(
			"train replicate 1 has n_generated ", train_n - 1,
			"; the saved study plan expects ", train_n
		)
	)
	DBI::dbRollback(conn = connection)
	DBI::dbBegin(conn = connection)
	DBI::dbExecute(
		conn = connection,
		statement = paste(
			"UPDATE metadata.population SET n_requested = ?",
			"WHERE split = 'train' AND replicate_id = 1"
		),
		params = list(train_n + 1)
	)
	testthat::expect_error(
		validateStudyPopulationMetadata(connection = connection),
		paste0(
			"train replicate 1 has n_requested ", train_n + 1,
			"; the saved study plan expects ", train_n
		)
	)
	DBI::dbRollback(conn = connection)
	DBI::dbBegin(conn = connection)
	DBI::dbExecute(
		conn = connection,
		statement = "DELETE FROM metadata.population WHERE split = 'test'"
	)
	testthat::expect_error(
		createAnalysisViews(connection = connection),
		"populations"
	)
	views <- DBI::dbGetQuery(
		conn = connection,
		statement = paste(
			"SELECT table_name FROM information_schema.views",
			"WHERE table_schema = 'analysis'"
		)
	)
	testthat::expect_false("core_dataset" %in% views$table_name)
	DBI::dbRollback(conn = connection)
	population <- generatePopulation(
		n = 100,
		configuration = configuration,
		seed = 789
	)
	writePopulation(
		connection = connection,
		population = population,
		populationId = "test_population",
		storeDiagnostics = TRUE
	)
	createAnalysisViews(connection = connection)
	analysisColumns <- DBI::dbListFields(
		conn = connection,
		name = DBI::Id(schema = "analysis", table = "core_dataset")
	)
	truthColumns <- DBI::dbListFields(
		conn = connection,
		name = DBI::Id(schema = "truth", table = "effects")
	)
	testthat::expect_false("true_cate" %in% analysisColumns)
	testthat::expect_true("true_cate" %in% truthColumns)
	DBI::dbExecute(conn = connection, statement = "UPDATE metadata.population SET seed = seed + 1 WHERE split = 'test'")
	testthat::expect_error(createAnalysisViews(connection), "does not match")
	DBI::dbExecute(conn = connection, statement = "UPDATE metadata.run SET population_layout = 'legacy'")
	testthat::expect_error(validateStudyPopulationMetadata(connection), "markers")
})
