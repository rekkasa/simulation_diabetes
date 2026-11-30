testthat::test_that("DuckDB storage separates analysis and truth", {
	testthat::skip_if_not_installed("duckdb")
	configuration <- readConfiguration(path = configurationPath)
	path <- tempfile(fileext = ".duckdb")
	connection <- openSimulationDatabase(path = path, overwrite = FALSE)
	on.exit(closeSimulationDatabase(connection = connection), add = TRUE)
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
})
