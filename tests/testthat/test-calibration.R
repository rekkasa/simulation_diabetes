testthat::test_that("calibration produces one row for every configured target", {
	configuration <- readConfiguration(path = configurationPath)
	population <- generatePopulation(
		n = 500,
		configuration = configuration,
		seed = 456
	)
	metrics <- evaluateCalibration(
		populationId = "test_population",
		population = population,
		configuration = configuration
	)
	expectedMetrics <- setdiff(
		names(configuration$calibration_targets),
		"invariants"
	)
	testthat::expect_setequal(metrics$metric_name, expectedMetrics)
	testthat::expect_true(all(is.finite(metrics$metric_value)))
})
