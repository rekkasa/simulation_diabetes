testthat::test_that("configuration is complete and valid", {
	configuration <- readConfiguration(path = configurationPath)
	testthat::expect_identical(configuration$active_profile, "prototype")
	testthat::expect_true(nzchar(hashConfiguration(path = configurationPath)))
	testthat::expect_equal(length(configuration$liabilities$order), 7)
	testthat::expect_identical(
		configuration$run$name,
		"primary_dgp_prototype_shared_test"
	)
	testthat::expect_identical(
		configuration$database$file_name,
		"primary_dgp_prototype_shared_test.duckdb"
	)
	testthat::expect_identical(
		stringr::str_c(
			configuration$run$name,
			configuration$report$output_file_suffix,
			sep = "_"
		),
		"primary_dgp_prototype_shared_test_pilot_diagnostics.html"
	)
})

testthat::test_that("population plan shares one test across replicates", {
	configuration <- readConfiguration(path = configurationPath)
	configuration$profiles$prototype$replicates <- 3L
	plan <- getStudyPopulationPlan(configuration = configuration)
	testthat::expect_equal(plan$split, c("pilot", rep("train", 3), "test"))
	testthat::expect_equal(plan$replicate_id, c(0L, 1L, 2L, 3L, 0L))
	testthat::expect_equal(plan$seed, configuration$run$base_seed + c(0, 1, 3, 5, 2))
	testthat::expect_equal(
		plan$population_id[5],
		stringr::str_c(configuration$run$name, "_test_shared")
	)
	testthat::expect_equal(plan$n_requested[5], 100000)
	configuration$omop$event_seed_offset <- 4L
	testthat::expect_error(getStudyPopulationPlan(configuration), "collide")
	configuration$omop$event_seed_offset <- 100000L
	configuration$run$base_seed <- .Machine$integer.max
	testthat::expect_error(getStudyPopulationPlan(configuration), "integer range")
	configuration <- readConfiguration(path = configurationPath)
	configuration$schema_version <- 1L
	testthat::expect_error(validateConfiguration(configuration), "schema_version")
})
