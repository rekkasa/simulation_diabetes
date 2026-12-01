testthat::test_that("study plan defines deterministic disjoint seed streams", {
	configuration <- readConfiguration(path = configurationPath)
	configuration$profiles$prototype$replicates <- 3L
	plan <- getStudyPopulationPlan(configuration = configuration)
	base_seed <- configuration$run$base_seed
	testthat::expect_equal(
		plan$population_id,
		paste(configuration$run$name, c("pilot_0", "train_1", "train_2", "train_3", "test_shared"),
			sep = "_")
	)
	testthat::expect_equal(plan$seed, base_seed + c(0, 1, 3, 5, 2))
	testthat::expect_equal(
		plan$event_seed,
		plan$seed + configuration$omop$event_seed_offset
	)
	testthat::expect_length(intersect(plan$seed, plan$event_seed), 0L)
	for (offset in 1:5) {
		configuration$omop$event_seed_offset <- offset
		testthat::expect_error(
			getStudyPopulationPlan(configuration = configuration),
			"collide"
		)
	}
	configuration$omop$event_seed_offset <- 7L
	testthat::expect_no_error(getStudyPopulationPlan(configuration = configuration))
	configuration$omop$event_seed_offset <- 6L
	testthat::expect_no_error(getStudyPopulationPlan(configuration = configuration))
	configuration$run$base_seed <- .Machine$integer.max - 10
	testthat::expect_error(
		getStudyPopulationPlan(configuration = configuration),
		"integer range"
	)
})

testthat::test_that("single replicate has no tibble column shadowing", {
	configuration <- readConfiguration(path = configurationPath)
	plan <- getStudyPopulationPlan(configuration = configuration)
	testthat::expect_equal(nrow(plan), 3L)
	testthat::expect_equal(
		plan$n_requested,
		c(100000, 25000, 100000)
	)
	configuration$omop$event_seed_offset <- 2L
	testthat::expect_error(
		getStudyPopulationPlan(configuration = configuration),
		"collide"
	)
})
