testthat::test_that("population generation is reproducible and structurally valid", {
	configuration <- readConfiguration(path = configurationPath)
	firstPopulation <- generatePopulation(
		n = 200,
		configuration = configuration,
		seed = 123
	)
	secondPopulation <- generatePopulation(
		n = 200,
		configuration = configuration,
		seed = 123
	)
	validatePopulation(population = firstPopulation, configuration = configuration)
	testthat::expect_equal(firstPopulation$core, secondPopulation$core)
	testthat::expect_equal(firstPopulation$factual, secondPopulation$factual)
	testthat::expect_equal(firstPopulation$truth, secondPopulation$truth)
	testthat::expect_equal(ncol(firstPopulation$core), 25)
	testthat::expect_equal(ncol(firstPopulation$nuisance), 10)
	testthat::expect_false("true_cate" %in% names(firstPopulation$core))
	testthat::expect_false("p0" %in% names(firstPopulation$core))
})
