testthat::test_that("configuration is complete and valid", {
	configuration <- readConfiguration(path = configurationPath)
	testthat::expect_identical(configuration$active_profile, "prototype")
	testthat::expect_true(nzchar(hashConfiguration(path = configurationPath)))
	testthat::expect_equal(length(configuration$liabilities$order), 7)
})
