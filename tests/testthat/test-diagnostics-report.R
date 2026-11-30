testthat::test_that("pilot diagnostics collect persisted private report inputs", {
	configuration <- readConfiguration(path = configurationPath)
	path <- tempfile(fileext = ".duckdb")
	connection <- openSimulationDatabase(path = path, overwrite = FALSE)
	on.exit(closeSimulationDatabase(connection = connection), add = TRUE)
	writeRunMetadata(
		connection = connection,
		runId = "test_run",
		configuration = configuration,
		configurationText = readConfigurationText(path = configurationPath),
		configurationHash = hashConfiguration(path = configurationPath)
	)
	population <- generatePopulation(
		n = 200,
		configuration = configuration,
		seed = 123
	)
	writePopulationMetadata(
		connection = connection,
		runId = "test_run",
		populationId = "test_pilot",
		split = "pilot",
		replicateId = 0,
		seed = 123,
		nRequested = 200,
		nGenerated = 200
	)
	writePopulation(
		connection = connection,
		population = population,
		populationId = "test_pilot",
		storeDiagnostics = TRUE
	)
	writeCalibrationMetrics(
		connection = connection,
		metrics = evaluateCalibration(
			populationId = "test_pilot",
			population = population,
			configuration = configuration
		)
	)
	diagnostics <- collectPilotDiagnostics(
		connection = connection,
		populationId = "test_pilot"
	)
	testthat::expect_setequal(
		names(diagnostics),
		c(
			"metadata", "calibration", "coreSummary", "liabilityCorrelation",
			"hingeActivation", "propensityByTreatment", "propensitySummary",
			"propensityByTreatmentSummary", "riskByPriorHf",
			"treatmentOutcomeSummary", "structuralInvariants", "nuisanceSummary",
			"nuisanceAssociations"
		)
	)
	testthat::expect_named(
		diagnostics$propensityByTreatment,
		c("treatment", "true_propensity")
	)
	testthat::expect_equal(nrow(diagnostics$propensityByTreatment), 200)
	testthat::expect_true(
		all(diagnostics$propensityByTreatment$treatment %in% c(0L, 1L))
	)
	testthat::expect_equal(
		as.integer(table(diagnostics$propensityByTreatment$treatment)),
		as.integer(table(population$factual$treatment))
	)
	testthat::expect_equal(
		diagnostics$propensityByTreatment$true_propensity,
		population$truth$true_propensity
	)
	testthat::expect_named(
		diagnostics$propensityByTreatmentSummary,
		c("treatment", "person_count", "minimum", "p01", "median", "p99", "maximum")
	)
	testthat::expect_equal(nrow(diagnostics$propensityByTreatmentSummary), 2)
	testthat::expect_equal(sum(diagnostics$propensityByTreatmentSummary$person_count), 200)
	testthat::expect_equal(
		diagnostics$propensityByTreatmentSummary$treatment,
		c(0L, 1L)
	)
	testthat::expect_true(all(diagnostics$structuralInvariants$violation_count == 0))
})

testthat::test_that("treatment-stratified propensity summaries preserve arm distributions", {
	propensityByTreatment <- tibble::tibble(
		treatment = c(0L, 0L, 1L, 1L),
		true_propensity = c(0.10, 0.30, 0.70, 0.90)
	)
	result <- summarizePropensityByTreatment(
		propensityByTreatment = propensityByTreatment
	)
	testthat::expect_equal(result$treatment, c(0L, 1L))
	testthat::expect_equal(result$person_count, c(2L, 2L))
	testthat::expect_equal(result$minimum, c(0.10, 0.70))
	testthat::expect_equal(result$median, c(0.20, 0.80))
	testthat::expect_equal(result$maximum, c(0.30, 0.90))
	testthat::expect_true(all(is.finite(result$p01)))
	testthat::expect_true(all(is.finite(result$p99)))
	testthat::expect_true(all(result$p01 >= result$minimum))
	testthat::expect_true(all(result$p99 <= result$maximum))
})

testthat::test_that("diagnostics collection rejects non-pilot populations", {
	configuration <- readConfiguration(path = configurationPath)
	path <- tempfile(fileext = ".duckdb")
	connection <- openSimulationDatabase(path = path, overwrite = FALSE)
	on.exit(closeSimulationDatabase(connection = connection), add = TRUE)
	writeRunMetadata(
		connection = connection,
		runId = "test_run",
		configuration = configuration,
		configurationText = readConfigurationText(path = configurationPath),
		configurationHash = hashConfiguration(path = configurationPath)
	)
	writePopulationMetadata(
		connection = connection,
		runId = "test_run",
		populationId = "test_train",
		split = "train",
		replicateId = 1,
		seed = 124,
		nRequested = 1,
		nGenerated = 1
	)
	testthat::expect_error(
		collectPilotDiagnostics(
			connection = connection,
			populationId = "test_train"
		),
		"pilot population"
	)
})

testthat::test_that("report rendering requires Quarto report dependencies", {
	configuration <- readConfiguration(path = configurationPath)
	testthat::skip_if_not_installed("ggplot2")
	testthat::skip_if_not_installed("knitr")
	testthat::skip_if(Sys.which("quarto") == "", "Quarto executable is unavailable")
	diagnostics <- list(
		metadata = tibble::tibble(population_id = "pilot", n_generated = 2),
		calibration = tibble::tibble(
			metric_name = "age_mean",
			stratum_name = "all",
			metric_value = 67,
			target_lower = 62,
			target_upper = 72,
			passes_target = TRUE
		),
		coreSummary = tibble::tibble(
			variable = "age",
			mean = 67,
			sd = 10,
			p05 = 50,
			median = 67,
			p95 = 84
		),
		liabilityCorrelation = tibble::tibble(
			first_liability = "g",
			second_liability = "r",
			correlation = 0.3
		),
		hingeActivation = tibble::tibble(
			hinge = "moderate_egfr_hinge",
			activation_rate = 0.2,
			active_p50 = 1,
			active_p95 = 2
		),
		propensityByTreatment = tibble::tibble(
			treatment = c(0L, 0L, 1L, 1L),
			true_propensity = c(0.3, 0.4, 0.6, 0.7)
		),
		propensitySummary = tibble::tibble(
			minimum = 0.3,
			p01 = 0.3,
			median = 0.5,
			p99 = 0.7,
			maximum = 0.7
		),
		propensityByTreatmentSummary = tibble::tibble(
			treatment = c(0L, 1L),
			person_count = c(2L, 2L),
			minimum = c(0.3, 0.6),
			p01 = c(0.3, 0.6),
			median = c(0.35, 0.65),
			p99 = c(0.4, 0.7),
			maximum = c(0.4, 0.7)
		),
		riskByPriorHf = tibble::tibble(
			prior_hf = c(0L, 1L),
			person_count = c(1L, 1L),
			mean_p0 = c(0.01, 0.10),
			mean_p1 = c(0.007, 0.07),
			mean_true_cate = c(0.003, 0.03)
		),
		treatmentOutcomeSummary = tibble::tibble(
			metric = "treatment_prevalence",
			value = 0.5
		),
		structuralInvariants = tibble::tibble(
			invariant = "mi_implies_cad",
			violation_count = 0L
		),
		nuisanceSummary = tibble::tibble(
			feature = "vaccination",
			feature_type = "binary",
			mean = 0.5,
			prevalence = 0.5,
			p95 = 1
		),
		nuisanceAssociations = tibble::tibble(
			feature = "vaccination",
			correlation_treatment = 0.1,
			correlation_outcome = 0.05
		)
	)
	outputPath <- tempfile(fileext = ".html")
	renderDiagnosticsReport(
		diagnostics = diagnostics,
		outputPath = outputPath,
		configuration = configuration
	)
	testthat::expect_true(file.exists(outputPath))
	testthat::expect_gt(file.info(outputPath)$size, 0)
})
