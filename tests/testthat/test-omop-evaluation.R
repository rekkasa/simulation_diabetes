testthat::test_that("prediction truth joins preserve order and calculate metrics", {
	testthat::skip_if_not_installed("duckdb")
	path <- tempfile(fileext = ".duckdb")
	connection <- DBI::dbConnect(drv = duckdb::duckdb(), dbdir = path)
	DBI::dbExecute(conn = connection, statement = "CREATE SCHEMA truth")
	truth <- data.frame(
		person_id = c(1, 2),
		index_date = as.Date(c("2025-01-01", "2025-01-01")),
		true_propensity = c(0.5, 0.6),
		p0 = c(0.3, 0.4),
		p1 = c(0.2, 0.2),
		true_cate = c(0.1, 0.2)
	)
	DBI::dbWriteTable(conn = connection, name = DBI::Id(schema = "truth", table = "person_truth"),
		value = truth)
	DBI::dbDisconnect(conn = connection, shutdown = TRUE)
	population <- data.frame(rowId = c(99, 12), subjectId = c(1, 2), indexDate = truth$index_date)
	predictions <- data.frame(rowId = c(12, 99), mu0 = c(0.5, 0.3),
		mu1 = c(0.2, 0.1), plce = c(0.3, 0.2))
	result <- readPredictionTruth(predictions = predictions, population = population,
		cdmDatabasePath = path)
	testthat::expect_equal(result$rowId, predictions$rowId)
	testthat::expect_equal(names(result), c("rowId", "subjectId", "indexDate", "mu0", "mu1",
		"plce", "true_propensity", "p0", "p1", "true_cate", "plce_error"))
	testthat::expect_equal(result$mu0, predictions$mu0)
	testthat::expect_equal(result$mu1, predictions$mu1)
	testthat::expect_equal(result$true_cate, c(0.2, 0.1))
	testthat::expect_equal(result$plce_error, c(0.1, 0.1))
	metrics <- calculateCateMetrics(predictionTruth = result)
	testthat::expect_equal(metrics$rmse, 0.1)
	testthat::expect_equal(metrics$mae, 0.1)
	testthat::expect_equal(metrics$mean_error, 0.1)
	testthat::expect_equal(metrics$correlation, 1)
	xPredictions <- data.frame(
		rowId = c(12, 99), tau_0 = c(0.4, 0.1), tau_1 = c(0.2, 0.3),
		weight = c(0.5, 0.5), plce = c(0.3, 0.2)
	)
	xResult <- readPredictionTruth(
		predictions = xPredictions, population = population, cdmDatabasePath = path
	)
	testthat::expect_equal(names(xResult), c("rowId", "subjectId", "indexDate", "tau_0", "tau_1",
		"weight", "plce", "true_propensity", "p0", "p1", "true_cate", "plce_error"))
	testthat::expect_equal(xResult[names(xPredictions)], xPredictions)
	testthat::expect_equal(xResult$true_cate, result$true_cate)
	testthat::expect_equal(xResult$plce_error, result$plce_error)
	testthat::expect_equal(calculateCateMetrics(predictionTruth = xResult), metrics)
	for (column in c("tau_0", "tau_1", "weight")) {
		invalid <- xPredictions
		invalid[[column]][[1]] <- Inf
		testthat::expect_error(
			readPredictionTruth(predictions = invalid, population = population, cdmDatabasePath = path),
			"finite"
		)
		invalid[[column]] <- NULL
		testthat::expect_error(
			readPredictionTruth(predictions = invalid, population = population, cdmDatabasePath = path),
			"Predictions"
		)
	}
	perfect <- predictions
	perfect$plce <- result$true_cate
	second_result <- readPredictionTruth(
		predictions = perfect,
		population = population,
		cdmDatabasePath = path
	)
	testthat::expect_equal(second_result$subjectId, result$subjectId)
	testthat::expect_equal(second_result$true_cate, result$true_cate)
	testthat::expect_equal(calculateCateMetrics(predictionTruth = second_result)$rmse, 0)
	constant <- result
	constant$plce <- 0.3
	constant$plce_error <- constant$plce - constant$true_cate
	testthat::expect_true(is.na(calculateCateMetrics(predictionTruth = constant)$correlation))
	duplicate <- predictions
	duplicate$rowId <- c(12, 12)
	testthat::expect_error(readPredictionTruth(duplicate, population, path), "unique")
	unknown <- predictions
	unknown$rowId[[1]] <- 123
	testthat::expect_error(readPredictionTruth(unknown, population, path), "missing from population")
	missing <- population
	missing$subjectId[[1]] <- 123
	testthat::expect_error(readPredictionTruth(predictions, missing, path), "match exactly one")
	connection <- DBI::dbConnect(drv = duckdb::duckdb(), dbdir = path)
	DBI::dbAppendTable(conn = connection, name = DBI::Id(schema = "truth", table = "person_truth"),
		value = truth[1, ])
	DBI::dbDisconnect(conn = connection, shutdown = TRUE)
	testthat::expect_error(readPredictionTruth(predictions, population, path), "duplicate")
})

testthat::test_that("truth materialization rejects missing and duplicate source keys", {
	testthat::skip_if_not_installed("duckdb")
	connection <- DBI::dbConnect(drv = duckdb::duckdb(), dbdir = ":memory:")
	on.exit(DBI::dbDisconnect(conn = connection, shutdown = TRUE), add = TRUE)
	DBI::dbExecute(conn = connection, statement = "CREATE SCHEMA truth")
	DBI::dbExecute(
		conn = connection,
		statement = paste(
			"CREATE TABLE truth.person_truth (person_id BIGINT, index_date DATE,",
			"population_id VARCHAR, source_person_id BIGINT, split VARCHAR, replicate_id INTEGER,",
			"true_propensity DOUBLE, p0 DOUBLE, p1 DOUBLE, true_cate DOUBLE)"
		)
	)
	people <- data.frame(
		population_id = c("a", "b"), person_id = c(1L, 1L), cdm_person_id = c(1, 2),
		index_date = as.Date(c("2025-01-01", "2025-01-01")),
		split = c("train", "test"), replicate_id = c(1L, 0L)
	)
	truth <- data.frame(
		population_id = c("a", "b"), person_id = c(1L, 1L),
		true_propensity = c(0.5, 0.6), p0 = c(0.3, 0.4),
		p1 = c(0.2, 0.2), true_cate = c(0.1, 0.2)
	)
	testthat::expect_error(
		writeTruthPersonTable(connection = connection, people = people, truth = truth[1, ]),
		"exactly once"
	)
	testthat::expect_error(
		writeTruthPersonTable(connection = connection, people = people, truth = rbind(truth, truth[1, ])),
		"exactly once"
	)
	writeTruthPersonTable(connection = connection, people = people, truth = truth)
	result <- DBI::dbGetQuery(conn = connection, statement = "SELECT * FROM truth.person_truth ORDER BY person_id")
	testthat::expect_equal(result$source_person_id, c(1, 1))
	testthat::expect_equal(result$population_id, c("a", "b"))
	testthat::expect_equal(result$replicate_id, c(1L, 0L))
})

testthat::test_that("cached test truth matches existing evaluation and rejects invalid coverage", {
	testthat::skip_if_not_installed("duckdb")
	path <- tempfile(fileext = ".duckdb")
	truth <- data.frame(
		person_id = c(1, 2, 3, 4),
		index_date = as.Date(rep("2025-01-01", 4)),
		split = c("test", "test", "train", "test"),
		replicate_id = c(0L, 0L, 1L, 1L),
		true_propensity = c(0.5, 0.6, 0.7, 0.8),
		p0 = c(0.3, 0.4, 0.5, 0.6), p1 = c(0.2, 0.2, 0.3, 0.4),
		true_cate = c(0.1, 0.2, 0.2, 0.2)
	)
	connection <- DBI::dbConnect(drv = duckdb::duckdb(), dbdir = path)
	DBI::dbExecute(conn = connection, statement = "CREATE SCHEMA truth")
	DBI::dbWriteTable(conn = connection, name = DBI::Id(schema = "truth", table = "person_truth"),
		value = truth)
	DBI::dbDisconnect(conn = connection, shutdown = TRUE)
	population <- data.frame(rowId = c(99, 12), subjectId = c(1, 2),
		indexDate = truth$index_date[1:2])
	predictions <- data.frame(rowId = c(12, 99), mu0 = c(0.5, 0.3),
		mu1 = c(0.2, 0.1), plce = c(0.3, 0.2))
	xPredictions <- data.frame(rowId = c(12, 99), tau_0 = c(0.4, 0.1),
		tau_1 = c(0.2, 0.3), weight = c(0.5, 0.5), plce = c(0.3, 0.2))
	cache <- readTestTruth(population = population, cdmDatabasePath = path)
	testthat::expect_equal(cache$rowId, population$rowId)
	for (input in list(predictions, xPredictions)) {
		old <- readPredictionTruth(predictions = input, population = population, cdmDatabasePath = path)
		result <- matchPredictionTruth(predictions = input, truthCache = cache[2:1, ])
		rownames(result) <- NULL
		testthat::expect_equal(result, old)
		testthat::expect_equal(calculateCateMetrics(predictionTruth = result),
			calculateCateMetrics(predictionTruth = old))
	}
	testthat::expect_error(matchPredictionTruth(predictions = predictions[1, ], truthCache = cache),
		"cover")
	invalid <- predictions
	invalid$rowId[1] <- 123
	testthat::expect_error(matchPredictionTruth(predictions = invalid, truthCache = cache), "cover")
	invalid$rowId <- c(12, 12)
	testthat::expect_error(matchPredictionTruth(predictions = invalid, truthCache = cache), "unique")
	invalid <- xPredictions
	invalid$weight[1] <- Inf
	testthat::expect_error(matchPredictionTruth(predictions = invalid, truthCache = cache), "finite")
	invalidCache <- cache
	invalidCache$p0[1] <- NA_real_
	testthat::expect_error(matchPredictionTruth(predictions = predictions, truthCache = invalidCache),
		"finite")
	invalidPopulation <- population
	invalidPopulation$subjectId[1] <- 123
	testthat::expect_error(readTestTruth(population = invalidPopulation, cdmDatabasePath = path),
		"exactly matching")
	testthat::expect_error(readTestTruth(population = population[1, ], cdmDatabasePath = path),
		"exactly matching")
	invalidPopulation <- population
	invalidPopulation$subjectId[2] <- invalidPopulation$subjectId[1]
	testthat::expect_error(readTestTruth(population = invalidPopulation, cdmDatabasePath = path),
		"unique")
	connection <- DBI::dbConnect(drv = duckdb::duckdb(), dbdir = path)
	DBI::dbExecute(conn = connection, statement = "UPDATE truth.person_truth SET p0 = NULL WHERE person_id = 1")
	DBI::dbDisconnect(conn = connection, shutdown = TRUE)
	testthat::expect_error(readTestTruth(population = population, cdmDatabasePath = path), "finite")
	connection <- DBI::dbConnect(drv = duckdb::duckdb(), dbdir = path)
	DBI::dbExecute(conn = connection, statement = "UPDATE truth.person_truth SET p0 = 0.3 WHERE person_id = 1")
	DBI::dbExecute(conn = connection, statement = paste(
		"INSERT INTO truth.person_truth SELECT * FROM truth.person_truth WHERE person_id = 1"
	))
	DBI::dbDisconnect(conn = connection, shutdown = TRUE)
	testthat::expect_error(readTestTruth(population = population, cdmDatabasePath = path), "unique")
})
