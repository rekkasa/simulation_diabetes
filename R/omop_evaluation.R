# Simulation-only prediction evaluation ---------------------------------------

#' Join learner predictions to simulator truth after prediction
#'
#' @param predictions Data frame with rowId and plce, plus either mu0 and mu1
#'   or tau_0, tau_1, and weight.
#' @param population Extracted population data frame with rowId, subjectId, indexDate.
#' @param cdmDatabasePath Path to the materialized DuckDB database.
#' @return A data frame in prediction order with truth values and plce_error.
readPredictionTruth <- function(predictions, population, cdmDatabasePath) {
	predictionColumns <- validateEvaluationPredictions(predictions = predictions)
	if (!is.data.frame(population) ||
		!all(c("rowId", "subjectId", "indexDate") %in% names(population)) ||
		anyNA(population[c("rowId", "subjectId", "indexDate")]) ||
		anyDuplicated(population$rowId) || !inherits(population$indexDate, "Date")) {
		stop("Population must have unique rowId, subjectId, and Date indexDate.", call. = FALSE)
	}
	positions <- match(predictions$rowId, population$rowId)
	if (anyNA(positions)) {
		stop("Prediction rowId is missing from population.", call. = FALSE)
	}
	if (length(cdmDatabasePath) != 1L || is.na(cdmDatabasePath) ||
		!file.exists(cdmDatabasePath)) {
		stop("CDM database does not exist.", call. = FALSE)
	}
	connection <- DBI::dbConnect(drv = duckdb::duckdb(), dbdir = cdmDatabasePath, read_only = TRUE)
	on.exit(DBI::dbDisconnect(conn = connection, shutdown = TRUE), add = TRUE)
	truth <- DBI::dbGetQuery(
		conn = connection,
		statement = paste(
			"SELECT person_id, index_date, true_propensity, p0, p1, true_cate",
			"FROM truth.person_truth"
		)
	)
	if (anyNA(truth[c("person_id", "index_date")]) ||
		anyDuplicated(truth[c("person_id", "index_date")])) {
		stop("Truth has missing or duplicate person and index date keys.", call. = FALSE)
	}
	selected <- population[positions, c("subjectId", "indexDate"), drop = FALSE]
	lookup <- data.frame(person_id = selected$subjectId, index_date = selected$indexDate)
	keys <- c("person_id", "index_date")
	matched <- dplyr::left_join(x = lookup, y = truth, by = keys)
	if (nrow(matched) != nrow(predictions) || anyNA(matched$true_cate) ||
		any(!is.finite(matched$true_cate))) {
		stop("Each prediction must match exactly one finite truth row.", call. = FALSE)
	}
	data.frame(
		rowId = predictions$rowId,
		subjectId = selected$subjectId,
		indexDate = selected$indexDate,
		predictions[setdiff(predictionColumns, "rowId")],
		true_propensity = matched$true_propensity,
		p0 = matched$p0,
		p1 = matched$p1,
		true_cate = matched$true_cate,
		plce_error = predictions$plce - matched$true_cate
	)
}

#' Validate learner predictions and identify their columns
#'
#' @param predictions Learner predictions.
#' @return Names of the columns required for the learner.
validateEvaluationPredictions <- function(predictions) {
	predictionColumns <- c("rowId", "mu0", "mu1", "plce")
	if (is.data.frame(predictions) &&
		!all(predictionColumns %in% names(predictions))) {
		predictionColumns <- c("rowId", "tau_0", "tau_1", "weight", "plce")
	}
	if (!is.data.frame(predictions) ||
		!all(predictionColumns %in% names(predictions)) ||
		nrow(predictions) == 0L || anyNA(predictions[predictionColumns]) ||
		anyDuplicated(predictions$rowId) ||
		!all(vapply(predictions[predictionColumns], is.numeric, logical(1))) ||
		any(!is.finite(as.matrix(predictions[predictionColumns]))) ||
		any(predictions$rowId != floor(predictions$rowId))) {
		stop("Predictions must have unique numeric rowId and finite learner predictions.", call. = FALSE)
	}
	predictionColumns
}

#' Load and validate truth for the complete test population
#'
#' @param population Extracted test population with rowId, subjectId and indexDate.
#' @param cdmDatabasePath Path to the materialized DuckDB database.
#' @return Truth keyed by rowId in population order.
readTestTruth <- function(population, cdmDatabasePath) {
	columns <- c("rowId", "subjectId", "indexDate")
	if (!is.data.frame(population) || !all(columns %in% names(population)) ||
		nrow(population) == 0L || anyNA(population[columns]) ||
		!is.numeric(population$rowId) || any(!is.finite(population$rowId)) ||
		any(population$rowId != floor(population$rowId)) || anyDuplicated(population$rowId) ||
		!inherits(population$indexDate, "Date") ||
		anyDuplicated(population[c("subjectId", "indexDate")])) {
		stop("Population must have unique, non-missing rowId and person/date keys.", call. = FALSE)
	}
	if (length(cdmDatabasePath) != 1L || is.na(cdmDatabasePath) ||
		!file.exists(cdmDatabasePath)) {
		stop("CDM database does not exist.", call. = FALSE)
	}
	connection <- DBI::dbConnect(drv = duckdb::duckdb(), dbdir = cdmDatabasePath, read_only = TRUE)
	on.exit(DBI::dbDisconnect(conn = connection, shutdown = TRUE), add = TRUE)
	truth <- DBI::dbGetQuery(conn = connection, statement = paste(
		"SELECT person_id, index_date, true_propensity, p0, p1, true_cate",
		"FROM truth.person_truth WHERE split = 'test' AND replicate_id = 0"
	))
	keys <- c("person_id", "index_date")
	values <- c("true_propensity", "p0", "p1", "true_cate")
	if (anyNA(truth[keys]) || anyDuplicated(truth[keys]) ||
		!all(vapply(truth[values], is.numeric, logical(1))) ||
		any(!is.finite(as.matrix(truth[values])))) {
		stop("Test truth must have unique keys and finite truth values.", call. = FALSE)
	}
	lookup <- data.frame(person_id = population$subjectId, index_date = population$indexDate)
	if (nrow(truth) != nrow(lookup) ||
		nrow(dplyr::anti_join(x = lookup, y = truth, by = keys)) != 0L ||
		nrow(dplyr::anti_join(x = truth, y = lookup, by = keys)) != 0L) {
		stop("Population and test truth must have exactly matching person/date keys.", call. = FALSE)
	}
	matched <- dplyr::left_join(x = lookup, y = truth, by = keys)
	data.frame(population[columns], matched[values])
}

#' Match complete learner predictions to cached test truth
#'
#' @param predictions Learner predictions for every cached rowId.
#' @param truthCache Data frame returned by readTestTruth().
#' @return Prediction and truth values in prediction order.
matchPredictionTruth <- function(predictions, truthCache) {
	predictionColumns <- validateEvaluationPredictions(predictions = predictions)
	columns <- c("rowId", "subjectId", "indexDate", "true_propensity", "p0", "p1", "true_cate")
	values <- c("true_propensity", "p0", "p1", "true_cate")
	if (!is.data.frame(truthCache) || !all(columns %in% names(truthCache)) ||
		nrow(truthCache) == 0L || anyNA(truthCache[columns]) ||
		!is.numeric(truthCache$rowId) || any(!is.finite(truthCache$rowId)) ||
		any(truthCache$rowId != floor(truthCache$rowId)) || anyDuplicated(truthCache$rowId) ||
		!inherits(truthCache$indexDate, "Date") ||
		anyDuplicated(truthCache[c("subjectId", "indexDate")]) ||
		!all(vapply(truthCache[values], is.numeric, logical(1))) ||
		any(!is.finite(as.matrix(truthCache[values])))) {
		stop("Truth cache must have unique keys and finite truth values.", call. = FALSE)
	}
	positions <- match(predictions$rowId, truthCache$rowId)
	if (nrow(predictions) != nrow(truthCache) || anyNA(positions)) {
		stop("Predictions must cover every truth cache rowId exactly once.", call. = FALSE)
	}
	matched <- truthCache[positions, , drop = FALSE]
	data.frame(
		rowId = predictions$rowId,
		subjectId = matched$subjectId,
		indexDate = matched$indexDate,
		predictions[setdiff(predictionColumns, "rowId")],
		matched[values],
		plce_error = predictions$plce - matched$true_cate
	)
}

#' Calculate simulation CATE prediction metrics
#'
#' @param predictionTruth Data frame returned by readPredictionTruth().
#' @return One-row data frame with count, RMSE, MAE, mean error and correlation.
calculateCateMetrics <- function(predictionTruth) {
	if (!is.data.frame(predictionTruth) || nrow(predictionTruth) == 0L ||
		!all(c("plce", "true_cate", "plce_error") %in% names(predictionTruth)) ||
		!all(vapply(predictionTruth[c("plce", "true_cate", "plce_error")], is.numeric, logical(1))) ||
		any(!is.finite(as.matrix(predictionTruth[c("plce", "true_cate", "plce_error")]))) ||
		!isTRUE(all.equal(predictionTruth$plce_error,
			predictionTruth$plce - predictionTruth$true_cate, tolerance = 1e-12))) {
		stop("predictionTruth must contain finite predictions, truth, and consistent errors.", call. = FALSE)
	}
	correlation <- NA_real_
	if (nrow(predictionTruth) > 1L && stats::sd(predictionTruth$plce) > 0 &&
		stats::sd(predictionTruth$true_cate) > 0) {
		correlation <- stats::cor(x = predictionTruth$plce, y = predictionTruth$true_cate)
	}
	data.frame(
		person_count = nrow(predictionTruth),
		rmse = sqrt(mean(predictionTruth$plce_error^2)),
		mae = mean(abs(predictionTruth$plce_error)),
		mean_error = mean(predictionTruth$plce_error),
		correlation = correlation
	)
}
