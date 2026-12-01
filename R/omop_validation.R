# OMOP CDM validation ---------------------------------------------------------

getTableRowCount <- function(connection, schema, table) {
	DBI::dbGetQuery(
		conn = connection,
		statement = stringr::str_c("SELECT COUNT(*) AS row_count FROM ", schema, ".", table)
	)$row_count[[1]]
}

validateOmopMaterialization <- function(connection, raw) {
	peopleCount <- length(unique(stringr::str_c(
		raw$people$population_id,
		raw$people$person_id,
		sep = ":"
	)))
	if (getTableRowCount(connection = connection, schema = "cdm", table = "person") != peopleCount) {
		stop("CDM person count does not match materialized simulation people.", call. = FALSE)
	}
	truth <- DBI::dbGetQuery(conn = connection, statement = "SELECT * FROM truth.person_truth")
	people <- DBI::dbGetQuery(conn = connection, statement = "SELECT person_id FROM cdm.person")
	if (nrow(truth) != peopleCount || anyNA(truth) ||
		anyDuplicated(truth[c("person_id", "index_date")]) ||
		anyDuplicated(truth$person_id) ||
		!setequal(truth$person_id, people$person_id) ||
		any(!truth$split %in% c("train", "test"))) {
		stop("Truth rows must match CDM persons exactly once.", call. = FALSE)
	}
	values <- truth[, c("true_propensity", "p0", "p1", "true_cate")]
	if (any(!is.finite(as.matrix(values))) ||
		any(truth$true_propensity <= 0 | truth$true_propensity >= 1) ||
		any(truth$p0 <= 0 | truth$p0 >= 1 | truth$p1 <= 0 | truth$p1 >= 1) ||
		any(truth$true_cate <= 0) ||
		any(abs(truth$true_cate - (truth$p0 - truth$p1)) > 1e-12)) {
		stop("Truth probabilities or CATE are invalid.", call. = FALSE)
	}
	source <- raw$truth
	names(source)[names(source) == "person_id"] <- "source_person_id"
	keys <- c("population_id", "source_person_id")
	if (anyDuplicated(source[keys]) || anyDuplicated(truth[keys]) ||
		nrow(dplyr::anti_join(x = truth, y = source, by = keys)) > 0L ||
		nrow(dplyr::anti_join(x = source, y = truth, by = keys)) > 0L) {
		stop("Materialized truth does not match raw truth keys.", call. = FALSE)
	}
	comparison <- dplyr::inner_join(x = truth, y = source, by = keys, suffix = c("", "_raw"))
	for (column in c("split", "replicate_id", "true_propensity", "p0", "p1", "true_cate")) {
		if (!isTRUE(all.equal(comparison[[column]], comparison[[paste0(column, "_raw")]],
			check.attributes = FALSE, tolerance = 0))) {
			stop("Materialized truth differs from raw truth: ", column, call. = FALSE)
		}
	}
	expectedCounts <- c(
		condition_occurrence = sum(raw$events$event_type == "condition"),
		measurement = sum(raw$events$event_type == "measurement"),
		drug_exposure = sum(raw$events$event_type == "drug"),
		procedure_occurrence = sum(raw$events$event_type == "procedure"),
		visit_occurrence = sum(raw$events$event_type == "visit")
	)
	for (table in names(expectedCounts)) {
		actualCount <- getTableRowCount(connection = connection, schema = "cdm", table = table)
		if (actualCount != expectedCounts[[table]]) {
			stop("CDM table count does not match event ledger: ", table, call. = FALSE)
		}
	}
	invalidColumns <- DBI::dbGetQuery(
		conn = connection,
		statement = paste(
			"SELECT column_name FROM information_schema.columns",
			"WHERE table_schema IN ('cdm', 'results')",
			"AND lower(column_name) IN ('p0', 'p1', 'true_cate', 'true_propensity')"
		)
	)
	if (nrow(invalidColumns) > 0L) {
		stop("OMOP database contains private simulator truth columns.", call. = FALSE)
	}
	eventConceptColumns <- c(
		condition_occurrence = "condition_concept_id",
		measurement = "measurement_concept_id",
		drug_exposure = "drug_concept_id",
		procedure_occurrence = "procedure_concept_id",
		visit_occurrence = "visit_concept_id"
	)
	for (table in names(eventConceptColumns)) {
		conceptColumn <- eventConceptColumns[[table]]
		missingConcepts <- DBI::dbGetQuery(
			conn = connection,
			statement = paste(
				"SELECT COUNT(*) AS row_count",
				stringr::str_c("FROM cdm.", table, " AS event"),
				"LEFT JOIN cdm.concept AS concept",
				stringr::str_c("ON event.", conceptColumn, " = concept.concept_id"),
				"WHERE concept.concept_id IS NULL"
			)
		)$row_count[[1]]
		if (missingConcepts > 0L) {
			stop("CDM table references concepts outside the study vocabulary: ", table, call. = FALSE)
		}
	}
	eventDateColumns <- list(
		condition_occurrence = c("condition_start_date", "condition_end_date"),
		measurement = c("measurement_date", "measurement_date"),
		drug_exposure = c("drug_exposure_start_date", "drug_exposure_end_date"),
		procedure_occurrence = c("procedure_date", "procedure_date"),
		visit_occurrence = c("visit_start_date", "visit_end_date")
	)
	for (table in names(eventDateColumns)) {
		dateColumns <- eventDateColumns[[table]]
		outOfObservationCount <- DBI::dbGetQuery(
			conn = connection,
			statement = paste(
				"SELECT COUNT(*) AS row_count",
				stringr::str_c("FROM cdm.", table, " AS event"),
				"INNER JOIN cdm.observation_period AS observation_period",
				"ON event.person_id = observation_period.person_id",
				stringr::str_c(
					"WHERE event.",
					dateColumns[[1]],
					" < observation_period.observation_period_start_date"
				),
				stringr::str_c(
					"OR event.",
					dateColumns[[2]],
					" > observation_period.observation_period_end_date"
				)
			)
		)$row_count[[1]]
		if (outOfObservationCount > 0L) {
			stop("CDM event falls outside its observation period: ", table, call. = FALSE)
		}
	}
	invisible(TRUE)
}
