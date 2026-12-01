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
