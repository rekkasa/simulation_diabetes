# OMOP CDM validation ---------------------------------------------------------

getTableRowCount <- function(connection, schema, table) {
	DBI::dbGetQuery(
		conn = connection,
		statement = stringr::str_c("SELECT COUNT(*) AS row_count FROM ", schema, ".", table)
	)$row_count[[1]]
}

validateRawOmopData <- function(connection) {
	for (table in c("analysis.core", "analysis.nuisance", "analysis.factual", "truth.effects")) {
		invalid <- DBI::dbGetQuery(
			conn = connection,
			statement = paste(
				"WITH counts AS (SELECT population_id, COUNT(*) AS n,",
				"COUNT(person_id) AS nonnull, COUNT(DISTINCT person_id) AS distinct_n",
				"FROM", table, "GROUP BY population_id)",
				"SELECT COUNT(*) AS n FROM metadata.population p",
				"FULL OUTER JOIN counts c USING (population_id)",
				"WHERE p.population_id IS NULL OR c.population_id IS NULL",
				"OR c.n <> p.n_generated OR c.nonnull <> c.n OR c.distinct_n <> c.n"
			)
		)$n[[1]]
		if (invalid > 0L) {
			stop("Invalid raw population counts or keys: ", table, call. = FALSE)
		}
		if (table != "analysis.core") {
			mismatch <- DBI::dbGetQuery(
				conn = connection,
				statement = paste(
					"SELECT COUNT(*) AS n FROM ((SELECT population_id, person_id",
					"FROM analysis.core EXCEPT SELECT population_id, person_id FROM", table,
					") UNION ALL (SELECT population_id, person_id FROM", table,
					"EXCEPT SELECT population_id, person_id FROM analysis.core))"
				)
			)$n[[1]]
			if (mismatch > 0L) {
				stop("Raw person keys do not match analysis.core: ", table, call. = FALSE)
			}
		}
	}
	invalid_events <- DBI::dbGetQuery(
		conn = connection,
		statement = paste(
			"SELECT COUNT(*) AS n FROM analysis.event_ledger e",
			"LEFT JOIN metadata.population p ON e.population_id = p.population_id",
			"LEFT JOIN analysis.core c ON e.population_id = c.population_id",
			"AND e.person_id = c.person_id",
			"WHERE p.population_id IS NULL OR p.split NOT IN ('train', 'test')",
			"OR c.person_id IS NULL"
		)
	)$n[[1]]
	if (invalid_events > 0L) {
		stop("Event ledger contains invalid population or person keys.", call. = FALSE)
	}
	invisible(TRUE)
}

validateOmopMaterialization <- function(connection, raw) {
	metadata <- validateStudyPopulationMetadata(connection = connection)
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
	populations <- metadata$populations
	populations <- populations[populations$split %in% c("train", "test"), ]
	for (index in seq_len(nrow(populations))) {
		population <- populations[index, ]
		members <- truth[truth$population_id == population$population_id, ]
		if (nrow(members) != population$n_generated ||
			any(members$split != population$split) ||
			any(members$replicate_id != population$replicate_id)) {
			stop("Truth membership does not match population metadata.", call. = FALSE)
		}
		table <- if (population$split == "test") {
			"cohort_test_shared"
		} else {
			stringr::str_c("cohort_train_", population$replicate_id)
		}
		identifier <- DBI::dbQuoteIdentifier(
			conn = connection,
			x = DBI::Id(schema = "results", table = table)
		)
		population_id <- DBI::dbQuoteString(
			conn = connection,
			x = population$population_id
		)
		difference <- DBI::dbGetQuery(
			conn = connection,
			statement = paste(
				"WITH expected AS (SELECT cohort.* FROM results.cohort cohort",
				"JOIN truth.person_truth truth ON cohort.subject_id = truth.person_id",
				"WHERE truth.population_id =", population_id, "),",
				"actual AS (SELECT * FROM", identifier, ")",
				"SELECT COUNT(*) AS n FROM ((SELECT * FROM expected EXCEPT ALL",
				"SELECT * FROM actual) UNION ALL (SELECT * FROM actual EXCEPT ALL",
				"SELECT * FROM expected))"
			)
		)$n[[1]]
		if (difference != 0L) {
			stop("Cohort rows do not match population membership: ", table, call. = FALSE)
		}
		missing_subjects <- DBI::dbGetQuery(
			conn = connection,
			statement = paste(
				"SELECT COUNT(*) AS n FROM (SELECT person_id FROM truth.person_truth",
				"WHERE population_id =", population_id,
				"EXCEPT SELECT subject_id FROM", identifier, ")"
			)
		)$n[[1]]
		if (missing_subjects > 0L) {
			stop("Cohort subjects do not match population truth: ", table, call. = FALSE)
		}
	}
	if (any(!truth$population_id %in% populations$population_id)) {
		stop("Truth membership does not match population metadata.", call. = FALSE)
	}
	aliases <- DBI::dbGetQuery(
		conn = connection,
		statement = paste(
			"SELECT table_name FROM information_schema.tables",
			"WHERE table_schema = 'results' AND table_name LIKE 'cohort_test_%'",
			"AND table_name <> 'cohort_test_shared'"
		)
	)
	if (nrow(aliases) > 0L) {
		stop("Per-replicate test cohort aliases are not allowed.", call. = FALSE)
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
