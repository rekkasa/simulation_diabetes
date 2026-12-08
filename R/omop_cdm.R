# OMOP CDM materialization ----------------------------------------------------

log_omop_event <- function(
	logger,
	level,
	event,
	fields = list(),
	console = TRUE,
	required = FALSE
) {
	if (is.null(logger)) {
		return(invisible(NULL))
	}
	log_study_event(
		logger = logger,
		level = level,
		event = event,
		fields = fields,
		console = console,
		required = required
	)
}

start_omop_stage <- function(logger, stage, fields = list(), console = FALSE) {
	if (is.null(logger)) {
		return(proc.time()[["elapsed"]])
	}
	set_study_log_context(logger = logger, stage = stage, fields = fields)
	log_omop_event(
		logger = logger,
		level = "INFO",
		event = "stage_started",
		console = console
	)
	proc.time()[["elapsed"]]
}

complete_omop_stage <- function(logger, started, fields = list(), console = FALSE) {
	if (is.null(logger)) {
		return(invisible(NULL))
	}
	if (!is.null(logger$context)) {
		logger$context[["component"]] <- NULL
	}
	log_omop_event(
		logger = logger,
		level = "INFO",
		event = "stage_completed",
		fields = c(
			fields,
			list(elapsed_seconds = proc.time()[["elapsed"]] - started)
		),
		console = console
	)
	invisible(NULL)
}

set_omop_component <- function(logger, component) {
	if (is.null(logger)) {
		return(invisible(NULL))
	}
	if (is.null(logger$context)) {
		logger$context <- list()
	}
	logger$context[["component"]] <- component
	invisible(NULL)
}

close_omop_connection_quietly <- function(connection, label) {
	failure <- tryCatch(
		expr = withCallingHandlers(
			{
				closeOmopDatabase(connection = connection)
				NULL
			},
			warning = function(warning) invokeRestart("muffleWarning"),
			message = function(message) invokeRestart("muffleMessage")
		),
		error = function(error) error
	)
	if (inherits(failure, "error")) {
		tryCatch(
			expr = cat(
				"Failed to close the ", label, " database during cleanup: ",
				conditionMessage(failure),
				"\n",
				sep = "",
				file = stderr()
			),
			error = function(error) NULL
		)
		return(invisible(FALSE))
	}
	invisible(TRUE)
}

createOmopTables <- function(connection) {
	statements <- c(
		"CREATE SCHEMA cdm",
		"CREATE SCHEMA results",
		"CREATE SCHEMA truth",
		"CREATE SCHEMA metadata",
		paste(
			"CREATE TABLE truth.person_truth (person_id BIGINT NOT NULL, index_date DATE NOT NULL,",
			"population_id VARCHAR NOT NULL, source_person_id BIGINT NOT NULL, split VARCHAR NOT NULL,",
			"replicate_id INTEGER NOT NULL, true_propensity DOUBLE NOT NULL, p0 DOUBLE NOT NULL,",
			"p1 DOUBLE NOT NULL, true_cate DOUBLE NOT NULL, PRIMARY KEY (person_id, index_date))"
		),
		paste(
			"CREATE TABLE cdm.person (person_id BIGINT, gender_concept_id BIGINT,",
			"year_of_birth INTEGER, month_of_birth INTEGER, day_of_birth INTEGER,",
			"birth_datetime TIMESTAMP, race_concept_id BIGINT, ethnicity_concept_id BIGINT,",
			"location_id BIGINT, provider_id BIGINT, care_site_id BIGINT,",
			"person_source_value VARCHAR, gender_source_value VARCHAR,",
			"gender_source_concept_id BIGINT, race_source_value VARCHAR,",
			"race_source_concept_id BIGINT, ethnicity_source_value VARCHAR,",
			"ethnicity_source_concept_id BIGINT)"
		),
		paste(
			"CREATE TABLE cdm.observation_period (observation_period_id BIGINT,",
			"person_id BIGINT, observation_period_start_date DATE,",
			"observation_period_end_date DATE, period_type_concept_id BIGINT)"
		),
		paste(
			"CREATE TABLE cdm.visit_occurrence (visit_occurrence_id BIGINT, person_id BIGINT,",
			"visit_concept_id BIGINT, visit_start_date DATE, visit_start_datetime TIMESTAMP,",
			"visit_end_date DATE, visit_end_datetime TIMESTAMP, visit_type_concept_id BIGINT,",
			"provider_id BIGINT, care_site_id BIGINT, visit_source_value VARCHAR,",
			"visit_source_concept_id BIGINT, admitted_from_concept_id BIGINT,",
			"admitted_from_source_value VARCHAR, discharged_to_concept_id BIGINT,",
			"discharged_to_source_value VARCHAR, preceding_visit_occurrence_id BIGINT)"
		),
		paste(
			"CREATE TABLE cdm.condition_occurrence (condition_occurrence_id BIGINT,",
			"person_id BIGINT, condition_concept_id BIGINT, condition_start_date DATE,",
			"condition_start_datetime TIMESTAMP, condition_end_date DATE,",
			"condition_end_datetime TIMESTAMP, condition_type_concept_id BIGINT,",
			"condition_status_concept_id BIGINT, stop_reason VARCHAR, provider_id BIGINT,",
			"visit_occurrence_id BIGINT, visit_detail_id BIGINT, condition_source_value VARCHAR,",
			"condition_source_concept_id BIGINT, condition_status_source_value VARCHAR)"
		),
		paste(
			"CREATE TABLE cdm.measurement (measurement_id BIGINT, person_id BIGINT,",
			"measurement_concept_id BIGINT, measurement_date DATE, measurement_datetime TIMESTAMP,",
			"measurement_time VARCHAR, measurement_type_concept_id BIGINT, operator_concept_id BIGINT,",
			"value_as_number DOUBLE, value_as_concept_id BIGINT, unit_concept_id BIGINT,",
			"range_low DOUBLE, range_high DOUBLE, provider_id BIGINT, visit_occurrence_id BIGINT,",
			"visit_detail_id BIGINT, measurement_source_value VARCHAR,",
			"measurement_source_concept_id BIGINT, unit_source_value VARCHAR,",
			"unit_source_concept_id BIGINT, value_source_value VARCHAR,",
			"measurement_event_id BIGINT, meas_event_field_concept_id BIGINT)"
		),
		paste(
			"CREATE TABLE cdm.drug_exposure (drug_exposure_id BIGINT, person_id BIGINT,",
			"drug_concept_id BIGINT, drug_exposure_start_date DATE,",
			"drug_exposure_start_datetime TIMESTAMP, drug_exposure_end_date DATE,",
			"drug_exposure_end_datetime TIMESTAMP, verbatim_end_date DATE,",
			"drug_type_concept_id BIGINT, stop_reason VARCHAR, refills INTEGER, quantity DOUBLE,",
			"days_supply INTEGER, sig VARCHAR, route_concept_id BIGINT, lot_number VARCHAR,",
			"provider_id BIGINT, visit_occurrence_id BIGINT, visit_detail_id BIGINT,",
			"drug_source_value VARCHAR, drug_source_concept_id BIGINT, route_source_value VARCHAR,",
			"dose_unit_source_value VARCHAR)"
		),
		paste(
			"CREATE TABLE cdm.procedure_occurrence (procedure_occurrence_id BIGINT,",
			"person_id BIGINT, procedure_concept_id BIGINT, procedure_date DATE,",
			"procedure_datetime TIMESTAMP, procedure_type_concept_id BIGINT, modifier_concept_id BIGINT,",
			"quantity INTEGER, provider_id BIGINT, visit_occurrence_id BIGINT, visit_detail_id BIGINT,",
			"procedure_source_value VARCHAR, procedure_source_concept_id BIGINT,",
			"modifier_source_value VARCHAR)"
		),
		"CREATE TABLE cdm.death (person_id BIGINT, death_date DATE, death_datetime TIMESTAMP, death_type_concept_id BIGINT, cause_concept_id BIGINT, cause_source_value VARCHAR, cause_source_concept_id BIGINT)",
		"CREATE TABLE cdm.observation (observation_id BIGINT, person_id BIGINT, observation_concept_id BIGINT, observation_date DATE, observation_datetime TIMESTAMP, observation_type_concept_id BIGINT, value_as_number DOUBLE, value_as_string VARCHAR, value_as_concept_id BIGINT, qualifier_concept_id BIGINT, unit_concept_id BIGINT, provider_id BIGINT, visit_occurrence_id BIGINT, visit_detail_id BIGINT, observation_source_value VARCHAR, observation_source_concept_id BIGINT, unit_source_value VARCHAR, qualifier_source_value VARCHAR, value_source_value VARCHAR, observation_event_id BIGINT, obs_event_field_concept_id BIGINT)",
		"CREATE TABLE cdm.condition_era (condition_era_id BIGINT, person_id BIGINT, condition_concept_id BIGINT, condition_era_start_date DATE, condition_era_end_date DATE, condition_occurrence_count INTEGER, gap_days INTEGER)",
		"CREATE TABLE cdm.drug_era (drug_era_id BIGINT, person_id BIGINT, drug_concept_id BIGINT, drug_era_start_date DATE, drug_era_end_date DATE, drug_exposure_count INTEGER, gap_days INTEGER)",
		"CREATE TABLE cdm.dose_era (dose_era_id BIGINT, person_id BIGINT, drug_concept_id BIGINT, unit_concept_id BIGINT, dose_value DOUBLE, dose_era_start_date DATE, dose_era_end_date DATE)",
		"CREATE TABLE cdm.device_exposure (device_exposure_id BIGINT, person_id BIGINT, device_concept_id BIGINT, device_exposure_start_date DATE, device_exposure_start_datetime TIMESTAMP, device_exposure_end_date DATE, device_exposure_end_datetime TIMESTAMP, device_type_concept_id BIGINT, unique_device_id VARCHAR, production_id VARCHAR, quantity INTEGER, provider_id BIGINT, visit_occurrence_id BIGINT, visit_detail_id BIGINT, device_source_value VARCHAR, device_source_concept_id BIGINT, unit_concept_id BIGINT, unit_source_value VARCHAR, unit_source_concept_id BIGINT)",
		"CREATE TABLE cdm.concept (concept_id BIGINT, concept_name VARCHAR, domain_id VARCHAR, vocabulary_id VARCHAR, concept_class_id VARCHAR, standard_concept VARCHAR, concept_code VARCHAR, valid_start_date DATE, valid_end_date DATE, invalid_reason VARCHAR)",
		"CREATE TABLE cdm.vocabulary (vocabulary_id VARCHAR, vocabulary_name VARCHAR, vocabulary_reference VARCHAR, vocabulary_version VARCHAR, vocabulary_concept_id BIGINT)",
		"CREATE TABLE cdm.domain (domain_id VARCHAR, domain_name VARCHAR, domain_concept_id BIGINT)",
		"CREATE TABLE cdm.concept_class (concept_class_id VARCHAR, concept_class_name VARCHAR, concept_class_concept_id BIGINT)",
		"CREATE TABLE cdm.concept_relationship (concept_id_1 BIGINT, concept_id_2 BIGINT, relationship_id VARCHAR, valid_start_date DATE, valid_end_date DATE, invalid_reason VARCHAR)",
		"CREATE TABLE cdm.relationship (relationship_id VARCHAR, relationship_name VARCHAR, is_hierarchical VARCHAR, defines_ancestry VARCHAR, reverse_relationship_id VARCHAR, relationship_concept_id BIGINT)",
		"CREATE TABLE cdm.concept_synonym (concept_id BIGINT, concept_synonym_name VARCHAR, language_concept_id BIGINT)",
		"CREATE TABLE cdm.concept_ancestor (ancestor_concept_id BIGINT, descendant_concept_id BIGINT, min_levels_of_separation INTEGER, max_levels_of_separation INTEGER)",
		"CREATE TABLE cdm.source_to_concept_map (source_code VARCHAR, source_concept_id BIGINT, source_vocabulary_id VARCHAR, source_code_description VARCHAR, target_concept_id BIGINT, target_vocabulary_id VARCHAR, valid_start_date DATE, valid_end_date DATE, invalid_reason VARCHAR)",
		"CREATE TABLE cdm.drug_strength (drug_concept_id BIGINT, ingredient_concept_id BIGINT, amount_value DOUBLE, amount_unit_concept_id BIGINT, numerator_value DOUBLE, numerator_unit_concept_id BIGINT, denominator_value DOUBLE, denominator_unit_concept_id BIGINT, box_size INTEGER, valid_start_date DATE, valid_end_date DATE, invalid_reason VARCHAR)",
		"CREATE TABLE cdm.cohort_definition (cohort_definition_id BIGINT, cohort_definition_name VARCHAR, cohort_definition_description VARCHAR, definition_type_concept_id BIGINT, cohort_definition_syntax VARCHAR, subject_concept_id BIGINT, cohort_initiation_date DATE)",
		"CREATE TABLE results.cohort (cohort_definition_id BIGINT, subject_id BIGINT, cohort_start_date DATE, cohort_end_date DATE)"
	)
	for (statement in statements) {
		DBI::dbExecute(conn = connection, statement = statement)
	}
	invisible(connection)
}

openOmopDatabase <- function(path, overwrite = FALSE) {
	if (file.exists(path)) {
		if (!overwrite) {
			stop("OMOP database already exists: ", path, call. = FALSE)
		}
		file.remove(path)
	}
	connection <- DBI::dbConnect(
		drv = duckdb::duckdb(),
		dbdir = path,
		read_only = FALSE
	)
	tryCatch(
		expr = createOmopTables(connection = connection),
		error = function(error) {
			try(
				expr = DBI::dbDisconnect(conn = connection, shutdown = TRUE),
				silent = TRUE
			)
			stop(error)
		}
	)
	connection
}

closeOmopDatabase <- function(connection) {
	DBI::dbDisconnect(conn = connection, shutdown = TRUE)
}

readSimulationMaterializationData <- function(connection) {
	people <- DBI::dbGetQuery(
		conn = connection,
		statement = paste(
			"SELECT core.*, nuisance.* EXCLUDE (population_id, person_id),",
			"factual.treatment, factual.outcome_hhf_365d, population.split,",
			"population.replicate_id",
			"FROM analysis.core AS core",
			"INNER JOIN analysis.nuisance AS nuisance USING (population_id, person_id)",
			"INNER JOIN analysis.factual AS factual USING (population_id, person_id)",
			"INNER JOIN metadata.population AS population USING (population_id)",
			"WHERE population.split IN ('train', 'test')"
		)
	)
	events <- DBI::dbGetQuery(
		conn = connection,
		statement = paste(
			"SELECT event_ledger.*",
			"FROM analysis.event_ledger AS event_ledger",
			"INNER JOIN metadata.population AS population",
			"USING (population_id)",
			"WHERE population.split IN ('train', 'test')"
		)
	)
	truth <- DBI::dbGetQuery(
		conn = connection,
		statement = paste(
			"SELECT effects.population_id, effects.person_id, effects.true_propensity,",
			"effects.p0, effects.p1, effects.true_cate, population.split, population.replicate_id",
			"FROM truth.effects AS effects",
			"INNER JOIN metadata.population AS population USING (population_id)",
			"WHERE population.split IN ('train', 'test')"
		)
	)
	list(people = people, events = events, truth = truth)
}

createPersonMap <- function(people, indexDate, baselineDays, followupDays) {
	people <- dplyr::arrange(people, population_id, person_id)
	people$cdm_person_id <- as.numeric(seq_len(nrow(people)))
	people$index_date <- as.Date(indexDate)
	people$birth_date <- people$index_date - round(people$age * 365.25)
	people$observation_start_date <- pmin(
		people$index_date - baselineDays,
		people$index_date - round(people$diabetes_duration * 365.25)
	)
	people$observation_end_date <- people$index_date + followupDays
	people
}

mapLedgerConceptIds <- function(events, mapping) {
	vapply(
		X = seq_len(nrow(events)),
		FUN = function(index) {
			resolveMappingConceptId(
				mapping = mapping,
				logicalConceptKey = events$logical_concept_key[[index]],
				eventKey = events$event_key[[index]]
			)
		},
		FUN.VALUE = numeric(1)
	)
}

writeCdmClinicalTables <- function(connection, people, ledger, mapping, logger = NULL) {
	set_omop_component(logger = logger, component = "person")
	person <- tibble::tibble(
		person_id = people$cdm_person_id,
		gender_concept_id = ifelse(
			test = people$sex == 1L,
			yes = mapping$concepts$female$concept_id,
			no = mapping$concepts$male$concept_id
		),
		year_of_birth = as.integer(format(people$birth_date, "%Y")),
		month_of_birth = as.integer(format(people$birth_date, "%m")),
		day_of_birth = as.integer(format(people$birth_date, "%d")),
		birth_datetime = as.POSIXct(people$birth_date),
		race_concept_id = 0,
		ethnicity_concept_id = 0,
		location_id = NA_real_,
		provider_id = NA_real_,
		care_site_id = NA_real_,
		person_source_value = stringr::str_c(people$population_id, people$person_id, sep = ":"),
		gender_source_value = ifelse(test = people$sex == 1L, yes = "F", no = "M"),
		gender_source_concept_id = 0,
		race_source_value = NA_character_,
		race_source_concept_id = 0,
		ethnicity_source_value = NA_character_,
		ethnicity_source_concept_id = 0
	)
	DBI::dbWriteTable(
		conn = connection,
		name = DBI::Id(schema = "cdm", table = "person"),
		value = person,
		append = TRUE
	)
	log_omop_event(
		logger = logger,
		level = "INFO",
		event = "clinical_table_written",
		fields = list(table = "person", n_rows = nrow(person))
	)
	set_omop_component(logger = logger, component = "observation_period")
	observationPeriod <- tibble::tibble(
		observation_period_id = people$cdm_person_id,
		person_id = people$cdm_person_id,
		observation_period_start_date = people$observation_start_date,
		observation_period_end_date = people$observation_end_date,
		period_type_concept_id = 44814724
	)
	DBI::dbWriteTable(
		conn = connection,
		name = DBI::Id(schema = "cdm", table = "observation_period"),
		value = observationPeriod,
		append = TRUE
	)
	log_omop_event(
		logger = logger,
		level = "INFO",
		event = "clinical_table_written",
		fields = list(table = "observation_period", n_rows = nrow(observationPeriod))
	)

	set_omop_component(logger = logger, component = "ledger_mapping")
	ledgerStarted <- proc.time()[["elapsed"]]
	log_omop_event(
		logger = logger,
		level = "INFO",
		event = "ledger_mapping_started",
		fields = list(n_events = nrow(ledger))
	)
	ledger <- dplyr::left_join(
		x = ledger,
		y = people[, c("population_id", "person_id", "cdm_person_id", "split", "replicate_id")],
		by = c("population_id", "person_id")
	)
	ledger$concept_id <- mapLedgerConceptIds(events = ledger, mapping = mapping)
	log_omop_event(
		logger = logger,
		level = "INFO",
		event = "ledger_mapping_completed",
		fields = list(
			n_events = nrow(ledger),
			elapsed_seconds = proc.time()[["elapsed"]] - ledgerStarted
		)
	)

	set_omop_component(logger = logger, component = "visit_occurrence")
	visitEvents <- dplyr::filter(ledger, event_type == "visit")
	visitEvents$visit_occurrence_id <- as.numeric(seq_len(nrow(visitEvents)))
	visit <- tibble::tibble(
		visit_occurrence_id = visitEvents$visit_occurrence_id,
		person_id = visitEvents$cdm_person_id,
		visit_concept_id = visitEvents$concept_id,
		visit_start_date = visitEvents$start_date,
		visit_start_datetime = as.POSIXct(visitEvents$start_date),
		visit_end_date = pmax(visitEvents$start_date, visitEvents$end_date),
		visit_end_datetime = as.POSIXct(pmax(visitEvents$start_date, visitEvents$end_date)),
		visit_type_concept_id = 32817,
		provider_id = NA_real_,
		care_site_id = NA_real_,
		visit_source_value = stringr::str_c("SIM:", visitEvents$logical_concept_key),
		visit_source_concept_id = 0,
		admitted_from_concept_id = 0,
		admitted_from_source_value = NA_character_,
		discharged_to_concept_id = 0,
		discharged_to_source_value = NA_character_,
		preceding_visit_occurrence_id = NA_real_
	)
	DBI::dbWriteTable(
		conn = connection,
		name = DBI::Id(schema = "cdm", table = "visit_occurrence"),
		value = visit,
		append = TRUE
	)
	log_omop_event(
		logger = logger,
		level = "INFO",
		event = "clinical_table_written",
		fields = list(table = "visit_occurrence", n_rows = nrow(visit))
	)
	visitReference <- visitEvents[, c("population_id", "person_id", "event_key", "visit_occurrence_id")]
	names(visitReference)[names(visitReference) == "event_key"] <- "visit_key"
	ledger <- dplyr::left_join(
		x = ledger,
		y = visitReference,
		by = c("population_id", "person_id", "visit_key")
	)

	set_omop_component(logger = logger, component = "condition_occurrence")
	conditionEvents <- dplyr::filter(ledger, event_type == "condition")
	condition <- tibble::tibble(
		condition_occurrence_id = as.numeric(seq_len(nrow(conditionEvents))),
		person_id = conditionEvents$cdm_person_id,
		condition_concept_id = conditionEvents$concept_id,
		condition_start_date = conditionEvents$start_date,
		condition_start_datetime = as.POSIXct(conditionEvents$start_date),
		condition_end_date = conditionEvents$end_date,
		condition_end_datetime = as.POSIXct(conditionEvents$end_date),
		condition_type_concept_id = 32020,
		condition_status_concept_id = 0,
		stop_reason = NA_character_,
		provider_id = NA_real_,
		visit_occurrence_id = conditionEvents$visit_occurrence_id,
		visit_detail_id = NA_real_,
		condition_source_value = stringr::str_c("SIM:", conditionEvents$logical_concept_key),
		condition_source_concept_id = 0,
		condition_status_source_value = NA_character_
	)
	DBI::dbWriteTable(
		conn = connection,
		name = DBI::Id(schema = "cdm", table = "condition_occurrence"),
		value = condition,
		append = TRUE
	)
	log_omop_event(
		logger = logger,
		level = "INFO",
		event = "clinical_table_written",
		fields = list(table = "condition_occurrence", n_rows = nrow(condition))
	)

	set_omop_component(logger = logger, component = "measurement")
	measurementEvents <- dplyr::filter(ledger, event_type == "measurement")
	measurement <- tibble::tibble(
		measurement_id = as.numeric(seq_len(nrow(measurementEvents))),
		person_id = measurementEvents$cdm_person_id,
		measurement_concept_id = measurementEvents$concept_id,
		measurement_date = measurementEvents$start_date,
		measurement_datetime = as.POSIXct(measurementEvents$start_date),
		measurement_time = NA_character_,
		measurement_type_concept_id = 44818702,
		operator_concept_id = 0,
		value_as_number = measurementEvents$value_as_number,
		value_as_concept_id = 0,
		unit_concept_id = vapply(
			X = measurementEvents$logical_concept_key,
			FUN = function(key) getMappingUnitConceptId(mapping = mapping, logicalConceptKey = key),
			FUN.VALUE = numeric(1)
		),
		range_low = NA_real_,
		range_high = NA_real_,
		provider_id = NA_real_,
		visit_occurrence_id = measurementEvents$visit_occurrence_id,
		visit_detail_id = NA_real_,
		measurement_source_value = stringr::str_c("SIM:", measurementEvents$logical_concept_key),
		measurement_source_concept_id = 0,
		unit_source_value = NA_character_,
		unit_source_concept_id = 0,
		value_source_value = as.character(measurementEvents$value_as_number),
		measurement_event_id = NA_real_,
		meas_event_field_concept_id = 0
	)
	DBI::dbWriteTable(
		conn = connection,
		name = DBI::Id(schema = "cdm", table = "measurement"),
		value = measurement,
		append = TRUE
	)
	log_omop_event(
		logger = logger,
		level = "INFO",
		event = "clinical_table_written",
		fields = list(table = "measurement", n_rows = nrow(measurement))
	)

	set_omop_component(logger = logger, component = "drug_exposure")
	drugEvents <- dplyr::filter(ledger, event_type == "drug")
	drug <- tibble::tibble(
		drug_exposure_id = as.numeric(seq_len(nrow(drugEvents))),
		person_id = drugEvents$cdm_person_id,
		drug_concept_id = drugEvents$concept_id,
		drug_exposure_start_date = drugEvents$start_date,
		drug_exposure_start_datetime = as.POSIXct(drugEvents$start_date),
		drug_exposure_end_date = drugEvents$end_date,
		drug_exposure_end_datetime = as.POSIXct(drugEvents$end_date),
		verbatim_end_date = drugEvents$end_date,
		drug_type_concept_id = 38000177,
		stop_reason = NA_character_,
		refills = 0L,
		quantity = NA_real_,
		days_supply = as.integer(drugEvents$end_date - drugEvents$start_date + 1L),
		sig = NA_character_,
		route_concept_id = 0,
		lot_number = NA_character_,
		provider_id = NA_real_,
		visit_occurrence_id = drugEvents$visit_occurrence_id,
		visit_detail_id = NA_real_,
		drug_source_value = stringr::str_c("SIM:", drugEvents$logical_concept_key),
		drug_source_concept_id = 0,
		route_source_value = NA_character_,
		dose_unit_source_value = NA_character_
	)
	DBI::dbWriteTable(
		conn = connection,
		name = DBI::Id(schema = "cdm", table = "drug_exposure"),
		value = drug,
		append = TRUE
	)
	log_omop_event(
		logger = logger,
		level = "INFO",
		event = "clinical_table_written",
		fields = list(table = "drug_exposure", n_rows = nrow(drug))
	)

	set_omop_component(logger = logger, component = "procedure_occurrence")
	procedureEvents <- dplyr::filter(ledger, event_type == "procedure")
	procedure <- tibble::tibble(
		procedure_occurrence_id = as.numeric(seq_len(nrow(procedureEvents))),
		person_id = procedureEvents$cdm_person_id,
		procedure_concept_id = procedureEvents$concept_id,
		procedure_date = procedureEvents$start_date,
		procedure_datetime = as.POSIXct(procedureEvents$start_date),
		procedure_type_concept_id = 32817,
		modifier_concept_id = 0,
		quantity = 1L,
		provider_id = NA_real_,
		visit_occurrence_id = procedureEvents$visit_occurrence_id,
		visit_detail_id = NA_real_,
		procedure_source_value = stringr::str_c("SIM:", procedureEvents$logical_concept_key),
		procedure_source_concept_id = 0,
		modifier_source_value = NA_character_
	)
	DBI::dbWriteTable(
		conn = connection,
		name = DBI::Id(schema = "cdm", table = "procedure_occurrence"),
		value = procedure,
		append = TRUE
	)
	log_omop_event(
		logger = logger,
		level = "INFO",
		event = "clinical_table_written",
		fields = list(table = "procedure_occurrence", n_rows = nrow(procedure))
	)
	list(ledger = ledger, people = people, visit = visit)
}

writeCdmCohorts <- function(connection, materialized, mapping, logger = NULL) {
	ledger <- materialized$ledger
	people <- materialized$people
	visit <- materialized$visit
	set_omop_component(logger = logger, component = "cohort")
	treatmentEvents <- dplyr::filter(
		ledger,
		event_type == "drug" & logical_concept_key %in% c("empagliflozin", "sitagliptin")
	)
	treatmentCohort <- tibble::tibble(
		cohort_definition_id = ifelse(
			test = treatmentEvents$logical_concept_key == "empagliflozin",
			yes = mapping$cohorts$empagliflozin,
			no = mapping$cohorts$sitagliptin
		),
		subject_id = treatmentEvents$cdm_person_id,
		cohort_start_date = treatmentEvents$start_date,
		cohort_end_date = treatmentEvents$start_date + mapping$cdm$followup_days
	)
	hhfEvents <- dplyr::filter(
		ledger,
		event_type == "condition" & logical_concept_key == "heart_failure" & !is.na(visit_occurrence_id)
	)
	outcomeCohort <- tibble::tibble(
		cohort_definition_id = mapping$cohorts$heart_failure_hospitalization,
		subject_id = hhfEvents$cdm_person_id,
		cohort_start_date = hhfEvents$start_date,
		cohort_end_date = hhfEvents$end_date
	)
	cohort <- dplyr::bind_rows(treatmentCohort, outcomeCohort)
	DBI::dbWriteTable(
		conn = connection,
		name = DBI::Id(schema = "results", table = "cohort"),
		value = cohort,
		append = TRUE
	)
	log_omop_event(
		logger = logger,
		level = "INFO",
		event = "cohort_table_written",
		fields = list(table = "cohort", n_rows = nrow(cohort)),
		console = FALSE
	)
	for (split in unique(people$split)) {
		for (replicateId in unique(people$replicate_id[people$split == split])) {
			personIds <- people$cdm_person_id[
				people$split == split & people$replicate_id == replicateId
			]
			splitCohort <- cohort[cohort$subject_id %in% personIds, , drop = FALSE]
			tableName <- if (split == "test") {
				"cohort_test_shared"
			} else {
				stringr::str_c("cohort_train_", replicateId)
			}
			set_omop_component(logger = logger, component = tableName)
			DBI::dbWriteTable(
				conn = connection,
				name = DBI::Id(schema = "results", table = tableName),
				value = splitCohort,
				overwrite = TRUE
			)
			fields <- list(
				table = tableName,
				n_rows = nrow(splitCohort),
				split = split
			)
			if (split != "test") {
				fields$replicate_id <- replicateId
			}
			log_omop_event(
				logger = logger,
				level = "INFO",
				event = "cohort_table_written",
				fields = fields,
				console = FALSE
			)
		}
	}
	set_omop_component(logger = logger, component = "cohort_definition")
	definitions <- tibble::tibble(
		cohort_definition_id = as.numeric(unlist(mapping$cohorts, use.names = FALSE)),
		cohort_definition_name = names(mapping$cohorts),
		cohort_definition_description = "Directly materialized synthetic OMOP cohort",
		definition_type_concept_id = 0,
		cohort_definition_syntax = NA_character_,
		subject_concept_id = 0,
		cohort_initiation_date = as.Date(mapping$cdm$index_date)
	)
	DBI::dbWriteTable(
		conn = connection,
		name = DBI::Id(schema = "cdm", table = "cohort_definition"),
		value = definitions,
		append = TRUE
	)
	log_omop_event(
		logger = logger,
		level = "INFO",
		event = "cohort_table_written",
		fields = list(table = "cohort_definition", n_rows = nrow(definitions)),
		console = FALSE
	)
	invisible(cohort)
}

writeTruthPersonTable <- function(connection, people, truth) {
	keys <- c("population_id", "person_id")
	if (anyNA(people[keys]) || anyNA(truth[keys]) ||
		anyDuplicated(people[keys]) || anyDuplicated(truth[keys]) ||
		nrow(dplyr::anti_join(x = people, y = truth, by = keys)) > 0L ||
		nrow(dplyr::anti_join(x = truth, y = people, by = keys)) > 0L) {
		stop("Raw truth must match each materialized person exactly once.", call. = FALSE)
	}
	joined <- dplyr::left_join(
		x = people[, c(keys, "cdm_person_id", "index_date", "split", "replicate_id")],
		y = truth[, c(keys, "true_propensity", "p0", "p1", "true_cate")],
		by = keys
	)
	result <- tibble::tibble(
		person_id = joined$cdm_person_id,
		index_date = joined$index_date,
		population_id = joined$population_id,
		source_person_id = joined$person_id,
		split = joined$split,
		replicate_id = joined$replicate_id,
		true_propensity = joined$true_propensity,
		p0 = joined$p0,
		p1 = joined$p1,
		true_cate = joined$true_cate
	)
	DBI::dbWriteTable(
		conn = connection,
		name = DBI::Id(schema = "truth", table = "person_truth"),
		value = result,
		append = TRUE
	)
	invisible(result)
}

materializeOmopCdm <- function(
	rawDatabasePath,
	cdmDatabasePath,
	mappingPath = "mapping.yaml",
	overwrite = FALSE,
	logger = NULL
) {
	stageFields <- list()
	started <- start_omop_stage(logger = logger, stage = "mapping")
	mapping <- readOmopMapping(path = mappingPath)
	complete_omop_stage(logger = logger, started = started)

	started <- start_omop_stage(logger = logger, stage = "raw_open")
	rawConnection <- DBI::dbConnect(
		drv = duckdb::duckdb(),
		dbdir = rawDatabasePath,
		read_only = TRUE
	)
	cdmConnection <- NULL
	on.exit(
		expr = {
			if (!is.null(cdmConnection)) {
				close_omop_connection_quietly(
					connection = cdmConnection,
					label = "CDM"
				)
				cdmConnection <- NULL
			}
			if (!is.null(rawConnection)) {
				close_omop_connection_quietly(
					connection = rawConnection,
					label = "raw"
				)
				rawConnection <- NULL
			}
		},
		add = TRUE
	)
	complete_omop_stage(logger = logger, started = started)

	started <- start_omop_stage(logger = logger, stage = "raw_metadata_validation")
	metadata <- validateStudyPopulationMetadata(connection = rawConnection)
	stageFields$source_run_id <- metadata$run$run_id[[1]]
	complete_omop_stage(
		logger = logger,
		started = started,
		fields = c(
			stageFields,
			list(
				configuration_sha256 = metadata$run$configuration_sha256[[1]],
				n_populations = nrow(metadata$populations)
			)
		)
	)

	started <- start_omop_stage(
		logger = logger,
		stage = "raw_data_validation",
		fields = stageFields,
		console = TRUE
	)
	validateRawOmopData(connection = rawConnection)
	complete_omop_stage(
		logger = logger,
		started = started,
		fields = stageFields,
		console = TRUE
	)

	started <- start_omop_stage(
		logger = logger,
		stage = "raw_data_loading",
		fields = stageFields,
		console = TRUE
	)
	raw <- readSimulationMaterializationData(connection = rawConnection)
	if (nrow(raw$people) == 0L) {
		stop("Raw simulator database contains no train or test populations.", call. = FALSE)
	}
	complete_omop_stage(
		logger = logger,
		started = started,
		fields = c(
			stageFields,
			list(
				n_people = nrow(raw$people),
				n_events = nrow(raw$events),
				n_truth = nrow(raw$truth)
			)
		),
		console = TRUE
	)

	started <- start_omop_stage(
		logger = logger,
		stage = "destination_open",
		fields = stageFields,
		console = TRUE
	)
	cdmConnection <- openOmopDatabase(path = cdmDatabasePath, overwrite = overwrite)
	complete_omop_stage(
		logger = logger,
		started = started,
		fields = stageFields,
		console = TRUE
	)

	started <- start_omop_stage(
		logger = logger,
		stage = "metadata_copy",
		fields = stageFields
	)
	for (table in c("run", "population")) {
		data <- if (table == "run") metadata$run else metadata$populations
		DBI::dbWriteTable(
			conn = cdmConnection,
			name = DBI::Id(schema = "metadata", table = table),
			value = data
		)
	}
	complete_omop_stage(logger = logger, started = started, fields = stageFields)

	vocabularyDirectory <- file.path(dirname(mappingPath), mapping$vocabulary$directory)
	started <- start_omop_stage(
		logger = logger,
		stage = "vocabulary",
		fields = c(stageFields, list(vocabulary_directory = vocabularyDirectory)),
		console = TRUE
	)
	concepts <- writeVocabularySubset(
		connection = cdmConnection,
		mapping = mapping,
		vocabularyDirectory = vocabularyDirectory
	)
	complete_omop_stage(
		logger = logger,
		started = started,
		fields = c(
			stageFields,
			list(
				vocabulary_directory = vocabularyDirectory,
				subset_version = mapping$vocabulary$subset_version,
				n_concepts = nrow(concepts)
			)
		),
		console = TRUE
	)

	started <- start_omop_stage(
		logger = logger,
		stage = "person_map",
		fields = stageFields,
		console = TRUE
	)
	people <- createPersonMap(
		people = raw$people,
		indexDate = mapping$cdm$index_date,
		baselineDays = mapping$cdm$observation_baseline_days,
		followupDays = mapping$cdm$followup_days
	)
	complete_omop_stage(
		logger = logger,
		started = started,
		fields = c(stageFields, list(n_people = nrow(people))),
		console = TRUE
	)

	started <- start_omop_stage(
		logger = logger,
		stage = "clinical_tables",
		fields = stageFields,
		console = TRUE
	)
	materialized <- writeCdmClinicalTables(
		connection = cdmConnection,
		people = people,
		ledger = raw$events,
		mapping = mapping,
		logger = logger
	)
	complete_omop_stage(
		logger = logger,
		started = started,
		fields = c(
			stageFields,
			list(
				n_people = nrow(materialized$people),
				n_events = nrow(materialized$ledger)
			)
		),
		console = TRUE
	)

	started <- start_omop_stage(
		logger = logger,
		stage = "cohorts",
		fields = stageFields,
		console = TRUE
	)
	cohort <- writeCdmCohorts(
		connection = cdmConnection,
		materialized = materialized,
		mapping = mapping,
		logger = logger
	)
	complete_omop_stage(
		logger = logger,
		started = started,
		fields = c(stageFields, list(n_rows = nrow(cohort))),
		console = TRUE
	)

	started <- start_omop_stage(
		logger = logger,
		stage = "truth",
		fields = stageFields,
		console = TRUE
	)
	truth <- writeTruthPersonTable(
		connection = cdmConnection,
		people = people,
		truth = raw$truth
	)
	complete_omop_stage(
		logger = logger,
		started = started,
		fields = c(stageFields, list(n_rows = nrow(truth))),
		console = TRUE
	)

	started <- start_omop_stage(
		logger = logger,
		stage = "output_validation",
		fields = stageFields,
		console = TRUE
	)
	validateOmopMaterialization(connection = cdmConnection, raw = raw)
	complete_omop_stage(
		logger = logger,
		started = started,
		fields = stageFields,
		console = TRUE
	)

	started <- start_omop_stage(
		logger = logger,
		stage = "database_close",
		fields = stageFields,
		console = TRUE
	)
	closeOmopDatabase(connection = cdmConnection)
	cdmConnection <- NULL
	closeOmopDatabase(connection = rawConnection)
	rawConnection <- NULL
	complete_omop_stage(
		logger = logger,
		started = started,
		fields = stageFields,
		console = TRUE
	)

	invisible(list(cdmDatabasePath = cdmDatabasePath))
}
