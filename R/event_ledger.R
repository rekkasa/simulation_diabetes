# OMOP event ledger -----------------------------------------------------------

createLedgerEvent <- function(
	populationId,
	personId,
	eventKey,
	eventType,
	logicalConceptKey,
	startDate,
	endDate = startDate,
	visitKey = NA_character_,
	valueAsNumber = NA_real_,
	valueConceptKey = NA_character_
) {
	list(
		population_id = populationId,
		person_id = as.integer(personId),
		event_key = eventKey,
		event_type = eventType,
		logical_concept_key = logicalConceptKey,
		start_date = as.Date(startDate),
		end_date = as.Date(endDate),
		visit_key = visitKey,
		value_as_number = as.numeric(valueAsNumber),
		value_concept_key = valueConceptKey
	)
}

createEventKey <- function(personId, prefix, sequence) {
	stringr::str_c(personId, prefix, sequence, sep = "_")
}

drawBaselineDate <- function(indexDate) {
	indexDate + sample(x = -365:-1, size = 1)
}

buildPersonEventLedger <- function(
	core,
	nuisance,
	factual,
	priorHhfEventTimes,
	populationId,
	personId,
	eventSeed,
	indexDate
) {
	makeEvents <- function() {
			events <- list()
			sequence <- 0L
			addEvent <- function(
				eventType,
				logicalConceptKey,
				startDate,
				endDate = startDate,
				visitKey = NA_character_,
				valueAsNumber = NA_real_,
				valueConceptKey = NA_character_
			) {
				sequence <<- sequence + 1L
				eventKey <- createEventKey(
					personId = personId,
					prefix = eventType,
					sequence = sequence
				)
				events[[length(events) + 1L]] <<- createLedgerEvent(
					populationId = populationId,
					personId = personId,
					eventKey = eventKey,
					eventType = eventType,
					logicalConceptKey = logicalConceptKey,
					startDate = startDate,
					endDate = endDate,
					visitKey = visitKey,
					valueAsNumber = valueAsNumber,
					valueConceptKey = valueConceptKey
				)
				eventKey
			}

			addEvent(
				eventType = "condition",
				logicalConceptKey = "type_2_diabetes",
				startDate = indexDate - round(core$diabetes_duration * 365.25)
			)

			measurementKeys <- c("bmi", "sbp", "hba1c", "egfr", "frailty")
			for (measurementKey in measurementKeys) {
				addEvent(
					eventType = "measurement",
					logicalConceptKey = measurementKey,
					startDate = indexDate - 1L,
					valueAsNumber = core[[measurementKey]]
				)
			}
			addEvent(
				eventType = "measurement",
				logicalConceptKey = "uacr_category",
				startDate = indexDate - 1L,
				valueAsNumber = core$uacr_category,
				valueConceptKey = stringr::str_c("uacr_category_", core$uacr_category)
			)

			conditionKeys <- c(
				atrial_fibrillation = "atrial_fibrillation",
				coronary_artery_disease = "coronary_artery_disease",
				prior_myocardial_infarction = "myocardial_infarction",
				prior_stroke_tia = "stroke_tia",
				peripheral_arterial_disease = "peripheral_arterial_disease",
				prior_genital_infection = "genital_infection",
				prior_dka = "diabetic_ketoacidosis",
				hypotension_volume_depletion = "hypotension",
				osteoarthritis = "osteoarthritis",
				chronic_back_pain = "chronic_back_pain"
			)
			personValues <- c(core, nuisance)
			for (columnName in names(conditionKeys)) {
				if (personValues[[columnName]] == 1L) {
					addEvent(
						eventType = "condition",
						logicalConceptKey = conditionKeys[[columnName]],
						startDate = drawBaselineDate(indexDate = indexDate)
					)
				}
			}

			priorHhfDates <- indexDate - ceiling(as.numeric(priorHhfEventTimes))
			if (length(priorHhfDates) > 0L) {
				for (eventDate in priorHhfDates) {
					visitEndDate <- min(eventDate + 2L, indexDate - 1L)
					visitKey <- addEvent(
						eventType = "visit",
						logicalConceptKey = "inpatient_visit",
						startDate = eventDate,
						endDate = visitEndDate
					)
					addEvent(
						eventType = "condition",
						logicalConceptKey = "heart_failure",
						startDate = eventDate,
						endDate = visitEndDate,
						visitKey = visitKey
					)
				}
			} else if (core$prior_hf == 1L) {
				addEvent(
					eventType = "condition",
					logicalConceptKey = "heart_failure",
					startDate = drawBaselineDate(indexDate = indexDate)
				)
			}

			for (index in seq_len(core$non_hf_hospital_count)) {
				visitDate <- drawBaselineDate(indexDate = indexDate)
				visitEndDate <- min(visitDate + 2L, indexDate - 1L)
				addEvent(
					eventType = "visit",
					logicalConceptKey = "inpatient_visit",
					startDate = visitDate,
					endDate = visitEndDate
				)
			}
			for (index in seq_len(core$emergency_visit_count)) {
				addEvent(
					eventType = "visit",
					logicalConceptKey = "emergency_visit",
					startDate = drawBaselineDate(indexDate = indexDate)
				)
			}

			if (core$baseline_insulin_use == 1L) {
				addEvent(
					eventType = "drug",
					logicalConceptKey = "insulin",
					startDate = indexDate - 30L,
					endDate = indexDate - 1L
				)
			}
			if (core$loop_diuretic_use == 1L) {
				addEvent(
					eventType = "drug",
					logicalConceptKey = "loop_diuretic",
					startDate = indexDate - 30L,
					endDate = indexDate - 1L
				)
			}
			for (index in seq_len(core$prior_glucose_class_count)) {
				addEvent(
					eventType = "drug",
					logicalConceptKey = "glucose_lowering_history",
					startDate = indexDate - 30L,
					endDate = indexDate - 1L
				)
			}

			procedureKeys <- c(
				orthopedic_visit = "orthopedic_visit",
				joint_imaging = "joint_imaging",
				physical_therapy = "physical_therapy",
				preventive_visit = "preventive_visit",
				screening = "screening"
			)
			for (columnName in names(procedureKeys)) {
				if (nuisance[[columnName]] == 1L) {
					visitDate <- drawBaselineDate(indexDate = indexDate)
					visitKey <- addEvent(
						eventType = "visit",
						logicalConceptKey = "outpatient_visit",
						startDate = visitDate
					)
					addEvent(
						eventType = "procedure",
						logicalConceptKey = procedureKeys[[columnName]],
						startDate = visitDate,
						visitKey = visitKey
					)
				}
			}
			for (index in seq_len(nuisance$routine_lab_order_count)) {
				visitDate <- drawBaselineDate(indexDate = indexDate)
				visitKey <- addEvent(
					eventType = "visit",
					logicalConceptKey = "outpatient_visit",
					startDate = visitDate
				)
				addEvent(
					eventType = "procedure",
					logicalConceptKey = "routine_lab_order",
					startDate = visitDate,
					visitKey = visitKey
				)
			}
			for (index in seq_len(nuisance$minor_diagnosis_count)) {
				visitDate <- drawBaselineDate(indexDate = indexDate)
				visitKey <- addEvent(
					eventType = "visit",
					logicalConceptKey = "outpatient_visit",
					startDate = visitDate
				)
				addEvent(
					eventType = "condition",
					logicalConceptKey = "minor_diagnosis",
					startDate = visitDate,
					visitKey = visitKey
				)
			}
			if (nuisance$vaccination == 1L) {
				addEvent(
					eventType = "drug",
					logicalConceptKey = "vaccination",
					startDate = drawBaselineDate(indexDate = indexDate)
				)
			}

			treatmentKey <- if (factual$treatment == 1L) {
				"empagliflozin"
			} else {
				"sitagliptin"
			}
			addEvent(
				eventType = "drug",
				logicalConceptKey = treatmentKey,
				startDate = indexDate,
				endDate = indexDate + 29L
			)
			if (factual$outcome_hhf_365d == 1L) {
				outcomeDate <- indexDate + sample(x = 1:365, size = 1)
				visitEndDate <- min(outcomeDate + 2L, indexDate + 365L)
				visitKey <- addEvent(
					eventType = "visit",
					logicalConceptKey = "inpatient_visit",
					startDate = outcomeDate,
					endDate = visitEndDate
				)
				addEvent(
					eventType = "condition",
					logicalConceptKey = "heart_failure",
					startDate = outcomeDate,
					endDate = visitEndDate,
					visitKey = visitKey
				)
			}
		events
	}
	if (is.null(eventSeed)) {
		return(makeEvents())
	}
	personSeed <- as.integer((eventSeed + personId * 7919L) %% .Machine$integer.max)
	if (personSeed == 0L) {
		personSeed <- 1L
	}
	withr::with_seed(seed = personSeed, code = makeEvents())
}

buildEventLedger <- function(population, populationId, eventSeed, indexDate) {
	indexDate <- as.Date(indexDate)
	personIndexes <- seq_len(nrow(population$core))
	events <- withr::with_seed(
		seed = eventSeed,
		code = lapply(
			X = personIndexes,
			FUN = function(index) {
				buildPersonEventLedger(
					core = population$core[index, ],
					nuisance = population$nuisance[index, ],
					factual = population$factual[index, ],
					priorHhfEventTimes = population$priorHhfEventTimes[[index]],
					populationId = populationId,
					personId = index,
					eventSeed = NULL,
					indexDate = indexDate
				)
			}
		)
	)
	dplyr::bind_rows(unlist(events, recursive = FALSE))
}
