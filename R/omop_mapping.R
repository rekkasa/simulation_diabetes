# OMOP mapping configuration --------------------------------------------------

readOmopMapping <- function(path = "mapping.yaml") {
	if (!file.exists(path)) {
		stop("OMOP mapping file does not exist: ", path, call. = FALSE)
	}
	mapping <- yaml::read_yaml(file = path)
	validateOmopMappingStructure(mapping = mapping)
	mapping
}

validateOmopMappingStructure <- function(mapping) {
	requiredFields <- c("schema_version", "cdm", "cohorts", "vocabulary", "concepts", "pools")
	missingFields <- setdiff(requiredFields, names(mapping))
	if (length(missingFields) > 0L) {
		stop(
			"OMOP mapping is missing required fields: ",
			paste(missingFields, collapse = ", "),
			call. = FALSE
		)
	}
	if (!identical(as.integer(mapping$schema_version), 1L)) {
		stop("Unsupported OMOP mapping schema_version.", call. = FALSE)
	}
	indexDate <- tryCatch(
		expr = as.Date(mapping$cdm$index_date),
		error = function(error) NA
	)
	if (length(indexDate) != 1L || is.na(indexDate)) {
		stop("mapping cdm.index_date must be an ISO-8601 date.", call. = FALSE)
	}
	if (anyDuplicated(unlist(mapping$cohorts, use.names = FALSE))) {
		stop("OMOP cohort identifiers must be unique.", call. = FALSE)
	}
	invisible(mapping)
}

getMappingConceptIds <- function(mapping) {
	directIds <- vapply(
		X = mapping$concepts,
		FUN = function(concept) {
			as.numeric(concept$concept_id)
		},
		FUN.VALUE = numeric(1)
	)
	unitIds <- vapply(
		X = mapping$concepts,
		FUN = function(concept) {
			if (is.null(concept$unit_concept_id)) {
				return(0)
			}
			as.numeric(concept$unit_concept_id)
		},
		FUN.VALUE = numeric(1)
	)
	poolIds <- as.numeric(unlist(mapping$pools, use.names = FALSE))
	supportingIds <- as.numeric(unlist(mapping$supporting_concept_ids, use.names = FALSE))
	conceptIds <- c(directIds, unitIds, poolIds, supportingIds)
	sort(unique(conceptIds[conceptIds > 0]))
}

resolveMappingConceptId <- function(mapping, logicalConceptKey, eventKey) {
	concept <- mapping$concepts[[logicalConceptKey]]
	if (!is.null(concept)) {
		return(as.numeric(concept$concept_id))
	}
	pool <- mapping$pools[[logicalConceptKey]]
	if (is.null(pool) || length(pool) == 0L) {
		stop("No OMOP concept mapping for logical event: ", logicalConceptKey, call. = FALSE)
	}
	checksum <- sum(utf8ToInt(eventKey))
	as.numeric(pool[[checksum %% length(pool) + 1L]])
}

getMappingUnitConceptId <- function(mapping, logicalConceptKey) {
	concept <- mapping$concepts[[logicalConceptKey]]
	if (is.null(concept) || is.null(concept$unit_concept_id)) {
		return(0)
	}
	as.numeric(concept$unit_concept_id)
}

validateMappingConcepts <- function(mapping, concepts) {
	requiredIds <- getMappingConceptIds(mapping = mapping)
	availableIds <- as.numeric(concepts$concept_id)
	missingIds <- setdiff(requiredIds, availableIds)
	if (length(missingIds) > 0L) {
		stop(
			"Vocabulary is missing mapped concept identifiers: ",
			paste(missingIds, collapse = ", "),
			call. = FALSE
		)
	}
	for (conceptKey in names(mapping$concepts)) {
		definition <- mapping$concepts[[conceptKey]]
		concept <- concepts[concepts$concept_id == definition$concept_id, , drop = FALSE]
		if (!identical(concept$domain_id[[1]], definition$domain_id)) {
			stop("Mapped concept has an unexpected domain: ", conceptKey, call. = FALSE)
		}
		if (!identical(concept$standard_concept[[1]], "S")) {
			stop("Mapped concept is not a valid standard concept: ", conceptKey, call. = FALSE)
		}
	}
	poolDomains <- c(glucose_lowering_history = "Drug", minor_diagnosis = "Condition")
	for (poolKey in names(poolDomains)) {
		poolIds <- as.numeric(mapping$pools[[poolKey]])
		poolConcepts <- concepts[concepts$concept_id %in% poolIds, , drop = FALSE]
		if (nrow(poolConcepts) != length(poolIds) ||
			any(poolConcepts$domain_id != poolDomains[[poolKey]]) ||
			any(poolConcepts$standard_concept != "S")) {
			stop("Mapped concept pool is invalid: ", poolKey, call. = FALSE)
		}
	}
	invisible(mapping)
}
