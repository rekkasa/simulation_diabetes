# Reduced OMOP vocabulary -----------------------------------------------------

quoteSqlText <- function(connection, values) {
	paste(DBI::dbQuoteString(conn = connection, x = values), collapse = ", ")
}

readVocabularyConcepts <- function(connection, vocabularyDirectory, conceptIds) {
	conceptPath <- file.path(vocabularyDirectory, "CONCEPT.csv")
	if (!file.exists(conceptPath)) {
		stop("Vocabulary CONCEPT.csv does not exist: ", conceptPath, call. = FALSE)
	}
	sql <- paste0(
		"SELECT * FROM read_csv_auto(",
		DBI::dbQuoteString(conn = connection, x = conceptPath),
		", delim = chr(9), header = TRUE) WHERE concept_id IN (",
		paste(as.numeric(conceptIds), collapse = ", "),
		")"
	)
	DBI::dbGetQuery(conn = connection, statement = sql)
}

readVocabularyTable <- function(connection, vocabularyDirectory, tableName) {
	path <- file.path(vocabularyDirectory, paste0(toupper(tableName), ".csv"))
	if (!file.exists(path)) {
		stop("Vocabulary table does not exist: ", path, call. = FALSE)
	}
	DBI::dbGetQuery(
		conn = connection,
		statement = paste0(
			"SELECT * FROM read_csv_auto(",
			DBI::dbQuoteString(conn = connection, x = path),
			", delim = chr(9), header = TRUE)"
		)
	)
}

normalizeVocabularyDate <- function(values) {
	if (inherits(values, "Date")) {
		return(values)
	}
	as.Date(as.character(values), format = "%Y%m%d")
}

writeVocabularySubset <- function(connection, mapping, vocabularyDirectory) {
	conceptIds <- getMappingConceptIds(mapping = mapping)
	concepts <- readVocabularyConcepts(
		connection = connection,
		vocabularyDirectory = vocabularyDirectory,
		conceptIds = conceptIds
	)
	concepts$valid_start_date <- normalizeVocabularyDate(values = concepts$valid_start_date)
	concepts$valid_end_date <- normalizeVocabularyDate(values = concepts$valid_end_date)
	validateMappingConcepts(mapping = mapping, concepts = concepts)
	DBI::dbWriteTable(
		conn = connection,
		name = DBI::Id(schema = "cdm", table = "concept"),
		value = concepts,
		append = TRUE
	)

	vocabulary <- readVocabularyTable(
		connection = connection,
		vocabularyDirectory = vocabularyDirectory,
		tableName = "vocabulary"
	)
	domain <- readVocabularyTable(
		connection = connection,
		vocabularyDirectory = vocabularyDirectory,
		tableName = "domain"
	)
	conceptClass <- readVocabularyTable(
		connection = connection,
		vocabularyDirectory = vocabularyDirectory,
		tableName = "concept_class"
	)
	DBI::dbWriteTable(
		conn = connection,
		name = DBI::Id(schema = "cdm", table = "vocabulary"),
		value = vocabulary[vocabulary$vocabulary_id %in% unique(concepts$vocabulary_id), , drop = FALSE],
		append = TRUE
	)
	DBI::dbWriteTable(
		conn = connection,
		name = DBI::Id(schema = "cdm", table = "domain"),
		value = domain[domain$domain_id %in% unique(concepts$domain_id), , drop = FALSE],
		append = TRUE
	)
	DBI::dbWriteTable(
		conn = connection,
		name = DBI::Id(schema = "cdm", table = "concept_class"),
		value = conceptClass[
			conceptClass$concept_class_id %in% unique(concepts$concept_class_id),
			,
			drop = FALSE
		],
		append = TRUE
	)
	ancestor <- tibble::tibble(
		ancestor_concept_id = as.numeric(concepts$concept_id),
		descendant_concept_id = as.numeric(concepts$concept_id),
		min_levels_of_separation = 0L,
		max_levels_of_separation = 0L
	)
	DBI::dbWriteTable(
		conn = connection,
		name = DBI::Id(schema = "cdm", table = "concept_ancestor"),
		value = ancestor,
		append = TRUE
	)
	invisible(concepts)
}
