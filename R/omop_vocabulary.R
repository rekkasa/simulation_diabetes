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

getVocabularyCachePath <- function(vocabularyDirectory) {
	file.path(vocabularyDirectory, "study_vocabulary_subset.rds")
}

readCachedVocabularySubset <- function(mapping, vocabularyDirectory) {
	cachePath <- getVocabularyCachePath(vocabularyDirectory = vocabularyDirectory)
	if (!file.exists(cachePath)) {
		return(NULL)
	}
	cache <- readRDS(file = cachePath)
	conceptIds <- getMappingConceptIds(mapping = mapping)
	if (!identical(cache$subsetVersion, mapping$vocabulary$subset_version) ||
		!identical(cache$conceptIds, conceptIds)) {
		return(NULL)
	}
	cache$subset
}

buildVocabularySubset <- function(connection, mapping, vocabularyDirectory) {
	conceptIds <- getMappingConceptIds(mapping = mapping)
	concepts <- readVocabularyConcepts(
		connection = connection,
		vocabularyDirectory = vocabularyDirectory,
		conceptIds = conceptIds
	)
	concepts$valid_start_date <- normalizeVocabularyDate(values = concepts$valid_start_date)
	concepts$valid_end_date <- normalizeVocabularyDate(values = concepts$valid_end_date)
	validateMappingConcepts(mapping = mapping, concepts = concepts)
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
	list(
		concept = concepts,
		vocabulary = vocabulary[
			vocabulary$vocabulary_id %in% unique(concepts$vocabulary_id),
			,
			drop = FALSE
		],
		domain = domain[domain$domain_id %in% unique(concepts$domain_id), , drop = FALSE],
		conceptClass = conceptClass[
			conceptClass$concept_class_id %in% unique(concepts$concept_class_id),
			,
			drop = FALSE
		]
	)
}

writeVocabularySubset <- function(connection, mapping, vocabularyDirectory) {
	subset <- readCachedVocabularySubset(
		mapping = mapping,
		vocabularyDirectory = vocabularyDirectory
	)
	if (is.null(subset)) {
		subset <- buildVocabularySubset(
			connection = connection,
			mapping = mapping,
			vocabularyDirectory = vocabularyDirectory
		)
		saveRDS(
			object = list(
				subsetVersion = mapping$vocabulary$subset_version,
				conceptIds = getMappingConceptIds(mapping = mapping),
				subset = subset
			),
			file = getVocabularyCachePath(vocabularyDirectory = vocabularyDirectory)
		)
	}
	DBI::dbWriteTable(
		conn = connection,
		name = DBI::Id(schema = "cdm", table = "concept"),
		value = subset$concept,
		append = TRUE
	)
	DBI::dbWriteTable(
		conn = connection,
		name = DBI::Id(schema = "cdm", table = "vocabulary"),
		value = subset$vocabulary,
		append = TRUE
	)
	DBI::dbWriteTable(
		conn = connection,
		name = DBI::Id(schema = "cdm", table = "domain"),
		value = subset$domain,
		append = TRUE
	)
	DBI::dbWriteTable(
		conn = connection,
		name = DBI::Id(schema = "cdm", table = "concept_class"),
		value = subset$conceptClass,
		append = TRUE
	)
	ancestor <- tibble::tibble(
		ancestor_concept_id = as.numeric(subset$concept$concept_id),
		descendant_concept_id = as.numeric(subset$concept$concept_id),
		min_levels_of_separation = 0L,
		max_levels_of_separation = 0L
	)
	DBI::dbWriteTable(
		conn = connection,
		name = DBI::Id(schema = "cdm", table = "concept_ancestor"),
		value = ancestor,
		append = TRUE
	)
	invisible(subset$concept)
}
