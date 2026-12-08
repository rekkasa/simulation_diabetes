create_omop_raw_fixture <- function(
	directory = tempfile(pattern = "omop-raw-"),
	run_id = "fixture",
	base_seed = 47L,
	replicates = 2L,
	train_n = 50L,
	test_n = 50L,
	pilot_n = 50L
) {
	dir.create(path = directory, recursive = TRUE, showWarnings = FALSE)
	configuration <- readConfiguration(path = configurationPath)
	configuration$schema_version <- 2L
	configuration$run$name <- run_id
	configuration$run$base_seed <- base_seed
	profile_name <- configuration$active_profile
	configuration$profiles[[profile_name]]$replicates <- replicates
	configuration$profiles[[profile_name]]$train_n <- train_n
	configuration$profiles[[profile_name]]$test_n <- test_n
	configuration$profiles[[profile_name]]$pilot_n <- pilot_n
	raw_path <- file.path(directory, paste0(run_id, ".duckdb"))
	connection <- openSimulationDatabase(path = raw_path, overwrite = FALSE)
	on.exit(
		expr = {
			if (!is.null(connection)) {
				closeSimulationDatabase(connection = connection)
			}
		},
		add = TRUE
	)
	configuration_text <- yaml::as.yaml(x = configuration)
	writeRunMetadata(
		connection = connection,
		runId = run_id,
		configuration = configuration,
		configurationText = configuration_text,
		configurationHash = digest::digest(
			object = configuration_text,
			algo = "sha256"
		)
	)
	plan <- getStudyPopulationPlan(configuration = configuration)
	for (index in seq_len(nrow(plan))) {
		population <- generatePopulation(
			n = as.integer(plan$n_requested[[index]]),
			configuration = configuration,
			seed = plan$seed[[index]]
		)
		writePopulationMetadata(
			connection = connection,
			runId = run_id,
			populationId = plan$population_id[[index]],
			split = plan$split[[index]],
			replicateId = plan$replicate_id[[index]],
			seed = plan$seed[[index]],
			nRequested = plan$n_requested[[index]],
			nGenerated = nrow(population$core)
		)
		writePopulation(
			connection = connection,
			population = population,
			populationId = plan$population_id[[index]],
			storeDiagnostics = FALSE,
			eventSeed = plan$event_seed[[index]],
			indexDate = configuration$omop$index_date,
			writeEventLedger = plan$split[[index]] != "pilot"
		)
	}
	closeSimulationDatabase(connection = connection)
	connection <- NULL
	raw_path
}

write_omop_fixture_csv <- function(data, path) {
	write.table(
		x = data,
		file = path,
		sep = "\t",
		row.names = FALSE,
		col.names = TRUE,
		quote = FALSE,
		na = ""
	)
}

create_omop_vocabulary_fixture <- function(
	directory = tempfile(pattern = "omop-vocabulary-")
) {
	dir.create(path = directory, recursive = TRUE, showWarnings = FALSE)
	vocabulary_directory <- file.path(directory, "vocabulary")
	dir.create(path = vocabulary_directory, showWarnings = FALSE)
	mapping <- yaml::read_yaml(file = file.path(simulationRoot, "mapping.yaml"))
	concept_domains <- list()
	for (concept in mapping$concepts) {
		concept_domains[[as.character(concept$concept_id)]] <- concept$domain_id
	}
	pool_domains <- c(
		glucose_lowering_history = "Drug",
		minor_diagnosis = "Condition"
	)
	for (pool_name in names(pool_domains)) {
		for (concept_id in mapping$pools[[pool_name]]) {
			key <- as.character(concept_id)
			if (is.null(concept_domains[[key]])) {
				concept_domains[[key]] <- pool_domains[[pool_name]]
			}
		}
	}
	for (concept in mapping$concepts) {
		unit_concept_id <- concept$unit_concept_id
		if (!is.null(unit_concept_id) && unit_concept_id > 0) {
			key <- as.character(unit_concept_id)
			if (is.null(concept_domains[[key]])) {
				concept_domains[[key]] <- "Unit"
			}
		}
	}
	for (concept_id in as.numeric(unlist(mapping$supporting_concept_ids))) {
		key <- as.character(concept_id)
		if (is.null(concept_domains[[key]])) {
			concept_domains[[key]] <- "Type Concept"
		}
	}
	concept_ids <- sort(unique(as.numeric(names(concept_domains))))
	concepts <- data.frame(
		concept_id = concept_ids,
		concept_name = paste0("Concept ", concept_ids),
		domain_id = vapply(
			X = concept_ids,
			FUN = function(concept_id) concept_domains[[as.character(concept_id)]],
			FUN.VALUE = character(1),
			USE.NAMES = FALSE
		),
		vocabulary_id = "SNOMED",
		concept_class_id = "Clinical Finding",
		standard_concept = "S",
		concept_code = as.character(concept_ids),
		valid_start_date = "19700101",
		valid_end_date = "20991231",
		invalid_reason = NA_character_,
		stringsAsFactors = FALSE
	)
	domain_ids <- sort(unique(concepts$domain_id))
	vocabulary <- data.frame(
		vocabulary_id = "SNOMED",
		vocabulary_name = "Synthetic Study Vocabulary",
		vocabulary_reference = "synthetic",
		vocabulary_version = "1",
		vocabulary_concept_id = 0,
		stringsAsFactors = FALSE
	)
	domain <- data.frame(
		domain_id = domain_ids,
		domain_name = domain_ids,
		domain_concept_id = seq_along(domain_ids),
		stringsAsFactors = FALSE
	)
	concept_class <- data.frame(
		concept_class_id = "Clinical Finding",
		concept_class_name = "Clinical Finding",
		concept_class_concept_id = 0,
		stringsAsFactors = FALSE
	)
	write_omop_fixture_csv(
		data = concepts,
		path = file.path(vocabulary_directory, "CONCEPT.csv")
	)
	write_omop_fixture_csv(
		data = vocabulary,
		path = file.path(vocabulary_directory, "VOCABULARY.csv")
	)
	write_omop_fixture_csv(
		data = domain,
		path = file.path(vocabulary_directory, "DOMAIN.csv")
	)
	write_omop_fixture_csv(
		data = concept_class,
		path = file.path(vocabulary_directory, "CONCEPT_CLASS.csv")
	)
	mapping$vocabulary$directory <- "vocabulary"
	mapping_path <- file.path(directory, "mapping.yaml")
	writeLines(
		text = yaml::as.yaml(x = mapping),
		con = mapping_path
	)
	list(
		directory = directory,
		mapping_path = mapping_path,
		vocabulary_directory = vocabulary_directory
	)
}
