# DuckDB storage --------------------------------------------------------------

openSimulationDatabase <- function(path, overwrite) {
	if (file.exists(path)) {
		if (!overwrite) {
			stop("Database already exists: ", path, call. = FALSE)
		}
		file.remove(path)
	}
	connection <- DBI::dbConnect(
		drv = duckdb::duckdb(),
		dbdir = path,
		read_only = FALSE
	)
	for (schema in c("metadata", "analysis", "truth", "diagnostics")) {
		DBI::dbExecute(
			conn = connection,
			statement = paste0("CREATE SCHEMA IF NOT EXISTS ", schema)
		)
	}
	connection
}

closeSimulationDatabase <- function(connection) {
	DBI::dbDisconnect(conn = connection, shutdown = TRUE)
}

writeRunMetadata <- function(
	connection,
	runId,
	configuration,
	configurationText,
	configurationHash
) {
	run <- tibble::tibble(
		run_id = runId,
		created_at = as.character(Sys.time()),
		dgp_name = configuration$dgp_name,
		dgp_version = configuration$dgp_version,
		base_seed = as.numeric(configuration$run$base_seed),
		configuration_yaml = configurationText,
		configuration_sha256 = configurationHash,
		configuration_schema_version = 2L,
		population_layout = "shared_test_v1",
		simulator_version = "0.2.0"
	)
	writeTable(
		connection = connection,
		schema = "metadata",
		table = "run",
		data = run
	)
}

writePopulationMetadata <- function(
	connection,
	runId,
	populationId,
	split,
	replicateId,
	seed,
	nRequested,
	nGenerated
) {
	population <- tibble::tibble(
		population_id = populationId,
		run_id = runId,
		split = split,
		replicate_id = as.integer(replicateId),
		seed = as.numeric(seed),
		n_requested = as.numeric(nRequested),
		n_generated = as.numeric(nGenerated),
		created_at = as.character(Sys.time())
	)
	writeTable(
		connection = connection,
		schema = "metadata",
		table = "population",
		data = population
	)
}

writePopulation <- function(
	connection,
	population,
	populationId,
	storeDiagnostics,
	eventSeed = 100001L,
	indexDate = "2025-01-01",
	writeEventLedger = TRUE
) {
	person <- tibble::tibble(
		population_id = populationId,
		person_id = seq_len(nrow(population$core))
	)
	core <- cbind(person, population$core)
	nuisance <- cbind(person, population$nuisance)
	factual <- cbind(person, population$factual)
	truth <- cbind(person, population$truth)
	writeTable(connection = connection, schema = "analysis", table = "core", data = core)
	writeTable(
		connection = connection,
		schema = "analysis",
		table = "nuisance",
		data = nuisance
	)
	writeTable(
		connection = connection,
		schema = "analysis",
		table = "factual",
		data = factual
	)
	writeTable(connection = connection, schema = "truth", table = "effects", data = truth)
	if (writeEventLedger) {
		eventLedger <- buildEventLedger(
			population = population,
			populationId = populationId,
			eventSeed = eventSeed,
			indexDate = indexDate
		)
		writeTable(
			connection = connection,
			schema = "analysis",
			table = "event_ledger",
			data = eventLedger
		)
	}
	if (storeDiagnostics) {
		diagnostics <- cbind(person, population$internal)
		writeTable(
			connection = connection,
			schema = "diagnostics",
			table = "internal_person",
			data = diagnostics
		)
	}
}

writeCalibrationMetrics <- function(connection, metrics) {
	writeTable(
		connection = connection,
		schema = "diagnostics",
		table = "calibration_metric",
		data = metrics
	)
}

writeTable <- function(connection, schema, table, data) {
	tableExists <- DBI::dbGetQuery(
		conn = connection,
		statement = paste(
			"SELECT COUNT(*) AS table_count",
			"FROM information_schema.tables",
			"WHERE table_schema = ? AND table_name = ?"
		),
		params = list(schema, table)
	)$table_count[1] > 0
	DBI::dbWriteTable(
		conn = connection,
		name = DBI::Id(schema = schema, table = table),
		value = data,
		append = tableExists
	)
}

validateStudyPopulationMetadata <- function(connection) {
	invalid <- function(message) {
		stop("Invalid study population metadata: ", message, call. = FALSE)
	}
	read_metadata <- function(table) {
		tryCatch(
			expr = DBI::dbReadTable(
				conn = connection,
				name = DBI::Id(schema = "metadata", table = table)
			),
			error = function(error) {
				invalid(paste0(
					"missing or unreadable metadata.", table, " table: ",
					conditionMessage(error)
				))
			}
		)
	}
	run <- read_metadata(table = "run")
	populations <- read_metadata(table = "population")
	run_fields <- c(
		"run_id", "base_seed", "configuration_yaml", "configuration_sha256",
		"configuration_schema_version", "population_layout", "simulator_version"
	)
	population_fields <- c(
		"population_id", "run_id", "split", "replicate_id", "seed",
		"n_requested", "n_generated"
	)
	missing_run_fields <- setdiff(run_fields, names(run))
	if ("configuration_yaml" %in% missing_run_fields) {
		invalid("metadata.run is missing configuration_yaml")
	}
	if ("configuration_sha256" %in% missing_run_fields) {
		invalid("metadata.run is missing configuration_sha256")
	}
	if (nrow(run) != 1L || length(missing_run_fields) > 0L ||
		!all(population_fields %in% names(populations))) {
		invalid("missing fields or incorrect run count")
	}
	if (is.na(run$configuration_yaml) || is.na(run$configuration_sha256)) {
		invalid("metadata.run is missing the saved configuration or its hash")
	}
	if (anyNA(run[run_fields]) ||
		!identical(as.numeric(run$configuration_schema_version), 2) ||
		!identical(run$population_layout, "shared_test_v1") ||
		!identical(run$simulator_version, "0.2.0")) {
		invalid("unsupported or malformed run markers")
	}
	configuration <- tryCatch(
		expr = yaml::yaml.load(string = run$configuration_yaml),
		error = function(error) invalid("malformed configuration YAML")
	)
	plan <- tryCatch(
		expr = {
			validateConfiguration(configuration = configuration, validateFiles = FALSE)
			getStudyPopulationPlan(configuration = configuration)
		},
		error = function(error) invalid("invalid stored configuration")
	)
	if (!identical(
		digest::digest(object = run$configuration_yaml, algo = "sha256"),
		run$configuration_sha256
	) || !identical(run$run_id, configuration$run$name) ||
		run$base_seed != configuration$run$base_seed) {
		invalid("run does not match stored configuration")
	}
	if (nrow(populations) != nrow(plan) || anyNA(populations[population_fields]) ||
		anyDuplicated(populations$population_id)) {
		invalid("missing, duplicate, or malformed populations")
	}
	for (field in c("population_id", "run_id", "split")) {
		if (!is.character(populations[[field]])) {
			invalid("malformed population field types")
		}
	}
	for (field in c("replicate_id", "seed", "n_requested", "n_generated")) {
		if (!is.numeric(populations[[field]])) {
			invalid("malformed population field types")
		}
	}
	populations <- populations[match(plan$population_id, populations$population_id), , drop = FALSE]
	if (anyNA(populations$population_id)) {
		invalid("population identifiers do not match the plan")
	}
	for (field in setdiff(names(plan), c("event_seed", "n_requested", "n_generated"))) {
		if (!all(populations[[field]] == plan[[field]])) {
			invalid(paste("population", field, "does not match the plan"))
		}
	}
	for (index in seq_len(nrow(plan))) {
		for (field in c("n_requested", "n_generated")) {
			actual <- populations[[field]][index]
			expected <- plan$n_requested[index]
			if (!isTRUE(actual == expected)) {
				invalid(paste0(
					plan$split[index], " replicate ", plan$replicate_id[index],
					" has ", field, " ", format(actual, scientific = FALSE, trim = TRUE),
					"; the saved study plan expects ",
					format(expected, scientific = FALSE, trim = TRUE), "."
				))
			}
		}
	}
	invisible(list(
		run = run,
		populations = populations,
		configuration = configuration,
		plan = plan
	))
}

createAnalysisViews <- function(connection) {
	validateStudyPopulationMetadata(connection = connection)
	DBI::dbExecute(
		conn = connection,
		statement = paste(
			"CREATE OR REPLACE VIEW analysis.core_dataset AS",
			"SELECT core.*, factual.treatment, factual.outcome_hhf_365d",
			"FROM analysis.core AS core",
			"INNER JOIN analysis.factual AS factual",
			"USING (population_id, person_id)"
		)
	)
	DBI::dbExecute(
		conn = connection,
		statement = paste(
			"CREATE OR REPLACE VIEW analysis.augmented_dataset AS",
			"SELECT core_dataset.*, nuisance.* EXCLUDE (population_id, person_id)",
			"FROM analysis.core_dataset AS core_dataset",
			"INNER JOIN analysis.nuisance AS nuisance",
			"USING (population_id, person_id)"
		)
	)
}
