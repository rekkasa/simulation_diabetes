# Pilot diagnostics report ----------------------------------------------------

collectPilotDiagnostics <- function(connection, populationId) {
	metadata <- DBI::dbGetQuery(
		conn = connection,
		statement = paste(
			"SELECT population.population_id, population.run_id, population.split,",
			"population.replicate_id, population.seed, population.n_generated,",
			"population.created_at, run.dgp_name, run.dgp_version,",
			"run.configuration_sha256",
			"FROM metadata.population AS population",
			"INNER JOIN metadata.run AS run USING (run_id)",
			"WHERE population.population_id = ?"
		),
		params = list(populationId)
	)
	if (nrow(metadata) != 1 || !identical(metadata$split[1], "pilot")) {
		stop("Diagnostics reports require one persisted pilot population.", call. = FALSE)
	}
	if (!databaseTableExists(
		connection = connection,
		schema = "diagnostics",
		table = "internal_person"
	)) {
		stop("Pilot internal diagnostics are unavailable.", call. = FALSE)
	}
	core <- readPopulationTable(
		connection = connection,
		schema = "analysis",
		table = "core",
		populationId = populationId
	)
	nuisance <- readPopulationTable(
		connection = connection,
		schema = "analysis",
		table = "nuisance",
		populationId = populationId
	)
	factual <- readPopulationTable(
		connection = connection,
		schema = "analysis",
		table = "factual",
		populationId = populationId
	)
	truth <- readPopulationTable(
		connection = connection,
		schema = "truth",
		table = "effects",
		populationId = populationId
	)
	internal <- readPopulationTable(
		connection = connection,
		schema = "diagnostics",
		table = "internal_person",
		populationId = populationId
	)
	calibration <- DBI::dbGetQuery(
		conn = connection,
		statement = paste(
			"SELECT metric_name, stratum_name, metric_value, target_lower,",
			"target_upper, passes_target",
			"FROM diagnostics.calibration_metric",
			"WHERE population_id = ?",
			"ORDER BY passes_target, metric_name"
		),
		params = list(populationId)
	)
	propensityByTreatment <- tibble::tibble(
		treatment = as.integer(factual$treatment),
		true_propensity = truth$true_propensity
	)
	list(
		metadata = tibble::as_tibble(metadata),
		calibration = tibble::as_tibble(calibration),
		coreSummary = summarizeCoreVariables(core = core),
		liabilityCorrelation = summarizeLiabilityCorrelation(internal = internal),
		hingeActivation = summarizeHingeActivation(internal = internal),
		propensityByTreatment = propensityByTreatment,
		propensitySummary = summarizePropensity(truth = truth),
		propensityByTreatmentSummary = summarizePropensityByTreatment(
			propensityByTreatment = propensityByTreatment
		),
		riskByPriorHf = summarizeRiskByPriorHf(core = core, truth = truth),
		treatmentOutcomeSummary = summarizeTreatmentOutcome(factual = factual),
		structuralInvariants = summarizeStructuralInvariants(core = core),
		nuisanceSummary = summarizeNuisanceFeatures(nuisance = nuisance),
		nuisanceAssociations = summarizeNuisanceAssociations(
			nuisance = nuisance,
			factual = factual
		)
	)
}

createDiagnosticsReport <- function(connection, populationId, outputPath, configuration) {
	diagnostics <- collectPilotDiagnostics(
		connection = connection,
		populationId = populationId
	)
	renderDiagnosticsReport(
		diagnostics = diagnostics,
		outputPath = outputPath,
		configuration = configuration
	)
	list(diagnostics = diagnostics, outputPath = outputPath)
}

renderDiagnosticsReport <- function(diagnostics, outputPath, configuration) {
	if (!isTRUE(configuration$report$enabled)) {
		return(invisible(NULL))
	}
	quartoPath <- Sys.which("quarto")
	if (!nzchar(quartoPath)) {
		stop("Quarto must be installed to render diagnostics reports.", call. = FALSE)
	}
	for (packageName in c("ggplot2", "knitr")) {
		if (!requireNamespace(package = packageName, quietly = TRUE)) {
			stop("Diagnostics report dependency is unavailable: ", packageName, call. = FALSE)
		}
	}
	templatePath <- file.path(
		dirname(configuration$configurationPath),
		configuration$report$template
	)
	if (!file.exists(templatePath)) {
		stop("Diagnostics report template does not exist.", call. = FALSE)
	}
	outputDirectory <- dirname(outputPath)
	dir.create(path = outputDirectory, recursive = TRUE, showWarnings = FALSE)
	diagnosticsPath <- tempfile(pattern = "diagnostics-", fileext = ".rds")
	parametersPath <- tempfile(pattern = "diagnostics-parameters-", fileext = ".yaml")
	renderedName <- "diagnostics.html"
	renderedPath <- file.path(dirname(templatePath), renderedName)
	renderedResourcesPath <- file.path(
		dirname(templatePath),
		paste0(tools::file_path_sans_ext(renderedName), "_files")
	)
	on.exit(
		unlink(
			x = c(
				diagnosticsPath,
				parametersPath,
				renderedPath,
				renderedResourcesPath
			),
			recursive = TRUE
		),
		add = TRUE
	)
	saveRDS(object = diagnostics, file = diagnosticsPath)
	yaml::write_yaml(
		x = list(diagnostics_path = normalizePath(diagnosticsPath, mustWork = TRUE)),
		file = parametersPath
	)
	renderOutput <- system2(
		command = quartoPath,
		args = c(
			"render",
			normalizePath(templatePath, mustWork = TRUE),
			"--to", "html",
			"--execute-params", parametersPath
		),
		stdout = TRUE,
		stderr = TRUE
	)
	status <- attr(renderOutput, "status")
	if (!is.null(status) && status != 0) {
		stop(
			"Quarto diagnostics rendering failed:\n",
			paste(renderOutput, collapse = "\n"),
			call. = FALSE
		)
	}
	if (!file.exists(renderedPath) || file.info(renderedPath)$size == 0) {
		stop("Quarto did not create a temporary diagnostics report.", call. = FALSE)
	}
	if (!file.copy(from = renderedPath, to = outputPath, overwrite = TRUE)) {
		stop("Could not copy diagnostics report to the output directory.", call. = FALSE)
	}
	invisible(outputPath)
}

databaseTableExists <- function(connection, schema, table) {
	tableCount <- DBI::dbGetQuery(
		conn = connection,
		statement = paste(
			"SELECT COUNT(*) AS table_count",
			"FROM information_schema.tables",
			"WHERE table_schema = ? AND table_name = ?"
		),
		params = list(schema, table)
	)$table_count[1]
	tableCount > 0
}

readPopulationTable <- function(connection, schema, table, populationId) {
	if (!databaseTableExists(connection = connection, schema = schema, table = table)) {
		stop("Required diagnostics table is unavailable: ", schema, ".", table, call. = FALSE)
	}
	query <- paste0(
		"SELECT * FROM ", schema, ".", table,
		" WHERE population_id = ? ORDER BY person_id"
	)
	tibble::as_tibble(DBI::dbGetQuery(
		conn = connection,
		statement = query,
		params = list(populationId)
	))
}

summarizeCoreVariables <- function(core) {
	variables <- c(
		"age", "bmi", "sbp", "hba1c", "egfr", "frailty",
		"prior_hhf_count", "non_hf_hospital_count", "emergency_visit_count"
	)
	do.call(what = dplyr::bind_rows, args = lapply(variables, function(variable) {
		values <- core[[variable]]
		tibble::tibble(
			variable = variable,
			mean = mean(values),
			sd = stats::sd(values),
			p05 = as.numeric(stats::quantile(values, probs = 0.05)),
			median = as.numeric(stats::median(values)),
			p95 = as.numeric(stats::quantile(values, probs = 0.95))
		)
	}))
}

summarizeLiabilityCorrelation <- function(internal) {
	liabilityColumns <- c("g", "r", "v", "h", "f", "w_msk", "w_care")
	correlation <- stats::cor(internal[, liabilityColumns])
	indexes <- which(upper.tri(correlation), arr.ind = TRUE)
	tibble::tibble(
		first_liability = rownames(correlation)[indexes[, 1]],
		second_liability = colnames(correlation)[indexes[, 2]],
		correlation = correlation[indexes]
	)
}

summarizeHingeActivation <- function(internal) {
	hingeColumns <- c(
		"moderate_egfr_hinge", "severe_egfr_hinge", "low_sbp_hinge",
		"high_sbp_hinge", "advanced_age_hinge"
	)
	do.call(what = dplyr::bind_rows, args = lapply(hingeColumns, function(column) {
		values <- internal[[column]]
		active <- values[values > 0]
		tibble::tibble(
			hinge = column,
			activation_rate = mean(values > 0),
			active_p50 = if (length(active) == 0) 0 else stats::median(active),
			active_p95 = if (length(active) == 0) 0 else as.numeric(
				stats::quantile(active, probs = 0.95)
			)
		)
	}))
}

summarizePropensity <- function(truth) {
	values <- truth$true_propensity
	tibble::tibble(
		minimum = min(values),
		p01 = as.numeric(stats::quantile(values, probs = 0.01)),
		median = stats::median(values),
		p99 = as.numeric(stats::quantile(values, probs = 0.99)),
		maximum = max(values)
	)
}

summarizePropensityByTreatment <- function(propensityByTreatment) {
	propensityByTreatment |>
		dplyr::group_by(treatment) |>
		dplyr::summarise(
			person_count = dplyr::n(),
			minimum = min(true_propensity),
			p01 = as.numeric(stats::quantile(true_propensity, probs = 0.01)),
			median = stats::median(true_propensity),
			p99 = as.numeric(stats::quantile(true_propensity, probs = 0.99)),
			maximum = max(true_propensity),
			.groups = "drop"
		) |>
		dplyr::arrange(treatment)
}

summarizeRiskByPriorHf <- function(core, truth) {
	tibble::tibble(
		prior_hf = core$prior_hf,
		p0 = truth$p0,
		p1 = truth$p1,
		true_cate = truth$true_cate
	) |>
		dplyr::group_by(prior_hf) |>
		dplyr::summarise(
			person_count = dplyr::n(),
			mean_p0 = mean(p0),
			mean_p1 = mean(p1),
			mean_true_cate = mean(true_cate),
			.groups = "drop"
		)
}

summarizeTreatmentOutcome <- function(factual) {
	tibble::tibble(
		metric = c("treatment_prevalence", "outcome_prevalence"),
		value = c(mean(factual$treatment), mean(factual$outcome_hhf_365d))
	) |>
		dplyr::bind_rows(
			factual |>
				dplyr::group_by(treatment) |>
				dplyr::summarise(
					metric = "outcome_prevalence_by_treatment",
					value = mean(outcome_hhf_365d),
					.groups = "drop"
				) |>
				dplyr::mutate(metric = paste(metric, treatment, sep = "_")) |>
				dplyr::select(metric, value)
		)
}

summarizeStructuralInvariants <- function(core) {
	tibble::tibble(
		invariant = c(
			"mi_implies_cad",
			"hhf_implies_prior_hf",
			"zero_hhf_requires_zero_recency"
		),
		violation_count = c(
			sum(core$prior_myocardial_infarction > core$coronary_artery_disease),
			sum(core$prior_hhf_count > 0 & core$prior_hf == 0),
			sum(core$prior_hhf_count == 0 & core$days_since_previous_hhf != 0)
		)
	)
}

summarizeNuisanceFeatures <- function(nuisance) {
	featureColumns <- setdiff(names(nuisance), c("population_id", "person_id"))
	do.call(what = dplyr::bind_rows, args = lapply(featureColumns, function(column) {
		values <- nuisance[[column]]
		isBinary <- all(values %in% c(0, 1))
		tibble::tibble(
			feature = column,
			feature_type = if (isBinary) "binary" else "count",
			mean = mean(values),
			prevalence = if (isBinary) mean(values) else NA_real_,
			p95 = as.numeric(stats::quantile(values, probs = 0.95))
		)
	}))
}

summarizeNuisanceAssociations <- function(nuisance, factual) {
	joined <- merge(
		x = nuisance,
		y = factual,
		by = c("population_id", "person_id"),
		all = FALSE
	)
	featureColumns <- setdiff(
		names(nuisance),
		c("population_id", "person_id")
	)
	do.call(what = dplyr::bind_rows, args = lapply(featureColumns, function(column) {
		values <- joined[[column]]
		tibble::tibble(
			feature = column,
			correlation_treatment = stats::cor(values, joined$treatment),
			correlation_outcome = stats::cor(values, joined$outcome_hhf_365d)
		)
	}))
}
