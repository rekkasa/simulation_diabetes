# Configuration ---------------------------------------------------------------

readConfiguration <- function(path) {
	if (!file.exists(path)) {
		stop("Configuration file does not exist: ", path, call. = FALSE)
	}
	configuration <- yaml::read_yaml(file = path)
	configuration$configurationPath <- normalizePath(path = path, mustWork = TRUE)
	validateConfiguration(configuration = configuration)
	configuration
}

readConfigurationText <- function(path) {
	paste(readLines(con = path, warn = FALSE), collapse = "\n")
}

hashConfiguration <- function(path) {
	digest::digest(
		object = readConfigurationText(path = path),
		algo = "sha256"
	)
}

getActiveProfile <- function(configuration) {
	profileName <- configuration$active_profile
	profile <- configuration$profiles[[profileName]]
	if (is.null(profile)) {
		stop("active_profile does not identify a configured profile.", call. = FALSE)
	}
	profile
}

validateConfiguration <- function(configuration) {
	requiredFields <- c(
		"schema_version", "active_profile", "profiles", "run", "database", "omop",
		"population", "liabilities", "transforms", "measurements", "histories",
		"utilization", "medication_histories", "safety_histories",
		"treatment_assignment", "comparator_risk", "treatment_effect",
		"nuisance_features", "calibration_targets", "report"
	)
	missingFields <- setdiff(requiredFields, names(configuration))
	if (length(missingFields) > 0) {
		stop(
			"Configuration is missing required fields: ",
			paste(missingFields, collapse = ", "),
			call. = FALSE
		)
	}
	if (!identical(as.integer(configuration$schema_version), 1L)) {
		stop("Unsupported configuration schema_version.", call. = FALSE)
	}
	profile <- getActiveProfile(configuration = configuration)
	validatePositiveInteger(value = profile$pilot_n, name = "profiles.pilot_n")
	validatePositiveInteger(value = profile$train_n, name = "profiles.train_n")
	validatePositiveInteger(value = profile$test_n, name = "profiles.test_n")
	validatePositiveInteger(value = profile$replicates, name = "profiles.replicates")
	validateProbability(
		value = configuration$population$sex$female_probability,
		name = "population.sex.female_probability"
	)
	validateLiabilityCorrelation(configuration = configuration)
	validateBounds(configuration = configuration)
	validateOmopConfiguration(configuration = configuration)
	validateCalibrationTargets(configuration = configuration)
	validateReportConfiguration(configuration = configuration)
	invisible(configuration)
}

validateOmopConfiguration <- function(configuration) {
	omop <- configuration$omop
	indexDate <- tryCatch(
		expr = as.Date(omop$index_date),
		error = function(error) NA
	)
	if (length(indexDate) != 1 || is.na(indexDate)) {
		stop("omop.index_date must be an ISO-8601 calendar date.", call. = FALSE)
	}
	validatePositiveInteger(
		value = omop$event_seed_offset,
		name = "omop.event_seed_offset"
	)
	invisible(omop)
}

validateReportConfiguration <- function(configuration) {
	report <- configuration$report
	if (!is.logical(report$enabled) || length(report$enabled) != 1) {
		stop("report.enabled must be one logical value.", call. = FALSE)
	}
	if (!report$enabled) {
		return(invisible(report))
	}
	if (!identical(report$engine, "quarto")) {
		stop("report.engine must be quarto.", call. = FALSE)
	}
	if (!is.character(report$template) || !nzchar(report$template)) {
		stop("report.template must be a nonempty path.", call. = FALSE)
	}
	if (!is.character(report$output_file_suffix) ||
		!grepl(pattern = "\\.html$", x = report$output_file_suffix)) {
		stop("report.output_file_suffix must end in .html.", call. = FALSE)
	}
	if (!isTRUE(report$self_contained)) {
		stop("report.self_contained must be true.", call. = FALSE)
	}
	if (isTRUE(report$include_internal_diagnostics) &&
		!("pilot" %in% configuration$run$store_internal_diagnostics_for)) {
		stop(
			"Pilot internal diagnostics must be stored when report diagnostics are enabled.",
			call. = FALSE
		)
	}
	templatePath <- file.path(dirname(configuration$configurationPath), report$template)
	if (!file.exists(templatePath)) {
		stop("Configured report template does not exist: ", templatePath, call. = FALSE)
	}
	invisible(report)
}

validatePositiveInteger <- function(value, name) {
	if (length(value) != 1 || !is.finite(value) || value < 1 || value != as.integer(value)) {
		stop(name, " must be one positive integer.", call. = FALSE)
	}
}

validateProbability <- function(value, name) {
	if (length(value) != 1 || !is.finite(value) || value <= 0 || value >= 1) {
		stop(name, " must be strictly between zero and one.", call. = FALSE)
	}
}

validateLiabilityCorrelation <- function(configuration) {
	correlation <- matrix(
		data = as.numeric(unlist(configuration$liabilities$correlation)),
		nrow = length(configuration$liabilities$order),
		byrow = TRUE
	)
	if (!isTRUE(all.equal(correlation, t(correlation), tolerance = 1e-12))) {
		stop("liabilities.correlation must be symmetric.", call. = FALSE)
	}
	if (!isTRUE(all.equal(diag(correlation), rep(1, nrow(correlation))))) {
		stop("liabilities.correlation must have a unit diagonal.", call. = FALSE)
	}
	tryCatch(
		expr = chol(correlation),
		error = function(error) {
			stop("liabilities.correlation must be positive definite.", call. = FALSE)
		}
	)
}

validateBounds <- function(configuration) {
	highEgfr <- configuration$transforms$hinges$egfr$moderate_threshold
	lowEgfr <- configuration$transforms$hinges$egfr$severe_threshold
	if (!is.finite(lowEgfr) || !is.finite(highEgfr) || lowEgfr >= highEgfr) {
		stop("eGFR hinge thresholds must satisfy severe < moderate.", call. = FALSE)
	}
	for (measurementName in c("bmi", "sbp", "hba1c", "egfr")) {
		measurement <- configuration$measurements[[measurementName]]
		if (measurement$lower >= measurement$upper) {
			stop(measurementName, " bounds must satisfy lower < upper.", call. = FALSE)
		}
	}
}

validateCalibrationTargets <- function(configuration) {
	targets <- configuration$calibration_targets
	metricNames <- setdiff(names(targets), "invariants")
	for (metricName in metricNames) {
		target <- targets[[metricName]]
		if (target$lower > target$upper) {
			stop(
				"Calibration target ", metricName,
				" must satisfy lower <= upper.",
				call. = FALSE
			)
		}
	}
}
