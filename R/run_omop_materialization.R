# OMOP materialization runner -------------------------------------------------

sourceOmopMaterializationFiles <- function() {
	for (file in c(
		"configuration.R", "duckdb_storage.R", "omop_mapping.R",
		"omop_vocabulary.R", "omop_cdm.R", "omop_validation.R"
	)) {
		source(file.path("R", file))
	}
}

runOmopMaterialization <- function(
	rawDatabasePath,
	cdmDatabasePath,
	mappingPath = "mapping.yaml",
	overwrite = FALSE
) {
	materializeOmopCdm(
		rawDatabasePath = rawDatabasePath,
		cdmDatabasePath = cdmDatabasePath,
		mappingPath = mappingPath,
		overwrite = overwrite
	)
	invisible(cdmDatabasePath)
}

if (identical(environment(), globalenv()) && !interactive()) {
	sourceOmopMaterializationFiles()
	arguments <- commandArgs(trailingOnly = TRUE)
	if (length(arguments) < 2L || length(arguments) > 3L) {
		stop(
			"Usage: Rscript R/run_omop_materialization.R <raw.duckdb> <cdm.duckdb> [mapping.yaml]",
			call. = FALSE
		)
	}
	runOmopMaterialization(
		rawDatabasePath = arguments[[1]],
		cdmDatabasePath = arguments[[2]],
		mappingPath = if (length(arguments) == 3L) arguments[[3]] else "mapping.yaml",
		overwrite = FALSE
	)
}
