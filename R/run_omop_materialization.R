# OMOP materialization runner -------------------------------------------------

sourceOmopMaterializationFiles <- function() {
	for (file in c("omop_mapping.R", "omop_vocabulary.R", "omop_cdm.R", "omop_validation.R")) {
		source(file.path("R", file))
	}
}

runOmopMaterialization <- function(
	rawDatabasePath,
	cdmDatabasePath,
	privateMapPath,
	mappingPath = "mapping.yaml",
	overwrite = FALSE
) {
	materializeOmopCdm(
		rawDatabasePath = rawDatabasePath,
		cdmDatabasePath = cdmDatabasePath,
		privateMapPath = privateMapPath,
		mappingPath = mappingPath,
		overwrite = overwrite
	)
	invisible(cdmDatabasePath)
}

if (identical(environment(), globalenv()) && !interactive()) {
	sourceOmopMaterializationFiles()
	arguments <- commandArgs(trailingOnly = TRUE)
	if (length(arguments) < 3L || length(arguments) > 4L) {
		stop(
			"Usage: Rscript R/run_omop_materialization.R <raw.duckdb> <cdm.duckdb> <private.duckdb> [mapping.yaml]",
			call. = FALSE
		)
	}
	runOmopMaterialization(
		rawDatabasePath = arguments[[1]],
		cdmDatabasePath = arguments[[2]],
		privateMapPath = arguments[[3]],
		mappingPath = if (length(arguments) == 4L) arguments[[4]] else "mapping.yaml",
		overwrite = TRUE
	)
}
