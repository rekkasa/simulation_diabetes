simulationRoot <- normalizePath(path = file.path("..", ".."), mustWork = TRUE)
for (file in c(
	"study_logging.R", "configuration.R", "random_draws.R", "generate_baseline.R",
	"generate_truth.R", "event_ledger.R", "validation.R", "duckdb_storage.R", "calibration.R",
	"omop_mapping.R", "omop_vocabulary.R", "omop_cdm.R", "omop_validation.R", "omop_evaluation.R",
	"diagnostics_report.R", "run_study.R", "run_omop_materialization.R"
)) {
	source(file.path(simulationRoot, "R", file))
}

configurationPath <- file.path(simulationRoot, "configuration.yaml")
