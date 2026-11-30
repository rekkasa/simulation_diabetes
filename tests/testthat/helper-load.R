simulationRoot <- normalizePath(path = file.path("..", ".."), mustWork = TRUE)
for (file in c(
	"configuration.R", "random_draws.R", "generate_baseline.R",
	"generate_truth.R", "validation.R", "duckdb_storage.R", "calibration.R",
	"diagnostics_report.R"
)) {
	source(file.path(simulationRoot, "R", file))
}

configurationPath <- file.path(simulationRoot, "configuration.yaml")
