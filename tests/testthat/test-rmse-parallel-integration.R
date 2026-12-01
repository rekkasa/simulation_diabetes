testthat::test_that("concurrent read-only connections perform real RMSE extraction", {
	for (package in c(
		"duckdb", "DBI", "DatabaseConnector", "PatientLevelCausalEffect",
		"PatientLevelPrediction", "FeatureExtraction", "Andromeda", "dplyr"
	)) {
		testthat::skip_if_not_installed(package)
	}
	cdmPath <- Sys.getenv("RMSE_INTEGRATION_CDM", unset = "")
	if (!nzchar(cdmPath) || !file.exists(cdmPath) || dir.exists(cdmPath)) {
		testthat::skip("Set RMSE_INTEGRATION_CDM to a materialized shared-test CDM fixture")
	}
	cdmPath <- normalizePath(path = cdmPath, mustWork = TRUE)
	barrier <- tempfile(pattern = "rmse-readers-")
	if (!dir.create(path = barrier)) {
		stop("Could not create reader synchronization directory.")
	}
	on.exit(unlink(x = barrier, recursive = TRUE), add = TRUE)
	cluster <- parallel::makePSOCKcluster(names = 2L)
	on.exit(parallel::stopCluster(cl = cluster), add = TRUE)
	results <- parallel::parLapply(
		cl = cluster, X = seq_len(2L),
		fun = function(worker, cdmPath, barrier, runnerPath, libraryPaths) {
			.libPaths(new = libraryPaths)
			environment <- new.env(parent = globalenv())
			sys.source(file = runnerPath, envir = environment)
			details <- DatabaseConnector::createDbiConnectionDetails(
				dbms = "duckdb", drv = duckdb::duckdb(), dbdir = cdmPath,
				read_only = TRUE, bigint = "integer64"
			)
			connection <- DatabaseConnector::connect(connectionDetails = details)
			on.exit(DatabaseConnector::disconnect(connection = connection), add = TRUE)
			mode <- DatabaseConnector::querySql(
				connection = connection, sql = "SELECT current_setting('access_mode') AS access_mode"
			)[[1]][[1]]
			if (tolower(mode) != "read_only") {
				stop("The DuckDB connection is not read-only.")
			}
			file.create(file.path(barrier, as.character(worker)))
			deadline <- Sys.time() + 60
			while (length(list.files(path = barrier)) < 2L) {
				if (Sys.time() > deadline) {
					stop("Timed out waiting for both read-only connections.")
				}
				Sys.sleep(time = 0.1)
			}
			settings <- environment$createRmseSettings()
			data <- environment$extractRmseCohort(
				connectionDetails = details, cohortTable = "cohort_test_shared", settings = settings
			)
			on.exit(Andromeda::close(data), add = TRUE)
			population <- dplyr::collect(x = data@population)
			file.create(file.path(barrier, paste0("done-", worker)))
			deadline <- Sys.time() + 60
			while (length(list.files(path = barrier, pattern = "^done-")) < 2L) {
				if (Sys.time() > deadline) {
					stop("Timed out waiting for both extractions.")
				}
				Sys.sleep(time = 0.1)
			}
			list(pid = Sys.getpid(), count = nrow(population), subjectIds = sort(population$subjectId))
		},
		cdmPath = cdmPath, barrier = barrier,
		runnerPath = file.path(simulationRoot, "R", "run_rmse_study.R"),
		libraryPaths = .libPaths()
	)
	testthat::expect_length(unique(vapply(results, `[[`, integer(1), "pid")), 2L)
	testthat::expect_gt(results[[1]]$count, 0L)
	testthat::expect_identical(results[[1]]$count, results[[2]]$count)
	testthat::expect_identical(results[[1]]$subjectIds, results[[2]]$subjectIds)
})
