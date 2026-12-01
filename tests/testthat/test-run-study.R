testthat::test_that("runner writes a validated shared-test study", {
	testthat::skip_if_not_installed(pkg = "duckdb")
	configuration <- readConfiguration(path = configurationPath)
	directory <- tempfile(pattern = "shared-study-")
	dir.create(path = directory)
	on.exit(unlink(x = directory, recursive = TRUE), add = TRUE)
	configuration$configurationPath <- NULL
	configuration$run$output_directory <- directory
	configuration$run$name <- "integration"
	configuration$database$file_name <- "study.duckdb"
	configuration$report$enabled <- FALSE
	configuration$profiles$prototype$pilot_n <- 200L
	configuration$profiles$prototype$train_n <- 60L
	configuration$profiles$prototype$test_n <- 80L
	configuration$profiles$prototype$replicates <- 2L
	path <- file.path(directory, "configuration.yaml")
	yaml::write_yaml(x = configuration, file = path)
	database_path <- runStudy(configurationPath = path)
	connection <- DBI::dbConnect(
		drv = duckdb::duckdb(),
		dbdir = database_path,
		read_only = TRUE
	)
	on.exit(DBI::dbDisconnect(conn = connection, shutdown = TRUE), add = TRUE)
	metadata <- validateStudyPopulationMetadata(connection = connection)
	plan <- getStudyPopulationPlan(configuration = configuration)
	testthat::expect_equal(metadata$populations$population_id, plan$population_id)
	testthat::expect_equal(metadata$populations$seed, plan$seed)
	testthat::expect_equal(metadata$run$configuration_schema_version, 2L)
	testthat::expect_equal(metadata$run$population_layout, "shared_test_v1")
	testthat::expect_equal(metadata$run$simulator_version, "0.2.0")
	counts <- DBI::dbGetQuery(
		conn = connection,
		statement = paste(
			"SELECT population_id, count(*) AS n FROM analysis.core_dataset",
			"GROUP BY population_id ORDER BY population_id"
		)
	)
	testthat::expect_equal(
		counts$n[match(plan$population_id, counts$population_id)],
		plan$n_requested
	)
	for (index in seq_len(nrow(plan))) {
		generated <- generatePopulation(
			n = plan$n_requested[index],
			configuration = configuration,
			seed = plan$seed[index]
		)
		stored <- DBI::dbGetQuery(
			conn = connection,
			statement = paste(
				"SELECT age FROM analysis.core WHERE population_id = ?",
				"ORDER BY person_id"
			),
			params = list(plan$population_id[index])
		)
		testthat::expect_equal(stored$age, generated$core$age)
		if (plan$split[index] != "pilot") {
			ledger <- buildEventLedger(
				population = generated,
				populationId = plan$population_id[index],
				eventSeed = plan$event_seed[index],
				indexDate = configuration$omop$index_date
			)
			ledger <- ledger[order(ledger$person_id, ledger$event_key), ]
			stored_ledger <- DBI::dbGetQuery(
				conn = connection,
				statement = paste(
					"SELECT event_key, start_date FROM analysis.event_ledger",
					"WHERE population_id = ? ORDER BY person_id, event_key"
				),
				params = list(plan$population_id[index])
			)
			testthat::expect_equal(stored_ledger$event_key, ledger$event_key)
			testthat::expect_equal(stored_ledger$start_date, ledger$start_date)
		}
	}
	pilot_events <- DBI::dbGetQuery(
		conn = connection,
		statement = paste(
			"SELECT count(*) AS n FROM analysis.event_ledger",
			"WHERE population_id = ?"
		),
		params = list(plan$population_id[1])
	)
	testthat::expect_equal(pilot_events$n, 0)
})

testthat::test_that("sourcing the runner does not start a study", {
	runner <- file.path(simulationRoot, "R", "run_study.R")
	environment <- new.env(parent = globalenv())
	testthat::expect_no_error(source(file = runner, local = environment))
	testthat::expect_true(is.function(environment$runStudy))
})
