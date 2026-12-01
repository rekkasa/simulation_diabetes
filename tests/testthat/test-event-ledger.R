testthat::test_that("event ledger preserves prior HHF count and recency", {
	configuration <- readConfiguration(path = configurationPath)
	population <- generatePopulation(
		n = 500L,
		configuration = configuration,
		seed = 2048L
	)
	ledger <- buildEventLedger(
		population = population,
		populationId = "test_population",
		eventSeed = 102048L,
		indexDate = configuration$omop$index_date
	)
	indexDate <- as.Date(configuration$omop$index_date)
	for (personId in seq_len(nrow(population$core))) {
		personLedger <- ledger[ledger$person_id == personId, , drop = FALSE]
		hhf <- personLedger[
			personLedger$event_type == "condition" &
				personLedger$logical_concept_key == "heart_failure" &
				!is.na(personLedger$visit_key) &
				personLedger$start_date < indexDate,
			,
			drop = FALSE
		]
		expectedCount <- population$core$prior_hhf_count[[personId]]
		testthat::expect_equal(nrow(hhf), expectedCount)
		if (expectedCount > 0L) {
			actualRecency <- min(as.numeric(indexDate - hhf$start_date))
			expectedRecency <- ceiling(
				population$core$days_since_previous_hhf[[personId]]
			)
			testthat::expect_equal(actualRecency, expectedRecency)
		}
	}
	testthat::expect_false(any(ledger$start_date > ledger$end_date))
})
