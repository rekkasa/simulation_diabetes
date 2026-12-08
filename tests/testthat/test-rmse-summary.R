# RMSE replication summary fixtures -------------------------------------------

new_rmse_summary_runner <- function() {
	runner <- new.env(parent = parent.frame())
	sys.source(
		file = file.path(simulationRoot, "R", "run_rmse_study.R"),
		envir = runner
	)
	runner
}

rmse_summary_columns <- function() {
	c(
		"learner", "n_selected", "n_completed", "n_success", "n_failed",
		"n_pending", "n_correlation", "rmse_mean", "rmse_sd", "mae_mean",
		"mae_sd", "mean_error_mean", "mean_error_sd", "correlation_mean",
		"correlation_sd"
	)
}

rmse_summary_row <- function(
	runner,
	replicate_id,
	learner,
	status = "success",
	rmse = 1,
	mae = 0.5,
	mean_error = 0,
	correlation = 0.5,
	error = "fixture failure"
) {
	learners <- c("S", "T", "X")
	train_seed <- 100L + as.integer(replicate_id)
	if (identical(status, "failed")) {
		rmse <- NA_real_
		mae <- NA_real_
		mean_error <- NA_real_
		correlation <- NA_real_
		person_count <- NA_integer_
		n_train <- NA_integer_
		failure_stage <- "fit"
	} else {
		person_count <- 20L
		n_train <- 10L
		failure_stage <- NA_character_
		error <- NA_character_
	}
	tibble::tibble(
		replicate_id = as.integer(replicate_id),
		learner = learner,
		seed = as.integer(
			1L + 3L * (replicate_id - 1L) + match(learner, learners)
		),
		train_population_seed = as.numeric(train_seed),
		test_population_seed = 200,
		configuration_sha256 = strrep(x = "a", times = 64L),
		n_train = n_train,
		n_test = 20L,
		status = status,
		failure_stage = failure_stage,
		error = error,
		person_count = person_count,
		rmse = rmse,
		mae = mae,
		mean_error = mean_error,
		correlation = correlation,
		attempt = 1L,
		worker_id = 1L
	)
}

create_rmse_summary_study <- function(
	runner,
	results = runner$emptyRmseResults(),
	replicate_ids = c(2L, 5L, 9L)
) {
	output_directory <- tempfile(pattern = "rmse-summary-")
	dir.create(path = output_directory)
	population_metadata <- data.frame(
		split = c("test", rep("train", length(replicate_ids))),
		replicate_id = c(0L, replicate_ids),
		seed = c(200L, 100L + replicate_ids),
		stringsAsFactors = FALSE
	)
	manifest <- list(
		version = 3L,
		cdmDatabasePath = "/missing/historical-cdm.duckdb",
		sourceSha256 = c(runner = "historical-source-hash"),
		replicateIds = replicate_ids,
		seed = 1L,
		expectedTrainN = 10L,
		expectedTestN = 20L,
		populationMetadata = population_metadata,
		configurationHash = strrep(x = "a", times = 64L)
	)
	saveRDS(object = manifest, file = file.path(output_directory, "manifest.rds"))
	runner$writeRmseCheckpoint(
		results = results,
		path = file.path(output_directory, "results.csv")
	)
	saveRDS(
		object = list(status = "aborted", marker = "unchanged"),
		file = file.path(output_directory, "reproducibility.rds")
	)
	list(
		path = output_directory,
		manifest = manifest,
		results = results,
		replicate_ids = replicate_ids
	)
}

rmse_summary_file_bytes <- function(path) {
	readBin(con = path, what = "raw", n = file.info(path)$size)
}

# Aggregation -----------------------------------------------------------------

testthat::test_that("summaries use per-replication arithmetic and sample SD", {
	runner <- new_rmse_summary_runner()
	results <- dplyr::bind_rows(
		list(
			rmse_summary_row(
				runner = runner,
				replicate_id = 2L,
				learner = "S",
				rmse = 1,
				mae = 2,
				mean_error = -1,
				correlation = 0.2
			),
			rmse_summary_row(
				runner = runner,
				replicate_id = 5L,
				learner = "S",
				rmse = 3,
				mae = 4,
				mean_error = 1,
				correlation = NA_real_
			),
			rmse_summary_row(
				runner = runner,
				replicate_id = 2L,
				learner = "T",
				status = "failed"
			),
			rmse_summary_row(
				runner = runner,
				replicate_id = 9L,
				learner = "T",
				mae = 7,
				mean_error = -3,
				correlation = 0.8
			),
			rmse_summary_row(
				runner = runner,
				replicate_id = 5L,
				learner = "X",
				correlation = NA_real_
			)
		)
	)
	summary <- runner$summarize_rmse_results(
		results = results,
		replicate_ids = c(2L, 5L, 9L)
	)
	testthat::expect_identical(summary$learner, c("S", "T", "X"))
	testthat::expect_identical(names(summary), rmse_summary_columns())
	testthat::expect_identical(summary$n_selected[1], 3L)
	testthat::expect_identical(summary$n_completed[1], 2L)
	testthat::expect_identical(summary$n_success[1], 2L)
	testthat::expect_identical(summary$n_failed[1], 0L)
	testthat::expect_identical(summary$n_pending[1], 1L)
	testthat::expect_identical(summary$n_correlation[1], 1L)
	testthat::expect_equal(summary$rmse_mean[1], 2)
	testthat::expect_equal(summary$rmse_sd[1], sqrt(2))
	testthat::expect_false(isTRUE(all.equal(summary$rmse_mean[1], sqrt(5))))
	testthat::expect_equal(summary$mae_mean[1], 3)
	testthat::expect_equal(summary$mae_sd[1], sqrt(2))
	testthat::expect_equal(summary$mean_error_mean[1], 0)
	testthat::expect_equal(summary$mean_error_sd[1], sqrt(2))
	testthat::expect_equal(summary$correlation_mean[1], 0.2)
	testthat::expect_true(is.na(summary$correlation_sd[1]))
	testthat::expect_identical(summary$n_completed[2], 2L)
	testthat::expect_identical(summary$n_success[2], 1L)
	testthat::expect_identical(summary$n_failed[2], 1L)
	testthat::expect_identical(summary$n_pending[2], 1L)
	testthat::expect_equal(summary$rmse_mean[2], 1)
	testthat::expect_identical(summary$n_completed[3], 1L)
	testthat::expect_identical(summary$n_pending[3], 2L)
	testthat::expect_true(is.na(summary$rmse_sd[3]))
	testthat::expect_identical(
		unname(vapply(summary, is.integer, logical(1))[2:7]),
		rep(TRUE, 6L)
	)
	testthat::expect_false(any(is.nan(as.matrix(summary[-1L]))))
})

testthat::test_that("empty and one-value summaries have stable missing values", {
	runner <- new_rmse_summary_runner()
	empty <- runner$summarize_rmse_results(
		results = runner$emptyRmseResults(),
		replicate_ids = c(2L, 5L)
	)
	testthat::expect_identical(empty$n_selected, rep(2L, 3L))
	testthat::expect_identical(empty$n_pending, rep(2L, 3L))
	testthat::expect_true(all(is.na(empty$rmse_mean)))
	testthat::expect_true(all(is.na(empty$rmse_sd)))
	testthat::expect_true(all(is.na(empty$correlation_mean)))
	testthat::expect_false(any(is.nan(as.matrix(empty[-1L]))))
	all_failed <- rmse_summary_row(
		runner = runner,
		replicate_id = 2L,
		learner = "T",
		status = "failed"
	)
	failed_summary <- runner$summarize_rmse_results(
		results = all_failed,
		replicate_ids = c(2L, 5L)
	)
	testthat::expect_identical(failed_summary$n_failed[2], 1L)
	testthat::expect_identical(failed_summary$n_success[2], 0L)
	testthat::expect_true(is.na(failed_summary$mae_mean[2]))
	testthat::expect_true(is.na(failed_summary$mae_sd[2]))
	one_value <- rmse_summary_row(
		runner = runner,
		replicate_id = 2L,
		learner = "S",
		correlation = NA_real_
	)
	one_summary <- runner$summarize_rmse_results(
		results = one_value,
		replicate_ids = c(2L, 5L)
	)
	testthat::expect_equal(one_summary$rmse_mean[1], 1)
	testthat::expect_true(is.na(one_summary$rmse_sd[1]))
	testthat::expect_identical(one_summary$n_correlation[1], 0L)
	testthat::expect_true(is.na(one_summary$correlation_mean[1]))
	testthat::expect_true(is.na(one_summary$correlation_sd[1]))
	testthat::expect_error(
		runner$summarize_rmse_results(
			results = runner$emptyRmseResults(),
			replicate_ids = c(2L, 2L)
		),
		"unique positive whole numbers"
	)
})

# Checkpoint CSV compatibility -------------------------------------------------

testthat::test_that("checkpoint CSV parsing preserves its schema and text", {
	runner <- new_rmse_summary_runner()
	checkpoint <- tempfile(pattern = "rmse-checkpoint-", fileext = ".csv")
	on.exit(unlink(x = checkpoint), add = TRUE)
	runner$writeRmseCheckpoint(
		results = runner$emptyRmseResults(),
		path = checkpoint
	)
	empty <- runner$read_rmse_checkpoint(path = checkpoint)
	testthat::expect_identical(names(empty), names(runner$emptyRmseResults()))
	testthat::expect_identical(nrow(empty), 0L)
	testthat::expect_true(all(vapply(empty, is.numeric, logical(1))[
		vapply(runner$emptyRmseResults(), is.numeric, logical(1))
	]))
	failed <- rmse_summary_row(
		runner = runner,
		replicate_id = 2L,
		learner = "S",
		status = "failed",
		error = "fit failed, with a \"quoted\" detail\nand another line"
	)
	runner$writeRmseCheckpoint(results = failed, path = checkpoint)
	parsed <- runner$read_rmse_checkpoint(path = checkpoint)
	testthat::expect_identical(names(parsed), names(runner$emptyRmseResults()))
	testthat::expect_true(all(vapply(parsed, is.numeric, logical(1))[
		vapply(runner$emptyRmseResults(), is.numeric, logical(1))
	]))
	testthat::expect_identical(parsed$error, failed$error)
	testthat::expect_true(is.na(parsed$rmse[1]))
	testthat::expect_identical(parsed$failure_stage, "fit")
})

testthat::test_that("checkpoint parser rejects malformed cells and headers", {
	runner <- new_rmse_summary_runner()
	checkpoint <- tempfile(pattern = "rmse-invalid-checkpoint-", fileext = ".csv")
	on.exit(unlink(x = checkpoint), add = TRUE)
	columns <- names(runner$emptyRmseResults())
	values <- rep("NA", length(columns))
	values[match("learner", columns)] <- "S"
	values[match("status", columns)] <- "success"
	values[match("n_train", columns)] <- "not-a-number"
	writeLines(
		text = c(
			paste(columns, collapse = ","),
			paste(values, collapse = ",")
		),
		con = checkpoint
	)
	testthat::expect_error(
		runner$read_rmse_checkpoint(path = checkpoint),
		"Invalid results checkpoint"
	)
	bad_headers <- list(
		columns[-1L],
		c(columns, "extra"),
		c(columns[-1L], columns[1]),
		c(columns[1], columns[1], columns[-c(1L, 2L)])
	)
	for (header in bad_headers) {
		writeLines(text = paste(header, collapse = ","), con = checkpoint)
		testthat::expect_error(
			runner$read_rmse_checkpoint(path = checkpoint),
			"Invalid results checkpoint"
		)
	}
	testthat::expect_error(
		runner$read_rmse_checkpoint(path = paste0(checkpoint, ".missing")),
		"Invalid results checkpoint"
	)
})

# Summary-only study regeneration ---------------------------------------------

testthat::test_that("historical complete and partial studies regenerate summary", {
	runner <- new_rmse_summary_runner()
	complete_rows <- list()
	for (replicate_id in c(2L, 5L, 9L)) {
		for (learner in c("S", "T", "X")) {
			complete_rows[[length(complete_rows) + 1L]] <- rmse_summary_row(
				runner = runner,
				replicate_id = replicate_id,
				learner = learner
			)
		}
	}
	results <- dplyr::bind_rows(complete_rows)
	complete_study <- create_rmse_summary_study(
		runner = runner,
		results = results
	)
	partial_study <- create_rmse_summary_study(
		runner = runner,
		results = results[1, , drop = FALSE]
	)
	on.exit(unlink(x = complete_study$path, recursive = TRUE), add = TRUE)
	on.exit(unlink(x = partial_study$path, recursive = TRUE), add = TRUE)
	writeLines(text = "stale", con = file.path(complete_study$path, "summary.csv"))
	manifest_bytes <- rmse_summary_file_bytes(
		file.path(complete_study$path, "manifest.rds")
	)
	checkpoint_bytes <- rmse_summary_file_bytes(
		file.path(complete_study$path, "results.csv")
	)
	reproducibility_bytes <- rmse_summary_file_bytes(
		file.path(complete_study$path, "reproducibility.rds")
	)
	summary <- runner$summarize_existing_rmse_study(
		output_directory = complete_study$path
	)
	read_summary <- readr::read_csv(
		file = file.path(complete_study$path, "summary.csv"),
		na = "NA",
		show_col_types = FALSE
	)
	testthat::expect_equal(
		as.data.frame(read_summary),
		as.data.frame(summary)
	)
	testthat::expect_identical(names(read_summary), rmse_summary_columns())
	testthat::expect_identical(summary$n_selected, rep(3L, 3L))
	testthat::expect_identical(summary$n_completed, rep(3L, 3L))
	testthat::expect_identical(summary$n_pending, rep(0L, 3L))
	testthat::expect_identical(
		rmse_summary_file_bytes(file.path(complete_study$path, "manifest.rds")),
		manifest_bytes
	)
	testthat::expect_identical(
		rmse_summary_file_bytes(file.path(complete_study$path, "results.csv")),
		checkpoint_bytes
	)
	testthat::expect_identical(
		rmse_summary_file_bytes(
			file.path(complete_study$path, "reproducibility.rds")
		),
		reproducibility_bytes
	)
	partial_summary <- runner$summarize_existing_rmse_study(
		output_directory = partial_study$path
	)
	testthat::expect_identical(partial_summary$n_completed, c(1L, 0L, 0L))
	testthat::expect_identical(partial_summary$n_pending, c(2L, 3L, 3L))
})

testthat::test_that("invalid manifests and checkpoints do not replace summaries", {
	runner <- new_rmse_summary_runner()
	study <- create_rmse_summary_study(runner = runner)
	on.exit(unlink(x = study$path, recursive = TRUE), add = TRUE)
	summary_path <- file.path(study$path, "summary.csv")
	writeLines(text = "preserve this summary", con = summary_path)
	original_summary <- rmse_summary_file_bytes(path = summary_path)
	manifest_path <- file.path(study$path, "manifest.rds")
	manifest_versions <- list(
		list(version = 2L),
		utils::modifyList(study$manifest, list(replicateIds = c(2L, 2L))),
		utils::modifyList(study$manifest, list(configurationHash = "bad")),
		utils::modifyList(
			study$manifest,
			list(populationMetadata = data.frame(split = "train"))
		)
	)
	for (manifest in manifest_versions) {
		saveRDS(object = manifest, file = manifest_path)
		testthat::expect_error(
			runner$summarize_existing_rmse_study(output_directory = study$path),
			"Invalid or unsupported RMSE summary manifest"
		)
		testthat::expect_identical(
			rmse_summary_file_bytes(path = summary_path),
			original_summary
		)
	}
	saveRDS(object = study$manifest, file = manifest_path)
	unlink(x = manifest_path)
	testthat::expect_error(
		runner$summarize_existing_rmse_study(output_directory = study$path),
		"Invalid or unsupported RMSE summary manifest"
	)
	testthat::expect_identical(
		rmse_summary_file_bytes(path = summary_path),
		original_summary
	)
	saveRDS(object = study$manifest, file = manifest_path)
	file.remove(file.path(study$path, "results.csv"))
	testthat::expect_error(
		runner$summarize_existing_rmse_study(output_directory = study$path),
		"Invalid results checkpoint"
	)
	testthat::expect_identical(
		rmse_summary_file_bytes(path = summary_path),
		original_summary
	)
})

testthat::test_that("result validation and locks protect existing study outputs", {
	runner <- new_rmse_summary_runner()
	bad_seed <- rmse_summary_row(
		runner = runner,
		replicate_id = 2L,
		learner = "S"
	)
	bad_seed$seed <- bad_seed$seed + 1L
	study <- create_rmse_summary_study(runner = runner, results = bad_seed)
	on.exit(unlink(x = study$path, recursive = TRUE), add = TRUE)
	summary_path <- file.path(study$path, "summary.csv")
	writeLines(text = "unchanged", con = summary_path)
	original_summary <- rmse_summary_file_bytes(path = summary_path)
	original_writer <- runner$write_rmse_summary
	testthat::expect_error(
		runner$summarize_existing_rmse_study(output_directory = study$path),
		"Invalid results keys or provenance"
	)
	testthat::expect_identical(
		rmse_summary_file_bytes(path = summary_path),
		original_summary
	)
	bad_hash <- rmse_summary_row(
		runner = runner,
		replicate_id = 2L,
		learner = "S"
	)
	bad_hash$configuration_sha256 <- strrep(x = "b", times = 64L)
	runner$writeRmseCheckpoint(
		results = bad_hash,
		path = file.path(study$path, "results.csv")
	)
	testthat::expect_error(
		runner$summarize_existing_rmse_study(output_directory = study$path),
		"Invalid results population provenance"
	)
	testthat::expect_identical(
		rmse_summary_file_bytes(path = summary_path),
		original_summary
	)
	valid_row <- rmse_summary_row(
		runner = runner,
		replicate_id = 2L,
		learner = "S"
	)
	duplicate_key <- dplyr::bind_rows(list(valid_row, valid_row))
	runner$writeRmseCheckpoint(
		results = duplicate_key,
		path = file.path(study$path, "results.csv")
	)
	testthat::expect_error(
		runner$summarize_existing_rmse_study(output_directory = study$path),
		"Invalid results keys or provenance"
	)
	testthat::expect_identical(
		rmse_summary_file_bytes(path = summary_path),
		original_summary
	)
	lock_path <- file.path(study$path, ".coordinator-lock")
	dir.create(path = lock_path)
	writeLines(text = "owner", con = file.path(lock_path, "owner.rds"))
	testthat::expect_error(
		runner$summarize_existing_rmse_study(output_directory = study$path),
		"Study is locked by another coordinator or a stale lock"
	)
	testthat::expect_true(dir.exists(lock_path))
	unlink(x = lock_path, recursive = TRUE)
	runner$saveRDS <- function(object, file) {
		stop("forced lock owner write failure", call. = FALSE)
	}
	testthat::expect_error(
		runner$acquire_rmse_lock(
			output_directory = study$path,
			started_at = Sys.time()
		),
		"forced lock owner write failure"
	)
	testthat::expect_false(dir.exists(lock_path))
	rm(x = "saveRDS", envir = runner)
	runner$writeRmseCheckpoint(
		results = runner$emptyRmseResults(),
		path = file.path(study$path, "results.csv")
	)
	runner$write_rmse_summary <- function(summary, path) {
		stop("forced summary replacement error", call. = FALSE)
	}
	testthat::expect_error(
		runner$summarize_existing_rmse_study(output_directory = study$path),
		"forced summary replacement error"
	)
	testthat::expect_false(dir.exists(lock_path))
	runner$write_rmse_summary <- original_writer
	unlink(x = summary_path)
	dir.create(path = summary_path)
	testthat::expect_error(
		runner$summarize_existing_rmse_study(output_directory = study$path),
		"Could not atomically replace RMSE summary"
	)
	testthat::expect_false(dir.exists(lock_path))
	unlink(x = summary_path, recursive = TRUE)
	writeLines(text = "unchanged", con = summary_path)
	testthat::expect_identical(
		rmse_summary_file_bytes(path = summary_path),
		original_summary
	)
})

# CLI -------------------------------------------------------------------------

testthat::test_that("summary-only CLI validates arguments and succeeds on failures", {
	runner <- new_rmse_summary_runner()
	failed <- rmse_summary_row(
		runner = runner,
		replicate_id = 2L,
		learner = "S",
		status = "failed"
	)
	study <- create_rmse_summary_study(runner = runner, results = failed)
	on.exit(unlink(x = study$path, recursive = TRUE), add = TRUE)
	testthat::expect_error(
		runner$runRmseStudyCli(arguments = "--summarize-existing"),
		"Usage:"
	)
	testthat::expect_error(
		runner$runRmseStudyCli(
			arguments = c("--summarize-existing", study$path, "extra")
		),
		"Usage:"
	)
	testthat::expect_error(
		runner$runRmseStudyCli(
			arguments = c("--summarize-existing", "--resume")
		),
		"Usage:"
	)
	testthat::expect_error(
		runner$runRmseStudyCli(
			arguments = c("cdm.duckdb", "output", "--workers")
		),
		"Unknown, repeated, or incomplete CLI option"
	)
	cli_output <- utils::capture.output(
		status <- runner$runRmseStudyCli(
			arguments = c("--summarize-existing", study$path)
		),
		type = "output"
	)
	testthat::expect_identical(status, 0L)
	testthat::expect_identical(
		cli_output,
		file.path(normalizePath(study$path, mustWork = TRUE), "summary.csv")
	)
	rscript <- file.path(R.home(), "bin", "Rscript")
	script_path <- file.path(simulationRoot, "R", "run_rmse_study.R")
	process_output <- system2(
		command = rscript,
		args = c(script_path, "--summarize-existing", study$path),
		stdout = TRUE,
		stderr = TRUE
	)
	testthat::expect_null(attr(process_output, "status"))
	testthat::expect_identical(
		sum(process_output == file.path(
			normalizePath(study$path, mustWork = TRUE), "summary.csv"
		)),
		1L
	)
})
