# Calibration reporting -------------------------------------------------------

evaluateCalibration <- function(populationId, population, configuration) {
	core <- population$core
	factual <- population$factual
	truth <- population$truth
	targets <- configuration$calibration_targets
	hasHf <- core$prior_hf == 1L
	metrics <- list(
		age_mean = mean(core$age),
		female_prevalence = mean(core$sex),
		prior_hf_prevalence = mean(core$prior_hf),
		hhf_prevalence_given_hf = mean(core$prior_hhf_count[hasHf] > 0),
		treatment_prevalence = mean(factual$treatment),
		propensity_p01 = as.numeric(stats::quantile(truth$true_propensity, probs = 0.01)),
		propensity_p99 = as.numeric(stats::quantile(truth$true_propensity, probs = 0.99)),
		p0_all_mean = mean(truth$p0),
		p0_prior_hf_mean = mean(truth$p0[hasHf]),
		p0_no_prior_hf_mean = mean(truth$p0[!hasHf]),
		true_cate_mean = mean(truth$true_cate)
	)
	metricRows <- lapply(names(metrics), function(metricName) {
		target <- targets[[metricName]]
		value <- metrics[[metricName]]
		tibble::tibble(
			population_id = populationId,
			metric_name = metricName,
			stratum_name = "all",
			metric_value = value,
			target_lower = target$lower,
			target_upper = target$upper,
			passes_target = is.finite(value) && value >= target$lower && value <= target$upper
		)
	})
	do.call(what = dplyr::bind_rows, args = metricRows)
}

calibrationPasses <- function(metrics) {
	all(metrics$passes_target)
}
