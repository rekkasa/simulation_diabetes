# Population validation -------------------------------------------------------

validatePopulation <- function(population, configuration) {
	core <- population$core
	factual <- population$factual
	truth <- population$truth
	validateBinaryColumns(
		data = core,
		columns = c(
			"sex", "prior_hf", "atrial_fibrillation", "coronary_artery_disease",
			"prior_myocardial_infarction", "prior_stroke_tia",
			"peripheral_arterial_disease", "baseline_insulin_use",
			"loop_diuretic_use", "prior_genital_infection", "prior_dka",
			"hypotension_volume_depletion"
		)
	)
	validateBinaryColumns(
		data = factual,
		columns = c("treatment", "outcome_hhf_365d")
	)
	if (any(core$prior_myocardial_infarction > core$coronary_artery_disease)) {
		stop("Population violates MI implies CAD.", call. = FALSE)
	}
	if (any(core$prior_hhf_count > 0 & core$prior_hf == 0)) {
		stop("Population violates prior HHF implies prior HF.", call. = FALSE)
	}
	if (any(core$prior_hhf_count == 0 & core$days_since_previous_hhf != 0)) {
		stop("Population violates zero-HHF recency sentinel.", call. = FALSE)
	}
	if (any(core$uacr_category < 1 | core$uacr_category > 3)) {
		stop("UACR categories must be in 1:3.", call. = FALSE)
	}
	if (any(core$age < configuration$population$age$minimum) ||
		any(core$age > configuration$population$age$maximum)) {
		stop("Generated ages are outside configured bounds.", call. = FALSE)
	}
	if (any(!is.finite(as.matrix(truth))) ||
		any(truth$true_propensity <= 0 | truth$true_propensity >= 1) ||
		any(truth$p0 <= 0 | truth$p0 >= 1) ||
		any(truth$p1 <= 0 | truth$p1 >= 1)) {
		stop("Truth probabilities must be finite and strictly between zero and one.", call. = FALSE)
	}
	if (!isTRUE(all.equal(truth$true_cate, truth$p0 - truth$p1, tolerance = 1e-12))) {
		stop("True CATE must equal p0 minus p1.", call. = FALSE)
	}
	if (any(truth$true_cate <= 0)) {
		stop("The configured constant effect must yield positive true CATE values.", call. = FALSE)
	}
	invisible(population)
}

validateBinaryColumns <- function(data, columns) {
	for (column in columns) {
		values <- data[[column]]
		if (any(is.na(values)) || any(!(values %in% c(0L, 1L)))) {
			stop("Column ", column, " must contain only zero and one.", call. = FALSE)
		}
	}
}
