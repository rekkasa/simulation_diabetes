# Treatment, outcome, and truth generation -----------------------------------

generatePopulation <- function(n, configuration, seed) {
	withr::with_seed(
		seed = seed,
		code = {
			baseline <- generateBaselinePopulation(n = n, configuration = configuration)
			truth <- generateTruth(
				core = baseline$core,
				internal = baseline$internal,
				configuration = configuration
			)
			list(
				core = baseline$core,
				nuisance = baseline$nuisance,
				factual = truth$factual,
				truth = truth$truth,
				internal = cbind(baseline$internal, truth$internal),
				priorHhfEventTimes = baseline$priorHhfEventTimes
			)
		}
	)
}

generateTruth <- function(core, internal, configuration) {
	inputs <- buildModelInputs(core = core, internal = internal, configuration = configuration)
	treatmentLogit <- linearPredictor(
		intercept = configuration$treatment_assignment$logit_intercept,
		inputs = inputs,
		coefficients = configuration$treatment_assignment$coefficients
	)
	propensity <- expit(treatmentLogit)
	comparatorLogit <- linearPredictor(
		intercept = configuration$comparator_risk$logit_intercept,
		inputs = inputs,
		coefficients = configuration$comparator_risk$coefficients
	)
	p0 <- expit(comparatorLogit)
	theta <- rep(configuration$treatment_effect$log_odds_ratio, nrow(core))
	p1 <- expit(comparatorLogit + theta)
	trueCate <- p0 - p1
	treatmentUniform <- stats::runif(n = nrow(core))
	treatment <- as.integer(treatmentUniform < propensity)
	factualRisk <- treatment * p1 + (1 - treatment) * p0
	outcomeUniform <- stats::runif(n = nrow(core))
	outcome <- as.integer(outcomeUniform < factualRisk)
	list(
		factual = tibble::tibble(
			treatment = treatment,
			outcome_hhf_365d = outcome
		),
		truth = tibble::tibble(
			true_propensity = propensity,
			p0 = p0,
			p1 = p1,
			true_cate = trueCate
		),
		internal = tibble::tibble(
			treatment_logit = treatmentLogit,
			comparator_risk_logit = comparatorLogit,
			treatment_effect_log_odds = theta,
			factual_risk = factualRisk
		)
	)
}

buildModelInputs <- function(core, internal, configuration) {
	list(
		age_z = standardize(
			value = core$age,
			specification = configuration$transforms$standardization$age
		),
		female = core$sex,
		bmi_z = standardize(
			value = core$bmi,
			specification = configuration$transforms$standardization$bmi
		),
		sbp_z = standardize(
			value = core$sbp,
			specification = configuration$transforms$standardization$sbp
		),
		hba1c_z = standardize(
			value = core$hba1c,
			specification = configuration$transforms$standardization$hba1c
		),
		duration_log = transformCount(
			value = core$diabetes_duration,
			specification = configuration$transforms$log_counts$diabetes_duration
		),
		prior_hf = core$prior_hf,
		hhf_any = internal$hhf_any_indicator,
		hhf_count = internal$hhf_count_transform,
		hhf_recency = internal$hhf_recency_decay,
		atrial_fibrillation = core$atrial_fibrillation,
		coronary_artery_disease = core$coronary_artery_disease,
		myocardial_infarction = core$prior_myocardial_infarction,
		stroke_tia = core$prior_stroke_tia,
		peripheral_arterial_disease = core$peripheral_arterial_disease,
		moderate_egfr_hinge = internal$moderate_egfr_hinge,
		severe_egfr_hinge = internal$severe_egfr_hinge,
		low_sbp_hinge = internal$low_sbp_hinge,
		high_sbp_hinge = internal$high_sbp_hinge,
		advanced_age_hinge = internal$advanced_age_hinge,
		uacr_2 = as.integer(core$uacr_category == 2L),
		uacr_3 = as.integer(core$uacr_category == 3L),
		hospital_count_log = transformCount(
			value = core$non_hf_hospital_count,
			specification = configuration$transforms$log_counts$hospital_count
		),
		ed_count_log = transformCount(
			value = core$emergency_visit_count,
			specification = configuration$transforms$log_counts$ed_count
		),
		frailty_z = standardize(
			value = core$frailty,
			specification = configuration$transforms$standardization$frailty
		),
		insulin = core$baseline_insulin_use,
		class_count_log = transformCount(
			value = core$prior_glucose_class_count,
			specification = configuration$transforms$log_counts$glucose_class_count
		),
		loop_diuretic = core$loop_diuretic_use,
		genital_infection = core$prior_genital_infection,
		dka = core$prior_dka,
		hypotension = core$hypotension_volume_depletion
	)
}
