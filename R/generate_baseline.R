# Baseline population generation ---------------------------------------------

generateBaselinePopulation <- function(n, configuration) {
	profile <- configuration$population
	ageBeta <- stats::rbeta(
		n = n,
		shape1 = profile$age$beta_shape_1,
		shape2 = profile$age$beta_shape_2
	)
	age <- profile$age$minimum +
		(profile$age$maximum - profile$age$minimum) * ageBeta
	sex <- stats::rbinom(
		n = n,
		size = 1,
		prob = profile$sex$female_probability
	)
	ageZ <- standardize(
		value = age,
		specification = configuration$transforms$standardization$age
	)
	diabetesDuration <- drawDiabetesDuration(
		n = n,
		age = age,
		ageZ = ageZ,
		configuration = configuration
	)

	liabilities <- drawCorrelatedLiabilities(n = n, configuration = configuration)
	g <- liabilities[, "g"]
	r <- liabilities[, "r"]
	v <- liabilities[, "v"]
	h <- liabilities[, "h"]
	f <- liabilities[, "f"]
	wMsk <- liabilities[, "w_msk"]
	wCare <- liabilities[, "w_care"]

	measurements <- generateMeasurements(
		age = age,
		ageZ = ageZ,
		sex = sex,
		diabetesDuration = diabetesDuration,
		g = g,
		r = r,
		f = f,
		configuration = configuration
	)
	histories <- generateClinicalHistories(
		ageZ = ageZ,
		sex = sex,
		diabetesDuration = diabetesDuration,
		measurements = measurements,
		g = g,
		v = v,
		h = h,
		configuration = configuration
	)
	utilization <- generateUtilization(
		ageZ = ageZ,
		measurements = measurements,
		histories = histories,
		f = f,
		h = h,
		configuration = configuration
	)
	medications <- generateMedicationHistories(
		diabetesDuration = diabetesDuration,
		measurements = measurements,
		histories = histories,
		g = g,
		h = h,
		configuration = configuration
	)
	safety <- generateSafetyHistories(
		sex = sex,
		measurements = measurements,
		histories = histories,
		medications = medications,
		configuration = configuration
	)
	nuisance <- generateNuisanceFeatures(
		n = n,
		wMsk = wMsk,
		wCare = wCare,
		configuration = configuration
	)

	core <- tibble::tibble(
		age = age,
		sex = as.integer(sex),
		bmi = measurements$bmi,
		sbp = measurements$sbp,
		hba1c = measurements$hba1c,
		diabetes_duration = diabetesDuration,
		prior_hf = histories$priorHf,
		prior_hhf_count = histories$priorHhfCount,
		days_since_previous_hhf = histories$daysSincePreviousHhf,
		atrial_fibrillation = histories$atrialFibrillation,
		coronary_artery_disease = histories$coronaryArteryDisease,
		prior_myocardial_infarction = histories$myocardialInfarction,
		prior_stroke_tia = histories$strokeTia,
		peripheral_arterial_disease = histories$peripheralArterialDisease,
		egfr = measurements$egfr,
		uacr_category = measurements$uacrCategory,
		non_hf_hospital_count = utilization$hospitalCount,
		emergency_visit_count = utilization$emergencyVisitCount,
		frailty = measurements$frailty,
		baseline_insulin_use = medications$insulin,
		prior_glucose_class_count = medications$glucoseClassCount,
		loop_diuretic_use = medications$loopDiuretic,
		prior_genital_infection = safety$genitalInfection,
		prior_dka = safety$dka,
		hypotension_volume_depletion = safety$hypotension
	)
	internal <- tibble::tibble(
		g = g,
		r = r,
		v = v,
		h = h,
		f = f,
		w_msk = wMsk,
		w_care = wCare,
		moderate_egfr_hinge = measurements$hinges$moderateEgfr,
		severe_egfr_hinge = measurements$hinges$severeEgfr,
		low_sbp_hinge = measurements$hinges$lowSbp,
		high_sbp_hinge = measurements$hinges$highSbp,
		advanced_age_hinge = measurements$hinges$advancedAge,
		hhf_any_indicator = histories$hhfAny,
		hhf_count_transform = histories$hhfCountTransform,
		hhf_recency_decay = histories$hhfRecency
	)
	list(
		core = core,
		nuisance = nuisance,
		internal = internal,
		priorHhfEventTimes = histories$priorHhfEventTimes
	)
}

drawDiabetesDuration <- function(n, age, ageZ, configuration) {
	specification <- configuration$population$diabetes_duration
	duration <- rep(NA_real_, n)
	indexes <- seq_len(n)
	for (attempt in seq_len(100L)) {
		if (length(indexes) == 0) {
			break
		}
		candidate <- exp(
			specification$log_intercept +
				specification$age_z_coefficient * ageZ[indexes] +
				specification$residual_sd * stats::rnorm(n = length(indexes))
		)
		valid <- candidate > 0 &
			candidate < age[indexes] - specification$minimum_age_at_onset
		duration[indexes[valid]] <- candidate[valid]
		indexes <- indexes[!valid]
	}
	if (anyNA(duration)) {
		stop("Could not draw valid diabetes durations.", call. = FALSE)
	}
	duration
}

generateMeasurements <- function(
	age,
	ageZ,
	sex,
	diabetesDuration,
	g,
	r,
	f,
	configuration
) {
	measurement <- configuration$measurements
	bmiSpecification <- measurement$bmi
	bmiMeanLog <- bmiSpecification$intercept +
		bmiSpecification$age_z * ageZ +
		bmiSpecification$age_z_squared * ageZ^2 +
		bmiSpecification$female * sex +
		bmiSpecification$g * g
	bmi <- drawTruncatedLogNormal(
		meanLog = bmiMeanLog,
		sdLog = bmiSpecification$residual_sd,
		lower = bmiSpecification$lower,
		upper = bmiSpecification$upper
	)

	sbpSpecification <- measurement$sbp
	sbpMean <- sbpSpecification$intercept +
		sbpSpecification$age_z * ageZ +
		sbpSpecification$age_z_squared * ageZ^2 +
		sbpSpecification$female * sex +
		sbpSpecification$g * g
	sbp <- drawTruncatedNormal(
		mean = sbpMean,
		sd = sbpSpecification$residual_sd,
		lower = sbpSpecification$lower,
		upper = sbpSpecification$upper
	)

	durationLog <- transformCount(
		value = diabetesDuration,
		specification = configuration$transforms$log_counts$diabetes_duration
	)
	hba1cSpecification <- measurement$hba1c
	hba1cPredictor <- hba1cSpecification$intercept +
		hba1cSpecification$duration_log * durationLog +
		hba1cSpecification$g * g +
		hba1cSpecification$residual_sd * stats::rnorm(n = length(age))
	hba1c <- hba1cSpecification$lower +
		(hba1cSpecification$upper - hba1cSpecification$lower) * expit(hba1cPredictor)

	egfrSpecification <- measurement$egfr
	egfrPredictor <- egfrSpecification$intercept +
		egfrSpecification$age_z * ageZ +
		egfrSpecification$age_z_squared * ageZ^2 -
		egfrSpecification$r * r +
		egfrSpecification$residual_sd * stats::rnorm(n = length(age))
	egfr <- egfrSpecification$lower +
		(egfrSpecification$upper - egfrSpecification$lower) * expit(egfrPredictor)

	hba1cZ <- standardize(
		value = hba1c,
		specification = configuration$transforms$standardization$hba1c
	)
	uacrSpecification <- measurement$uacr
	uacrPredictor <- uacrSpecification$intercept +
		uacrSpecification$hba1c_z * hba1cZ +
		uacrSpecification$r * r +
		uacrSpecification$g * g
	uacrCutpoints <- unlist(uacrSpecification$cutpoints)
	uacrFirst <- expit(uacrCutpoints[1] - uacrPredictor)
	uacrSecond <- expit(uacrCutpoints[2] - uacrPredictor)
	uacrUniform <- stats::runif(n = length(age))
	uacrCategory <- ifelse(
		test = uacrUniform <= uacrFirst,
		yes = 1L,
		no = ifelse(test = uacrUniform <= uacrSecond, yes = 2L, no = 3L)
	)

	frailtySpecification <- measurement$frailty
	frailtyMean <- expit(
		frailtySpecification$intercept +
			frailtySpecification$age_z * ageZ +
			frailtySpecification$age_z_squared * ageZ^2 +
			frailtySpecification$female * sex +
			frailtySpecification$f * f
	)
	frailty <- stats::rbeta(
		n = length(age),
		shape1 = frailtyMean * frailtySpecification$precision,
		shape2 = (1 - frailtyMean) * frailtySpecification$precision
	)

	hinges <- calculateHinges(age = age, sbp = sbp, egfr = egfr, configuration = configuration)
	list(
		bmi = bmi,
		sbp = sbp,
		hba1c = hba1c,
		egfr = egfr,
		uacrCategory = as.integer(uacrCategory),
		frailty = frailty,
		durationLog = durationLog,
		hba1cZ = hba1cZ,
		bmiZ = standardize(value = bmi, specification = configuration$transforms$standardization$bmi),
		sbpZ = standardize(value = sbp, specification = configuration$transforms$standardization$sbp),
		frailtyZ = standardize(value = frailty, specification = configuration$transforms$standardization$frailty),
		hinges = hinges
	)
}

calculateHinges <- function(age, sbp, egfr, configuration) {
	hingeSpecification <- configuration$transforms$hinges
	list(
		moderateEgfr = positivePart(hingeSpecification$egfr$moderate_threshold - egfr) /
			hingeSpecification$egfr$scale,
		severeEgfr = positivePart(hingeSpecification$egfr$severe_threshold - egfr) /
			hingeSpecification$egfr$scale,
		lowSbp = positivePart(hingeSpecification$sbp$low_threshold - sbp) /
			hingeSpecification$sbp$scale,
		highSbp = positivePart(sbp - hingeSpecification$sbp$high_threshold) /
			hingeSpecification$sbp$scale,
		advancedAge = positivePart(age - hingeSpecification$age$high_threshold) /
			hingeSpecification$age$scale
	)
}

generateClinicalHistories <- function(
	ageZ,
	sex,
	diabetesDuration,
	measurements,
	g,
	v,
	h,
	configuration
) {
	history <- configuration$histories
	n <- length(ageZ)
	uacr2 <- as.integer(measurements$uacrCategory == 2L)
	uacr3 <- as.integer(measurements$uacrCategory == 3L)
	hinges <- measurements$hinges

	afibSpecification <- history$atrial_fibrillation
	afibProbability <- expit(
		afibSpecification$intercept +
			afibSpecification$age_z * ageZ +
			afibSpecification$age_z_squared * ageZ^2 +
			afibSpecification$h * h
	)
	atrialFibrillation <- stats::rbinom(n = n, size = 1, prob = afibProbability)

	cadSpecification <- history$coronary_artery_disease
	cadProbability <- expit(
		cadSpecification$intercept +
			cadSpecification$age_z * ageZ +
			cadSpecification$age_z_squared * ageZ^2 +
			cadSpecification$female * sex +
			cadSpecification$bmi_z * measurements$bmiZ +
			cadSpecification$sbp_z * measurements$sbpZ +
			cadSpecification$v * v
	)
	coronaryArteryDisease <- stats::rbinom(n = n, size = 1, prob = cadProbability)

	strokeSpecification <- history$stroke_tia
	strokeProbability <- expit(
		strokeSpecification$intercept +
			strokeSpecification$age_z * ageZ +
			strokeSpecification$sbp_z * measurements$sbpZ +
			strokeSpecification$atrial_fibrillation * atrialFibrillation +
			strokeSpecification$v * v
	)
	strokeTia <- stats::rbinom(n = n, size = 1, prob = strokeProbability)

	padSpecification <- history$peripheral_arterial_disease
	padProbability <- expit(
		padSpecification$intercept +
			padSpecification$age_z * ageZ +
			padSpecification$duration_log * measurements$durationLog +
			padSpecification$v * v
	)
	peripheralArterialDisease <- stats::rbinom(n = n, size = 1, prob = padProbability)

	miSpecification <- history$myocardial_infarction
	miProbability <- expit(
		miSpecification$intercept +
			miSpecification$age_z * ageZ +
			miSpecification$female * sex +
			miSpecification$v * v
	)
	myocardialInfarction <- coronaryArteryDisease * stats::rbinom(
		n = n,
		size = 1,
		prob = miProbability
	)

	hfSpecification <- history$prior_hf
	hfProbability <- expit(
		hfSpecification$intercept +
			hfSpecification$age_z * ageZ +
			hfSpecification$h * h +
			hfSpecification$atrial_fibrillation * atrialFibrillation +
			hfSpecification$coronary_artery_disease * coronaryArteryDisease +
			hfSpecification$myocardial_infarction * myocardialInfarction +
			hfSpecification$stroke_tia * strokeTia +
			hfSpecification$peripheral_arterial_disease * peripheralArterialDisease +
			hfSpecification$moderate_egfr_hinge * hinges$moderateEgfr +
			hfSpecification$uacr_2 * uacr2 +
			hfSpecification$uacr_3 * uacr3
	)
	priorHf <- stats::rbinom(n = n, size = 1, prob = hfProbability)

	hhfAnySpecification <- history$prior_hhf$any
	hhfAnyProbability <- expit(
		hhfAnySpecification$intercept +
			hhfAnySpecification$h * h +
			hhfAnySpecification$moderate_egfr_hinge * hinges$moderateEgfr +
			hhfAnySpecification$uacr_2 * uacr2 +
			hhfAnySpecification$uacr_3 * uacr3 +
			hhfAnySpecification$frailty_z * measurements$frailtyZ
	)
	hhfAny <- priorHf * stats::rbinom(n = n, size = 1, prob = hhfAnyProbability)
	hhfCountSpecification <- history$prior_hhf$count
	hhfCountMean <- exp(
		hhfCountSpecification$log_mean_intercept +
			hhfCountSpecification$h * h +
			hhfCountSpecification$moderate_egfr_hinge * hinges$moderateEgfr +
			hhfCountSpecification$frailty_z * measurements$frailtyZ
	)
	priorHhfCount <- integer(n)
	positiveHhf <- hhfAny == 1L
	priorHhfCount[positiveHhf] <- 1L + stats::rnbinom(
		n = sum(positiveHhf),
		size = hhfCountSpecification$dispersion,
		mu = hhfCountMean[positiveHhf]
	)
	hhfTimeSpecification <- history$prior_hhf$time
	hhfRate <- exp(
		hhfTimeSpecification$log_rate_times_window_intercept +
			hhfTimeSpecification$h * h +
			hhfTimeSpecification$moderate_egfr_hinge * hinges$moderateEgfr +
			hhfTimeSpecification$severe_egfr_hinge * hinges$severeEgfr +
			hhfTimeSpecification$frailty_z * measurements$frailtyZ
	) / configuration$population$baseline_window_days
	priorHhfEventTimes <- drawHhfEventTimes(
		count = priorHhfCount,
		rate = hhfRate,
		baselineWindowDays = configuration$population$baseline_window_days
	)
	daysSincePreviousHhf <- vapply(
		X = priorHhfEventTimes,
		FUN = function(times) {
			if (length(times) == 0) {
				return(0)
			}
			min(times)
		},
		FUN.VALUE = numeric(1)
	)
	hhfAnyIndicator <- as.integer(priorHhfCount > 0L)
	hhfCountTransform <- transformCount(
		value = priorHhfCount,
		specification = configuration$transforms$log_counts$hhf_count
	)
	hhfRecency <- hhfAnyIndicator * exp(
		-daysSincePreviousHhf /
			configuration$transforms$hinges$hhf_recency_decay_days
	)

	list(
		atrialFibrillation = as.integer(atrialFibrillation),
		coronaryArteryDisease = as.integer(coronaryArteryDisease),
		strokeTia = as.integer(strokeTia),
		peripheralArterialDisease = as.integer(peripheralArterialDisease),
		myocardialInfarction = as.integer(myocardialInfarction),
		priorHf = as.integer(priorHf),
		priorHhfCount = as.integer(priorHhfCount),
		priorHhfEventTimes = priorHhfEventTimes,
		daysSincePreviousHhf = daysSincePreviousHhf,
		hhfAny = hhfAnyIndicator,
		hhfCountTransform = hhfCountTransform,
		hhfRecency = hhfRecency
	)
}

generateUtilization <- function(ageZ, measurements, histories, f, h, configuration) {
	inputs <- list(
		age_z = ageZ,
		f = f,
		h = h,
		prior_hf = histories$priorHf,
		coronary_artery_disease = histories$coronaryArteryDisease,
		myocardial_infarction = histories$myocardialInfarction,
		stroke_tia = histories$strokeTia,
		peripheral_arterial_disease = histories$peripheralArterialDisease,
		moderate_egfr_hinge = measurements$hinges$moderateEgfr,
		severe_egfr_hinge = measurements$hinges$severeEgfr,
		uacr_2 = as.integer(measurements$uacrCategory == 2L),
		uacr_3 = as.integer(measurements$uacrCategory == 3L),
		frailty_z = measurements$frailtyZ
	)
	hospitalSpecification <- configuration$utilization$hospital
	hospitalLogMean <- linearPredictor(
		intercept = hospitalSpecification$log_mean_intercept,
		inputs = inputs,
		coefficients = hospitalSpecification$coefficients
	)
	hospitalCount <- stats::rnbinom(
		n = length(ageZ),
		size = hospitalSpecification$dispersion,
		mu = exp(hospitalLogMean)
	)
	edAnySpecification <- configuration$utilization$emergency_department$any
	edAnyLogit <- linearPredictor(
		intercept = edAnySpecification$intercept,
		inputs = inputs,
		coefficients = edAnySpecification$coefficients
	)
	edCountSpecification <- configuration$utilization$emergency_department$count
	edCountLogMean <- linearPredictor(
		intercept = edCountSpecification$log_mean_intercept,
		inputs = inputs,
		coefficients = edCountSpecification$coefficients
	)
	ed <- drawHurdleNegativeBinomial(
		anyProbability = expit(edAnyLogit),
		logMean = edCountLogMean,
		dispersion = edCountSpecification$dispersion
	)
	list(
		hospitalCount = as.integer(hospitalCount),
		emergencyVisitCount = as.integer(ed$count)
	)
}

generateMedicationHistories <- function(
	diabetesDuration,
	measurements,
	histories,
	g,
	h,
	configuration
) {
	uacr2 <- as.integer(measurements$uacrCategory == 2L)
	uacr3 <- as.integer(measurements$uacrCategory == 3L)
	classSpecification <- configuration$medication_histories$glucose_class_count
	classInputs <- list(
		duration_log = measurements$durationLog,
		hba1c_z = measurements$hba1cZ,
		g = g,
		prior_hf = histories$priorHf,
		coronary_artery_disease = histories$coronaryArteryDisease,
		myocardial_infarction = histories$myocardialInfarction,
		stroke_tia = histories$strokeTia,
		peripheral_arterial_disease = histories$peripheralArterialDisease,
		moderate_egfr_hinge = measurements$hinges$moderateEgfr,
		severe_egfr_hinge = measurements$hinges$severeEgfr,
		uacr_2 = uacr2,
		uacr_3 = uacr3
	)
	classMean <- expit(linearPredictor(
		intercept = classSpecification$logit_mean_intercept,
		inputs = classInputs,
		coefficients = classSpecification$coefficients
	))
	classProbability <- stats::rbeta(
		n = length(diabetesDuration),
		shape1 = classMean * classSpecification$precision,
		shape2 = (1 - classMean) * classSpecification$precision
	)
	glucoseClassCount <- stats::rbinom(
		n = length(diabetesDuration),
		size = classSpecification$maximum_classes,
		prob = classProbability
	)
	classCountLog <- transformCount(
		value = glucoseClassCount,
		specification = configuration$transforms$log_counts$glucose_class_count
	)

	insulinSpecification <- configuration$medication_histories$insulin
	insulinLogit <- insulinSpecification$intercept +
		insulinSpecification$hba1c_z * measurements$hba1cZ +
		insulinSpecification$duration_log * measurements$durationLog +
		insulinSpecification$class_count_log * classCountLog +
		insulinSpecification$moderate_egfr_hinge * measurements$hinges$moderateEgfr +
		insulinSpecification$severe_egfr_hinge * measurements$hinges$severeEgfr +
		insulinSpecification$frailty_z * measurements$frailtyZ +
		insulinSpecification$g * g
	insulin <- stats::rbinom(
		n = length(diabetesDuration),
		size = 1,
		prob = expit(insulinLogit)
	)

	loopSpecification <- configuration$medication_histories$loop_diuretic
	loopLogit <- loopSpecification$intercept +
		loopSpecification$prior_hf * histories$priorHf +
		loopSpecification$hhf_any * histories$hhfAny +
		loopSpecification$hhf_count * histories$hhfCountTransform +
		loopSpecification$hhf_recency * histories$hhfRecency +
		loopSpecification$moderate_egfr_hinge * measurements$hinges$moderateEgfr +
		loopSpecification$severe_egfr_hinge * measurements$hinges$severeEgfr -
		loopSpecification$low_sbp_hinge * measurements$hinges$lowSbp +
		loopSpecification$frailty_z * measurements$frailtyZ +
		loopSpecification$h * h
	loopDiuretic <- stats::rbinom(
		n = length(diabetesDuration),
		size = 1,
		prob = expit(loopLogit)
	)
	list(
		glucoseClassCount = as.integer(glucoseClassCount),
		classCountLog = classCountLog,
		insulin = as.integer(insulin),
		loopDiuretic = as.integer(loopDiuretic)
	)
}

generateSafetyHistories <- function(
	sex,
	measurements,
	histories,
	medications,
	configuration
) {
	genitalSpecification <- configuration$safety_histories$genital_infection
	genitalSusceptibility <- stats::rnorm(
		n = length(sex),
		sd = genitalSpecification$susceptibility_sd
	)
	genitalLogit <- genitalSpecification$intercept +
		genitalSpecification$female * sex +
		genitalSpecification$hba1c_z * measurements$hba1cZ +
		genitalSpecification$bmi_z * measurements$bmiZ +
		genitalSpecification$susceptibility_loading * genitalSusceptibility
	genitalInfection <- stats::rbinom(
		n = length(sex),
		size = 1,
		prob = expit(genitalLogit)
	)

	dkaSpecification <- configuration$safety_histories$dka
	dkaSusceptibility <- stats::rnorm(
		n = length(sex),
		sd = dkaSpecification$susceptibility_sd
	)
	dkaLogit <- dkaSpecification$intercept +
		dkaSpecification$insulin * medications$insulin +
		dkaSpecification$hba1c_z * measurements$hba1cZ +
		dkaSpecification$duration_log * measurements$durationLog +
		dkaSpecification$susceptibility_loading * dkaSusceptibility
	dka <- stats::rbinom(n = length(sex), size = 1, prob = expit(dkaLogit))

	hypotensionSpecification <- configuration$safety_histories$hypotension
	uacr2 <- as.integer(measurements$uacrCategory == 2L)
	uacr3 <- as.integer(measurements$uacrCategory == 3L)
	hypotensionLogit <- hypotensionSpecification$intercept +
		hypotensionSpecification$low_sbp_hinge * measurements$hinges$lowSbp +
		hypotensionSpecification$frailty_z * measurements$frailtyZ +
		hypotensionSpecification$prior_hf * histories$priorHf +
		hypotensionSpecification$moderate_egfr_hinge * measurements$hinges$moderateEgfr +
		hypotensionSpecification$severe_egfr_hinge * measurements$hinges$severeEgfr +
		hypotensionSpecification$uacr_2 * uacr2 +
		hypotensionSpecification$uacr_3 * uacr3 +
		hypotensionSpecification$loop_diuretic * medications$loopDiuretic
	hypotension <- stats::rbinom(
		n = length(sex),
		size = 1,
		prob = expit(hypotensionLogit)
	)
	list(
		genitalInfection = as.integer(genitalInfection),
		dka = as.integer(dka),
		hypotension = as.integer(hypotension)
	)
}

generateNuisanceFeatures <- function(n, wMsk, wCare, configuration) {
	mskSpecification <- configuration$nuisance_features$musculoskeletal
	msk <- matrix(nrow = n, ncol = length(mskSpecification$names))
	for (index in seq_along(mskSpecification$names)) {
		msk[, index] <- stats::rbinom(
			n = n,
			size = 1,
			prob = expit(
				mskSpecification$intercepts[index] +
					mskSpecification$loadings[index] * wMsk
			)
		)
	}
	colnames(msk) <- unlist(mskSpecification$names)
	careBinarySpecification <- configuration$nuisance_features$routine_care_binary
	careBinary <- matrix(nrow = n, ncol = length(careBinarySpecification$names))
	for (index in seq_along(careBinarySpecification$names)) {
		careBinary[, index] <- stats::rbinom(
			n = n,
			size = 1,
			prob = expit(
				careBinarySpecification$intercepts[index] +
					careBinarySpecification$loadings[index] * wCare
			)
		)
	}
	colnames(careBinary) <- unlist(careBinarySpecification$names)
	careCountSpecification <- configuration$nuisance_features$routine_care_count
	careCount <- matrix(nrow = n, ncol = length(careCountSpecification$names))
	for (index in seq_along(careCountSpecification$names)) {
		careCount[, index] <- stats::rnbinom(
			n = n,
			size = careCountSpecification$dispersions[index],
			mu = exp(
				careCountSpecification$log_mean_intercepts[index] +
					careCountSpecification$loadings[index] * wCare
			)
		)
	}
	colnames(careCount) <- unlist(careCountSpecification$names)
	tibble::as_tibble(cbind(msk, careBinary, careCount))
}
