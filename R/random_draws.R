# Random draws and transforms ------------------------------------------------

expit <- function(value) {
	stats::plogis(q = value)
}

standardize <- function(value, specification) {
	(value - specification$mean) / specification$sd
}

transformCount <- function(value, specification) {
	(log(1 + value / specification$offset) - specification$mean) /
		specification$sd
}

positivePart <- function(value) {
	pmax(value, 0)
}

linearPredictor <- function(intercept, inputs, coefficients) {
	predictor <- rep(intercept, length(inputs[[1]]))
	for (coefficientName in names(coefficients)) {
		if (is.null(inputs[[coefficientName]])) {
			stop("Missing predictor input: ", coefficientName, call. = FALSE)
		}
		predictor <- predictor + coefficients[[coefficientName]] *
			inputs[[coefficientName]]
	}
	predictor
}

drawTruncatedNormal <- function(mean, sd, lower, upper) {
	lowerProbability <- stats::pnorm(q = (lower - mean) / sd)
	upperProbability <- stats::pnorm(q = (upper - mean) / sd)
	uniform <- stats::runif(n = length(mean))
	mean + sd * stats::qnorm(
		p = lowerProbability + uniform * (upperProbability - lowerProbability)
	)
}

drawTruncatedLogNormal <- function(meanLog, sdLog, lower, upper) {
	lowerProbability <- stats::pnorm(q = (log(lower) - meanLog) / sdLog)
	upperProbability <- stats::pnorm(q = (log(upper) - meanLog) / sdLog)
	uniform <- stats::runif(n = length(meanLog))
	exp(meanLog + sdLog * stats::qnorm(
		p = lowerProbability + uniform * (upperProbability - lowerProbability)
	))
}

drawCorrelatedLiabilities <- function(n, configuration) {
	correlation <- matrix(
		data = as.numeric(unlist(configuration$liabilities$correlation)),
		nrow = length(configuration$liabilities$order),
		byrow = TRUE
	)
	standardNormals <- matrix(
		data = stats::rnorm(n = n * ncol(correlation)),
		nrow = n,
		ncol = ncol(correlation)
	)
	liabilities <- standardNormals %*% chol(correlation)
	colnames(liabilities) <- configuration$liabilities$order
	liabilities
}

drawHurdleNegativeBinomial <- function(anyProbability, logMean, dispersion) {
	hasEvent <- stats::rbinom(
		n = length(anyProbability),
		size = 1,
		prob = anyProbability
	)
	count <- integer(length(anyProbability))
	positive <- hasEvent == 1L
	count[positive] <- 1L + stats::rnbinom(
		n = sum(positive),
		size = dispersion,
		mu = exp(logMean[positive])
	)
	list(has_event = hasEvent, count = count)
}

drawHhfEventTimes <- function(count, rate, baselineWindowDays) {
	eventTimes <- vector(mode = "list", length = length(count))
	positiveIndexes <- which(count > 0)
	for (index in positiveIndexes) {
		uniform <- stats::runif(n = count[index])
		eventTimes[[index]] <- -log(
			1 - uniform * (1 - exp(-rate[index] * baselineWindowDays))
		) / rate[index]
	}
	eventTimes
}

drawHhfRecency <- function(count, rate, baselineWindowDays) {
	eventTimes <- drawHhfEventTimes(
		count = count,
		rate = rate,
		baselineWindowDays = baselineWindowDays
	)
	vapply(
		X = eventTimes,
		FUN = function(times) {
			if (length(times) == 0) {
				return(0)
			}
			min(times)
		},
		FUN.VALUE = numeric(1)
	)
}
