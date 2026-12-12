#
# Copyright (C) 2013-2025 University of Amsterdam
#
# This program is free software: you can redistribute it and/or modify
# it under the terms of the GNU General Public License as published by
# the Free Software Foundation, either version 2 of the License, or
# (at your option) any later version.
#
# This program is distributed in the hope that it will be useful,
# but WITHOUT ANY WARRANTY; without even the implied warranty of
# MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
# GNU General Public License for more details.
#
# You should have received a copy of the GNU General Public License
# along with this program.  If not, see <http://www.gnu.org/licenses/>.
#

#'@importFrom jaspBase jaspDeps %setOrRetrieve% createJaspPlot createJaspState createJaspTable
#'@importFrom rlang .data


#'@export
bayesianProcessCapabilityStudies <- function(jaspResults, dataset, options) {

  jaspBase::.setSeedJASP(options)

  options[["capabilitySpecificationLowerLimit"]] <- .bpcsSpecificationValue(options[["capabilitySpecificationLowerLimit"]], gettext("Lower limit"))
  options[["capabilitySpecificationTargetValue"]] <- .bpcsSpecificationValue(options[["capabilitySpecificationTargetValue"]], gettext("Target value"))
  options[["capabilitySpecificationUpperLimit"]] <- .bpcsSpecificationValue(options[["capabilitySpecificationUpperLimit"]], gettext("Upper limit"))

  rawDataset <- dataset
  nMissing <- if (!is.null(dataset) && ncol(dataset) > 0L) sum(is.na(dataset[[1L]])) else 0L
  if (nMissing > 0L)
    dataset <- dataset[!is.na(dataset[[1L]]), , drop = FALSE]

  fit <- if (.bpcsIsReady(options)) tryCatch({
    if (is.null(dataset) || nrow(dataset) == 0L)
      stop(gettext("No observations remain after excluding missing measurements."), call. = FALSE)
    if (any(!is.finite(dataset[[1L]])))
      stop(gettext("Measurements must be finite. Remove or replace infinite values."), call. = FALSE)
    .bpcsSamplePosteriorOrPrior(jaspResults, dataset, options)
  }, error = function(e) list(error = conditionMessage(e))) else NULL
  posteriorReady <- !is.null(fit) && is.null(fit$error)
  priorFit <- if (.bpcsSpecificationsReady(options) && .bpcsPriorRequested(options, posteriorReady))
    .bpcsSamplePosteriorOrPrior(jaspResults, dataset, options, prior = TRUE) else NULL
  predictive <- lapply(c("Posterior", "Prior"), function(type) {
    base <- paste0("priorAndPosteriorPredictivePlots", type, "PredictiveDistribution")
    ready <- if (type == "Prior") .bpcsSpecificationsReady(options) else posteriorReady
    if (ready && options[[base]])
      .bpcsPredictiveSamples(jaspResults, dataset, options, if (type == "Prior") priorFit else fit, base)
  })
  .bpcsCapabilityTable(jaspResults, dataset, options, position = 1, fit = fit,
                       nMissing = nMissing, predictive = predictive)

  .bpcsProcessOverviewPlot(jaspResults, dataset, options, fit, priorFit, position = 2, rawDataset = rawDataset)
  .bpcsTimeSeriesPlot(jaspResults, rawDataset, options, position = 3)
  .bpcsCapabilityPlot(jaspResults, options, fit, priorFit, position = 4)
  .bpcsCapabilityPlot(jaspResults, options, fit, priorFit, position = 5, base = "priorAndPosteriorInferencePriorDistribution")

  .bpcsIntervalTable(jaspResults, options, fit, position = 6)
  .bpcsParameterTable(jaspResults, options, fit, position = 7, predictive = predictive)

  .bpcsSequentialPointEstimatePlot(   jaspResults, dataset, options, fit, position = 8)
  .bpcsSequentialIntervalEstimatePlot(jaspResults, dataset, options, fit, position = 9)

  .bpcsPlotPredictive(jaspResults, dataset, options, fit,      position = 10, base = "priorAndPosteriorPredictivePlotsPosteriorPredictiveDistribution")
  .bpcsPlotPredictive(jaspResults, dataset, options, priorFit, position = 11, base = "priorAndPosteriorPredictivePlotsPriorPredictiveDistribution")

}

.bpcsPriorRequested <- function(options, posteriorReady) {
  (posteriorReady && options[["statisticsProcessOverview"]]) ||
    options[["priorAndPosteriorInferencePriorDistribution"]] ||
    (posteriorReady && options[["priorAndPosteriorInferencePosteriorDistribution"]] && options[["priorAndPosteriorInferencePosteriorDistributionShowPriorDistribution"]]) ||
    options[["priorAndPosteriorPredictivePlotsPriorPredictiveDistribution"]]
}

.bpcsSpecificationValue <- function(value, label) {
  if (trimws(as.character(value)) == "")
    return("")

  # Optional formula fields preserve their text so empty inputs remain unset.
  functions <- c("+", "-", "*", "/", "^", "%%", "%/%", "(", "abs", "sqrt", "exp", "log", "log10", "round", "signif")
  valid <- function(node) {
    if (is.numeric(node))
      return(TRUE)
    if (is.name(node))
      return(identical(node, as.name("pi")))
    is.call(node) && is.name(node[[1L]]) && as.character(node[[1L]]) %in% functions &&
      all(vapply(as.list(node)[-1L], valid, logical(1)))
  }
  result <- tryCatch({
    expression <- parse(text = as.character(value))
    if (length(expression) != 1L || !valid(expression[[1L]]))
      stop("Invalid numeric expression")
    eval(expression, envir = baseenv())
  }, error = function(e) NULL)

  if (!is.numeric(result) || is.complex(result) || length(result) != 1L || !is.finite(result))
    jaspBase::.quitAnalysis(gettextf("%s must be a finite numeric value or arithmetic expression.", label))

  result
}

.bpcsIsReady <- function(options) {
  hasData <- length(options[["measurement"]]) > 0L && options[["measurement"]] != ""
  hasData && .bpcsSpecificationsReady(options)
}

.bpcsSpecificationsReady <- function(options) {
  options[["capabilitySpecificationLowerLimit"]] != "" &&
    options[["capabilitySpecificationUpperLimit"]] != "" &&
    options[["capabilitySpecificationTargetValue"]] != ""
}

.bpcsStateDeps <- function(options, prior = FALSE, mcmc = options[["advancedEstimationMethod"]] == "mcmc") {
  c(
      # data
      "measurement",
      # specification
      "capabilitySpecificationTargetValue", "capabilitySpecificationLowerLimit", "capabilitySpecificationUpperLimit",
      # likelihood
      "dataDistribution", "advancedEstimationMethod",
      # prior
      "priorDistribution", "priorDistributionUnitInformationValue", "priorDistributionsCustomIndependentNormal", "priorDistributionsCustomIndependentStudentT",
      "priorDistributionsCustomSpecification", "priorDistributionsCustomDependentMeanMu", "priorDistributionsCustomDependentMeanKappa", "priorDistributionsCustomDependentSigmaSquaredAlpha", "priorDistributionsCustomDependentSigmaSquaredBeta",
      # MCMC settings
      if (mcmc) .bpcsMcmcDeps(),
      "setSeed", "seed",
      if (prior && options[["advancedEstimationMethod"]] == "integration") "advancedPriorSamples"
  )
}

.bpcsDefaultDeps <- function(options, prior = FALSE) {
  c(
      .bpcsStateDeps(options, prior = prior),
      # metrics
      paste0("statisticsMetrics", .bpcsAllMetrics())
  )
}

.bpcsMcmcDeps <- function() {
  c("advancedMcmcSettingsIterations", "advancedMcmcSettingsWarmup", "advancedMcmcSettingsChains",
    "advancedMcmcSettingsAdaptDelta", "advancedMcmcSettingsMaximumTreedepth", "advancedMcmcSettingsThin")
}

.bpcsPredictiveDeps <- function(options) {
  bases <- c("priorAndPosteriorPredictivePlotsPosteriorPredictiveDistribution",
             "priorAndPosteriorPredictivePlotsPriorPredictiveDistribution")
  c(bases, if (any(vapply(bases, function(base) options[[base]], logical(1)))) .bpcsMcmcDeps(),
    if (options[[bases[2L]]]) .bpcsStateDeps(options, prior = TRUE))
}

.bpcsAllMetrics <- function() {
  # casing must match the metric names qc uses, it errors on CpU / CpL
  c("Cp", "Cpu", "Cpl", "Cpk", "Cpc", "Cpm", "PPM")
}

.bpcsDistributionFromOptions <- function(options) {
  switch(
    options[["dataDistribution"]],
    "normal" = "normal",
    "studentT" = "t",
    stop(gettextf("Unknown selection for Data distribution: %s.", options[["dataDistribution"]]), call. = FALSE)
  )
}

# Share model settings across posterior, prior, sequential, and predictive fits.
.bpcsFit <- function(x, options, prior = .bpcsPriorHelper(options), samplePriors = FALSE,
                     method = options[["advancedEstimationMethod"]]) {
  jaspBase::.setSeedJASP(options)
  priorMcSamples <- qc::qc.get_option("prior_mc_samples")
  on.exit(qc::qc.options(prior_mc_samples = priorMcSamples), add = TRUE)
  qc::qc.options(prior_mc_samples = options[["advancedPriorSamples"]])

  qc::bpc(
    x,
    distribution  = .bpcsDistributionFromOptions(options),
    method        = method,
    target        = options[["capabilitySpecificationTargetValue"]],
    LSL           = options[["capabilitySpecificationLowerLimit"]],
    USL           = options[["capabilitySpecificationUpperLimit"]],
    prior         = prior,
    chains        = options[["advancedMcmcSettingsChains"]],
    warmup        = options[["advancedMcmcSettingsWarmup"]],
    iter          = options[["advancedMcmcSettingsIterations"]] + options[["advancedMcmcSettingsWarmup"]],
    thin          = options[["advancedMcmcSettingsThin"]],
    control       = qc::set_control(adapt_delta = options[["advancedMcmcSettingsAdaptDelta"]], max_treedepth = options[["advancedMcmcSettingsMaximumTreedepth"]]),
    silent        = TRUE,
    seed          = jaspBase::.getSeedJASP(options),
    sample_priors = samplePriors
  )
}

# The part of a qc fit or summary that the plots and interval queries need. qc stores the integration
# results several times: next to the metrics and, within the metrics, also in their distributions.
.bpcsCompactMetrics <- function(fit) {
  metrics <- fit$metrics
  if (!is.null(attr(metrics, "distributions")))
    attr(metrics, "results") <- NULL
  metrics
}

# Plot recipes are stored in the state, so they only get the options their plot needs.
.bpcsOptionsStartingWith <- function(options, prefixes) {
  options[Reduce(`|`, lapply(prefixes, startsWith, x = names(options)))]
}

.bpcsPlotLayoutDeps <- function(base, hasPrior = TRUE, hasEstimate = TRUE, hasCi = TRUE, hasInterval = FALSE) {
  c(
    base,
    if (hasEstimate) .bpcsPlotLayoutEstimateDeps(base),
    if (hasCi)       .bpcsPlotLayoutCiDeps(base),
    if (hasInterval) .bpcsPlotLayoutIntervalDeps(base),
    if (hasPrior)    .bpcsPlotLayoutPriorDeps(base)
  )
}

.bpcsPlotLayoutEstimateDeps <- function(base) { paste0(base, c("PointEstimate", "PointEstimateType")) }
.bpcsPlotLayoutCiDeps       <- function(base) { paste0(base, c("Ci", "CiType", "CiMass", "CiLower", "CiUpper")) }
.bpcsPlotLayoutIntervalDeps <- function(base) {
  paste0(base, c("IntervalLower", "IntervalUpper", "PpmLower", "PpmUpper"))
}
.bpcsPlotLayoutAxesDeps     <- function(base) { paste0(base, c("Layout", "Axes", "CustomAxesXMin", "CustomAxesXMax", "CustomAxesYMin", "CustomAxesYMax")) }
.bpcsPlotLayoutPriorDeps    <- function(base) { paste0(base, "ShowPriorDistribution") }

.bpcsProcessCriteriaDeps <- function() {
  "processCriteria"
}

.bpcsOverviewOptionDeps <- function() {
  c("statisticsProcessOverview", "statisticsProcessOverviewCapabilityMetric", "statisticsProcessOverviewThreshold", "statisticsProcessOverviewSensitivityAnalysisPrior",
    .bpcsBinningDeps("statisticsProcessOverview"))
}

.bpcsBinningDeps <- function(base) {
  paste0(base, c("SequentialUpdates", "SequentialUpdatesBinsValue", "SequentialUpdatesObservationsPerBinValue"))
}

.bpcsScalarOption <- function(value, type = c("numeric", "character")) {
  type <- match.arg(type)
  if (length(value) != 1L)
    return(if (type == "numeric") NA_real_ else NA_character_)
  if (type == "numeric") suppressWarnings(as.numeric(value)) else as.character(value)
}

.bpcsProcessCriteria <- function(options, metric = "Cpk") {
  regions <- options[["processCriteria"]]
  if (!is.list(regions) || length(regions) < 2L)
    stop(gettext("Specify at least two regions under Process Criteria."), call. = FALSE)

  n <- length(regions)
  labels <- vapply(regions, function(region) .bpcsScalarOption(region[["classification"]], "character"), character(1))
  if (anyNA(labels) || any(!nzchar(trimws(labels))))
    stop(gettext("Each region in Process Criteria needs a Classification."), call. = FALSE)

  ppm <- metric == "PPM"
  field <- if (ppm) "ppmBound" else "rightBound"
  values <- vapply(head(regions, -1L), function(region) .bpcsScalarOption(region[[field]]), numeric(1))
  keys <- as.character(seq_len(n))
  if (ppm) {
    if (any(!is.finite(values) | values < 0 | values > 1e6) || any(diff(values) >= 0))
      stop(gettext("PPM bounds in Process Criteria must decrease from top to bottom and be between 0 and 1,000,000."), call. = FALSE)
    values <- rev(values)
    keys <- rev(keys)
    labels <- rev(labels)
  } else {
    if (any(!is.finite(values)))
      stop(gettext("Upper index bounds in Process Criteria must be numeric."), call. = FALSE)
    if (any(diff(values) <= 0))
      stop(gettext("Each upper index bound in Process Criteria must be larger than the previous one."), call. = FALSE)
  }

  list(lower = c(if (ppm) 0 else -Inf, values), upper = c(values, if (ppm) 1e6 else Inf),
       keys = keys, labels = labels, values = values, lowerIsBetter = ppm)
}

.bpcsSelectedProcessCriteria <- function(options, metrics) {
  list(index = if (any(metrics != "PPM")) .bpcsProcessCriteria(options),
       ppm = if ("PPM" %in% metrics) .bpcsProcessCriteria(options, "PPM"))
}

.bpcsPriorComponentByName <- function(options, name) {
  listName <- switch(
    .bpcsDistributionFromOptions(options),
    "normal" = "priorDistributionsCustomIndependentNormal",
    "t"      = "priorDistributionsCustomIndependentStudentT"
  )
  for (comp in options[[listName]]) {
    if (identical(comp[["parameter"]], name))
      return(comp)
  }
  parameterLabel <- switch(name, mean = gettext("Mean"), sigma = gettext("Sigma"), df = "df - 2")
  stop(gettextf("No prior distribution is specified for %s under Prior Distributions (Custom).", parameterLabel), call. = FALSE)
}

.bpcsPriorFromComponent <- function(optionsPrior, paramName) {
  if (optionsPrior[["distribution"]] == "jeffreys")
    return(paste0("Jeffreys_", paramName))

  arguments <- list()

  arguments[["distribution"]] <- switch(
    optionsPrior[["distribution"]],
    "gammaAB" = "gamma",
    "gammaK0" = "gamma",
    optionsPrior[["distribution"]]
  )

  arguments[["parameters"]] <- switch(
    optionsPrior[["distribution"]],
    "normal"      = list("mean" = optionsPrior[["mu"]], "sd" = optionsPrior[["sigma"]]),
    "t"           = list("location" = optionsPrior[["mu"]], "scale" = optionsPrior[["sigma"]], "df" = optionsPrior[["nu"]]),
    "cauchy"      = list("location" = optionsPrior[["x0"]], "scale" = optionsPrior[["theta"]]),
    "gammaAB"     = list("shape" = optionsPrior[["alpha"]], "rate" = optionsPrior[["beta"]]),
    "gammaK0"     = list("shape" = optionsPrior[["k"]], "rate" = 1/optionsPrior[["theta"]]),
    "invgamma"    = list("shape" = optionsPrior[["alpha"]], "scale" = optionsPrior[["beta"]]),
    "lognormal"   = list("meanlog" = optionsPrior[["mu"]], "sdlog" = optionsPrior[["sigma"]]),
    "beta"        = list("alpha" = optionsPrior[["alpha"]], "beta" = optionsPrior[["beta"]]),
    "uniform"     = list("a" = optionsPrior[["a"]], "b" = optionsPrior[["b"]]),
    "exponential" = list("rate" = optionsPrior[["lambda"]]),
    "spike"       = list("location" = optionsPrior[["x0"]])
  )

  if (!arguments[["distribution"]] %in% c("spike", "uniform")) {
    arguments[["truncation"]] <- list(
      lower   = optionsPrior[["truncationLower"]],
      upper   = optionsPrior[["truncationUpper"]]
    )
  }

  return(do.call(BayesTools::prior, arguments))
}

.bpcsPriorHelper <- function(options) {
  if (options[["priorDistribution"]] == "default")
    return("DCSI")
  if (options[["priorDistribution"]] == "unitInformation")
    return(qc::prior_unit_information(n0 = options[["priorDistributionUnitInformationValue"]]))
  if (options[["priorDistribution"]] == "jeffreys")
    return("Jeffreys")
  if (options[["priorDistributionsCustomSpecification"]] == "dependent")
    return(qc::prior_conjugate(
      mu0    = options[["priorDistributionsCustomDependentMeanMu"]],
      k0     = options[["priorDistributionsCustomDependentMeanKappa"]],
      alpha0 = options[["priorDistributionsCustomDependentSigmaSquaredAlpha"]],
      beta0  = options[["priorDistributionsCustomDependentSigmaSquaredBeta"]]
    ))

  args <- list(
    mu    = .bpcsPriorFromComponent(.bpcsPriorComponentByName(options, "mean"), "mu"),
    sigma = .bpcsPriorFromComponent(.bpcsPriorComponentByName(options, "sigma"), "sigma")
  )
  if (options[["dataDistribution"]] == "studentT")
    args$nu <- .bpcsPriorFromComponent(.bpcsPriorComponentByName(options, "df"), "df")

  do.call(qc::prior_independent, args)
}

# Tables ----
.bpcsCapabilityTable <- function(jaspResults, dataset, options, position, fit, nMissing, predictive) {

  # Check if we already have the results cached
  if (!is.null(jaspResults[["bpcsCapabilityTable"]])) {
    if (!.bpcsIsReady(options))
      return(NULL)
    return(fit)
  }

  table <- .bpcsCapabilityTableMeta(jaspResults, options, position = position)
  if (nMissing > 0L)
    table$addFootnote(sprintf(ngettext(nMissing,
      "%d observation with a missing measurement was excluded.",
      "%d observations with missing measurements were excluded."), nMissing))
  if (!is.null(fit$error)) {
    table$setError(gettextf("The process capability model could not be fitted: %s", fit$error))
    return(fit)
  }
  for (i in seq_along(predictive)) {
    if (isTRUE(predictive[[i]]$fallback))
      table$addFootnote(if (i == 1L)
        gettext("Posterior predictive sampling switched to MCMC because predictive sampling was unavailable for the numerical integration fit.") else
        gettext("Prior predictive sampling switched to MCMC because predictive sampling was unavailable for the numerical integration fit."))
  }
  if (!.bpcsIsReady(options)) {

    if (options[["capabilitySpecificationLowerLimit"]] == "" || options[["capabilitySpecificationUpperLimit"]] == "" || options[["capabilitySpecificationTargetValue"]] == "")
      table$addFootnote(gettext(
        "Please specify Lower limit, Target value, and Upper limit under Capability Specification to compute the capability metrics."
      ))
    else
      table$addFootnote(gettext("Assign a measurement variable to compute posterior results."))

    return(NULL)
  }

  resultsObject <- fit

  .bpcsCapabilityTableFill(table, resultsObject, options)
  return(resultsObject)

}

# Returns list(rawfit, summaryObject), assembled from the dependency-controlled fit and summary
# states on every call. For prior = TRUE an unavailable prior gives list(error = <message>) instead,
# so the posterior outputs keep working and the prior-only outputs can explain why they are empty.
.bpcsSamplePosteriorOrPrior <- function(jaspResults, dataset, options, prior = FALSE) {

  base <- if (prior) "bpcsPriors" else "bpcs"
  x <- if (!is.null(dataset) && ncol(dataset) > 0L) dataset[[1L]] else NULL
  if (prior && options[["priorDistribution"]] == "unitInformation" && (length(x) < 2L || any(!is.finite(x))))
    return(list(error = gettext("The unit information prior requires at least two finite measurements. Assign a measurement variable or choose a fully specified proper prior.")))
  if (prior && options[["priorDistribution"]] != "unitInformation") x <- NULL

  sample <- function() {
    rawfit <- jaspResults[[paste0(base, "State")]] %setOrRetrieve% (
      .bpcsFit(x, options, samplePriors = prior) |>
        createJaspState(jaspDeps(.bpcsStateDeps(options, prior = prior)))
    )

    summaryObject <- jaspResults[[paste0(base, "SummaryState")]] %setOrRetrieve% (
      summary(
        rawfit, ci.level = options[["statisticsCredibleInterval"]]
      ) |>
        createJaspState(jaspDeps(
            options = c(.bpcsStateDeps(options, prior = prior), "statisticsCredibleInterval")
        ))
    )

    list(
      rawfit           = rawfit,
      summaryObject    = summaryObject
    )
  }

  if (!prior)
    return(sample())

  tryCatch(sample(), error = function(e) {
    list(error = gettextf("The selected Prior distribution could not be computed: %s", conditionMessage(e)))
  })
}

.bpcsPriorIsUsable <- function(priorFit) {
  !is.null(priorFit) && is.null(priorFit[["error"]])
}

.bpcsCapabilityTableMeta <- function(jaspResults, options, position) {

  table <- createJaspTable(title = gettext("Capability Table"), position = position)
  table$addColumnInfo(name = "metric",  title = gettext("Measure"), type = "string")
  table$addColumnInfo(name = "mean",    title = gettext("Mean"),    type = "number")
  table$addColumnInfo(name = "median",  title = gettext("Median"),  type = "number")
  table$addColumnInfo(name = "sd",      title = gettext("Std"),     type = "number")

  overtitle <- gettextf("%s%% Credible Interval", 100 * options[["statisticsCredibleInterval"]])
  table$addColumnInfo(name = "lower", title = gettext("Lower"), type = "number", overtitle = overtitle)
  table$addColumnInfo(name = "upper", title = gettext("Upper"), type = "number", overtitle = overtitle)

  table$dependOn(c(.bpcsDefaultDeps(options), "statisticsCredibleInterval",
    .bpcsPredictiveDeps(options)))

  jaspResults[["bpcsCapabilityTable"]] <- table
  return(table)

}

.bpcsGetSelectedMetrics <- function(options) {
  allMetrics <- .bpcsAllMetrics()
  allMetrics[vapply(paste0("statisticsMetrics", allMetrics), function(key) options[[key]], logical(1))]
}

.bpcsGetCustomAxisLimits <- function(options, base) {
  keys <- c(paste0(base, "CustomAxesX", c("Min", "Max")), paste0(base, "CustomAxesY", c("Min", "Max")))
  values <- lapply(keys, function(k) options[[k]])
  names(values) <- c("xmin", "xmax", "ymin", "ymax")
  values
}
# end utils

.bpcsCapabilityTableFill <- function(table, resultsObject, options) {

  df <- as.data.frame(resultsObject[["summaryObject"]][["summary"]])

  # Filter metrics based on user selection
  selectedMetrics <- .bpcsGetSelectedMetrics(options)

  df <- df[df$metric %in% selectedMetrics, , drop = FALSE]

  if (length(selectedMetrics) == 0L)
    table$addFootnote(gettext("Select at least one capability metric under Statistics > Metrics."))

  table$setData(df)
  diagnostics <- resultsObject$summaryObject$divergence_diagnostics
  if (!is.null(diagnostics)) {
    for (i in seq_len(nrow(diagnostics))) {
      metric <- diagnostics$metric[i]
      if (!metric %in% selectedMetrics) next
      if (diagnostics$mean_divergent[i])
        table$addFootnote(gettextf("%s: the posterior mean is infinite under the selected prior.", metric))
      if (diagnostics$sd_divergent[i])
        table$addFootnote(gettextf("%s: the posterior standard deviation is infinite under the selected prior.", metric))
    }
  }

}

.bpcsParameterSummary <- function(rawfit, ciMass) {
  isT <- rawfit$distribution == "t"
  estimated <- c(rawfit$stan_priors$estimate_mu, rawfit$stan_priors$estimate_sigma,
                 if (isT) rawfit$stan_priors$estimate_nu) == 1L
  pars <- c("mu", if (isT) "scale" else "sigma", if (isT) "nu")
  draws <- rstan::extract(rawfit$stanfit, pars = pars, permuted = FALSE, inc_warmup = FALSE)
  if (isT) {
    draws[, , "scale"] <- draws[, , "scale"] * sqrt(draws[, , "nu"] / (draws[, , "nu"] - 2))
    dimnames(draws)[[3L]][2L] <- "sigma"
    if (!estimated[2L]) draws[, , "sigma"] <- rawfit$stan_priors$fixed_sigma[1L]
  }
  alpha <- (1 - ciMass) / 2
  sm <- rstan::monitor(draws, warmup = 0, probs = c(alpha, 0.5, 1 - alpha), print = FALSE)
  data <- as.data.frame(sm[, c(1L, 3L, 5L, 4L, 6L, 2L, 7L, 8L), drop = FALSE])
  names(data) <- c("mean", "sd", "median", "lower", "upper", "mcse", "ess", "rhat")
  data[!estimated, c("mcse", "ess", "rhat")] <- NA_real_
  data$parameter <- c(gettext("Mean (\u03bc)"), gettext("SD (\u03c3)"), if (isT) gettext("df (\u03bd)"))
  list(data = data, fixed = !estimated)
}

.bpcsParameterTable <- function(jaspResults, options, fit, position, predictive) {
  if (!options[["statisticsParameterEstimates"]] ||
      !is.null(jaspResults[["parameterEstimates"]])) return()
  table <- createJaspTable(title = gettext("Parameter estimates"), position = position)
  table$dependOn(c(.bpcsStateDeps(options), .bpcsPredictiveDeps(options), "statisticsParameterEstimates", "statisticsCredibleInterval"))
  jaspResults[["parameterEstimates"]] <- table
  table$addColumnInfo(name = "parameter", title = gettext("Parameter"), type = "string")
  table$addColumnInfo(name = "source", title = gettext("Distribution"), type = "string")
  columns <- c(mean = gettext("Mean"), median = gettext("Median"), sd = gettext("SD"),
               lower = gettext("Lower"), upper = gettext("Upper"), mcse = gettext("MCSE"),
               ess = gettext("Effective sample size"), rhat = gettext("R-hat"))
  for (name in names(columns))
    table$addColumnInfo(name = name, title = columns[[name]], type = "number",
      overtitle = if (name %in% c("lower", "upper")) gettextf("%s%% CI", 100 * options[["statisticsCredibleInterval"]]) else "")
  if (!is.null(fit$error)) return(table$setError(fit$error))
  if (is.null(fit) && all(vapply(predictive, function(x) is.null(x$mcmcFit), logical(1)))) return()
  tryCatch({
    fits <- list()
    if (!is.null(fit) && fit$rawfit$method == "mcmc") fits[[gettext("Posterior")]] <- fit$rawfit
    labels <- c(gettext("Posterior predictive MCMC fit"), gettext("Prior predictive MCMC fit"))
    for (i in seq_along(predictive))
      if (!is.null(predictive[[i]]$mcmcFit)) fits[[labels[i]]] <- predictive[[i]]$mcmcFit
    if (length(fits) == 0L) {
      table$addFootnote(gettext("No MCMC fit was required. Parameter estimates and sampler diagnostics are available for MCMC fits only."))
      return()
    }
    rows <- lapply(names(fits), function(label) {
      result <- .bpcsParameterSummary(fits[[label]], options[["statisticsCredibleInterval"]])
      result$data$source <- label
      if (any(result$fixed))
        table$addFootnote(gettext("Parameters fixed by a point prior have no sampling diagnostics."))
      sampler <- do.call(rbind, rstan::get_sampler_params(fits[[label]]$stanfit, inc_warmup = FALSE))
      table$addFootnote(gettextf("%1$s: %2$d post-warmup transitions were divergent; %3$d reached the maximum treedepth (%4$d).",
        label, sum(sampler[, "divergent__"]), sum(sampler[, "treedepth__"] >= options[["advancedMcmcSettingsMaximumTreedepth"]]),
        options[["advancedMcmcSettingsMaximumTreedepth"]]))
      result$data
    })
    table$setData(do.call(rbind, rows))
    table$addFootnote(gettext("MCSE is the Monte Carlo standard error of the mean. Effective sample size and R-hat are computed by Stan using post-warmup draws."))
  }, error = function(e) table$setError(gettextf("Parameter estimates could not be computed: %s", conditionMessage(e))))
}

.bpcsIntervalTable <- function(jaspResults, options, fit, position) {

  if (!options[["statisticsIntervalTable"]] || !is.null(jaspResults[["bpcsIntervalTable"]]))
    return()

  selectedMetrics <- .bpcsGetSelectedMetrics(options)
  criteria <- tryCatch(.bpcsSelectedProcessCriteria(options, selectedMetrics), error = function(e) e)
  table <- .bpcsIntervalTableMeta(jaspResults, options, position, criteria)
  if (inherits(criteria, "error")) {
    table$setError(gettextf("Invalid Process Criteria: %s", conditionMessage(criteria)))
    return()
  }

  if (!is.null(fit$error)) return(table$setError(fit$error))
  if (!.bpcsIsReady(options) || is.null(fit) || !length(selectedMetrics))
    return()

  tryCatch({
    rows <- lapply(selectedMetrics, function(metric) {
      ppm <- metric == "PPM"
      bounds <- if (ppm) criteria$ppm else criteria$index
      probabilities <- .bpcsCriteriaProbabilities(fit$rawfit$metrics, metric, bounds, forTable = TRUE)
      if (ppm) probabilities <- rev(probabilities)
      stats::setNames(c(list(metric), as.list(probabilities)),
                      c("metric", paste0("interval", seq_along(probabilities))))
    })
    table$setData(do.call(rbind, lapply(rows, as.data.frame)))

  }, error = function(e) {

    table$setError(gettextf("Unexpected error in Interval table: %s", e$message))

  })

  return()
}

.bpcsIntervalTableMeta <- function(jaspResults, options, position, criteria) {

  table <- createJaspTable(title = gettext("Interval Table"), position = position)
  table$dependOn(c("statisticsIntervalTable", .bpcsDefaultDeps(options), .bpcsProcessCriteriaDeps()))
  jaspResults[["bpcsIntervalTable"]] <- table

  table$addColumnInfo(name = "metric", title = gettext("Capability\nMeasure"), type = "string")

  if (inherits(criteria, "error"))
    return(table)

  index <- criteria$index
  ppm <- criteria$ppm
  bounds <- if (is.null(index)) ppm else index
  if (is.null(bounds)) return(table)

  intervalLabels <- function(criteria) {
    if (criteria$lowerIsBetter) {
      left <- c("[", rep("(", length(criteria$values)))
      right <- rep("]", length(left))
      fmt <- .bpcsFormatPpm
    } else {
      left <- c("(", rep("[", length(criteria$values)))
      right <- rep(")", length(left))
      fmt <- function(x) formatC(x, digits = 3, format = "f", drop0trailing = TRUE)
    }
    paste0(left, fmt(criteria$lower), ", ", fmt(criteria$upper), right)
  }
  labels <- if (is.null(index)) rev(ppm$labels) else index$labels
  intervals <- if (is.null(index)) rev(intervalLabels(ppm)) else intervalLabels(index)
  for (i in seq_along(labels)) {
    title <- if (!is.null(index) && !is.null(ppm)) labels[i] else paste(labels[i], intervals[i])
    table$addColumnInfo(name = paste0("interval", i), title = title, type = "number")
  }
  if (!is.null(index) && !is.null(ppm)) {
    table$addFootnote(gettextf("Capability-index intervals: %s", paste(intervals, collapse = ", ")))
    table$addFootnote(gettextf("PPM intervals: %s", paste(rev(intervalLabels(ppm)), collapse = ", ")))
  }

  return(table)
}


# Plots ----
.bpcsProcessOverviewPlot <- function(jaspResults, dataset, options, fit, priorFit, position, rawDataset) {

  base <- "statisticsProcessOverview"
  if (!options[[base]] || !is.null(jaspResults[[base]]))
    return()

  plot <- createJaspPlot(
    title = gettext("Process Overview"), width = 1200, height = 800,
    position = position,
    dependencies = jaspDeps(c(
      .bpcsOverviewOptionDeps(), .bpcsStateDeps(options, prior = TRUE), .bpcsProcessCriteriaDeps()
    ))
  )
  jaspResults[[base]] <- plot

  if (!is.null(fit$error)) return(plot$setError(fit$error))
  if (!.bpcsIsReady(options) || is.null(fit) || jaspResults$getError())
    return()

  tryCatch({
    metric <- options[["statisticsProcessOverviewCapabilityMetric"]]
    criteria <- .bpcsProcessCriteria(options, metric)
    data <- .bpcsOverviewData(jaspResults, dataset, options, fit, criteria, metric)
    plot$plotObject <- jaspGraphs::createJaspPlotRecipe(
      .bpcsMakeProcessOverviewPlot,
      .bpcsOverviewPlotArgs(rawDataset, options, fit, priorFit, data, criteria)
    )
  }, error = function(e) {
    plot$setError(gettextf("Unexpected error in Process overview: %s", e$message))
  })
}

# Cache the linear indices together and compute PPM queries only when requested.
# A label change keeps the cached numeric results when the thresholds are unchanged.
.bpcsOverviewData <- function(jaspResults, dataset, options, fit, criteria, metric) {
  suffix <- if (criteria$lowerIsBetter) "Ppm" else ""
  metrics <- if (criteria$lowerIsBetter) metric else setdiff(.bpcsAllMetrics(), "PPM")
  sequential <- .bpcsCachedForBoundaries(
    jaspResults, paste0("statisticsProcessOverviewSequentialData", suffix), criteria$values,
    deps    = c(.bpcsBinningDeps("statisticsProcessOverview"), .bpcsStateDeps(options)),
    compute = function() .bpcsComputeOverviewSequentialData(jaspResults, dataset, options, fit, criteria, metrics)
  )
  reference <- .bpcsCachedForBoundaries(
    jaspResults, paste0("statisticsProcessOverviewReferenceData", suffix), criteria$values,
    deps    = c("statisticsProcessOverviewSensitivityAnalysisPrior", .bpcsStateDeps(options)),
    compute = function() .bpcsComputeOverviewReferenceData(dataset, options, fit, criteria, metrics)
  )
  list(sequential = sequential, sensitivity = reference)
}

# State that survives option changes (via deps) and is additionally recomputed when the region
# boundaries it was computed for differ from the current ones.
.bpcsCachedForBoundaries <- function(jaspResults, key, boundaries, deps, compute) {
  state <- jaspResults[[key]]
  if (!is.null(state) && identical(unname(state$object[["boundaries"]]), unname(boundaries)))
    return(state$object)

  result <- compute()
  result[["boundaries"]] <- boundaries
  if (is.null(state))
    jaspResults[[key]] <- createJaspState(result, jaspDeps(deps))
  else
    state$object <- result
  result
}

.bpcsOverviewThresholdIndex <- function(options, criteria) {
  threshold <- .bpcsScalarOption(options[["statisticsProcessOverviewThreshold"]])
  indexValues <- vapply(head(options[["processCriteria"]], -1L), function(region) .bpcsScalarOption(region[["rightBound"]]), numeric(1))
  index <- if (is.finite(threshold)) which(indexValues == threshold) else integer()
  if (!length(index) && is.finite(threshold))
    index <- which(abs(indexValues - threshold) <= 1e-9 * max(1, abs(threshold)))
  if (length(index) != 1L)
    stop(gettext("Select a threshold from the Process Criteria bounds."), call. = FALSE)
  if (criteria$lowerIsBetter) length(criteria$values) + 1L - index else index
}

.bpcsOverviewRegionColors <- function(criteria) {
  colors <- qc::default_region_colors()
  if (length(criteria$labels) > length(colors))
    colors <- grDevices::hcl.colors(length(criteria$labels), palette = "Set 2")
  else
    colors <- colors[seq_len(length(criteria$labels))]

  colors <- stats::setNames(colors, as.character(seq_along(colors)))
  colors[criteria$keys]
}

# ggplot2 orders legends without an explicit order by a hash that differs between R sessions, so
# the prior/posterior legend gets a fixed place. Only linetype: jaspBase replaces the colour and fill
# guides when it renders the plot.
.bpcsLegendOrder <- function() {
  ggplot2::guides(linetype = ggplot2::guide_legend(order = 1))
}

.bpcsLabelProcessCriteria <- function(plot, criteria) {
  fillScale <- plot$scales$get_scales("fill")
  fillScale$labels <- stats::setNames(criteria$labels, criteria$keys)
  plot
}

# Cumulative-fit checkpoints: each one refits the model on the first k observations.
.bpcsSequentialSampleSizes <- function(n, options, base) {
  if (n < 3L)
    stop(gettext("Sequential updates require at least 3 observations."), call. = FALSE)

  n <- as.integer(n)
  mode <- options[[paste0(base, "SequentialUpdates")]]
  if (identical(mode, "perObservation"))
    return(seq.int(3L, n))

  if (identical(mode, "observationsPerBin")) {
    size <- options[[paste0(base, "SequentialUpdatesObservationsPerBinValue")]]
    return(unique(c(seq.int(3L, n, by = size), n)))
  }

  if (identical(mode, "bins")) {
    bins <- min(options[[paste0(base, "SequentialUpdatesBinsValue")]], n - 2L)
    if (bins == 1L)
      return(n)
    return(unique(as.integer(round(seq(3, n, length.out = bins)))))
  }

  stop(gettext("Unknown selection for Sequential updates."), call. = FALSE)
}

.bpcsPriorLabel <- function(prior) {
  if (inherits(prior, "PriorUnitInformation"))
    return(gettextf("Unit information prior (Units of information = %s)", prior$n0))
  if (is.character(prior) && length(prior) == 1L) {
    return(switch(prior,
      unit_information = gettext("Unit information prior"),
      Jeffreys         = gettext("Jeffreys prior"),
      DCSI             = gettext("DCSI prior"),
      prior
    ))
  }
  gettext("Custom prior")
}

.bpcsCriteriaProbabilities <- function(metrics, metric, criteria, forTable = FALSE) {
  breaks <- c(-Inf, criteria$values, Inf)
  qc::extract_interval_probabilities(metrics, breaks, metric,
    right = !forTable || criteria$lowerIsBetter)[[metric]]
}

.bpcsThresholdProbabilities <- function(fittedMetrics, metric, criteria) {
  probabilities <- .bpcsCriteriaProbabilities(fittedMetrics, metric, criteria)
  if (any(!is.finite(probabilities) | probabilities < -1e-8 | probabilities > 1 + 1e-8))
    stop(gettext("The posterior probabilities are invalid."), call. = FALSE)
  if (criteria$lowerIsBetter) head(cumsum(probabilities), -1L) else rev(cumsum(rev(probabilities[-1L])))
}

.bpcsComputeOverviewSequentialData <- function(jaspResults, dataset, options, fit, criteria, metrics) {

  sampleSizes <- .bpcsSequentialSampleSizes(nrow(dataset), options, "statisticsProcessOverview")
  probabilities <- stats::setNames(lapply(metrics, function(.) {
    matrix(NA_real_, nrow = length(sampleSizes), ncol = length(criteria$values))
  }), metrics)
  failed <- logical(length(sampleSizes))
  firstError <- NULL
  jaspBase::startProgressbar(length(sampleSizes), label = gettext("Running process overview"))
  for (i in seq_along(sampleSizes)) {
    # fitting and extracting the probabilities form one checkpoint, it is only stored if both succeed
    checkpoint <- tryCatch(
      {
        prefix <- .bpcsPrefixMetrics(jaspResults, dataset, options, fit, sampleSizes[i])
        if (inherits(prefix, "error")) stop(prefix)
        lapply(metrics, function(metric) .bpcsThresholdProbabilities(prefix, metric, criteria))
      },
      error = function(e) e
    )

    if (inherits(checkpoint, "error")) {
      failed[i] <- TRUE
      if (is.null(firstError))
        firstError <- list(n = sampleSizes[i], message = .bpcsShortErrorMessage(checkpoint))
    } else {
      for (j in seq_along(metrics)) probabilities[[j]][i, ] <- checkpoint[[j]]
    }
    jaspBase::progressbarTick()
  }

  list(
    sampleSizes   = sampleSizes,
    probabilities = probabilities,
    failed        = failed,
    firstError    = firstError
  )
}

# First line of an error message, shortened so it fits in a plot caption.
.bpcsShortErrorMessage <- function(e, maxChars = 150L) {
  lines   <- trimws(strsplit(conditionMessage(e), "\n", fixed = TRUE)[[1L]])
  message <- lines[nzchar(lines)][1L]
  if (is.na(message))
    return(gettext("unknown error"))
  if (nchar(message) > maxChars)
    message <- paste0(substr(message, 1L, maxChars - 3L), "...")
  message
}

# Which sequential update failed first and why, wrapped for a plot caption. Empty without failures.
.bpcsFirstFailureText <- function(firstError, width = 60L) {
  if (is.null(firstError))
    return(character())
  text <- gettextf("First failure at %1$d observations: %2$s", as.integer(firstError$n), firstError$message)
  paste(strwrap(text, width = width), collapse = "\n")
}

.bpcsComputeOverviewReferenceData <- function(dataset, options, fit, criteria, metrics) {

  activePrior    <- .bpcsPriorHelper(options)
  referencePrior <- options[["statisticsProcessOverviewSensitivityAnalysisPrior"]]
  activeLabel    <- gettextf("%s (active)", .bpcsPriorLabel(activePrior))
  referenceLabel <- .bpcsPriorLabel(referencePrior)

  entries <- stats::setNames(list(fit$rawfit), activeLabel)
  unavailable <- character()

  if (identical(referencePrior, activePrior)) {
    entries[[referenceLabel]] <- fit$rawfit
  } else {
    referenceFit <- tryCatch(.bpcsFit(dataset[[1L]], options, prior = referencePrior), error = function(e) e)
    if (inherits(referenceFit, "error")) {
      unavailable <- gettextf("The Sensitivity analysis prior (%1$s) could not be fitted: %2$s", referenceLabel, conditionMessage(referenceFit))
    } else {
      entries[[referenceLabel]] <- referenceFit
    }
  }

  probabilities <- stats::setNames(vector("list", length(metrics)), metrics)
  densities <- atoms <- list()
  for (label in names(entries)) {
    result <- tryCatch({
      density <- if (criteria$lowerIsBetter) qc::extract_ppm_log_density(entries[[label]]$metrics, floor = .bpcsPpmFloor) else
        list(data = qc::extract_density_data(entries[[label]], what = metrics))
      list(probabilities = lapply(metrics, function(metric) .bpcsThresholdProbabilities(entries[[label]]$metrics, metric, criteria)),
           density = density$data, atoms = density$atoms)
    }, error = function(e) e)

    if (inherits(result, "error")) {
      if (identical(label, activeLabel))
        stop(result)
      unavailable <- c(unavailable, gettextf("Results for Sensitivity analysis prior (%1$s) could not be computed: %2$s", label, conditionMessage(result)))
      next
    }

    for (j in seq_along(metrics))
      probabilities[[j]] <- cbind(probabilities[[j]],
        matrix(result$probabilities[[j]], ncol = 1L, dimnames = list(NULL, label)))

    density <- as.data.frame(result$density)
    density$prior <- label
    densities[[label]] <- density
    if (!is.null(result$atoms) && nrow(result$atoms)) {
      result$atoms$source <- label
      atoms[[label]] <- result$atoms
    }
  }

  list(
    probabilities = probabilities,
    densities     = do.call(rbind, unname(densities)),
    atoms         = do.call(rbind, unname(atoms)),
    unavailable   = paste(unavailable, collapse = "\n")
  )
}

.bpcsUnavailablePanel <- function(title, message) {
  ggplot2::ggplot() +
    ggplot2::annotate("text", x = 0, y = 0, label = message, size = 5) +
    ggplot2::labs(title = title) +
    ggplot2::theme_void() +
    ggplot2::theme(plot.title = ggplot2::element_text(size = 18))
}

# The results of the selected metric and threshold, which is all that the overview plot shows.
.bpcsOverviewPlotArgs <- function(dataset, options, fit, priorFit, data, criteria) {

  metric         <- options[["statisticsProcessOverviewCapabilityMetric"]]
  thresholdIndex <- .bpcsOverviewThresholdIndex(options, criteria)

  sequential <- data$sequential[c("sampleSizes", "failed", "firstError")]
  sequential$probability <- data$sequential$probabilities[[metric]][, thresholdIndex]

  densities   <- data$sensitivity$densities
  sensitivity <- list(
    probabilities = data$sensitivity$probabilities[[metric]][thresholdIndex, ],
    priorLabels   = colnames(data$sensitivity$probabilities[[metric]]),
    density       = if (metric == "PPM") densities else densities[densities$metric == metric, , drop = FALSE],
    atoms         = data$sensitivity$atoms,
    unavailable   = data$sensitivity$unavailable
  )

  priorDensity     <- NULL
  priorProbability <- NA_real_
  if (.bpcsPriorIsUsable(priorFit)) {
    if (metric != "PPM") {
      priorDensity <- qc::extract_density_data(priorFit$summaryObject, what = metric)
      priorDensity <- data.frame(x = priorDensity$x, y = priorDensity$density, type = "prior")
    }
    priorProbability <- tryCatch(
      .bpcsThresholdProbabilities(priorFit$rawfit$metrics, metric, criteria)[thresholdIndex],
      error = function(e) NA_real_
    )
  }

  list(
    x                = dataset[[1L]],
    LSL              = options[["capabilitySpecificationLowerLimit"]],
    target           = options[["capabilitySpecificationTargetValue"]],
    USL              = options[["capabilitySpecificationUpperLimit"]],
    metric           = metric,
    thresholdIndex   = thresholdIndex,
    criteria         = criteria,
    metrics          = .bpcsCompactMetrics(fit$summaryObject),
    priorDensity     = priorDensity,
    priorMetrics     = if (metric == "PPM" && .bpcsPriorIsUsable(priorFit)) .bpcsCompactMetrics(priorFit$summaryObject),
    priorProbability = priorProbability,
    priorError       = priorFit[["error"]],
    sequential       = sequential,
    sensitivity      = sensitivity
  )
}

.bpcsMakeProcessOverviewPlot <- function(x, LSL, target, USL, metric, thresholdIndex, criteria, metrics, priorDensity, priorMetrics,
                                         priorProbability, priorError, sequential, sensitivity) {

  threshold    <- criteria$values[thresholdIndex]
  regionColors <- .bpcsOverviewRegionColors(criteria)

  if (length(priorError))
    priorError <- paste(strwrap(priorError, width = 64L), collapse = "\n")

  timeSeriesPlot <- .bpcsMakeTimeSeriesPlot(x, LSL, target, USL) +
    ggplot2::labs(title = gettext("A. Time series"))

  if (criteria$lowerIsBetter) {
    densityPlot <- .bpcsMakePpmDensityPlot(metrics, priorMetrics, criteria = criteria, caption = priorError) +
      ggplot2::labs(title = gettext("B. Prior and posterior distributions"))
  } else {
    densityPlot <- qc::plot_density(
      metrics,
      what = metric,
      point_estimate = "none",
      ci = "none",
      single_panel = TRUE,
      show_regions = TRUE,
      textsize = 8,
      region_cutoffs = criteria$values,
      region_colors = regionColors
    )

    densityPlot <- .bpcsLabelProcessCriteria(densityPlot, criteria)
    densityPlot <- suppressMessages(densityPlot + jaspGraphs::scale_x_continuous())

    # a single metric, already named on the x-axis, so no colour legend
    for (i in seq_along(densityPlot$layers)) {
      if (inherits(densityPlot$layers[[i]]$geom, "GeomLine"))
        densityPlot$layers[[i]]$show.legend <- c(colour = FALSE, linetype = TRUE)
    }

    if (!is.null(priorDensity)) {
      densityPlot <- densityPlot +
        ggplot2::geom_line(
          data = priorDensity,
          mapping = ggplot2::aes(x = .data$x, y = .data$y, linetype = .data$type),
          inherit.aes = FALSE
        ) +
        ggplot2::scale_linetype_manual(
          name = NULL,
          values = c(prior = "dashed"),
          labels = c(prior = gettext("Prior"))
        )
    }

    densityPlot <- densityPlot +
      ggplot2::labs(title = gettext("B. Prior and posterior distributions"), x = metric, y = gettext("Density"),
                    caption = priorError) +
      jaspGraphs::geom_rangeframe() +
      jaspGraphs::themeJaspRaw(legend.position = "right") +
      .bpcsLegendOrder()
  }

  overTimeTitle <- if (criteria$lowerIsBetter)
    gettextf("C. Monitoring P(PPM ≤ %s | data) sequentially", .bpcsFormatPpm(threshold))
  else gettextf("C. Monitoring P(%1$s > %2$g | data) sequentially", metric, threshold)
  overTimePlot <- .bpcsMakeOverviewSequentialPanel(sequential, priorProbability, overTimeTitle)

  sensitivityPlot <- .bpcsMakeOverviewSensitivityPanel(sensitivity, metric, thresholdIndex, threshold, regionColors)

  panels <- lapply(list(timeSeriesPlot, densityPlot, overTimePlot, sensitivityPlot), function(panel) {
    panel + ggplot2::theme(plot.margin = ggplot2::margin(10, 10, 10, 10))
  })
  if (criteria$lowerIsBetter)
    panels[[4L]] <- panels[[4L]] + ggplot2::theme(plot.margin = ggplot2::margin(10, 28, 10, 10))
  jaspGraphs:::jaspGraphsPlot$new(
    subplots = panels,
    layout   = matrix(1:4, ncol = 2, byrow = TRUE),
    widths   = c(1, 1),
    heights  = c(1, 1)
  )
}

.bpcsMakeOverviewSequentialPanel <- function(sequential, priorProbability, title) {

  failed <- sequential$failed
  nFailed <- sum(failed)
  nTotal <- length(failed)
  failureText <- .bpcsFirstFailureText(sequential$firstError)
  if (nFailed / nTotal > 0.1)
    return(.bpcsUnavailablePanel(title, paste(c(gettextf(
      "%1$d of %2$d sequential updates failed (more than 10%%),\nso the sequential probabilities cannot be shown.",
      nFailed, nTotal
    ), failureText), collapse = "\n\n")))

  overTimeData <- data.frame(
    observation = sequential$sampleSizes,
    probability = sequential$probability
  )[!failed, , drop = FALSE]
  # consecutive successful checkpoints share a segment, so lines never bridge a failed update
  overTimeData$segment <- cumsum(c(TRUE, diff(which(!failed)) != 1L))

  captions <- character()
  if (nFailed > 0L)
    captions <- c(captions, gettextf("%1$d of %2$d sequential updates failed and are omitted.", nFailed, nTotal), failureText)
  if (failed[nTotal])
    captions <- c(captions, gettext("The update with all observations failed, so the final probability is unavailable."))

  priorLine <- if (is.finite(priorProbability))
    ggplot2::geom_hline(yintercept = priorProbability, linetype = "dashed")

  ggplot2::ggplot(overTimeData, ggplot2::aes(x = .data$observation, y = .data$probability, group = .data$segment)) +
    (if (anyDuplicated(overTimeData$segment)) ggplot2::geom_line()) +
    ggplot2::geom_point(size = 3, colour = "black", fill = "grey", shape = 21) +
    priorLine +
    jaspGraphs::scale_x_continuous() +
    jaspGraphs::scale_y_continuous(limits = c(0, 1)) +
    ggplot2::labs(
      title = title,
      x = gettext("Number of observations"), y = gettext("Posterior probability"),
      caption = if (length(captions) > 0L) paste(captions, collapse = "\n")
    ) +
    jaspGraphs::geom_rangeframe() +
    jaspGraphs::themeJaspRaw()
}

.bpcsMakeOverviewSensitivityPanel <- function(sensitivity, metric, thresholdIndex, threshold, regionColors) {

  priorLabels <- sensitivity$priorLabels
  sensitivityDensity <- sensitivity$density

  ppm <- metric == "PPM"
  cut <- if (ppm) .bpcsLogPpm(threshold) else threshold
  sides <- if (ppm) c(gettext("At or below threshold"), gettext("Above threshold")) else
    c(gettext("Below threshold"), gettext("Above threshold"))
  sensitivityProbabilityLabels <- if (ppm)
    gettextf("%1$s\nP(PPM ≤ %2$s | data) = %3$.2f", priorLabels, .bpcsFormatPpm(threshold), sensitivity$probabilities)
  else sprintf("%s\nP(%s > %g | data) = %.2f", priorLabels, metric, threshold, sensitivity$probabilities)
  sensitivityDensity$prior <- factor(
    sensitivityProbabilityLabels[match(sensitivityDensity$prior, priorLabels)],
    levels = sensitivityProbabilityLabels
  )

  atoms <- sensitivity$atoms
  atomLayer <- NULL
  if (!is.null(atoms)) {
    atoms$prior <- factor(sensitivityProbabilityLabels[match(atoms$source, priorLabels)], levels = sensitivityProbabilityLabels)
    atomLayer <- ggplot2::geom_vline(data = atoms, ggplot2::aes(xintercept = .data$x), colour = "grey30")
  }
  caption <- paste(c(sensitivity$unavailable, if (!is.null(atoms)) .bpcsPpmAtomCaption(atoms)), collapse = "\n")

  regions <- do.call(rbind, lapply(split(sensitivityDensity, sensitivityDensity$prior), function(data) {
    pieces <- .bpcsSplitDensityRegions(data, cut, sides)
    pieces$prior <- data$prior[1L]
    pieces
  }))

  ggplot2::ggplot(sensitivityDensity, ggplot2::aes(x = .data$x, y = .data$density)) +
    ggplot2::geom_area(data = regions, ggplot2::aes(fill = .data$region),
                       alpha = 0.7, color = NA, stat = "identity", position = "identity") +
    ggplot2::geom_line(color = "grey20", linewidth = 0.7) +
    ggplot2::geom_vline(xintercept = cut, linetype = "dashed") + atomLayer +
    ggplot2::scale_fill_manual(
      values = stats::setNames(
        c(regionColors[[thresholdIndex]], regionColors[[thresholdIndex + 1L]]),
        sides)
    ) +
    ggplot2::facet_wrap(~prior) +
    (if (ppm) .bpcsPpmAxis(c(sensitivityDensity$x, cut, atoms$x)) else
      jaspGraphs::scale_x_continuous(guide = ggplot2::guide_axis(check.overlap = TRUE))) +
    ggplot2::labs(
      title = gettext("D. Sensitivity analysis"),
      x = metric, y = if (ppm) gettext("Density per log10 unit") else gettext("Posterior density"), fill = NULL,
      caption = if (nzchar(caption)) caption
    ) +
    jaspGraphs::geom_rangeframe() +
    jaspGraphs::themeJaspRaw() +
    ggplot2::theme(
      axis.text = ggplot2::element_text(size = 14),
      strip.text = ggplot2::element_text(size = 14)
    ) +
    (if (ppm) ggplot2::theme(axis.text.x = ggplot2::element_text(size = 11)))
}

.bpcsTimeSeriesPlot <- function(jaspResults, dataset, options, position) {

  base <- "timeSeriesPlot"
  if (!options[[base]] || !is.null(jaspResults[[base]]))
    return()

  distribution <- options[["timeSeriesPlotDistribution"]]
  plot <- createJaspPlot(
    title = gettext("Time Series Plot"),
    width = if (distribution == "none") 600 else 720, height = 400,
    position = position,
    dependencies = jaspDeps(c(
      base, "measurement", "timeSeriesPlotType", "timeSeriesPlotDistribution",
      "capabilitySpecificationLowerLimit", "capabilitySpecificationTargetValue", "capabilitySpecificationUpperLimit"
    ))
  )
  jaspResults[[base]] <- plot

  if (is.null(dataset) || ncol(dataset) == 0L || jaspResults$getError())
    return()

  if (any(is.infinite(dataset[[1L]])))
    return(plot$setError(gettext("Measurements must be finite. Remove or replace infinite values.")))

  tryCatch({
    plot$plotObject <- jaspGraphs::createJaspPlotRecipe(.bpcsMakeStandaloneTimeSeriesPlot, list(
      x            = dataset[[1L]],
      LSL          = if (options[["capabilitySpecificationLowerLimit"]] != "") options[["capabilitySpecificationLowerLimit"]] else NULL,
      target       = if (options[["capabilitySpecificationTargetValue"]] != "") options[["capabilitySpecificationTargetValue"]] else NULL,
      USL          = if (options[["capabilitySpecificationUpperLimit"]] != "") options[["capabilitySpecificationUpperLimit"]] else NULL,
      type         = options[["timeSeriesPlotType"]],
      distribution = distribution
    ))
  }, error = function(e) {
    plot$setError(gettextf("Unexpected error in Time series plot: %s", e$message))
  })
}

.bpcsMakeTimeSeriesPlot <- function(x, LSL, target, USL) {
  qc::plot_time_series(x, LSL = LSL, target = target, USL = USL) +
    ggplot2::labs(x = gettext("Observation number"), y = gettext("Measurements")) +
    jaspGraphs::scale_x_continuous() +
    jaspGraphs::geom_rangeframe() +
    jaspGraphs::themeJaspRaw()
}

.bpcsMakeStandaloneTimeSeriesPlot <- function(x, LSL, target, USL, type, distribution) {
  plot <- suppressMessages(.bpcsMakeTimeSeriesPlot(x, LSL, target, USL) + jaspGraphs::scale_y_continuous())
  omitted <- switch(type, points = "GeomLine", line = "GeomPoint", both = NULL)
  if (!is.null(omitted))
    plot$layers <- Filter(function(layer) !inherits(layer$geom, omitted), plot$layers)
  if (distribution == "none") return(plot)

  values <- x[is.finite(x)]
  if (distribution == "density" && length(values) < 2L)
    return(plot + ggplot2::labs(caption = gettext("A density requires at least two finite measurements.")))
  if (!length(values))
    return(plot + ggplot2::labs(caption = gettext("A histogram requires at least one finite measurement.")))

  panel <- ggplot2::ggplot_build(plot)$layout$panel_params[[1L]]
  marginal <- ggplot2::ggplot(data.frame(value = values), ggplot2::aes(x = .data$value)) +
    switch(distribution,
      density = list(ggplot2::geom_density(fill = "grey80", linewidth = 0.5),
                     ggplot2::scale_x_continuous(limits = panel$y$get_limits())),
      histogram = ggplot2::geom_histogram(fill = "grey80", colour = "white", bins = 30)
    ) +
    ggplot2::coord_flip(xlim = panel$y.range, expand = FALSE) +
    ggplot2::theme_void()

  jaspGraphs::makeAlignedMatrixPlot(mainPlot = plot, rightPlot = marginal, size = 4)
}

.bpcsCapabilityPlot <- function(jaspResults, options, fit, priorFit, position, base = "priorAndPosteriorInferencePosteriorDistribution") {

  if (!options[[base]] || !is.null(jaspResults[[base]]))
    return()

  selectedMetrics <- .bpcsGetSelectedMetrics(options)
  # content layout (facetted vs combined into one panel), set by the "Layout" radio button
  singlePanel     <- options[["priorAndPosteriorInferenceLayout"]] != "multiplePanels" && !.bpcsMixedPpm(selectedMetrics)
  # Match facet_wrap's grid; a combined plot always has one panel.
  panelLayout     <- rev(grDevices::n2mfrow(if (singlePanel) 1L else max(1L, length(selectedMetrics))))

  isPost <- base == "priorAndPosteriorInferencePosteriorDistribution"
  summaryObject <- if (isPost) fit$summaryObject else priorFit$summaryObject
  # only if the user asked for it and the prior is available
  priorSummaryObject <- if (isPost && options[[paste0(base, "ShowPriorDistribution")]] && .bpcsPriorIsUsable(priorFit)) priorFit$summaryObject else NULL

  plotWidth <- 600 * panelLayout[2L]

  jaspPlt <- createJaspPlot(
    title = if (isPost) gettext("Posterior Distribution") else gettext("Prior Distribution"),
    width  = plotWidth,
    height = 400 * panelLayout[1L],
    position = position,
    dependencies = jaspDeps(
      options = c(
        .bpcsDefaultDeps(options, prior = !isPost || options[[paste0(base, "ShowPriorDistribution")]]),
        .bpcsPlotLayoutDeps(base, hasPrior = base == "priorAndPosteriorInferencePosteriorDistribution"),
        .bpcsPlotLayoutAxesDeps("priorAndPosteriorInference"),
        "priorAndPosteriorInferenceShowProcessCriteria", .bpcsProcessCriteriaDeps()
      )
    )
  )
  jaspResults[[base]] <- jaspPlt

  ready <- if (isPost) .bpcsIsReady(options) else .bpcsSpecificationsReady(options)
  if (!ready || (isPost && is.null(fit)) || (!isPost && is.null(priorFit)))
    return()

  if (isPost && !is.null(fit$error)) return(jaspPlt$setError(fit$error))
  if (!isPost && !is.null(priorFit[["error"]])) {
    jaspPlt$width <- 400
    jaspPlt$height <- 400
    jaspPlt$setError(priorFit[["error"]])
    return()
  }

  if (length(selectedMetrics) == 0L)
    return()

  tryCatch({

    # qc draws the point estimate / ci annotation with ggtext::geom_richtext(size = ...),
    # whose size is in mm and defaults to 18 (~51pt), swamping the panel. Scale it to the
    # width one panel actually gets instead: 3mm is the largest that keeps the longest
    # label ("Mean = x.xxx; xx.x% CI [x.xxx, x.xxx]") inside a 400px panel. Never grow past
    # the standard jasp font size.
    panelWidth     <- plotWidth / panelLayout[2L]
    annotationSize <- min(3 * panelWidth / 400, jaspGraphs::graphOptions("fontsize") / ggplot2::.pt)

    jaspPlt$plotObject <- jaspGraphs::createJaspPlotRecipe(.bpcsMakeCapabilityPlot, list(
      metrics         = .bpcsCompactMetrics(summaryObject),
      priorMetrics    = if (!is.null(priorSummaryObject)) .bpcsCompactMetrics(priorSummaryObject) else NULL,
      selectedMetrics = selectedMetrics,
      pointEstimate   = if (options[[paste0(base, "PointEstimate")]]) options[[paste0(base, "PointEstimateType")]] else "none",
      ci              = if (options[[paste0(base, "Ci")]])            options[[paste0(base, "CiType")]]            else "none",
      ciMass          = options[[paste0(base, "CiMass")]],
      ciLower         = options[[paste0(base, "CiLower")]],
      ciUpper         = options[[paste0(base, "CiUpper")]],
      singlePanel     = singlePanel,
      axes            = options[["priorAndPosteriorInferenceAxes"]],
      axesCustom      = .bpcsGetCustomAxisLimits(options, "priorAndPosteriorInference"),
      annotationSize  = annotationSize,
      # only parsed when the regions are shown, so invalid criteria do not break the plot otherwise
      criteria        = if (options[["priorAndPosteriorInferenceShowProcessCriteria"]]) .bpcsSelectedProcessCriteria(options, selectedMetrics),
      source          = if (isPost) gettext("Posterior") else gettext("Prior"),
      caption         = if (isPost && options[[paste0(base, "ShowPriorDistribution")]]) priorFit[["error"]] else NULL
    ))
  }, error = function(e) {
    jaspPlt$width  <- 400
    jaspPlt$height <- 400
    jaspPlt$setError(
      if (isPost) gettextf("Unexpected error in Posterior distribution: %s", e$message)
      else gettextf("Unexpected error in Prior distribution: %s", e$message)
    )
  })

}

.bpcsMakeCapabilityPlot <- function(metrics, priorMetrics, selectedMetrics, pointEstimate, ci, ciMass, ciLower, ciUpper,
                                    singlePanel, axes, axesCustom, annotationSize, criteria, caption, source) {

  if (.bpcsMixedPpm(selectedMetrics)) {
    panels <- lapply(selectedMetrics, function(metric) {
      .bpcsMakeCapabilityPlot(metrics, priorMetrics, metric, pointEstimate, ci, ciMass, ciLower, ciUpper,
                              TRUE, "free", NULL, annotationSize, criteria, caption, source)
    })
    return(.bpcsPlotGrid(panels, plotFunction = .bpcsDrawCapabilityGrid))
  }
  if (identical(selectedMetrics, "PPM")) {
    return(.bpcsMakePpmDensityPlot(metrics, priorMetrics, criteria$ppm, caption,
      pointEstimate, ci, ciMass, ciLower, ciUpper, if (axes == "custom") axesCustom, source,
      inference = TRUE))
  }
  criteria <- criteria$index

  # the regions follow the user's process criteria (qc's defaults are unused while show_regions is FALSE)
  showRegions <- !is.null(criteria)

  densityPlot <- qc::plot_density(
    metrics,
    what               = selectedMetrics,
    point_estimate     = pointEstimate,
    ci                 = ci,
    ci_level           = ciMass,
    ci_custom_left     = ciLower,
    ci_custom_right    = ciUpper,
    single_panel       = singlePanel,
    axes               = axes,
    axes_custom        = axesCustom,
    priorSummaryObject = priorMetrics,
    textsize           = annotationSize,
    colorScheme        = if (singlePanel && length(selectedMetrics) > 1L) grDevices::hcl.colors(length(selectedMetrics), "Dark 3") else NULL,
    show_regions       = showRegions,
    region_cutoffs     = if (showRegions) criteria$values                    else qc::default_region_cutoffs(),
    region_colors      = if (showRegions) .bpcsOverviewRegionColors(criteria) else qc::default_region_colors()
  )

  if (showRegions)
    densityPlot <- .bpcsLabelProcessCriteria(densityPlot, criteria)

  xScale <- if (axes == "custom") {
    jaspGraphs::scale_x_continuous(limits = c(axesCustom[["xmin"]], axesCustom[["xmax"]]))
  } else jaspGraphs::scale_x_continuous()
  densityPlot <- suppressMessages(densityPlot + xScale)

  priorScale <- densityPlot$scales$get_scales("linetype")
  if (!is.null(priorScale))
    priorScale$breaks <- "prior"
  if (length(selectedMetrics) == 1L)
    densityPlot <- densityPlot + ggplot2::facet_wrap(~ metric)

  densityPlot <- densityPlot +
    ggplot2::labs(fill = if (showRegions) gettext("Region"), caption = caption) +
    jaspGraphs::geom_rangeframe() +
    jaspGraphs::themeJaspRaw(legend.position = "right")
  .bpcsCapabilityLegends(densityPlot, criteria, showPrior = !is.null(priorScale),
                         showMetrics = singlePanel && length(selectedMetrics) > 1L)
}

.bpcsCapabilityLegends <- function(plot, criteria, showPrior, showMetrics = FALSE) {
  if (!is.null(criteria)) {
    fill <- plot$scales$get_scales("fill")
    keys <- if (criteria$lowerIsBetter) rev(criteria$keys) else criteria$keys
    fill$limits <- fill$breaks <- keys
    fill$drop <- FALSE
    for (i in seq_along(plot$layers)) {
      layer <- plot$layers[[i]]
      if (inherits(layer$geom, "GeomArea") && !is.null(layer$mapping$fill))
        layer$show.legend <- c(fill = TRUE, colour = FALSE, linetype = FALSE)
    }
  }
  plot + ggplot2::guides(
    linetype = if (showPrior) ggplot2::guide_legend(order = 1,
      override.aes = list(colour = "grey50", linewidth = 1),
      theme = ggplot2::theme(legend.key = ggplot2::element_blank())) else "none",
    fill = if (!is.null(criteria)) ggplot2::guide_legend(order = 2) else "none",
    colour = if (showMetrics) ggplot2::guide_legend(order = 3) else "none"
  )
}

.bpcsMixedPpm <- function(metrics) "PPM" %in% metrics && length(metrics) > 1L

.bpcsPlotGrid <- function(panels, ...) {
  shape <- grDevices::n2mfrow(length(panels))
  layout <- matrix(c(seq_along(panels), rep(NA_integer_, prod(shape) - length(panels))),
                   nrow = shape[2L], ncol = shape[1L], byrow = TRUE)
  jaspGraphs:::jaspGraphsPlot$new(subplots = panels, layout = layout,
    widths = rep(1, shape[1L]), heights = rep(1, shape[2L]), ...)
}

.bpcsDrawCapabilityGrid <- function(subplots, args, grob = FALSE, newpage = TRUE, ...) {
  # Every metric uses the same classification colors, so one panel supplies the fill guide.
  for (i in seq_along(subplots)[-1L])
    subplots[[i]] <- subplots[[i]] + ggplot2::guides(fill = "none")
  combined <- patchwork::wrap_plots(subplots, nrow = nrow(args$layout), ncol = ncol(args$layout),
                                   guides = "collect") & ggplot2::theme(legend.position = "right")
  drawn <- patchwork::patchworkGrob(combined)
  if (grob)
    return(drawn)
  if (newpage)
    grid::grid.newpage()
  grid::grid.draw(drawn)
}

.bpcsSequentialPlotSize <- function(options) {
  metrics <- .bpcsGetSelectedMetrics(options)
  panels <- if (options[["sequentialAnalysisLayout"]] == "multiplePanels" || .bpcsMixedPpm(metrics))
    max(1L, length(metrics)) else 1L
  grDevices::n2mfrow(panels) * c(600L, 400L)
}

.bpcsSequentialPointEstimatePlot <- function(jaspResults, dataset, options, fit, position) {

  base <- "sequentialAnalysisPointEstimatePlot"
  if (!options[[base]] || !is.null(jaspResults[[base]]))
    return()
  if (!options[[paste0(base, "PointEstimate")]] && !options[[paste0(base, "Ci")]])
    return()

  size <- .bpcsSequentialPlotSize(options)
  plt <- createJaspPlot(title = gettext("Sequential Analysis Point Estimate"),
                        width = size[1L], height = size[2L],
                        position = position,
                        dependencies = jaspDeps(c(
                          .bpcsDefaultDeps(options),
                          .bpcsPlotLayoutDeps(base, hasPrior = FALSE),
                          .bpcsBinningDeps("sequentialAnalysis"),
                          .bpcsPlotLayoutAxesDeps("sequentialAnalysis"),
                          "sequentialAnalysisShowProcessCriteria",
                          if (options[["sequentialAnalysisShowProcessCriteria"]]) .bpcsProcessCriteriaDeps()
                        )))
  jaspResults[[base]] <- plt

  # without metrics there is nothing to show, so skip the sequential fits
  if (!is.null(fit$error)) return(plt$setError(fit$error))
  if (!.bpcsIsReady(options) || jaspResults$getError() || length(.bpcsGetSelectedMetrics(options)) == 0L) return()

  sequentialPlotData <- .bpcsGetSequentialAnalysis(jaspResults, dataset, options, fit, custom = FALSE)

  if (!is.null(sequentialPlotData$error)) {
    plt$setError(sequentialPlotData$error)
  } else {
    tryCatch({
      plt$plotObject <- jaspGraphs::createJaspPlotRecipe(.bpcsMakeSequentialPlot, list(
        estimates = sequentialPlotData$data,
        options   = .bpcsOptionsStartingWith(options, c("sequentialAnalysis", "statisticsMetrics")),
        base      = base,
        custom    = FALSE,
        criteria  = if (options[["sequentialAnalysisShowProcessCriteria"]]) .bpcsSelectedProcessCriteria(options, .bpcsGetSelectedMetrics(options))
      ))
    }, error = function(e) {
      plt$setError(gettextf("Unexpected error in Point estimate plot (Sequential Analysis): %s", e$message))
    }
    )
  }
}

.bpcsSequentialIntervalEstimatePlot <- function(jaspResults, dataset, options, fit, position) {

  base <- "sequentialAnalysisIntervalEstimatePlot"
  if (!options[[base]] || !is.null(jaspResults[[base]]))
    return()

  size <- .bpcsSequentialPlotSize(options)
  plt <- createJaspPlot(title = gettext("Sequential Analysis Interval Estimate"),
                        width = size[1L], height = size[2L],
                        position = position,
                        dependencies = jaspDeps(c(
                          .bpcsDefaultDeps(options),
                          # mirrors the flags set on this plot's Common.PlotLayout in the qml
                          .bpcsPlotLayoutDeps(base, hasPrior = FALSE, hasEstimate = FALSE, hasCi = FALSE, hasInterval = TRUE),
                          .bpcsBinningDeps("sequentialAnalysis"),
                          .bpcsPlotLayoutAxesDeps("sequentialAnalysis")
                        )))
  jaspResults[[base]] <- plt

  if (!is.null(fit$error)) return(plt$setError(fit$error))
  if (!.bpcsIsReady(options) || jaspResults$getError() || length(.bpcsGetSelectedMetrics(options)) == 0L) return()

  sequentialPlotData <- .bpcsGetSequentialAnalysis(jaspResults, dataset, options, fit, custom = TRUE)

  if (!is.null(sequentialPlotData$error)) {
    plt$setError(sequentialPlotData$error)
  } else {
    tryCatch({
      plt$plotObject <- jaspGraphs::createJaspPlotRecipe(.bpcsMakeSequentialPlot, list(
        estimates = sequentialPlotData$data,
        options   = .bpcsOptionsStartingWith(options, c("sequentialAnalysis", "statisticsMetrics")),
        base      = base,
        custom    = TRUE,
        criteria  = NULL
      ))
    }, error = function(e) {
      plt$setError(gettextf("Unexpected error in Interval estimate plot (Sequential Analysis): %s", e$message))
    }
    )
  }
}

# The metrics of the fits survive changes to interval presentation; only their summaries are rebuilt.
.bpcsGetSequentialAnalysis <- function(jaspResults, dataset, options, fit, custom) {
  if (!.bpcsIsReady(options) || jaspResults$getError()) return()

  tryCatch({
    fitDeps <- c(.bpcsStateDeps(options), .bpcsBinningDeps("sequentialAnalysis"))
    summaryKey <- if (custom) "SequentialIntervalData" else "SequentialPointData"
    pointBase <- "sequentialAnalysisPointEstimatePlot"
    summaryDeps <- if (custom) .bpcsPlotLayoutIntervalDeps("sequentialAnalysisIntervalEstimatePlot") else
      c(paste0(pointBase, "Ci"), if (options[[paste0(pointBase, "Ci")]])
        paste0(pointBase, c("CiType", if (options[[paste0(pointBase, "CiType")]] == "custom") c("CiLower", "CiUpper") else "CiMass")))
    sequentialPlotData <- jaspResults[[summaryKey]] %setOrRetrieve% {
      sequentialFits <- .bpcsFitSequentialAnalysis(jaspResults, dataset, options, fit)
      .bpcsComputeSequentialAnalysis(sequentialFits, options, custom) |>
        createJaspState(dependencies = jaspDeps(c(fitDeps, summaryDeps, paste0("statisticsMetrics", .bpcsAllMetrics()))))
    }
    list(data = sequentialPlotData, error = NULL)
  }, error = function(e) {
    list(data = NULL, error = e$message)
  })
}

.bpcsPrefixMetrics <- function(jaspResults, dataset, options, fit, n) {
  if (n == nrow(dataset)) return(.bpcsCompactMetrics(fit$rawfit))

  state <- jaspResults[["bpcsPrefixMetrics"]]
  if (is.null(state)) {
    state <- createJaspState(list(), jaspDeps(.bpcsStateDeps(options)))
    jaspResults[["bpcsPrefixMetrics"]] <- state
  }
  cached <- state$object
  key <- as.character(n)
  if (is.null(cached[[key]])) {
    cached[[key]] <- tryCatch(
      .bpcsCompactMetrics(.bpcsFit(dataset[[1L]][seq_len(n)], options)),
      error = function(e) simpleError(conditionMessage(e))
    )
    state$object <- cached
  }
  cached[[key]]
}

.bpcsFitSequentialAnalysis <- function(jaspResults, dataset, options, fit) {
  nseq <- .bpcsSequentialSampleSizes(nrow(dataset), options, "sequentialAnalysis")
  fits <- vector("list", length(nseq))
  nFailed <- 0L
  firstError <- NULL

  jaspBase::startProgressbar(length(nseq), label = gettext("Running sequential analysis"))
  for (i in seq_along(nseq)) {
    fits[[i]] <- .bpcsPrefixMetrics(jaspResults, dataset, options, fit, nseq[i])
    if (inherits(fits[[i]], "error")) {
      nFailed <- nFailed + 1L
      if (is.null(firstError))
        firstError <- list(n = nseq[i], message = .bpcsShortErrorMessage(fits[[i]]))
    }
    jaspBase::progressbarTick()
  }
  if (nFailed > 0L && nFailed / length(nseq) > 0.1) {
    stop(paste(
      gettextf("%1$d of %2$d sequential fits failed (%3$.0f%%). Cannot render plot.",
               nFailed, length(nseq), 100 * nFailed / length(nseq)),
      .bpcsFirstFailureText(firstError, width = 1000L)
    ), call. = FALSE)
  }
  list(fits = fits, nseq = nseq)
}

.bpcsSequentialSummary <- function(fittedMetrics, options, custom) {
  metrics <- .bpcsGetSelectedMetrics(options)
  base <- "sequentialAnalysisPointEstimatePlot"
  if (custom) {
    groups <- split(metrics, metrics == "PPM")
    stats <- do.call(rbind, lapply(groups, function(group) {
      bounds <- .bpcsSequentialIntervalBounds(options, ppm = identical(group, "PPM"))
      qc::extract_capability_statistics(fittedMetrics, group, ci = "custom",
        ci_custom_left = bounds[1L], ci_custom_right = bounds[2L])
    }))
  } else {
    stats <- qc::extract_capability_statistics(fittedMetrics, metrics,
      ci = if (options[[paste0(base, "Ci")]]) options[[paste0(base, "CiType")]] else "none",
      ci_level = options[[paste0(base, "CiMass")]],
      ci_custom_left = options[[paste0(base, "CiLower")]],
      ci_custom_right = options[[paste0(base, "CiUpper")]])
  }
  stats$custom <- stats$coverage
  stats
}

.bpcsSequentialIntervalBounds <- function(options, ppm) {
  prefix <- if (ppm) "sequentialAnalysisIntervalEstimatePlotPpm" else "sequentialAnalysisIntervalEstimatePlotInterval"
  c(options[[paste0(prefix, "Lower")]], options[[paste0(prefix, "Upper")]])
}

.bpcsComputeSequentialAnalysis <- function(sequentialFits, options, custom) {
  metrics <- .bpcsGetSelectedMetrics(options)
  keys <- c("mean", "median", "lower", "upper", "custom")
  estimates <- array(NA_real_, c(length(metrics), length(keys), length(sequentialFits$nseq)),
                     dimnames = list(metrics, keys, NULL))
  failed <- logical(length(sequentialFits$fits))
  firstError <- NULL
  for (i in seq_along(sequentialFits$fits)) {
    fit <- sequentialFits$fits[[i]]
    data <- if (inherits(fit, "error")) fit else
      tryCatch(.bpcsSequentialSummary(fit, options, custom), error = function(e) e)
    if (inherits(data, "error")) {
      failed[i] <- TRUE
      if (is.null(firstError)) firstError <- list(n = sequentialFits$nseq[i], message = .bpcsShortErrorMessage(data))
    } else estimates[, , i] <- as.matrix(data[match(metrics, data$metric), keys])
  }
  if (mean(failed) > 0.1)
    stop(paste(gettextf("%1$d of %2$d sequential updates failed (more than 10%%). Cannot render plot.", sum(failed), length(failed)),
               .bpcsFirstFailureText(firstError)), call. = FALSE)
  captions <- character()
  if (any(failed)) captions <- c(gettextf("%1$d of %2$d sequential updates failed and are omitted.", sum(failed), length(failed)), .bpcsFirstFailureText(firstError))
  if (tail(failed, 1L)) captions <- c(captions, gettext("The update with all observations failed, so the final estimate is unavailable."))
  attr(estimates, "nseq") <- sequentialFits$nseq
  attr(estimates, "failed") <- failed
  attr(estimates, "caption") <- if (length(captions)) paste(captions, collapse = "\n") else NULL
  estimates
}
# Secondary y axis that names the process criteria regions: alternating (unlabelled) ticks at the
# region boundaries and labels halfway between them, with the open-ended outer regions placed
# halfway between the outermost boundary and the axis limit.
.bpcsSequentialCriteriaAxis <- function(leftLimits, gridLines, categoryNames) {
  nGrid <- length(gridLines)
  innerPositions <- if (nGrid > 1L) (gridLines[-1L] + gridLines[-nGrid]) / 2 else numeric()
  rightBreaksShown <- c(
    (leftLimits[1L] + gridLines[1L]) / 2,
    innerPositions,
    (leftLimits[2L] + gridLines[nGrid]) / 2
  )
  rightBreaks <- numeric(2L*length(rightBreaksShown) + 1L)
  rightBreaks[1L]                                 <- leftLimits[1L]
  rightBreaks[seq(2, length(rightBreaks), 2)]     <- rightBreaksShown
  rightBreaks[seq(3, length(rightBreaks) - 2, 2)] <- gridLines
  rightBreaks[length(rightBreaks)]                <- leftLimits[2L]

  rightLabels <- character(length(rightBreaks))
  labelIndices <- seq(2L, length(rightLabels), by = 2L)
  spaced <- c(TRUE, diff(rightBreaksShown) >= 0.05 * diff(leftLimits))
  rightLabels[labelIndices[spaced]] <- categoryNames[spaced]
  ggplot2::sec_axis(identity, breaks = rightBreaks, labels = rightLabels)
}

.bpcsSequentialYScale <- function(plotted, gridLines, categoryNames, custom, addInfo) {
  if (custom) {
    # probabilities, so the axis is fixed and unrelated to the process criteria
    leftBreaks <- jaspGraphs::getPrettyAxisBreaks(c(0, 1))
  } else {
    finite <- plotted[is.finite(plotted)]
    observedRange <- if (length(finite)) range(finite) else c(0, 1)
    dist <- observedRange[2L] - observedRange[1L]

    if (length(gridLines)) {
      observedRange[1L] <- min(observedRange[1L], gridLines[1L] - 0.1 * dist)
      observedRange[2L] <- max(observedRange[2L], gridLines[length(gridLines)] + 0.1 * dist)
    }

    leftBreaks <- jaspGraphs::getPrettyAxisBreaks(observedRange)
  }
  leftLimits <- range(leftBreaks)

  rightAxis <- if (addInfo) .bpcsSequentialCriteriaAxis(leftLimits, gridLines, categoryNames) else ggplot2::waiver()

  ggplot2::scale_y_continuous(breaks = leftBreaks, limits = leftLimits,
                              minor_breaks = if (custom) ggplot2::waiver() else gridLines,
                              sec.axis = rightAxis)
}

.bpcsSequentialRuns <- function(data, usable) {
  if (any(!usable)) {
    gaps <- stats::ave(as.integer(!usable), data$metric, FUN = cumsum)
    data$segment <- interaction(data$segment, gaps)
  }
  data <- data[usable, , drop = FALSE]
  groups <- data[c("metric", "segment")]
  connected <- duplicated(groups) | duplicated(groups, fromLast = TRUE)
  list(connected = data[connected, , drop = FALSE], isolated = data[!connected, , drop = FALSE])
}

.bpcsMakeSequentialPlot <- function(estimates, options, base, custom, criteria,
                                     selectedMetrics = .bpcsGetSelectedMetrics(options), forceAutomatic = FALSE) {

  if (.bpcsMixedPpm(selectedMetrics)) {
    return(.bpcsPlotGrid(lapply(selectedMetrics, function(metric) {
      .bpcsMakeSequentialPlot(estimates, options, base, custom, criteria, metric, forceAutomatic = TRUE)
    })))
  }

  ppm <- !custom && identical(selectedMetrics, "PPM")
  criteria <- if (ppm) criteria$ppm else criteria$index
  singlePanel <- options[["sequentialAnalysisLayout"]] != "multiplePanels"
  axes <- if (forceAutomatic ||
              (identical(selectedMetrics, "PPM") && options[["sequentialAnalysisPointEstimatePlot"]] &&
               options[["sequentialAnalysisIntervalEstimatePlot"]]))
    "free" else options[["sequentialAnalysisAxes"]]
  axesCustom  <- .bpcsGetCustomAxisLimits(options, "sequentialAnalysis")

  hasPointEstimate <- custom || options[[paste0(base, "PointEstimate")]]
  pointEstimateName <- if (custom) "custom" else options[[paste0(base, "PointEstimateType")]]
  showProcessCriteria <- !is.null(criteria)

  hasCi <- !custom && options[[paste0(base, "Ci")]]

  if (custom) {
    ppmInterval <- identical(selectedMetrics, "PPM")
    bounds <- .bpcsSequentialIntervalBounds(options, ppm = ppmInterval)
    labels <- if (ppmInterval) .bpcsFormatPpm(bounds) else sprintf("%.3f", bounds)
    yTitle <- gettextf("P(%1$s \u2264 %2$s \u2264 %3$s)", labels[1L],
                       if (length(selectedMetrics) == 1L) selectedMetrics else gettext("Metric"), labels[2L])
    gridLines <- numeric()
    categoryNames <- character()
  } else {

    yTitle <- if (hasPointEstimate) {
      switch(pointEstimateName, mean = gettext("Mean"), median = gettext("Median"))
    } else gettext("Capability metric")
    intervalLabel <- NULL
    if (hasCi) {
      intervalLabel <- switch(options[[paste0(base, "CiType")]],
        custom = gettextf("Custom interval: [%1$.3f, %2$.3f]", options[[paste0(base, "CiLower")]], options[[paste0(base, "CiUpper")]]),
        HPD = bquote(.(gettextf("%s%%", 100 * options[[paste0(base, "CiMass")]]))~CI[HPD]),
        central = gettextf("%s%% CI", 100 * options[[paste0(base, "CiMass")]])
      )
    }

    categoryNames <- if (showProcessCriteria) criteria$labels else character()
    gridLines <- if (showProcessCriteria) criteria$values else numeric()
  }

  # Keep the summary state as a compact array; construct plotting data only here.

  nseq <- attr(estimates, "nseq")

  tb <- tibble::tibble(
    metric = factor(rep(rownames(estimates), times = length(nseq))),
    n      = rep(nseq, each = nrow(estimates)),
    mean   = as.vector(estimates[, pointEstimateName, ]),
    lower  = as.vector(estimates[, "lower", ]),
    upper  = as.vector(estimates[, "upper", ]),
  )
  tb <- tb[tb$metric %in% selectedMetrics, , drop = FALSE]
  failed <- attr(estimates, "failed")
  segments <- cumsum(failed)
  tb$segment <- segments[match(tb$n, nseq)]
  tb <- tb[!failed[match(tb$n, nseq)], , drop = FALSE]
  if (length(selectedMetrics) == 1L)
    singlePanel <- TRUE

  plottedValues <- function(data) {
    c(if (hasPointEstimate) data$mean, if (hasCi) c(data$lower, data$upper))
  }
  caption <- attr(estimates, "caption")
  if (ppm) {
    if (any(plottedValues(tb) <= .bpcsPpmFloor, na.rm = TRUE))
      caption <- paste(c(caption, gettext("PPM values at or below 0.000001 are shown at the display floor.")), collapse = "\n")
    tb[c("mean", "lower", "upper")] <- lapply(tb[c("mean", "lower", "upper")], .bpcsLogPpm)
    gridLines <- .bpcsLogPpm(gridLines)
    distinct <- !duplicated(gridLines, fromLast = TRUE)
    gridLines <- gridLines[distinct]
    if (showProcessCriteria) categoryNames <- categoryNames[c(which(distinct), length(categoryNames))]
    values <- c(plottedValues(tb), gridLines)
    leftLimits <- if (axes == "custom") .bpcsPpmLimits(axesCustom, c("ymin", "ymax")) else .bpcsPpmAxisLimits(values)
    rightAxis <- if (showProcessCriteria) .bpcsSequentialCriteriaAxis(leftLimits, gridLines, categoryNames) else ggplot2::waiver()
    facetScale <- .bpcsPpmAxis(values, leftLimits, y = TRUE, secAxis = rightAxis)
  } else if (!singlePanel && axes %in% c("automatic", "free")) {
    scalesPerMetric <- lapply(split(tb, tb$metric, drop = TRUE), function(data) {
      .bpcsSequentialYScale(plottedValues(data), gridLines, categoryNames, custom, showProcessCriteria)
    })
    facetScale <- ggh4x::facetted_pos_scales(y = scalesPerMetric)
  } else {
    facetScale <- .bpcsSequentialYScale(plottedValues(tb), gridLines, categoryNames, custom, showProcessCriteria)
  }

  lines <- if (hasPointEstimate) .bpcsSequentialRuns(tb, is.finite(tb$mean))
  intervals <- if (hasCi) .bpcsSequentialRuns(tb, is.finite(tb$lower) & is.finite(tb$upper))
  ribbon <- if (hasCi && nrow(intervals$connected))
    ggplot2::geom_ribbon(data = intervals$connected, ggplot2::aes(ymin = .data$lower, ymax = .data$upper), alpha = 0.3)
  intervalAtPoint <- if (hasCi && nrow(intervals$isolated))
    ggplot2::geom_linerange(data = intervals$isolated, ggplot2::aes(ymin = .data$lower, ymax = .data$upper))
  estimateAtPoint <- if (hasPointEstimate && nrow(lines$isolated))
    ggplot2::geom_point(data = lines$isolated)

  infinite <- do.call(rbind, lapply(c(if (hasPointEstimate) "mean", if (hasCi) c("lower", "upper")), function(column) {
    rows <- is.infinite(tb[[column]])
    data.frame(n = tb$n[rows], metric = tb$metric[rows], y = tb[[column]][rows])
  }))
  infiniteMarkers <- NULL
  if (!is.null(infinite) && nrow(infinite)) {
    infinite <- unique(infinite)
    infinite$label <- ifelse(infinite$y > 0, "\u221E", "\u2212\u221E")
    infinite$offset <- ifelse(infinite$y > 0, 1.15, -0.15)
    infiniteMarkers <- ggplot2::geom_text(
      data = infinite,
      ggplot2::aes(x = .data$n, y = .data$y, label = .data$label, vjust = .data$offset, colour = .data$metric),
      inherit.aes = FALSE, show.legend = FALSE, size = 5
    )
    caption <- paste(c(caption, gettext("Infinite estimates or interval bounds are marked at the edge of the plot.")), collapse = "\n")
  }

  extraTheme <- gridLinesLayer <- NULL
  sides <- "bl"
  if (showProcessCriteria) {
    # the outermost ticks are hidden (NA) because one of their bounds is infinite. The inner ticks
    # alternate between NA and black, so there is a tick at the grid lines but no tick at the
    # criteria text (which is secretly an axis tick label).
    rightTickColors <- c(NA, rep(c(NA, "black"), length.out = 2L * length(gridLines) + 1L), NA)
    extraTheme <- ggplot2::theme(axis.ticks.y.right = ggplot2::element_line(colour = rightTickColors))
    sides      <- "blr"
    # I tried using minor.breaks for this, but these are not drawn properly with facet_grid and facetted_pos_scales
    gridLinesLayer <- ggplot2::geom_hline(
      data = data.frame(yintercept = gridLines),
      ggplot2::aes(yintercept = .data$yintercept),
      linewidth = .5, color = "lightgray", linetype = "dashed"
    )

  }

  xScale <- jaspGraphs::scale_x_continuous()
  if (axes == "custom") {
    xScale <- jaspGraphs::scale_x_continuous(limits = c(axesCustom[["xmin"]], axesCustom[["xmax"]]))
    if (!ppm) {
      leftLimits <- c(axesCustom[["ymin"]], axesCustom[["ymax"]])
      rightAxis <- if (showProcessCriteria) .bpcsSequentialCriteriaAxis(leftLimits, gridLines, categoryNames) else ggplot2::waiver()
      facetScale <- ggplot2::scale_y_continuous(
        breaks = jaspGraphs::getPrettyAxisBreaks(leftLimits), limits = leftLimits,
        minor_breaks = if (custom) ggplot2::waiver() else gridLines, sec.axis = rightAxis
      )
    }
  }
  facet <- if (!singlePanel) ggplot2::facet_wrap(~metric, scales = if (axes %in% c("automatic", "free")) "free_y" else "fixed")

  # a single metric has no facet strip to say which one it is, and doesn't need a legend either
  singleMetricTitle <- if (length(selectedMetrics) == 1L) as.character(selectedMetrics) else NULL
  showLegend        <- singlePanel && length(selectedMetrics) > 1L

  ggplot2::ggplot(tb, ggplot2::aes(x = .data$n, y = .data$mean, group = interaction(.data$metric, .data$segment),
                                   color = .data$metric, fill = .data$metric)) +
    gridLinesLayer +
    ribbon + intervalAtPoint + estimateAtPoint +
    (if (hasPointEstimate && nrow(lines$connected)) ggplot2::geom_line(data = lines$connected, linewidth = 1)) +
    infiniteMarkers +
    facet + facetScale + xScale +
    (if (axes != "custom") ggplot2::expand_limits(x = range(nseq))) +
    ggplot2::labs(
      title = singleMetricTitle,
      subtitle = if (!custom) intervalLabel,
      caption = caption,
      x     = gettext("Number of observations"),
      y     = yTitle,
      color = gettext("Metric"),
      fill  = gettext("Metric")
    ) +
    jaspGraphs::geom_rangeframe(sides = sides) +
    jaspGraphs::themeJaspRaw(legend.position = if (showLegend) "right" else "none") +
    ggplot2::theme(plot.title = ggplot2::element_text(hjust = 0.5),
                   plot.subtitle = ggplot2::element_text(hjust = 0.5, size = jaspGraphs::graphOptions("fontsize"))) +
    extraTheme

}

# Additional plot functions ----
.bpcsPredictiveSampleOption <- function(isPrior) {
  if (isPrior) "advancedPriorPredictiveSamples" else "advancedPosteriorPredictiveSamples"
}

.bpcsPlotPredictive <- function(jaspResults, dataset, options, fit, position, base = c("priorAndPosteriorPredictivePlotsPosteriorPredictiveDistribution", "priorAndPosteriorPredictivePlotsPriorPredictiveDistribution")) {

  base <- match.arg(base)
  isPrior <- base == "priorAndPosteriorPredictivePlotsPriorPredictiveDistribution"

  if (!options[[base]] || !is.null(jaspResults[[base]]))
    return()

  plot <- createJaspPlot(
    title = if (isPrior) gettext("Prior Predictive Distribution") else gettext("Posterior Predictive Distribution"),
    width = 600,
    height = 400,
    position = position,
    dependencies = c(
    .bpcsDefaultDeps(options, prior = isPrior), .bpcsMcmcDeps(),
    if (options[["advancedEstimationMethod"]] == "integration") .bpcsPredictiveSampleOption(isPrior),
    base,
    paste0(base, "PointEstimate"),
    paste0(base, "PointEstimateType"),
    paste0(base, "Ci"),
    paste0(base, "CiType"),
    paste0(base, "CiMass"),
    paste0(base, "CiLower"),
    paste0(base, "CiUpper")
  ))

  jaspResults[[base]] <- plot

  ready <- if (isPrior) .bpcsSpecificationsReady(options) else .bpcsIsReady(options)
  if (!ready || is.null(fit) || jaspResults$getError()) return()

  if (!is.null(fit[["error"]])) {
    plot$setError(fit[["error"]])
    return()
  }

  tryCatch({
    predictive <- .bpcsPredictiveSamples(jaspResults, dataset, options, fit, base)
    if (!is.null(predictive$error)) stop(predictive$error, call. = FALSE)
    measurement <- if (nzchar(options[["measurement"]])) jaspBase::decodeColNames(options[["measurement"]]) else gettext("Measurement")
    plot$plotObject <- jaspGraphs::createJaspPlotRecipe(.bpcsMakePredictivePlot, list(
      predictiveSamples = predictive$samples,
      measurement       = measurement,
      options           = .bpcsOptionsStartingWith(options, base),
      base              = base
    ))
  }, error = function(e) {
    plot$setError(
      if (isPrior) gettextf("Unexpected error in Prior predictive distribution: %s", e$message)
      else gettextf("Unexpected error in Posterior predictive distribution: %s", e$message)
    )
  })
}

.bpcsPredictiveSamples <- function(jaspResults, dataset, options, fit, base) {
  key <- paste0(base, "Samples")
  if (!is.null(jaspResults[[key]])) return(jaspResults[[key]]$object)
  isPrior <- base == "priorAndPosteriorPredictivePlotsPriorPredictiveDistribution"
  state <- createJaspState()
  jaspResults[[key]] <- state
  fallback <- FALSE
  mcmcFit <- NULL
  state$object <- tryCatch({
    if (!is.null(fit$error)) stop(fit$error, call. = FALSE)
    samples <- tryCatch({
      jaspBase::.setSeedJASP(options)
      if (fit$rawfit$method == "integration")
        qc::extract_predictive_samples(fit$rawfit, n_samples = options[[.bpcsPredictiveSampleOption(isPrior)]])
      else qc::extract_predictive_samples(fit$rawfit)
    }, error = function(e) {
      if (fit$rawfit$method != "integration") stop(e)
      fallback <<- TRUE
      x <- if (!isPrior && !is.null(dataset) && ncol(dataset) > 0L) dataset[[1L]] else NULL
      mcmcFit <<- .bpcsFit(x, options, prior = fit$rawfit$prior,
                         samplePriors = isPrior, method = "mcmc")
      jaspBase::.setSeedJASP(options)
      qc::extract_predictive_samples(mcmcFit)
    })
    list(samples = samples, fallback = fallback, mcmcFit = mcmcFit, error = NULL)
  }, error = function(e) list(samples = NULL, fallback = fallback, mcmcFit = mcmcFit, error = conditionMessage(e)))
  state$dependOn(c(
    .bpcsStateDeps(options, prior = isPrior, mcmc = fallback || options[["advancedEstimationMethod"]] == "mcmc"),
    if (options[["advancedEstimationMethod"]] == "integration") .bpcsPredictiveSampleOption(isPrior)
  ))
  state$object
}

.bpcsMakePredictivePlot <- function(predictiveSamples, measurement, options, base) {
  plt <- jaspGraphs::jaspHistogram(
    predictiveSamples,
    xName = measurement,
    density = TRUE
  )

  # Calculate density for positioning elements above histogram
  dens <- stats::density(predictiveSamples)
  maxDensity <- max(dens$y)
  pointLabel <- intervalLabel <- NULL

  # Add point estimate if requested
  if (options[[paste0(base, "PointEstimate")]]) {
    pointEstimateType <- options[[paste0(base, "PointEstimateType")]]
    pointEstimate <- switch(pointEstimateType,
      "mean"   = mean(predictiveSamples),
      "median" = stats::median(predictiveSamples),
      "mode"   = dens$x[which.max(dens$y)]
    )
    pointLabel <- gettextf("%1$s = %2$.3f",
      switch(pointEstimateType, mean = gettext("Mean"), median = gettext("Median"), mode = gettext("Mode")),
      pointEstimate)
    plt <- plt + ggplot2::geom_point(
      data = data.frame(x = pointEstimate, y = 0),
      ggplot2::aes(x = .data$x, y = .data$y),
      size = 3,
      inherit.aes = FALSE
    )
  }

  # Add CI if requested
  if (options[[paste0(base, "Ci")]]) {
    ciType <- options[[paste0(base, "CiType")]]

    ciInterval <- if (ciType == "custom") {
      c(options[[paste0(base, "CiLower")]],
        options[[paste0(base, "CiUpper")]])
    } else {
      ciMass <- options[[paste0(base, "CiMass")]]
      if (ciType == "central") {
        stats::quantile(predictiveSamples, probs = c((1 - ciMass) / 2, (1 + ciMass) / 2))
      } else if (ciType == "HPD") {
        HDInterval::hdi(predictiveSamples, credMass = ciMass)
      }
    }

    boundsLabel <- sprintf("[%.3f, %.3f]", ciInterval[1], ciInterval[2])
    intervalLabel <- switch(ciType,
      custom = gettextf("P(%1$.3f \u2264 x \u2264 %2$.3f) = %3$.1f%%",
        ciInterval[1], ciInterval[2],
        100 * mean(predictiveSamples >= ciInterval[1] & predictiveSamples <= ciInterval[2])),
      central = gettextf("%1$s%% CI: %2$s", format(100 * ciMass, trim = TRUE), boundsLabel),
      HPD = bquote(.(gettextf("%s%%", format(100 * ciMass, trim = TRUE)))~CI[HPD]*": "*.(boundsLabel))
    )

    # Position errorbar above both the histogram and its density estimate.
    histogramHeight <- max(ggplot2::ggplot_build(plt)$data[[1]]$y, na.rm = TRUE)
    maxDensity <- max(maxDensity, histogramHeight)
    yPosition <- maxDensity * 1.1
    plt <- plt + ggplot2::geom_errorbarh(
      data = data.frame(x = mean(ciInterval), xmin = ciInterval[1], xmax = ciInterval[2], y = yPosition),
      ggplot2::aes(x = .data$x, xmin = .data$xmin, xmax = .data$xmax, y = .data$y),
      height = maxDensity * 0.05,
      linewidth = 0.75,
      inherit.aes = FALSE
    )
  }

  annotation <- if (is.null(pointLabel)) intervalLabel else if (is.null(intervalLabel)) pointLabel else
    bquote(.(pointLabel)*"; "*.(intervalLabel))
  plt + ggplot2::labs(subtitle = annotation) +
    ggplot2::theme(plot.subtitle = ggplot2::element_text(hjust = 0.5, size = jaspGraphs::graphOptions("fontsize")))
}
