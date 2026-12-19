# bayesianProcessCapabilityPpm ----
local({
test_that("PPM criteria use the separate decreasing bounds and include zero", {
  options <- jaspTools::analysisOptions("bayesianProcessCapabilityStudies")
  criteria <- jaspBayesianQualityControl:::.bpcsProcessCriteria(options, "PPM")
  expect_equal(criteria$values, c(.002, 6.795, 66, 2700))
  expect_identical(criteria$keys, as.character(5:1))
  expect_true(criteria$lowerIsBetter)
  expect_equal(criteria$lower[1L], 0)
  expect_equal(criteria$upper[5L], 1e6)
  metrics <- structure(list(PPM = c(0, .002, 6.795, 2701)), class = "capability_metrics")
  probabilities <- qc::extract_interval_probabilities(metrics, c(-Inf, criteria$values, Inf), "PPM")$PPM
  expect_equal(probabilities, c(.5, .25, 0, 0, .25))
  options$processCriteria[[2L]]$ppmBound <- 3000
  expect_error(jaspBayesianQualityControl:::.bpcsProcessCriteria(options, "PPM"), "must decrease")
})

test_that("PPM renders separately from Cpk and honors sequential and predictive options", {
  options <- jaspTools::analysisOptions("bayesianProcessCapabilityStudies")
  options$measurement <- "measurement"
  options$capabilitySpecificationLowerLimit <- "8"
  options$capabilitySpecificationTargetValue <- "10"
  options$capabilitySpecificationUpperLimit <- "12"
  options$statisticsMetricsPPM <- TRUE
  options$statisticsIntervalTable <- TRUE
  options$statisticsProcessOverview <- TRUE
  options$statisticsProcessOverviewCapabilityMetric <- "PPM"
  options$statisticsProcessOverviewSequentialUpdatesBinsValue <- 1
  options$priorAndPosteriorInferencePriorDistribution <- TRUE
  options$priorAndPosteriorInferencePosteriorDistribution <- TRUE
  options$priorAndPosteriorInferencePosteriorDistributionShowPriorDistribution <- TRUE
  options$sequentialAnalysisPointEstimatePlot <- TRUE
  options$sequentialAnalysisIntervalEstimatePlot <- TRUE
  options$sequentialAnalysisSequentialUpdates <- "observationsPerBin"
  options$sequentialAnalysisSequentialUpdatesObservationsPerBinValue <- 6
  options$priorAndPosteriorPredictivePlotsPriorPredictiveDistribution <- TRUE
  options$advancedPriorPredictiveSamples <- 137
  options$setSeed <- TRUE
  options$seed <- 51
  dataset <- data.frame(measurement = c(9, 10.1, 11, 9.5, 10.5, 8.8, 11.2, 10.2, 10.8, 9.3))
  result <- jaspTools::runAnalysis("bayesianProcessCapabilityStudies", dataset, options, view = FALSE, quiet = TRUE)
  expect_equal(result$status, "complete")
  table <- result$results[["bpcsIntervalTable"]]
  expect_identical(unname(vapply(table$data, function(x) x[["metric"]], character(1))), c("Cpk", "PPM"))
  expect_match(table$footnotes[[2L]]$text, "PPM intervals")

  plot <- function(key) {
    output <- result$results[[key]]
    expect_true(is.null(output[["error"]]), info = key)
    jaspGraphs::materializeJaspPlotRecipe(result$state$figures[[output$data]]$obj)
  }
  posterior <- plot("priorAndPosteriorInferencePosteriorDistribution")$subplots
  expect_length(posterior, 2)
  expect_equal(ggplot2::get_labs(posterior[[2L]])$y, "Density per log10 unit")
  expect_false(any(grepl("e[+-]", posterior[[2L]]$scales$get_scales("x")$labels)))
  priorStyle <- function(panel, key) {
    unname(ggplot2::ggplot_build(panel)$plot$scales$get_scales("linetype")$map(key))
  }
  expect_identical(priorStyle(posterior[[1L]], "prior"), "dashed")
  expect_identical(priorStyle(posterior[[2L]], "Prior"), "dashed")
  prior <- plot("priorAndPosteriorInferencePriorDistribution")$subplots
  expect_equal(ggplot2::get_labs(prior[[2L]])$y, "Density per log10 unit")
  overview <- plot("statisticsProcessOverview")$subplots
  expect_match(ggplot2::get_labs(overview[[3L]])$title, "P(PPM ≤", fixed = TRUE)
  expect_equal(ggplot2::get_labs(overview[[4L]])$y, "Density per log10 unit")
  expect_identical(priorStyle(overview[[2L]], "Prior"), "dashed")

  point <- plot("sequentialAnalysisPointEstimatePlot")$subplots[[2L]]
  interval <- plot("sequentialAnalysisIntervalEstimatePlot")$subplots[[2L]]
  expect_equal(unique(point$data$n), c(3, 9, 10))
  expect_equal(unique(interval$data$n), c(3, 9, 10))
  expect_equal(result$results[["sequentialAnalysisPointEstimatePlot"]]$width, 1200)
  expect_equal(result$results[["sequentialAnalysisIntervalEstimatePlot"]]$height, 400)
  expect_equal(ggplot2::get_labs(point)$y, "Mean")
  expect_equal(interval$scales$get_scales("y")$limits, c(0, 1))
  predictive <- plot("priorAndPosteriorPredictivePlotsPriorPredictiveDistribution")
  expect_equal(sum(ggplot2::get_layer_data(predictive)$count), 137)
  expect_null(ggplot2::get_labs(predictive)$caption)
})
})

# bayesianProcessCapabilityRegressions ----
local({
capabilityRegressionOptions <- function() {
  options <- jaspTools::analysisOptions("bayesianProcessCapabilityStudies")
  modifyList(options, list(
    measurement = "x",
    capabilitySpecificationLowerLimit = "-3",
    capabilitySpecificationTargetValue = "0",
    capabilitySpecificationUpperLimit = "3"
  ))
}

runCapabilityRegression <- function(x, options) {
  jaspTools::runAnalysis("bayesianProcessCapabilityStudies", data.frame(x = x),
                         options, view = FALSE, quiet = TRUE)
}

capabilityRegressionPlot <- function(result, name) {
  element <- result$results[[name]]
  expect_true(is.null(element[["error"]]), info = name)
  jaspGraphs::materializeJaspPlotRecipe(result$state$figures[[element$data]]$obj)
}

test_that("Normal MCMC can draw both default-prior plots", {
  options <- modifyList(capabilityRegressionOptions(), list(
    measurement = "",
    advancedEstimationMethod = "mcmc",
    advancedMcmcSettingsIterations = 300L,
    advancedMcmcSettingsWarmup = 100L,
    priorAndPosteriorInferencePriorDistribution = TRUE,
    priorAndPosteriorPredictivePlotsPriorPredictiveDistribution = TRUE,
    setSeed = TRUE,
    seed = 41L
  ))
  prior <- "priorAndPosteriorInferencePriorDistribution"
  predictive <- "priorAndPosteriorPredictivePlotsPriorPredictiveDistribution"
  result <- runCapabilityRegression(c(-1, 0, 1), options)
  expect_s3_class(capabilityRegressionPlot(result, prior), "ggplot")
  plot <- capabilityRegressionPlot(result, predictive)
  expect_equal(sum(ggplot2::get_layer_data(plot)$count), 300)
  expect_null(ggplot2::get_labs(plot)$caption)

  options$dataDistribution <- "studentT"
  result <- runCapabilityRegression(c(-1, 0, 1), options)
  expect_match(result$results[[prior]]$error$errorMessage, "[Ii]mproper")
})

test_that("a measurement error still allows independent prior plots", {
  options <- modifyList(capabilityRegressionOptions(), list(
    priorAndPosteriorInferencePriorDistribution = TRUE,
    priorAndPosteriorPredictivePlotsPriorPredictiveDistribution = TRUE,
    priorAndPosteriorInferencePosteriorDistribution = TRUE,
    sequentialAnalysisPointEstimatePlot = TRUE,
    statisticsIntervalTable = TRUE
  ))
  prior <- "priorAndPosteriorInferencePriorDistribution"
  predictive <- "priorAndPosteriorPredictivePlotsPriorPredictiveDistribution"
  result <- runCapabilityRegression(c(Inf, 0, 1), options)
  for (key in c("bpcsCapabilityTable", "bpcsIntervalTable",
                "priorAndPosteriorInferencePosteriorDistribution", "sequentialAnalysisPointEstimatePlot")) {
    expect_match(result$results[[key]]$error$errorMessage, "Measurements must be finite")
  }
  expect_s3_class(capabilityRegressionPlot(result, prior), "ggplot")
  expect_s3_class(capabilityRegressionPlot(result, predictive), "ggplot")

  options$priorDistribution <- "unitInformation"
  result <- runCapabilityRegression(c(Inf, 0, 1), options)
  expect_match(result$results[[prior]]$error$errorMessage, "requires at least two finite measurements")
  expect_match(result$results[[predictive]]$error$errorMessage, "requires at least two finite measurements")
})

test_that("cumulative plots reuse fits and mark infinite estimates beside finite ones", {
  options <- modifyList(capabilityRegressionOptions(), list(
    priorDistribution = "jeffreys",
    statisticsMetricsCp = TRUE,
    statisticsMetricsCpk = FALSE,
    statisticsProcessOverview = TRUE,
    statisticsProcessOverviewSensitivityAnalysisPrior = "Jeffreys",
    statisticsProcessOverviewSequentialUpdatesBinsValue = 3L,
    sequentialAnalysisPointEstimatePlot = TRUE,
    sequentialAnalysisSequentialUpdatesBinsValue = 3L,
    sequentialAnalysisShowProcessCriteria = FALSE
  ))
  x <- c(0, 0, 0, .02, -.03, .04, -.01, .03, -.02, .01)
  sampleSizes <- integer()
  fit <- qc::bpc
  testthat::local_mocked_bindings(
    bpc = function(x, ..., sample_priors = FALSE) {
      if (!sample_priors) sampleSizes <<- c(sampleSizes, length(x))
      fit(x, ..., sample_priors = sample_priors)
    },
    .package = "qc"
  )

  result <- runCapabilityRegression(x, options)
  expect_equal(sampleSizes, c(10L, 3L, 6L))
  point <- capabilityRegressionPlot(result, "sequentialAnalysisPointEstimatePlot")
  built <- ggplot2::ggplot_build(point)
  layer <- function(geom) which(vapply(point$layers, function(x) inherits(x$geom, geom), logical(1)))
  line <- built$data[[layer("GeomLine")]]
  marker <- built$data[[layer("GeomText")]]
  expect_equal(line$x, c(6, 10))
  expect_true(all(is.finite(line$y)))
  expect_equal(tail(line$y, 1L), result$results$bpcsCapabilityTable$data[[1L]]$mean)
  expect_equal(marker$x, 3)
  expect_equal(marker$label, "\u221E")
})

test_that("splitting a PPM density at a threshold conserves its area", {
  options <- modifyList(capabilityRegressionOptions(), list(
    capabilitySpecificationLowerLimit = "-10",
    capabilitySpecificationUpperLimit = "10",
    priorDistribution = "jeffreys",
    statisticsProcessOverviewSensitivityAnalysisPrior = "Jeffreys",
    statisticsProcessOverviewCapabilityMetric = "PPM",
    statisticsProcessOverviewThreshold = "1.33",
    statisticsProcessOverviewSequentialUpdatesBinsValue = 1L,
    statisticsProcessOverview = TRUE,
    statisticsMetricsPPM = TRUE
  ))
  result <- runCapabilityRegression(c(-1, 0, 1), options)
  panels <- capabilityRegressionPlot(result, "statisticsProcessOverview")$subplots
  caption <- strsplit(ggplot2::get_labs(panels[[2L]])$caption, "\n")[[1L]]
  expect_true(all(nchar(caption) <= 64L))
  area <- function(data) sum(diff(data$x) * (head(data$density, -1L) + tail(data$density, -1L)) / 2)
  for (i in c(2L, 4L)) {
    panel <- panels[[i]]
    layer <- Filter(function(x) inherits(x$geom, "GeomArea"), panel$layers)[[1L]]
    if (i == 4L) {
      for (prior in levels(panel$data$prior)) {
        pieces <- layer$data[layer$data$prior == prior, ]
        original <- panel$data[panel$data$prior == prior, ]
        expect_equal(sum(vapply(split(pieces, pieces$region), area, numeric(1))),
                     area(original), tolerance = 1e-10)
      }
    } else {
      expect_equal(sum(vapply(split(layer$data, layer$data$region), area, numeric(1))),
                   area(panel$data), tolerance = 1e-10)
    }
  }
})

test_that("custom PPM axes within one decade have labeled ticks", {
  for (y in c(FALSE, TRUE)) {
    scale <- jaspBayesianQualityControl:::.bpcsPpmAxis(numeric(), log10(c(20, 80)), y = y)
    expect_equal(10^scale$breaks, c(20, 40, 60, 80))
    expect_equal(scale$labels, c("20", "40", "60", "80"))
  }
})
})

# bayesianProcessCapabilityStudies ----
local({
context("Bayesian Process Capability Studies")

datasetPath <- testthat::test_path("datasets", "processCapability.csv")

getOptions <- function(...) {
  options <- jaspTools::analysisOptions("bayesianProcessCapabilityStudies")
  options$measurement                        <- "measurement"
  options$capabilitySpecificationLowerLimit  <- "8"
  options$capabilitySpecificationTargetValue <- "10"
  options$capabilitySpecificationUpperLimit  <- "12"
  modifyList(options, list(...))
}

runBpcs <- function(options, dataset = datasetPath) {
  set.seed(1)
  jaspTools::runAnalysis("bayesianProcessCapabilityStudies", dataset, options, view = FALSE, quiet = TRUE)
}

getPlot <- function(results, name) {
  results[["state"]][["figures"]][[results[["results"]][[name]][["data"]]]][["obj"]]
}

footnotes <- function(table) {
  vapply(table[["footnotes"]], function(footnote) footnote[["text"]], character(1))
}

# Numerical integration with the default (DCSI) prior and all outputs that do not need MCMC ----
options <- getOptions(
  statisticsMetricsCp                                                 = TRUE,
  statisticsMetricsCpu                                                = TRUE,
  statisticsMetricsCpl                                                = TRUE,
  statisticsMetricsCpc                                                = TRUE,
  statisticsMetricsCpm                                                = TRUE,
  statisticsIntervalTable                                             = TRUE,
  timeSeriesPlot                                                      = TRUE,
  priorAndPosteriorInferencePosteriorDistribution                     = TRUE,
  priorAndPosteriorInferencePosteriorDistributionShowPriorDistribution = TRUE,
  statisticsProcessOverview                                           = TRUE,
  sequentialAnalysisPointEstimatePlot                                 = TRUE
)
results <- runBpcs(options)

test_that("Capability table results match", {
  table <- results[["results"]][["bpcsCapabilityTable"]]
  jaspTools::expect_snapshot_table(table, "capability")
})

test_that("Interval table results match", {
  # Capability-index probabilities use right = FALSE. Each finite upper
  # cutoff belongs to the next interval, so these labels end in ")".
  table <- results[["results"]][["bpcsIntervalTable"]]
  jaspTools::expect_snapshot_table(table, "interval")
})

test_that("Time series plot matches", {
  jaspTools::expect_equal_plots(getPlot(results, "timeSeriesPlot"), "time-series")
})

test_that("Posterior distribution plot matches", {
  jaspTools::expect_equal_plots(getPlot(results, "priorAndPosteriorInferencePosteriorDistribution"), "posterior-distribution")
})

test_that("Process overview plot matches", {
  jaspTools::expect_equal_plots(getPlot(results, "statisticsProcessOverview"), "process-overview")
})

test_that("Sequential point estimate plot matches", {
  jaspTools::expect_equal_plots(getPlot(results, "sequentialAnalysisPointEstimatePlot"), "sequential-point-estimate")
})

# Other priors ----
test_that("Unit information prior gives the expected capability table", {
  results <- runBpcs(getOptions(priorDistribution = "unitInformation"))
  snapshotTableNode <- results[["results"]][["bpcsCapabilityTable"]]
  table   <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "unit-information-prior-gives-the-expected-capability-table")
})

test_that("Dependent custom prior gives the expected capability table", {
  results <- runBpcs(getOptions(
    priorDistribution                      = "custom",
    priorDistributionsCustomSpecification  = "dependent",
    priorDistributionsCustomDependentMeanMu = 10
  ))
  snapshotTableNode <- results[["results"]][["bpcsCapabilityTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "dependent-custom-prior-gives-the-expected-capability-table")
})

# MCMC draws differ across platforms, so only check that the outputs are filled ----
test_that("MCMC fit fills the capability and parameter tables", {
  results <- runBpcs(getOptions(
    advancedEstimationMethod       = "mcmc",
    advancedMcmcSettingsIterations = 1000L,
    advancedMcmcSettingsWarmup     = 500L,
    statisticsParameterEstimates   = TRUE
  ))
  expect_equal(results[["status"]], "complete")
  expect_length(results[["results"]][["bpcsCapabilityTable"]][["data"]], 1L)
  expect_length(results[["results"]][["parameterEstimates"]][["data"]], 2L)
})

test_that("Default prior is DCSI for both estimation methods", {
  mcmc <- runBpcs(getOptions(
    advancedEstimationMethod       = "mcmc",
    advancedMcmcSettingsIterations = 4000L,
    advancedMcmcSettingsWarmup     = 1000L
  ))
  integration <- results[["results"]][["bpcsCapabilityTable"]][["data"]]
  cpk <- function(table) Filter(function(row) row[["metric"]] == "Cpk", table)[[1L]]
  # Monte Carlo error of the posterior mean is about 0.002
  expect_equal(cpk(mcmc[["results"]][["bpcsCapabilityTable"]][["data"]])[["mean"]], cpk(integration)[["mean"]], tolerance = 0.02)

  studentT <- runBpcs(getOptions(
    dataDistribution               = "studentT",
    advancedEstimationMethod       = "mcmc",
    advancedMcmcSettingsIterations = 1000L,
    advancedMcmcSettingsWarmup     = 500L
  ))
  expect_equal(studentT[["status"]], "complete")
  expect_length(studentT[["results"]][["bpcsCapabilityTable"]][["data"]], 1L)
})

# Invalid input ----
test_that("Missing measurements are excluded with a footnote", {
  dataset <- read.csv(datasetPath)
  dataset$measurement[c(3, 7)] <- NA
  results <- runBpcs(getOptions(), dataset)
  table   <- results[["results"]][["bpcsCapabilityTable"]]
  expect_length(table[["data"]], 1L)
  expect_true("2 observations with missing measurements were excluded." %in% footnotes(table))
})

test_that("Infinite measurements give an error", {
  dataset <- read.csv(datasetPath)
  dataset$measurement[5] <- Inf
  results <- runBpcs(getOptions(), dataset)
  expect_match(results[["results"]][["bpcsCapabilityTable"]][["error"]][["errorMessage"]], "Measurements must be finite")
})

test_that("A lower limit above the upper limit gives an error", {
  results <- runBpcs(getOptions(capabilitySpecificationLowerLimit = "13"))
  expect_match(results[["results"]][["bpcsCapabilityTable"]][["error"]][["errorMessage"]], "`LSL` must be lower than `USL`")
})

test_that("Arithmetic specification limits are evaluated, other text is rejected", {
  results <- runBpcs(getOptions(capabilitySpecificationLowerLimit = "10 - 2*1"))
  jaspTools::expect_snapshot_table(results[["results"]][["bpcsCapabilityTable"]], "arithmetic-specification-limits-are-evaluated-other-text-is-rejected")

  results <- runBpcs(getOptions(capabilitySpecificationLowerLimit = "abc"))
  expect_equal(results[["status"]], "validationError")
  expect_match(results[["results"]][["errorMessage"]], "Lower limit must be a finite numeric value")
})

test_that("An improper prior cannot be shown as a prior distribution", {
  results <- runBpcs(getOptions(priorDistribution = "jeffreys", priorAndPosteriorInferencePriorDistribution = TRUE))
  expect_length(results[["results"]][["bpcsCapabilityTable"]][["data"]], 1L)
  expect_match(results[["results"]][["priorAndPosteriorInferencePriorDistribution"]][["error"]][["errorMessage"]], "improper")
})

test_that("Process criteria that do not increase give an error", {
  options <- getOptions(statisticsIntervalTable = TRUE)
  options$processCriteria[[2]]$rightBound <- 0.5
  results <- runBpcs(options)
  expect_match(results[["results"]][["bpcsIntervalTable"]][["error"]][["errorMessage"]], "must be larger than the previous one")
})

test_that("Without metrics the capability table asks for one and sequential plots stay empty", {
  results <- runBpcs(getOptions(statisticsMetricsCpk = FALSE, sequentialAnalysisPointEstimatePlot = TRUE))
  table   <- results[["results"]][["bpcsCapabilityTable"]]
  expect_true("Select at least one capability metric under Statistics > Metrics." %in% footnotes(table))
  expect_null(getPlot(results, "sequentialAnalysisPointEstimatePlot"))
})
})
