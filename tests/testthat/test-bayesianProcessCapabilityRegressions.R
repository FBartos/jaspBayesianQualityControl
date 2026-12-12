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
