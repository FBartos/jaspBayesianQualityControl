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
