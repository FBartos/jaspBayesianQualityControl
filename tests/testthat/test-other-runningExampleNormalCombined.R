context("Other: runningExampleNormalCombined")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in tests/testthat/jaspfiles/other/.

test_that("bayesianProcessCapabilityStudies (analysis 1) results match", {

  # Load from JASP example file
  jaspFile <- testthat::test_path("jaspfiles", "other", "runningExampleNormalCombined.jasp")
  opts <- jaspTools::analysisOptions(jaspFile)[[1]]
  dataset <- jaspTools::extractDatasetFromJASPFile(jaspFile)

  # Run analysis
  set.seed(1)
  results <- jaspTools::runAnalysis("bayesianProcessCapabilityStudies", dataset, opts)

  snapshotTableNode <- results[["results"]][["bpcsCapabilityTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-1-bpcs-capability")

  snapshotTableNode <- results[["results"]][["bpcsIntervalTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-1-bpcs-interval")

  plotName <- results[["results"]][["priorAndPosteriorInferencePosteriorDistribution"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_posterior-distribution")

  plotName <- results[["results"]][["sequentialAnalysisPointEstimatePlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-2_sequential-analysis-point-estimate")

})

test_that("bayesianProcessCapabilityStudies (analysis 2) results match", {

  # Load from JASP example file
  jaspFile <- testthat::test_path("jaspfiles", "other", "runningExampleNormalCombined.jasp")
  opts <- jaspTools::analysisOptions(jaspFile)[[2]]
  dataset <- jaspTools::extractDatasetFromJASPFile(jaspFile)

  # Run analysis
  set.seed(1)
  results <- jaspTools::runAnalysis("bayesianProcessCapabilityStudies", dataset, opts)

  snapshotTableNode <- results[["results"]][["bpcsCapabilityTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-bpcs-capability")

  plotName <- results[["results"]][["sequentialAnalysisIntervalEstimatePlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-2_figure-1_sequential-analysis-interval-estimate")

})

test_that("bayesianProcessCapabilityStudies (analysis 3) results match", {

  # Load from JASP example file
  jaspFile <- testthat::test_path("jaspfiles", "other", "runningExampleNormalCombined.jasp")
  opts <- jaspTools::analysisOptions(jaspFile)[[3]]
  dataset <- jaspTools::extractDatasetFromJASPFile(jaspFile)

  # Run analysis
  set.seed(1)
  results <- jaspTools::runAnalysis("bayesianProcessCapabilityStudies", dataset, opts)

  snapshotTableNode <- results[["results"]][["bpcsCapabilityTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-3-bpcs-capability")

  snapshotTableNode <- results[["results"]][["bpcsIntervalTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-3-bpcs-interval")

  plotName <- results[["results"]][["priorAndPosteriorInferencePosteriorDistribution"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-3_figure-1_posterior-distribution")

})

test_that("bayesianProcessCapabilityStudies (analysis 4) results match", {

  # Load from JASP example file
  jaspFile <- testthat::test_path("jaspfiles", "other", "runningExampleNormalCombined.jasp")
  opts <- jaspTools::analysisOptions(jaspFile)[[4]]
  dataset <- jaspTools::extractDatasetFromJASPFile(jaspFile)

  # Run analysis
  set.seed(1)
  results <- jaspTools::runAnalysis("bayesianProcessCapabilityStudies", dataset, opts)

  snapshotTableNode <- results[["results"]][["bpcsCapabilityTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-4-bpcs-capability")

  snapshotTableNode <- results[["results"]][["bpcsIntervalTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-4-bpcs-interval")

  plotName <- results[["results"]][["priorAndPosteriorInferencePosteriorDistribution"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-4_figure-1_posterior-distribution")

})

test_that("bayesianProcessCapabilityStudies (analysis 5) results match", {

  # Load from JASP example file
  jaspFile <- testthat::test_path("jaspfiles", "other", "runningExampleNormalCombined.jasp")
  opts <- jaspTools::analysisOptions(jaspFile)[[5]]
  dataset <- jaspTools::extractDatasetFromJASPFile(jaspFile)

  # Run analysis
  set.seed(1)
  results <- jaspTools::runAnalysis("bayesianProcessCapabilityStudies", dataset, opts)

  snapshotTableNode <- results[["results"]][["bpcsCapabilityTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-5-bpcs-capability")

  snapshotTableNode <- results[["results"]][["bpcsIntervalTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-5-bpcs-interval")

  plotName <- results[["results"]][["priorAndPosteriorInferencePosteriorDistribution"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-5_figure-1_posterior-distribution")

})

test_that("bayesianProcessCapabilityStudies (analysis 6) results match", {

  # Load from JASP example file
  jaspFile <- testthat::test_path("jaspfiles", "other", "runningExampleNormalCombined.jasp")
  opts <- jaspTools::analysisOptions(jaspFile)[[6]]
  dataset <- jaspTools::extractDatasetFromJASPFile(jaspFile)

  # Run analysis
  set.seed(1)
  results <- jaspTools::runAnalysis("bayesianProcessCapabilityStudies", dataset, opts)

  snapshotTableNode <- results[["results"]][["bpcsCapabilityTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-6-bpcs-capability")

  snapshotTableNode <- results[["results"]][["bpcsIntervalTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-6-bpcs-interval")

})

