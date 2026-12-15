context("Other: secom100")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in tests/testthat/jaspfiles/other/.

test_that("bayesianProcessCapabilityStudies results match", {

  # Load from JASP example file
  jaspFile <- testthat::test_path("jaspfiles", "other", "secom100.jasp")
  opts <- jaspTools::analysisOptions(jaspFile)
  dataset <- jaspTools::extractDatasetFromJASPFile(jaspFile)

  # Run analysis
  set.seed(1)
  results <- jaspTools::runAnalysis("bayesianProcessCapabilityStudies", dataset, opts)

  snapshotTableNode <- results[["results"]][["bpcsCapabilityTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "bpcs-capability")

  snapshotTableNode <- results[["results"]][["bpcsIntervalTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "bpcs-interval")

  plotName <- results[["results"]][["statisticsProcessOverview"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_process-overview")

})

