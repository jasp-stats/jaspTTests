context("Library: Directed Reading Activities")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in inst/examples/.

test_that("TTestIndependentSamples (analysis 1) results match", {

  # Load from JASP example file
  jaspFile <- jaspTools::examplePath("Directed Reading Activities.jasp", source = "library")
  opts <- jaspTools::analysisOptions(jaspFile)[[1]]
  dataset <- jaspTools::extractDatasetFromJASPFile(jaspFile)

  # Run analysis
  set.seed(1)
  results <- jaspTools::runAnalysis("TTestIndependentSamples", dataset, opts)

  snapshotTableNode <- results[["results"]][["AssumptionChecks"]][["collection"]][["AssumptionChecks_equalityVariance"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-1-assumption-checks-equality-variance")

  snapshotTableNode <- results[["results"]][["AssumptionChecks"]][["collection"]][["AssumptionChecks_ttestNormalTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-1-assumption-checks-t-test-normal")

  snapshotTableNode <- results[["results"]][["ttest"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-1-t-test")

  plotName <- results[["results"]][["ttestDescriptives"]][["collection"]][["ttestDescriptives_plots"]][["collection"]][["ttestDescriptives_plots_drp"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_drp")

  snapshotTableNode <- results[["results"]][["ttestDescriptives"]][["collection"]][["ttestDescriptives_table"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-1-t-test-descriptives")

})

