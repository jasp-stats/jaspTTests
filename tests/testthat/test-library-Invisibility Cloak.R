context("Library: Invisibility Cloak")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in inst/examples/.

test_that("TTestIndependentSamples results match", {

  # Load from JASP example file
  jaspFile <- jaspTools::examplePath("Invisibility Cloak.jasp", source = "library")
  opts <- jaspTools::analysisOptions(jaspFile)
  dataset <- jaspTools::extractDatasetFromJASPFile(jaspFile)

  # Run analysis
  set.seed(1)
  results <- jaspTools::runAnalysis("TTestIndependentSamples", dataset, opts)

  snapshotTableNode <- results[["results"]][["AssumptionChecks"]][["collection"]][["AssumptionChecks_equalityVariance"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "assumption-checks-equality-variance")

  snapshotTableNode <- results[["results"]][["AssumptionChecks"]][["collection"]][["AssumptionChecks_ttestNormalTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "assumption-checks-t-test-normal")

  snapshotTableNode <- results[["results"]][["ttest"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "t-test")

  plotName <- results[["results"]][["ttestDescriptives"]][["collection"]][["ttestDescriptives_plots"]][["collection"]][["ttestDescriptives_plots_Mischief"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_mischief")

  snapshotTableNode <- results[["results"]][["ttestDescriptives"]][["collection"]][["ttestDescriptives_table"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "t-test-descriptives")

})

