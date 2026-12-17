context("Library: Kitchen Rolls")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in inst/examples/.

test_that("TTestBayesianIndependentSamples (analysis 1) results match", {

  # Load from JASP example file
  jaspFile <- jaspTools::examplePath("Kitchen Rolls.jasp", source = "library")
  opts <- jaspTools::analysisOptions(jaspFile)[[1]]
  dataset <- jaspTools::extractDatasetFromJASPFile(jaspFile)

  # Run analysis
  set.seed(1)
  results <- jaspTools::runAnalysis("TTestBayesianIndependentSamples", dataset, opts)

  snapshotTableNode <- results[["results"]][["descriptivesContainer"]][["collection"]][["descriptivesContainer_table"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-1-descriptives")

  plotName <- results[["results"]][["ttestContainer"]][["collection"]][["ttestContainer_inferentialPlots"]][["collection"]][["ttestContainer_inferentialPlots_mean_NEO"]][["collection"]][["ttestContainer_inferentialPlots_mean_NEO_priorAndPosteriorPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_prior-and-posterior")

  snapshotTableNode <- results[["results"]][["ttestContainer"]][["collection"]][["ttestContainer_ttestTable"]]
  table <- snapshotTableNode[["data"]]
  # The reported integration error differed by up to 5.4e-7 relative across platforms.
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-1-t-test",
                                  columns = list(error = list(rtol = 6e-7)))

})

test_that("TTestIndependentSamples (analysis 2) results match", {

  # Load from JASP example file
  jaspFile <- jaspTools::examplePath("Kitchen Rolls.jasp", source = "library")
  opts <- jaspTools::analysisOptions(jaspFile)[[2]]
  dataset <- jaspTools::extractDatasetFromJASPFile(jaspFile)

  # Run analysis
  set.seed(1)
  results <- jaspTools::runAnalysis("TTestIndependentSamples", dataset, opts)

  snapshotTableNode <- results[["results"]][["AssumptionChecks"]][["collection"]][["AssumptionChecks_equalityVariance"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-assumption-checks-equality-variance")

  snapshotTableNode <- results[["results"]][["AssumptionChecks"]][["collection"]][["AssumptionChecks_ttestNormalTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-assumption-checks-t-test-normal")

  snapshotTableNode <- results[["results"]][["ttest"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-t-test")

  snapshotTableNode <- results[["results"]][["ttestDescriptives"]][["collection"]][["ttestDescriptives_table"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-t-test-descriptives")

})

