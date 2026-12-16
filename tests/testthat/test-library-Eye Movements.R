context("Library: Eye Movements")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in inst/examples/.

test_that("TTestBayesianIndependentSamples results match", {

  # Load from JASP example file
  jaspFile <- jaspTools::examplePath("Eye Movements.jasp", source = "library")
  opts <- jaspTools::analysisOptions(jaspFile)
  dataset <- jaspTools::extractDatasetFromJASPFile(jaspFile)

  # Run analysis
  set.seed(1)
  results <- jaspTools::runAnalysis("TTestBayesianIndependentSamples", dataset, opts)

  plotName <- results[["results"]][["descriptivesContainer"]][["collection"]][["descriptivesContainer_plots"]][["collection"]][["descriptivesContainer_plots_CriticalRecall"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_criticalrecall")

  snapshotTableNode <- results[["results"]][["descriptivesContainer"]][["collection"]][["descriptivesContainer_table"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "descriptives")

  plotName <- results[["results"]][["ttestContainer"]][["collection"]][["ttestContainer_inferentialPlots"]][["collection"]][["ttestContainer_inferentialPlots_CriticalRecall"]][["collection"]][["ttestContainer_inferentialPlots_CriticalRecall_priorAndPosteriorPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-2_prior-and-posterior")

  plotName <- results[["results"]][["ttestContainer"]][["collection"]][["ttestContainer_inferentialPlots"]][["collection"]][["ttestContainer_inferentialPlots_CriticalRecall"]][["collection"]][["ttestContainer_inferentialPlots_CriticalRecall_robustnessPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-3_bayes-factor-robustness-check")

  snapshotTableNode <- results[["results"]][["ttestContainer"]][["collection"]][["ttestContainer_ttestTable"]]
  table <- snapshotTableNode[["data"]]
  # The reported integration error differed by 1.1e-5 relative on macOS.
  jaspTools::expect_snapshot_table(snapshotTableNode, "t-test",
                                  columns = list(error = list(rtol = 1.2e-5)))

})

