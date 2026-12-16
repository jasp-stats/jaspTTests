context("Library: Stereograms")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in inst/examples/.

test_that("TTestBayesianIndependentSamples (analysis 2) results match", {

  # Load from JASP example file
  jaspFile <- jaspTools::examplePath("Stereograms.jasp", source = "library")
  opts <- jaspTools::analysisOptions(jaspFile)[[2]]
  dataset <- jaspTools::extractDatasetFromJASPFile(jaspFile)

  # Run analysis
  set.seed(1)
  results <- jaspTools::runAnalysis("TTestBayesianIndependentSamples", dataset, opts)

  plotName <- results[["results"]][["descriptivesContainer"]][["collection"]][["descriptivesContainer_plots"]][["collection"]][["descriptivesContainer_plots_logFuseTime"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-2_figure-1_logfusetime")

  plotName <- results[["results"]][["ttestContainer"]][["collection"]][["ttestContainer_inferentialPlots"]][["collection"]][["ttestContainer_inferentialPlots_logFuseTime"]][["collection"]][["ttestContainer_inferentialPlots_logFuseTime_priorAndPosteriorPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-2_figure-2_prior-and-posterior")

  plotName <- results[["results"]][["ttestContainer"]][["collection"]][["ttestContainer_inferentialPlots"]][["collection"]][["ttestContainer_inferentialPlots_logFuseTime"]][["collection"]][["ttestContainer_inferentialPlots_logFuseTime_robustnessPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-2_figure-3_bayes-factor-robustness-check")

  snapshotTableNode <- results[["results"]][["ttestContainer"]][["collection"]][["ttestContainer_ttestTable"]]
  table <- snapshotTableNode[["data"]]
  # The reported integration error differed by 1.2e-8 relative on macOS.
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-t-test",
                                  columns = list(error = list(rtol = 1.5e-8)))

})

