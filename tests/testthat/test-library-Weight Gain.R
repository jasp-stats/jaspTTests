context("Library: Weight Gain")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in inst/examples/.

test_that("TTestOneSample (analysis 2) results match", {

  # Load from JASP example file
  jaspFile <- jaspTools::examplePath("Weight Gain.jasp", source = "library")
  opts <- jaspTools::analysisOptions(jaspFile)[[2]]
  dataset <- jaspTools::extractDatasetFromJASPFile(jaspFile)

  # Run analysis
  set.seed(1)
  results <- jaspTools::runAnalysis("TTestOneSample", dataset, opts)

  snapshotTableNode <- results[["results"]][["AssumptionChecks"]][["collection"]][["AssumptionChecks_ttestNormalTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-assumption-checks-t-test-normal")

  snapshotTableNode <- results[["results"]][["ttest"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-t-test")

})

