context("Library: Missing Data")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in the module's inst/examples/ folder.

test_that("TTestBayesianPairedSamples (analysis 1) results match", {

  # Run the R syntax of analysis 1 of the JASP example file on the data of the file
  jaspFile <- jaspTools::examplePath("Missing Data.jasp", source = "library")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspTTests::TTestBayesianPairedSamples(
          data = NULL,
          version = "0.96.5",
          pairs = list(c("varA", "varB"), c("varB", "varC"), c("varC", "varD"), c("varD", "varE"), c("varE", "varF"))))

  snapshotTableNode <- results[["results"]][["ttestContainer"]][["collection"]][["ttestContainer_ttestTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-1-t-test")

})

test_that("TTestBayesianPairedSamples (analysis 2) results match", {

  # Run the R syntax of analysis 2 of the JASP example file on the data of the file
  jaspFile <- jaspTools::examplePath("Missing Data.jasp", source = "library")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspTTests::TTestBayesianPairedSamples(
          data = NULL,
          version = "0.96.5",
          naAction = "listwise",
          pairs = list(c("varA", "varB"), c("varB", "varC"), c("varC", "varD"), c("varD", "varE"))))

  snapshotTableNode <- results[["results"]][["ttestContainer"]][["collection"]][["ttestContainer_ttestTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-t-test")

})

test_that("TTestBayesianIndependentSamples (analysis 3) results match", {

  # Run the R syntax of analysis 3 of the JASP example file on the data of the file
  jaspFile <- jaspTools::examplePath("Missing Data.jasp", source = "library")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspTTests::TTestBayesianIndependentSamples(
          data = NULL,
          version = "0.96.5",
          formula =  ~ varA + varB + varC,
          descriptives = TRUE,
          group = ~ Group))

  snapshotTableNode <- results[["results"]][["descriptivesContainer"]][["collection"]][["descriptivesContainer_table"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-3-descriptives")

  snapshotTableNode <- results[["results"]][["ttestContainer"]][["collection"]][["ttestContainer_ttestTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-3-t-test")

})

test_that("TTestBayesianIndependentSamples (analysis 4) results match", {

  # Run the R syntax of analysis 4 of the JASP example file on the data of the file
  jaspFile <- jaspTools::examplePath("Missing Data.jasp", source = "library")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspTTests::TTestBayesianIndependentSamples(
          data = NULL,
          version = "0.96.5",
          formula =  ~ varA + varB + varC,
          descriptives = TRUE,
          group = ~ Group,
          naAction = "listwise"))

  snapshotTableNode <- results[["results"]][["descriptivesContainer"]][["collection"]][["descriptivesContainer_table"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-4-descriptives")

  snapshotTableNode <- results[["results"]][["ttestContainer"]][["collection"]][["ttestContainer_ttestTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-4-t-test")

})

