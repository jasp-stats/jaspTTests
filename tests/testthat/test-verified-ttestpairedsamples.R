context("Paired Samples TTest -- Verification project")

# does not test
# - missing values exclusion
# - error handling of plots


# https://jasp-stats.github.io/jasp-verification-project/t-tests.html#paired-samples-t-test
test_that("Main table results match R, SPSS, SAS and MiniTab", {
  options <- jaspTools::analysisOptions("TTestPairedSamples")
  options$pairs <- list(c("Husband", "Wife"))
  options$meanDifference <- TRUE
  options$meanDifferenceCi <- TRUE
  results <- jaspTools::runAnalysis("TTestPairedSamples", "Pairedsamplettest.csv", options)

  resultTable <- results$results$ttest

  jaspTools::expect_snapshot_table(resultTable, "paired-samples-t-test")
})


# https://jasp-stats.github.io/jasp-verification-project/t-tests.html#wilcoxon-test
test_that("Wilcoxon results match R, SPSS, SAS and MiniTab", {
  options <- jaspTools::analysisOptions("TTestPairedSamples")
  options$pairs <- list(c("Control", "Treatment."))
  options$student <- FALSE
  options$wilcoxon <- TRUE

  results <- jaspTools::runAnalysis("TTestPairedSamples", "Wilcoxon.csv", options)

  # Main Table
  resultTable <- results$results$ttest

  jaspTools::expect_snapshot_table(resultTable, "wilcoxon-results-match-r-spss-sas-and-mini-tab")
})
