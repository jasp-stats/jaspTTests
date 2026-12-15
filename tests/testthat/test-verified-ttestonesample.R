context("One Sample TTest -- Verification project")


# https://jasp-stats.github.io/jasp-verification-project/t-tests.html#one-sample-t-test
test_that("Main table results match R, SPSS, SAS and MiniTab", {
  options <- jaspTools::analysisOptions("TTestOneSample")

  options$testValue <- 3
  options$meanDifference <- TRUE
  options$effectSize <- TRUE
  options$meanDifferenceCi <- TRUE
  options$effectSizeCi <- TRUE
  options$dependent <- "V1"

  results <- jaspTools::runAnalysis("TTestOneSample", "OSTT.csv", options)

  resultTable <- results$results$ttest

  jaspTools::expect_snapshot_table(resultTable, "one-sample-t-test")
})
