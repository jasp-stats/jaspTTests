context("Independent Samples TTest -- Verification project")

# does not test
# - missing values exclusion
# - error handling of plots


options <- jaspTools::analysisOptions("TTestIndependentSamples")
options$dependent <- "Score"
options$group <- "Group"
options$group.types <- "nominal"
options$student <- TRUE
options$welch <- TRUE
options$mannWhitneyU <- FALSE
options$meanDifference <- TRUE
options$meanDifferenceCi <- TRUE
options$descriptives <- TRUE

results <- jaspTools::runAnalysis("TTestIndependentSamples", "IndependentSamplettest.csv", options)

# https://jasp-stats.github.io/jasp-verification-project/t-tests.html#independent-samples-t-test
test_that("Main table results match R, SPSS, SAS and Minitab 1", {
  resultTable <- results$results$ttest

  jaspTools::expect_snapshot_table(resultTable, "independent-samples-t-test")
})

# https://jasp-stats.github.io/jasp-verification-project/t-tests.html#independent-samples-t-test
test_that("Descriptives table results match R, SPSS, SAS and Minitab 1", {
  # Descriptives
  resultTable <- results$results$ttestDescriptives$collection$ttestDescriptives_table

  jaspTools::expect_snapshot_table(resultTable, "descriptives-table-results-match-r-spss-sas-and-minitab-1")
})

# https://jasp-stats.github.io/jasp-verification-project/t-tests.html#mann-whitney-test
test_that("Mann-Whitney U table results match R, SPSS, SAS and MiniTab", {
  options <- jaspTools::analysisOptions("TTestIndependentSamples")
  options$dependent <- "Score"
  options$group <- "Group"
  options$student <- FALSE
  options$welch <- FALSE
  options$mannWhitneyU <- TRUE

  results <- jaspTools::runAnalysis("TTestIndependentSamples", "MannWhitney.csv", options)

  # Main table
  resultTable <- results$results$ttest

  jaspTools::expect_snapshot_table(resultTable, "mann-whitney-u-table-results-match-r-spss-sas-and-mini-tab")
})
