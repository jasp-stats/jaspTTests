context("Independent Samples TTest")

# does not test
# - missing values exclusion
# - error handling of plots

test_that("Main table results match", {
  options <- initTTestOptions("TTestIndependentSamples")
  options$dependent <- "contNormal"
  options$group <- "contBinom"
  options$student <- TRUE
  options$welch <- TRUE
  options$mannWhitneyU  <- TRUE
  options$meanDifference <- TRUE
  options$effectSize <- TRUE
  options$vovkSellke <- TRUE
  options$effectSizeCi <- TRUE
  results <- jaspTools::runAnalysis("TTestIndependentSamples", "test.csv", options)
  table <- results[["results"]][["ttest"]]
  jaspTools::expect_snapshot_table(table, "independent-samples-t-test")
})

test_that("Normality table matches", {
  options <- initTTestOptions("TTestIndependentSamples")
  options$dependent <- "contNormal"
  options$group <- "contBinom"
  options$normalityTest <- TRUE
  results <- jaspTools::runAnalysis("TTestIndependentSamples", "test.csv", options)
  table <- results[["results"]][["AssumptionChecks"]][["collection"]][["AssumptionChecks_ttestNormalTable"]]
  jaspTools::expect_snapshot_table(table, "normality")
})

test_that("Equality of variances table matches", {
  options <- initTTestOptions("TTestIndependentSamples")
  options$dependent <- "contNormal"
  options$group <- "contBinom"
  options$equalityOfVariancesTest<- TRUE
  results <- jaspTools::runAnalysis("TTestIndependentSamples", "test.csv", options)
  table <- results[["results"]][["AssumptionChecks"]][["collection"]][["AssumptionChecks_equalityVariance"]]
  jaspTools::expect_snapshot_table(table, "equality-of-variances")
})

test_that("Descriptives table matches", {
  options <- initTTestOptions("TTestIndependentSamples")
  options$dependent <- "contNormal"
  options$group <- "contBinom"
  options$descriptives <- TRUE
  results <- jaspTools::runAnalysis("TTestIndependentSamples", "test.csv", options)
  table <- results[["results"]][["ttestDescriptives"]][["collection"]][["ttestDescriptives_table"]]
  jaspTools::expect_snapshot_table(table, "descriptives")
})

test_that("Descriptives plot matches", {
  options <- initTTestOptions("TTestIndependentSamples")
  options$dependent <- "contNormal"
  options$group <- "contBinom"
  options$descriptivesPlot <- TRUE
  results <- jaspTools::runAnalysis("TTestIndependentSamples", "test.csv", options)
  testPlot <- results[["state"]][["figures"]][[1]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "descriptives")
})

test_that("Bar plot matches", {
  options <- initTTestOptions("TTestIndependentSamples")
  options$dependent <- "contNormal"
  options$group <- "contBinom"
  options$barPlot <- TRUE
  options$barPlotErrorType <- "se"
  results <- jaspTools::runAnalysis("TTestIndependentSamples", "test.csv", options)
  testPlot <- results[["state"]][["figures"]][[1]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "barPlot")
})

test_that("Raincloud plot matches (vertical)", {
  options <- initTTestOptions("TTestIndependentSamples")
  options$dependent <- "contNormal"
  options$group <- "contBinom"
  options$raincloudPlot <- TRUE
  set.seed(12312414)
  results <- jaspTools::runAnalysis("TTestIndependentSamples", "test.csv", options)
  testPlot <- results[["state"]][["figures"]][[1]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "raincloud-vertical")
})

test_that("Raincloud plot matches (horizontal)", {
  options <- initTTestOptions("TTestIndependentSamples")
  options$dependent <- "contNormal"
  options$group <- "contBinom"
  options$raincloudPlot <- TRUE
  options$raincloudPlotHorizontal <- TRUE
  set.seed(12312414)
  results <- jaspTools::runAnalysis("TTestIndependentSamples", "test.csv", options)
  testPlot <- results[["state"]][["figures"]][[1]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "raincloud-horizontal")
})

test_that("Analysis handles errors", {
  options <- initTTestOptions("TTestIndependentSamples")
  dat <- errorCheckData()
  options$group <- "group"

  options$dependent <- "withInf"
  results <- jaspTools::runAnalysis("TTestIndependentSamples", dat, options)
  notes <- unlist(results[["results"]][["ttest"]][["footnotes"]])
  expect_true(any(grepl("infinity", notes, ignore.case=TRUE)), label = "Inf check")

  options$dependent <- "perGroup"
  results <- jaspTools::runAnalysis("TTestIndependentSamples", dat, options)
  notes <- unlist(results[["results"]][["ttest"]][["footnotes"]])
  expect_true(any(grepl("variance", notes, ignore.case=TRUE)), label = "No variance check")

  options$dependent <- "onePerGroup"
  results <- jaspTools::runAnalysis("TTestIndependentSamples", dat, options)
  notes <- unlist(results[["results"]][["ttest"]][["footnotes"]])
  expect_true(any(grepl("observations", notes, ignore.case=TRUE)), label = "Too few obs check")

  # a grouping variable with 1 level is rejected by the QML
  options <- initTTestOptions("TTestIndependentSamples")
  options$dependent <- "contNormal"
  options$group <- "debSame"
  expectRejectedByQml("TTestIndependentSamples", options, pattern = "Minimum number of levels")

  # per https://github.com/jasp-stats/jaspTTests/pull/301
  # shapiro test fails gracefully
  options <- initTTestOptions("TTestIndependentSamples")
  options$dependent <- c("drp", "g")
  options$group <- "group"
  options$normalityTest <- TRUE
  dataset <- testExamplePath("Directed Reading Activities.csv")
  results <- jaspTools::runAnalysis("TTestIndependentSamples", dataset, options)
  status <- results[["status"]]
  expect_identical(status, "complete", label = "Shapiro-Wilk fails gracefully")
  snapshotTableNode <- results[["results"]][["AssumptionChecks"]][["collection"]][["AssumptionChecks_ttestNormalTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-handles-errors")
  footnote <- results[["results"]][["AssumptionChecks"]][["collection"]][["AssumptionChecks_ttestNormalTable"]]$footnotes[[2]]
  expect_identical(footnote$cols[[1]], "W")
  expect_identical(footnote$rows[[1]], "g")
  expect_true(grepl("variance", footnote$text, fixed = TRUE), label = "Shapiro-Wilk has footnote when variance check fails")
})

test_that("Shapiro-Wilk does not crash for large sample sizes", {
  set.seed(1)
  dataset <- data.frame(variable = rnorm(6000), group = factor(rep(c("a", "b"), each = 3000)))

  options <- initTTestOptions("TTestIndependentSamples")
  options$dependent <- "variable"
  options$group <- "group"
  options$normalityTest <- TRUE
  results <- jaspTools::runAnalysis("TTestIndependentSamples", dataset, options)

  normalTable <- results[["results"]][["AssumptionChecks"]][["collection"]][["AssumptionChecks_ttestNormalTable"]]
  jaspTools::expect_equal_tables(
    normalTable, 
    list("FALSE", 1, "NaN", "variable", 0, "<em>Note.</em>", "Significant results suggest a deviation from normality.",
    "W", 5, "variable", 0, "Number of observations is < 3 or > 5000 in variable",
    "AssumptionChecks_ttestNormalTable", "FALSE", "dep", "Residuals",
    "string", "sf:4;dp:3", "W", "W", "number", "dp:3;p:.001", "p",
    "p", "pvalue", "complete", "Test of Normality (Shapiro-Wilk)"
    )
  )
})

test_that("Mann-Whitney ranks in the descriptives table exclude rows without a group", {
  # the last row has no group, so only the other 8 scores are ranked:
  # group a gets ranks 1 to 4 (mean 2.5, sum 10) and group b gets ranks 5 to 8 (mean 6.5, sum 26)
  dataset <- data.frame(y = c(3, 5, 6, 8, 10, 11, 12, 13, 1),
                        g = factor(c("a", "a", "a", "a", "b", "b", "b", "b", NA)))

  options <- initTTestOptions("TTestIndependentSamples")
  options$dependent <- "y"
  options$group <- "g"
  options$mannWhitneyU <- TRUE
  options$descriptives <- TRUE
  results <- jaspTools::runAnalysis("TTestIndependentSamples", dataset, options)
  snapshotTableNode <- results[["results"]][["ttestDescriptives"]][["collection"]][["ttestDescriptives_table"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "mann-whitney-ranks-in-the-descriptives-table-exclude-rows-without-a-group")
})


test_that("Analysis works with unicode", {

  # This test fails on macos, probably due to font issues. Needs further investigation at some point
  testthat::skip_on_os("mac")

  options <- initTTestOptions("TTestIndependentSamples")
  options$descriptives <- TRUE
  options$descriptivesPlot <- TRUE
  options$raincloudPlot <- TRUE
  options$effectSize <- TRUE
  options$equalityOfVariancesTest <- TRUE
  options$group <- "Cloak"
  options$meanDifference <- TRUE
  options$normalityTest <- TRUE
  options$plotHeight <- 300
  options$plotWidth <- 350
  options$dependent <- "Mischief"
  options$welch <- TRUE
  options$student <- TRUE
  set.seed(1)
  dataset <- structure(list(Participant = 1:24,
                            Cloak = structure(c(1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L),
                                              .Label = c("\U672A\U9009\U4E2D", "\U9009\U4E2D"), class = "factor"),
                            Mischief = c(3L, 1L, 5L, 4L, 6L, 4L, 6L, 2L, 0L, 5L, 4L, 5L, 4L, 3L, 6L, 6L, 8L, 5L, 5L, 4L, 2L, 5L, 7L, 5L)),
                       row.names = c(NA, -24L), class = "data.frame")

  results <- jaspTools::runAnalysis("TTestIndependentSamples", dataset, options)


  snapshotTableNode <- results[["results"]][["AssumptionChecks"]][["collection"]][["AssumptionChecks_equalityVariance"]]
  table <- snapshotTableNode[["data"]]

  jaspTools::expect_snapshot_table(snapshotTableNode, "test-of-equality-of-variances-brown-forsythe-table-results-match")


  # NOTE: these results are bogus and this test should be updated, once .hasErrors handles unicode properly so that the shapiro wilk test actually runs
  # table <- results[["results"]][["AssumptionChecks"]][["collection"]][["AssumptionChecks_ttestNormalTable"]][["data"]]
  # jaspTools::expect_equal_tables(
  #   table,
  #   list(1, "TRUE", "NaN", "Mischief", "<unicode><unicode><unicode><unicode><unicode><unicode><unicode><unicode><unicode>",
  #        1, "FALSE", "NaN", "Mischief", "<unicode><unicode><unicode><unicode><unicode><unicode>"
  #   ),
  #   label = "Test of Normality (Shapiro-Wilk) table results match"
  # )

  snapshotTableNode <- results[["results"]][["ttest"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "independent-samples-t-test-table-results-match")

  plotName <- results[["results"]][["ttestDescriptives"]][["collection"]][["ttestDescriptives_plots"]][["collection"]][["ttestDescriptives_plots_Mischief"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "mischief-Descriptives-plot")

  plotName <- results[["results"]][["ttestDescriptives"]][["collection"]][["ttestDescriptives_plotsRainCloud"]][["collection"]][["ttestDescriptives_plotsRainCloud_Mischief"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "mischief-raincloud-plot")

  snapshotTableNode <- results[["results"]][["ttestDescriptives"]][["collection"]][["ttestDescriptives_table"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "group-descriptives-table-results-match")

})
