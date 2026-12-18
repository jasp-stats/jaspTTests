context("One Sample TTest")

# does not test
# - missing values exclusion
# - error handling of plots

test_that("Main table results match for t-test", {
  options <- initTTestOptions("TTestOneSample")
  options$dependent <- "contGamma"
  options$meanDifference <- TRUE
  options$effectSize <- TRUE
  options$vovkSellke <- TRUE
  results <- jaspTools::runAnalysis("TTestOneSample", "test.csv", options)
  table <- results[["results"]][["ttest"]]
  jaspTools::expect_snapshot_table(table, "one-sample-t-test")
})

test_that("Main table results match for Wilcoxon signed rank", {
  options <- initTTestOptions("TTestOneSample")
  options$dependent <- "contNormal"
  options$meanDifference <- TRUE
  options$effectSize <- TRUE
  options$effectSizeCi <- TRUE
  options$effectSizeSE <- TRUE
  options$student <- FALSE
  options$wilcoxon <- TRUE

  results <- jaspTools::runAnalysis("TTestOneSample", "test.csv", options)
  table <- results[["results"]][["ttest"]]

  jaspTools::expect_snapshot_table(table, "wilcoxon-signed-rank")
})

# https://github.com/jasp-stats/jasp-issues/issues/1158
test_that("Rank biserial is consistent with rcompanion::wilcoxonOneSampleRC", {
  tempTestDat <- data.frame("marieAguirre"=c(0, 1/3, 1/2, 3/7, 1/4, 1/4, 1/2, 0, 0, 1/5, 3/7, 3/4, 1, 1, 3/4, 0, 1, 1))

  options <- initTTestOptions("TTestOneSample")
  options$testValue <- 0.5
  options$meanDifference <- TRUE
  options$effectSize <- TRUE
  options$wilcoxon <- TRUE
  options$effectSize <- TRUE
  options$meanDifferenceCi <- TRUE
  options$effectSizeCi <- TRUE
  options$effectSizeSE <- TRUE
  options$dependent <- "marieAguirre"

  results <- jaspTools::runAnalysis("TTestOneSample", tempTestDat, options)

  resultTable <- results[["results"]][["ttest"]]

  jaspTools::expect_snapshot_table(resultTable, "rank-biserial")
})

test_that("Main table results match for Z-test", {
  options <- initTTestOptions("TTestOneSample")
  options$dependent <- "contNormal"
  options$student <- FALSE
  options$zTest <- TRUE
  options$zTestSd <- 1.5
  options$effectSize <- TRUE
  options$effectSizeCi <- TRUE
  results <- jaspTools::runAnalysis("TTestOneSample", "test.csv", options)
  table <- results[["results"]][["ttest"]]
  jaspTools::expect_snapshot_table(table, "z-test")
})

test_that("Normality table matches", {
  options <- initTTestOptions("TTestOneSample")
  options$dependent <- "contGamma"
  options$normalityTest <- TRUE
  results <- jaspTools::runAnalysis("TTestOneSample", "test.csv", options)
  table <- results[["results"]][["AssumptionChecks"]][["collection"]][["AssumptionChecks_ttestNormalTable"]]
  jaspTools::expect_snapshot_table(table, "normality")
})

test_that("Descriptives table matches", {
  options <- initTTestOptions("TTestOneSample")
  options$dependent <- "contGamma"
  options$descriptives <- TRUE
  results <- jaspTools::runAnalysis("TTestOneSample", "test.csv", options)
  table <- results[["results"]][["ttestDescriptives"]][["collection"]][["ttestDescriptives_table"]]
  jaspTools::expect_snapshot_table(table, "descriptives")
})

test_that("Descriptives plot matches", {
  options <- initTTestOptions("TTestOneSample")
  options$dependent <- "contGamma"
  options$descriptivesPlot <- TRUE
  results <- jaspTools::runAnalysis("TTestOneSample", "test.csv", options)
  testPlot <- results[["state"]][["figures"]][[1]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "descriptives")
})

test_that("Bar plot matches", {
  options <- initTTestOptions("TTestOneSample")
  options$dependent <- "contGamma"
  options$barPlot <- TRUE
  options$barPlotErrorType <- "se"
  results <- jaspTools::runAnalysis("TTestOneSample", "test.csv", options)
  testPlot <- results[["state"]][["figures"]][[1]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "barPlot")
})

test_that("Raincloud plot matches (vertical)", {
  options <- initTTestOptions("TTestOneSample")
  options$dependent <- "contGamma"
  options$raincloudPlot <- TRUE
  set.seed(12312414)
  results <- jaspTools::runAnalysis("TTestOneSample", "test.csv", options)
  testPlot <- results[["state"]][["figures"]][[1]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "raincloud-vertical")
})

test_that("Raincloud plot matches (horizontal)", {
  options <- initTTestOptions("TTestOneSample")
  options$dependent <- "contGamma"
  options$raincloudPlot <- TRUE
  options$raincloudPlotHorizontal <- TRUE
  set.seed(12312414)
  results <- jaspTools::runAnalysis("TTestOneSample", "test.csv", options)
  testPlot <- results[["state"]][["figures"]][[1]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "raincloud-horizontal")
})

test_that("Raincloud plot matches (missing data)", {
  options <- initTTestOptions("TTestOneSample")
  options$dependent <- "debMiss30"
  options$raincloudPlot <- TRUE
  set.seed(12312414)
  results <- jaspTools::runAnalysis("TTestOneSample", "test.csv", options)
  testPlot <- results[["state"]][["figures"]][[1]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "raincloud-missing")
})

test_that("Analysis handles errors", {
  options <- initTTestOptions("TTestOneSample")
  dat <- errorCheckData()

  options$dependent <- "withInf"
  results <- jaspTools::runAnalysis("TTestOneSample", dat, options)
  notes <- unlist(results[["results"]][["ttest"]][["footnotes"]])
  expect_true(any(grepl("infinity", notes, ignore.case=TRUE)), label = "Inf check")
  expect_identical(results[["status"]], "complete")

  # a variable without variance, or with fewer than 2 observations, has fewer than 2 numeric
  # values, which the QML already rejects
  options$dependent <- "debSame"
  expectRejectedByQml("TTestOneSample", options)

  options$dependent <- "debMiss99"
  expectRejectedByQml("TTestOneSample", options)
})

test_that("One-sample Wilcoxon with zero differences keeps W and rank-biserial bounded in [-1, 1] for n < 50", {
  # On R >= 4.6, stats::wilcox.test() uses Pratt zero-handling for n < 50, inflating W above
  # maxw = nd*(nd+1)/2 and producing r_rb = +2.806 and NaN CI.
  dataset <- data.frame(x = c(rep(5, 14), 5 + 1:30))
  options <- initTTestOptions("TTestOneSample")
  options$dependent <- "x"
  options$testValue <- 5
  options$student <- FALSE
  options$wilcoxon <- TRUE
  options$meanDifference <- TRUE
  options$meanDifferenceCi <- TRUE
  options$effectSize <- TRUE
  options$effectSizeCi <- TRUE
  results <- jaspTools::runAnalysis("TTestOneSample", dataset, options)
  row <- results[["results"]][["ttest"]][["data"]][[1L]]
  nd <- 30
  maxw <- nd * (nd + 1) / 2
  expect_equal(row[["V"]], maxw)
  expect_equal(row[["d"]], 1.0, tolerance = 1e-12)
  # Hodges-Lehmann location estimate & CI must also use the non-zero differences (matching R < 4.6)
  expect_equal(row[["m"]], 15.5, tolerance = 1e-12)
  expect_equal(row[["lowerCIlocationParameter"]], 12.0, tolerance = 1e-12)
  expect_equal(row[["upperCIlocationParameter"]], 19.0, tolerance = 1e-12)

  datasetMixed <- data.frame(x = c(rep(5, 12), 5 + c(-5:-1, 1:15)))
  resultsMixed <- jaspTools::runAnalysis("TTestOneSample", datasetMixed, options)
  rowMixed <- resultsMixed[["results"]][["ttest"]][["data"]][[1L]]
  expect_true(is.finite(rowMixed[["d"]]) && abs(rowMixed[["d"]]) <= 1)
  expect_true(is.finite(rowMixed[["lowerCIeffectSize"]]) && rowMixed[["lowerCIeffectSize"]] >= -1)
  expect_true(is.finite(rowMixed[["upperCIeffectSize"]]) && rowMixed[["upperCIeffectSize"]] <= 1)
})
