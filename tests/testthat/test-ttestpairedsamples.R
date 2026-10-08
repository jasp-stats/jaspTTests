context("Paired Samples TTest")

# does not test
# - missing values exclusion
# - error handling of plots

test_that("Main table results match for one pair * multiple tests", {
  options <- initTTestOptions("TTestPairedSamples")
  options$pairs <- list(c("contNormal", "contGamma"))
  options$wilcoxon <- TRUE
  options$alternative <- "greater"
  options$meanDifference <- TRUE
  options$effectSize <- TRUE
  options$effectSizeCi <- TRUE
  options$vovkSellke <- TRUE
  results <- jaspTools::runAnalysis("TTestPairedSamples", "test.csv", options)
  table <- results[["results"]][["ttest"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("TRUE", -11.6121720596087, 1, -1.16121720596087, 99, 0.188325608332799,
                                      -1.37211873031366, -2.22170938375, 1, 0.191325909773409, "-",
                                      "Student", "<unicode>", "contNormal", "contGamma", "FALSE",
                                      199, 1, -0.921188118811881, "", 0.114677177073573, -0.94536640190499,
                                      -2.1796113893332, 0.999999999999999, "", "", "Wilcoxon", "<unicode>",
                                      "", "", -7.99754358622852))
})

test_that("Main table results match for multiple pairs * one test", {
  options <- initTTestOptions("TTestPairedSamples")
  options$pairs <- list(c("contNormal", "contGamma"), c("contNormal", "contcor1"))
  results <- jaspTools::runAnalysis("TTestPairedSamples", "test.csv", options)
  table <- results[["results"]][["ttest"]][["data"]]
  jaspTools::expect_equal_tables(table,
                      list("FALSE", 99, 3.4809614504484e-20, "-", -11.6121720596087, "contNormal",
	                         "contGamma", "FALSE", 99, 0.0750733655901379, "-", -1.79895113042557,
	                         "contNormal", "contcor1")
  )
})

test_that("Normality table matches", {
  options <- initTTestOptions("TTestPairedSamples")
  options$pairs <- list(c("contNormal", "contGamma"))
  options$normalityTest <- TRUE
  results <- jaspTools::runAnalysis("TTestPairedSamples", "test.csv", options)
  table <- results[["results"]][["AssumptionChecks"]][["collection"]][["AssumptionChecks_ttestNormalTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
                      list(0.969542808533914, 0.0203952735337306, "-", "contNormal", "contGamma")
  )
})

test_that("Descriptives table matches", {
  options <- initTTestOptions("TTestPairedSamples")
  options$pairs <- list(c("contNormal", "contGamma"))
  options$descriptives <- TRUE
  results <- jaspTools::runAnalysis("TTestPairedSamples", "test.csv", options)
  table <- results[["results"]][["ttestDescriptives"]][["collection"]][["ttestDescriptives_table"]][["data"]]
  jaspTools::expect_equal_tables(table,
      list(100, -5.60753128268502, -0.18874858754, 1.05841360919316, 0.105841360919316,
           "contNormal", 100, 0.753782920490781, 2.03296079621, 1.53241112621044,
           0.153241112621044, "contGamma"))
})

test_that("Descriptives plot matches", {
  options <- initTTestOptions("TTestPairedSamples")
  options$pairs <- list(c("contNormal", "contGamma"))
  options$descriptivesPlot <- TRUE
  results <- jaspTools::runAnalysis("TTestPairedSamples", "test.csv", options)
  testPlot <- results[["state"]][["figures"]][[1]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "descriptives")
})

test_that("Bar plot matches", {
  options <- initTTestOptions("TTestPairedSamples")
  options$pairs <- list(c("contNormal", "contGamma"))
  options$barPlot <- TRUE
  options$barPlotErrorType <- "se"
  results <- jaspTools::runAnalysis("TTestPairedSamples", "test.csv", options)
  testPlot <- results[["state"]][["figures"]][[1]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "barPlot")
})

test_that("Raincloud plot matches", {
  options <- initTTestOptions("TTestPairedSamples")
  options$pairs <- list(c("contNormal", "contGamma"))
  options$raincloudPlot <- TRUE
  set.seed(12312414)
  results <- jaspTools::runAnalysis("TTestPairedSamples", "test.csv", options)
  testPlot <- results[["state"]][["figures"]][[1]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "raincloud")
})

test_that("Raincloud difference plot matches (vertical)", {
  options <- initTTestOptions("TTestPairedSamples")
  options$pairs <- list(c("contNormal", "contGamma"))
  options$differenceRaincloudPlot <- TRUE
  set.seed(12312414)
  results <- jaspTools::runAnalysis("TTestPairedSamples", "test.csv", options)
  testPlot <- results[["state"]][["figures"]][[1]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "raincloud-diff-vertical")
})

test_that("Raincloud difference plot matches (horizontal)", {
  options <- initTTestOptions("TTestPairedSamples")
  options$pairs <- list(c("contNormal", "contGamma"))
  options$differenceRaincloudPlot <- TRUE
  options$differenceRaincloudPlotHorizontal <- TRUE
  set.seed(12312414)
  results <- jaspTools::runAnalysis("TTestPairedSamples", "test.csv", options)
  testPlot <- results[["state"]][["figures"]][[1]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "raincloud-diff-horizontal")
})

test_that("Analysis handles errors", {
  options <- initTTestOptions("TTestPairedSamples")
  dat <- errorCheckData()

  options$pairs <- list(c("x", "withInf"))
  results <- jaspTools::runAnalysis("TTestPairedSamples", dat, options)
  notes <- unlist(results[["results"]][["ttest"]][["footnotes"]])
  expect_true(any(grepl("infinity", notes, ignore.case=TRUE)), label = "Inf check")

  options$pairs <- list(c("x", "xPlus1"))
  results <- jaspTools::runAnalysis("TTestPairedSamples", dat, options)
  expect_identical(results[["status"]], "validationError", label = "No variance check")
  expect_true(grepl("variance", results[["results"]][["errorMessage"]], ignore.case=TRUE), label = "No variance message")

  options$pairs <- list(c("x", "onePair"))
  results <- jaspTools::runAnalysis("TTestPairedSamples", dat, options)
  notes <- unlist(results[["results"]][["ttest"]][["footnotes"]])
  expect_true(any(grepl("observations", notes, ignore.case=TRUE)), label = "Too few obs check")

  options <- initTTestOptions("TTestPairedSamples")
  options$pairs <- list(c("contNormal", "contNormal"))
  results <- jaspTools::runAnalysis("TTestPairedSamples", "test.csv", options)
  status <- results[["status"]]
  expect_identical(status, "validationError")
})

test_that("Paired t-test runs when one measure is constant but the difference is not", {
  # y has no variance, the difference x - y does; expected values from
  # t.test(x, y, paired = TRUE), wilcox.test(x, y, paired = TRUE) and shapiro.test(x - y)
  dataset <- data.frame(x = c(2, 4, 3, 3, 3, 4, 3), y = rep(4, 7))
  options <- initTTestOptions("TTestPairedSamples")
  options$pairs <- list(c("x", "y"))
  options$wilcoxon <- TRUE
  options$meanDifference <- TRUE
  options$normalityTest <- TRUE
  results <- jaspTools::runAnalysis("TTestPairedSamples", dataset, options)
  table <- results[["results"]][["ttest"]][["data"]]
  expect_equal(table[[1]][["Statistic"]], -3.28633535, tolerance = 1e-6)
  expect_equal(table[[1]][["df"]], 6)
  expect_equal(table[[1]][["p"]], 0.01668998, tolerance = 1e-6)
  expect_equal(table[[1]][["md"]], -6 / 7, tolerance = 1e-6)
  expect_equal(table[[2]][["Statistic"]], 0)
  expect_equal(table[[2]][["p"]], 0.04771488, tolerance = 1e-6)
  normalTable <- results[["results"]][["AssumptionChecks"]][["collection"]][["AssumptionChecks_ttestNormalTable"]][["data"]]
  expect_equal(normalTable[[1]][["W"]], 0.8400438, tolerance = 1e-6)
  expect_equal(normalTable[[1]][["p"]], 0.09945145, tolerance = 1e-6)
})

test_that("Paired t-test still stops when the difference is constant", {
  # both measures are constant, so the difference x - y has no variance
  dataset <- data.frame(x = rep(3, 7), y = rep(4, 7))
  options <- initTTestOptions("TTestPairedSamples")
  options$pairs <- list(c("x", "y"))
  results <- jaspTools::runAnalysis("TTestPairedSamples", dataset, options)
  expect_identical(results[["status"]], "validationError")
  expect_true(grepl("variance", results[["results"]][["errorMessage"]], ignore.case = TRUE))
})

test_that("Paired normality check requires three complete pairs", {
  dataset <- data.frame(x = c(2, 4, 3, NA), y = c(4, 4, NA, 4))
  options <- initTTestOptions("TTestPairedSamples")
  options$pairs <- list(c("x", "y"))
  options$normalityTest <- TRUE

  results <- jaspTools::runAnalysis("TTestPairedSamples", dataset, options)[["results"]]
  expect_equal(results[["ttest"]][["data"]][[1]][["t"]], -1)
  normality <- results[["AssumptionChecks"]][["collection"]][["AssumptionChecks_ttestNormalTable"]]
  expect_match(paste(unlist(normality[["footnotes"]]), collapse = " "), "between 3 and 5000 complete pairs", fixed = TRUE)
})

test_that("Paired t-test with a constant measure keeps the t-test when the effect size is corrected for correlation", {
  # the correlation with a constant measure is undefined, so the corrected d and its interval are empty;
  # t and p as in t.test(x, y, paired = TRUE)
  dataset <- data.frame(x = c(2, 4, 3, 3, 3, 4, 3), y = rep(4, 7))
  options <- initTTestOptions("TTestPairedSamples")
  options$pairs <- list(c("x", "y"))
  options$effectSize <- TRUE
  options$effectSizeCi <- TRUE
  options$effectSizeCorrection <- TRUE
  results <- jaspTools::runAnalysis("TTestPairedSamples", dataset, options)
  table <- results[["results"]][["ttest"]]
  expect_equal(table[["data"]][[1]][["t"]], -3.28633535, tolerance = 1e-6)
  expect_equal(table[["data"]][[1]][["p"]], 0.01668998, tolerance = 1e-6)
  expect_identical(table[["data"]][[1]][["d"]], "")
  expect_identical(table[["data"]][[1]][["lowerCIeffectSize"]], "")
  expect_identical(table[["data"]][[1]][["upperCIeffectSize"]], "")
})

test_that("Descriptives plot and bar plot use only the complete pairs", {
  # pre is missing in rows 6 and 7, so the plots use the 6 complete pairs, as the raincloud plot does:
  # means 10.5 and 71 / 6 = 11.833. The within-subject 95% CI for two conditions (Cousineau-Morey) has
  # half-width qt(.975, 5) * sd(pre - post) / sqrt(2 * 6), with sd(pre - post) = sqrt(4 / 15), so 0.383
  dataset <- data.frame(pre  = c(10, 11,  9, 12, 10, NA, NA, 11),
                        post = c(12, 12, 11, 13, 11, 15, 16, 12))

  options <- initTTestOptions("TTestPairedSamples")
  options$pairs <- list(c("pre", "post"))
  options$descriptivesPlot <- TRUE
  options$barPlot <- TRUE
  results <- jaspTools::runAnalysis("TTestPairedSamples", dataset, options)
  halfWidth <- qt(.975, 5) * sqrt(4 / 15) / sqrt(12)
  expect_length(results[["state"]][["figures"]], 2)
  for (figure in results[["state"]][["figures"]]) {
    plot <- jaspGraphs::materializeJaspPlotRecipe(figure[["obj"]])
    isErrorBar <- vapply(plot[["layers"]], function(layer) inherits(layer[["geom"]], "GeomErrorbar"), logical(1))
    errorBars <- ggplot2::layer_data(plot, which(isErrorBar))
    errorBars <- errorBars[order(errorBars[["x"]]), ]
    expect_equal(errorBars[["y"]], c(10.5, 71 / 6))
    expect_equal(errorBars[["ymax"]] - errorBars[["y"]], rep(halfWidth, 2))
    expect_equal(errorBars[["y"]] - errorBars[["ymin"]], rep(halfWidth, 2))
  }
})

test_that("Descriptives plot and bar plot show an error without complete pairs", {
  # no row has both pre and post, so there is no complete pair to plot
  dataset <- data.frame(pre  = c(10, 11,  9, NA, NA, NA),
                        post = c(NA, NA, NA, 12, 11, 13))

  options <- initTTestOptions("TTestPairedSamples")
  options$pairs <- list(c("pre", "post"))
  options$descriptivesPlot <- TRUE
  options$barPlot <- TRUE
  results <- jaspTools::runAnalysis("TTestPairedSamples", dataset, options)
  descriptives <- results[["results"]][["ttestDescriptives"]][["collection"]]
  for (plots in c("ttestDescriptives_plots", "ttestDescriptives_barPlots")) {
    plot <- descriptives[[plots]][["collection"]][[paste0(plots, "_pre - post")]]
    expect_identical(plot[["status"]], "error")
    expect_true(grepl("Number of observations is < 1", plot[["error"]][["errorMessage"]], fixed = TRUE))
  }
})

test_that("Descriptives plot and bar plot draw a single complete pair", {
  # only row 4 has both pre and post, so the plots draw that pair (pre 12, post 14) without error bars
  dataset <- data.frame(pre  = c(10, 11, NA, 12),
                        post = c(NA, NA, 12, 14))

  options <- initTTestOptions("TTestPairedSamples")
  options$pairs <- list(c("pre", "post"))
  options$descriptivesPlot <- TRUE
  options$barPlot <- TRUE
  results <- jaspTools::runAnalysis("TTestPairedSamples", dataset, options)
  descriptives <- results[["results"]][["ttestDescriptives"]][["collection"]]
  for (plots in c("ttestDescriptives_plots", "ttestDescriptives_barPlots")) {
    plot <- descriptives[[plots]][["collection"]][[paste0(plots, "_pre - post")]]
    expect_identical(plot[["status"]], "complete")
  }
  expect_length(results[["state"]][["figures"]], 2)
  for (figure in results[["state"]][["figures"]]) {
    plot <- jaspGraphs::materializeJaspPlotRecipe(figure[["obj"]])
    isMean <- vapply(plot[["layers"]], function(layer) inherits(layer[["geom"]], c("GeomPoint", "GeomBar")), logical(1))
    means <- ggplot2::layer_data(plot, which(isMean)[1])
    expect_equal(means[order(means[["x"]]), "y"], c(12, 14))
    yLimits <- ggplot2::ggplot_build(plot)[["layout"]][["panel_scales_y"]][[1]]$get_limits()
    expect_true(yLimits[1] <= 12 && yLimits[2] >= 14)
  }
})

test_that("Paired plot helpers accept one observed value in a measure", {
  dataset <- data.frame(pre = c(12, NA, NA), post = c(14, 10, 13))
  pair <- c("pre", "post")
  options <- initTTestOptions("TTestPairedSamples")

  descriptives <- suppressWarnings(jaspTTests:::.ttestPairedDescriptivesPlotFill(dataset, options, pair))
  bar <- suppressWarnings(jaspTTests:::.ttestDescriptivesBarPlotFill(dataset, options, pair))
  descriptives <- jaspGraphs::materializeJaspPlotRecipe(descriptives)
  bar <- jaspGraphs::materializeJaspPlotRecipe(bar)
  expect_equal(descriptives$data$y[order(descriptives$data$x)], c(12, 14))
  expect_equal(bar$data$dependent, c(12, 14))
  expect_true(all(is.na(bar$data$ciLower) & is.na(bar$data$ciUpper)))
})
