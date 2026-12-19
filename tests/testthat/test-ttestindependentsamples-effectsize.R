context("Independent Samples TTest: effect size SE and CI")

# Glass' delta with unequal group variances (https://github.com/jasp-stats/jasp-issues/issues/4762).
# Group 1: n = 12, mean 42, sd 14; group 2 (the reference group of Glass' delta): n = 30, mean 50, sd 7.97.
glassData <- data.frame(
  group = factor(rep(c(1, 2), c(12, 30))),
  score = c(52, 55, 23, 59, 36, 51, 24, 56, 28, 34, 56, 30,
            67, 55, 54, 46, 43, 41, 57, 41, 54, 44, 40, 47, 41, 51, 45, 47, 62, 44,
            49, 54, 69, 36, 56, 49, 51, 53, 58, 53, 52, 41)
)

glassOptions <- function(effectSizeType = "glass", alternative = "twoSided") {
  options <- initTTestOptions("TTestIndependentSamples")
  options$dependent      <- "score"
  options$group          <- "group"
  options$student        <- TRUE
  options$welch          <- TRUE
  options$effectSize     <- TRUE
  options$effectSizeType <- effectSizeType
  options$effectSizeCi   <- TRUE
  options$alternative    <- alternative
  options
}

# Expected values computed in plain R from the formulas, not from JASP:
# delta = (42 - 50) / sd2; the interval is the noncentral t interval with df = n2 - 1 = 29 and the factor
# k = sqrt(1/n2 + sd1^2 / (n1 * sd2^2)) (Algina, Keselman & Penfield, 2006): the noncentrality limits for
# delta / k, found with uniroot() on pt(), times k; the SE is Bonett's (2008)
# sqrt(1/(n2 - 1) + sd1^2 / (sd2^2 * (n1 - 1)) + delta^2 / (2 * (n2 - 1))).

test_that("Glass' delta confidence interval and SE do not assume equal variances", {
  results <- jaspTools::runAnalysis("TTestIndependentSamples", glassData, glassOptions())
  table   <- results[["results"]][["ttest"]][["data"]]

  # the Student and Welch rows share the Glass' delta computation
  for (row in table) {
    expect_equal(row[["d"]],                 -1.003793023641, tolerance = 1e-8, label = paste(row[["test"]], "delta"))
    expect_equal(row[["lowerCIeffectSize"]], -2.082853647847, tolerance = 1e-6, label = paste(row[["test"]], "lower CI"))
    expect_equal(row[["upperCIeffectSize"]],  0.091563349860, tolerance = 1e-6, label = paste(row[["test"]], "upper CI"))
    expect_equal(row[["effectSizeSe"]],       0.576524328036, tolerance = 1e-8, label = paste(row[["test"]], "SE"))
  }

  # as the results table shows them, with three decimals
  expect_identical(sprintf("%.3f", c(table[[1]][["lowerCIeffectSize"]], table[[1]][["upperCIeffectSize"]],
                                     table[[1]][["effectSizeSe"]])),
                   c("-2.083", "0.092", "0.577"))
})

test_that("One-sided Glass' delta confidence bound does not assume equal variances", {
  # the one-sided 95% bound is the limit of the two-sided 90% interval: noncentrality limit for
  # probability 0.95 (greater) or 0.05 (less) below delta / k, times k
  # (Student and Welch rows)
  results <- jaspTools::runAnalysis("TTestIndependentSamples", glassData, glassOptions(alternative = "greater"))
  for (row in results[["results"]][["ttest"]][["data"]]) {
    expect_equal(row[["lowerCIeffectSize"]], -1.907872865237, tolerance = 1e-6, label = paste(row[["test"]], "lower bound"))
    expect_identical(sprintf("%.3f", row[["lowerCIeffectSize"]]), "-1.908")
  }

  results <- jaspTools::runAnalysis("TTestIndependentSamples", glassData, glassOptions(alternative = "less"))
  for (row in results[["results"]][["ttest"]][["data"]]) {
    expect_equal(row[["upperCIeffectSize"]], -0.083044486654, tolerance = 1e-6, label = paste(row[["test"]], "upper bound"))
    expect_identical(sprintf("%.3f", row[["upperCIeffectSize"]]), "-0.083")
  }
})

test_that("Cohen's d and its confidence interval are not affected by the Glass' delta computation", {
  # Student row: d = (42 - 50) / pooled sd; noncentral t interval with df = n1 + n2 - 2 = 40 and
  # the factor sqrt(1/n1 + 1/n2), computed in plain R as above
  results <- jaspTools::runAnalysis("TTestIndependentSamples", glassData, glassOptions(effectSizeType = "cohen"))
  row     <- results[["results"]][["ttest"]][["data"]][[1]]
  expect_identical(row[["test"]], "Student")
  expect_equal(row[["d"]],                 -0.800200075031, tolerance = 1e-8)
  expect_equal(row[["lowerCIeffectSize"]], -1.487418848592, tolerance = 1e-6)
  expect_equal(row[["upperCIeffectSize"]], -0.103623292328, tolerance = 1e-6)
})

test_that("SE of Cohen's d and Hedges' g uses both group sizes and does not depend on the group order", {
  # https://github.com/jasp-stats/jasp-issues/issues/4763
  # Expected values computed in plain R, not from JASP: Borenstein et al. (2009) eq. 4.20,
  # V_d = 1/n1 + 1/n2 + d^2 / (2 * (n1 + n2)), and eq. 4.24, V_g = J^2 * V_d with the uncorrected d,
  # J = gamma(40/2) / (sqrt(40/2) * gamma(39/2)). Student row: d with the pooled sd;
  # Welch row: d with sqrt((sd1^2 + sd2^2) / 2), as the analysis computes it.
  expected <- list(cohen  = c(Student = 0.352547196437, Welch = 0.350054816998),
                   hedges = c(Student = 0.345888353538, Welch = 0.343443049678))
  swapped <- glassData
  swapped$group <- factor(swapped$group, levels = c(2, 1))  # group 1 now has n = 30

  for (effectSizeType in names(expected)) for (dataset in list(glassData, swapped)) {
    results <- jaspTools::runAnalysis("TTestIndependentSamples", dataset, glassOptions(effectSizeType = effectSizeType))
    for (row in results[["results"]][["ttest"]][["data"]])
      expect_equal(row[["effectSizeSe"]], expected[[effectSizeType]][[row[["test"]]]], tolerance = 1e-8,
                   label = paste(effectSizeType, row[["test"]], levels(dataset$group)[1], "first"))
  }

  results <- jaspTools::runAnalysis("TTestIndependentSamples", glassData, glassOptions(effectSizeType = "cohen"))
  expect_identical(sprintf("%.3f", results[["results"]][["ttest"]][["data"]][[1]][["effectSizeSe"]]), "0.353")
})
