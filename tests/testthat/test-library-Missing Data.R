context("Library: Missing Data")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in the module's inst/examples/ folder.

test_that("TTestBayesianPairedSamples (analysis 1) results match", {

  # Run the R syntax of analysis 1 of the JASP example file on the data of the file
  jaspFile <- testthat::test_path("..", "..", "inst", "examples", "Missing Data.jasp")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspTTests::TTestBayesianPairedSamples(
          data = NULL,
          version = "0.96.5",
          pairs = list(c("varA", "varB"), c("varB", "varC"), c("varC", "varD"), c("varD", "varE"), c("varE", "varF"))))

  table <- results[["results"]][["ttestContainer"]][["collection"]][["ttestContainer_ttestTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(9.92266053448761, 6.19796251777977e-05, "-", "varA", "varB", 0.586557388048738,
     0.0129483618106145, "-", "varB", "varC", 0.821929676792663,
     0.0185612588435082, "-", "varC", "varD", 0.977060962735377,
     0.0214730892109243, "-", "varD", "varE", 0.784853419578742,
     0.0177899421129042, "-", "varE", "varF"))

})

test_that("TTestBayesianPairedSamples (analysis 2) results match", {

  # Run the R syntax of analysis 2 of the JASP example file on the data of the file
  jaspFile <- testthat::test_path("..", "..", "inst", "examples", "Missing Data.jasp")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspTTests::TTestBayesianPairedSamples(
          data = NULL,
          version = "0.96.5",
          naAction = "listwise",
          pairs = list(c("varA", "varB"), c("varB", "varC"), c("varC", "varD"), c("varD", "varE"))))

  table <- results[["results"]][["ttestContainer"]][["collection"]][["ttestContainer_ttestTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(9.92266053448761, 6.19796251777977e-05, "-", "varA", "varB", 0.777901857932839,
     0.0167288387767683, "-", "varB", "varC", 0.866206933813535,
     0.0186187882240213, "-", "varC", "varD", 0.74805039702567, 0.016042379386148,
     "-", "varD", "varE"))

})

test_that("TTestBayesianIndependentSamples (analysis 3) results match", {

  # Run the R syntax of analysis 3 of the JASP example file on the data of the file
  jaspFile <- testthat::test_path("..", "..", "inst", "examples", "Missing Data.jasp")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspTTests::TTestBayesianIndependentSamples(
          data = NULL,
          version = "0.96.5",
          formula =  ~ varA + varB + varC,
          descriptives = TRUE,
          group = ~ Group))

  table <- results[["results"]][["descriptivesContainer"]][["collection"]][["descriptivesContainer_table"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(4, 0.118923320794415, 0, 2.28872682429016, 2.8229175, 0.335710723428669,
     0.167855361714334, 3.35710817570984, "varA", 4, 0.0675414262729304,
     1, 2.35217777541696, 2.635415, 0.177999687921075, 0.0889998439605374,
     2.91865222458304, "varA", 5, 0.167290339344973, 0, 2.9578502816066,
     3.733332, 0.624550377167447, 0.279307419743909, 4.5088137183934,
     "varB", 4, 0.0341583729312514, 1, 3.27528651762159, 3.4635425,
     0.118308976378239, 0.0591544881891194, 3.65179848237841, "varB",
     5, 0.0659616483670758, 0, 3.77185055427369, 4.108332, 0.270992350759205,
     0.12119146353601, 4.44481344572631, "varC", 4, 0.126301264923283,
     1, 2.75913639576487, 3.4531225, 0.43613373968505, 0.218066869842525,
     4.14710860423513, "varC"))

  table <- results[["results"]][["ttestContainer"]][["collection"]][["ttestContainer_ttestTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(0.690205617218, 0.00191154716714105, "varA", 0.6271193072836,
     0.00126655217644161, "varB", 2.71778049438404, 0.00711434630785852,
     "varC"))

})

test_that("TTestBayesianIndependentSamples (analysis 4) results match", {

  # Run the R syntax of analysis 4 of the JASP example file on the data of the file
  jaspFile <- testthat::test_path("..", "..", "inst", "examples", "Missing Data.jasp")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspTTests::TTestBayesianIndependentSamples(
          data = NULL,
          version = "0.96.5",
          formula =  ~ varA + varB + varC,
          descriptives = TRUE,
          group = ~ Group,
          naAction = "listwise"))

  table <- results[["results"]][["descriptivesContainer"]][["collection"]][["descriptivesContainer_table"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(4, 0.118923320794415, 0, 2.28872682429016, 2.8229175, 0.335710723428669,
     0.167855361714334, 3.35710817570984, "varA", 4, 0.0675414262729304,
     1, 2.35217777541696, 2.635415, 0.177999687921075, 0.0889998439605374,
     2.91865222458304, "varA", 4, 0.180586251869585, 0, 2.57592128442729,
     3.6145825, 0.652743905748393, 0.326371952874196, 4.65324371557271,
     "varB", 4, 0.0341583729312514, 1, 3.27528651762159, 3.4635425,
     0.118308976378239, 0.0591544881891194, 3.65179848237841, "varB",
     4, 0.0705464717912465, 0, 3.68506426072016, 4.15104, 0.292841226264336,
     0.146420613132168, 4.61701573927984, "varC", 4, 0.126301264923283,
     1, 2.75913639576487, 3.4531225, 0.43613373968505, 0.218066869842525,
     4.14710860423513, "varC"))

  table <- results[["results"]][["ttestContainer"]][["collection"]][["ttestContainer_ttestTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(0.690205617218, 0.00191154716714105, "varA", 0.556920682517186,
     0.000470875132918225, "varB", 2.2623651034362, 0.0182224430159877,
     "varC"))

})

