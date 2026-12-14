context("Library: policeCadetEvaluation")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in the module's inst/examples/ folder.

test_that("mlClassificationDecisionTree results match", {

  # Run the R syntax of analysis 1 of the JASP example file on the data of the file
  jaspFile <- testthat::test_path("..", "..", "inst", "examples", "policeCadetEvaluation.jasp")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspMachineLearning::mlClassificationDecisionTree(
          data = NULL,
          version = "0.96.5",
          complexityParameter = 0.001,
          decisionTreePlot = TRUE,
          modelOptimization = "manual",
          predictors = ~ Age + Chdn.scale + ExEd.scale + CR + SecE,
          scaleVariables = FALSE,
          setSeed = TRUE,
          splitsTable = TRUE,
          target = ~ FinalE))

  snapshotTableNode <- results[["results"]][["classificationTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "classification")

  snapshotTableNode <- results[["results"]][["confusionTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "confusion")

  # The decision tree plot is not tested: the tree has no splits, so the plot only shows an error.

  plotName <- results[["results"]][["plotDataSplit"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-2_data-split")

})

