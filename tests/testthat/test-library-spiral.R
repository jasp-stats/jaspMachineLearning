context("Library: spiral")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in the module's inst/examples/ folder.

test_that("mlClassificationSvm results match", {

  # Run the R syntax of analysis 1 of the JASP example file on the data of the file
  jaspFile <- testthat::test_path("..", "..", "inst", "examples", "spiral.jasp")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspMachineLearning::mlClassificationSvm(
          data = NULL,
          version = "0.96.5",
          decisionBoundary = TRUE,
          gamma = 3,
          modelOptimization = "manual",
          predictors = ~ x + y,
          seed = 20,
          setSeed = TRUE,
          target = ~ color,
          validationMeasures = TRUE,
          weights = "radial"))

  table <- results[["results"]][["classificationTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(1, 40, 160, 0.875, 125))

  table <- results[["results"]][["confusionTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("Observed", "Black", 17, 2, "", "Red", 3, 18))

  plotName <- results[["results"]][["decisionBoundary"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_decision-boundary-matrix")

  plotName <- results[["results"]][["plotDataSplit"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-2_data-split")

  table <- results[["results"]][["validationMeasures"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(0.875, 0.87593984962406, 0.871794871794872, 0.15, 0.105263157894737,
     0.1, 0.142857142857143, "Black", 0.750939261482638, 0.9, 0.85,
     0.894736842105263, 0.5, 19, 0.857142857142857, 0.772727272727273,
     0.875, 0.87593984962406, 0.878048780487805, 0.1, 0.142857142857143,
     0.15, 0.105263157894737, "Red", 0.750939261482638, 0.85, 0.9,
     0.857142857142857, 0.5, 21, 0.894736842105263, 0.782608695652174,
     0.875, 0.87593984962406, 0.875078173858662, 0.125, 0.12406015037594,
     0.125, 0.12406015037594, "Average / Total", 0.750939261482638,
     0.875, 0.87625, 0.875, 1, 40, 0.87593984962406, 0.777667984189723
    ))

})

