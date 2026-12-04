context("Library: studentGrades")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in the module's inst/examples/ folder.

test_that("mlRegressionBoosting results match", {

  # Run the R syntax of analysis 1 of the JASP example file on the data of the file
  jaspFile <- testthat::test_path("..", "..", "inst", "examples", "studentGrades.jasp")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspMachineLearning::mlRegressionBoosting(
          data = NULL,
          version = "0.96.5",
          predictedPerformancePlot = TRUE,
          predictors = ~ school + sex + age.scale + address + famsize + Pstatus + Medu.scale + Fedu.scale + Mjob + Fjob + reason + guardian + traveltime.scale + studytime.scale + failures.scale + schoolsup + famsup + paid + activities + nursery + higher + internet + romantic + famrel.scale + freetime.scale + goout.scale + Dalc.scale + Walc.scale + health.scale + absences,
          target = ~ G3))

  plotName <- results[["results"]][["plotDataSplit"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_data-split")

  plotName <- results[["results"]][["predictedPerformancePlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-2_predictive-performance-plot")

  table <- results[["results"]][["regressionTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("Gaussian", 79, 252, 64, 0.1, 17.9370036364461, 18, 19.4950249261441
    ))

})

