context("Machine Learning Linear Regression")

# Test fixed model #############################################################
options <- initMlOptions("mlRegressionLinear", "iris.csv")
options$addIndicator <- FALSE
options$addPredictions <- FALSE
options$savePath <- ""
options$saveModel <- FALSE
options$holdoutData <- "holdoutManual"
options$modelOptimization <- "manual"
options$predictedPerformancePlot <- TRUE
options$predictors <- c("Petal.Width", "Sepal.Length", "Sepal.Width", "Species")
options$predictors.types <- c("scale", "scale", "scale", "nominal")
options$setSeed <- TRUE
options$target <- "Petal.Length"
options$target.types <- "scale"
options$testDataManual <- 0.2
options$testIndicatorColumn <- ""
options$testSetIndicatorVariable <- ""
options$validationDataManual <- 0.2
options$validationMeasures <- TRUE
options$predictionsColumn <- ""
options$tableShap <- TRUE
options$fromIndex <- 1
options$toIndex <- 5
options$coefTable <- TRUE
set.seed(1)
results <- jaspTools::runAnalysis("mlRegressionLinear", "iris.csv", options)


test_that("Regression Coefficients table results match", {
	table <- results[["results"]][["coefTable"]]
	jaspTools::expect_snapshot_table(table, "regression-coefficients")
})

test_that("Data Split plot matches", {
	plotName <- results[["results"]][["plotDataSplit"]][["data"]]
	testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
	jaspTools::expect_equal_plots(testPlot, "data-split")
})

test_that("Predictive Performance Plot matches", {
	plotName <- results[["results"]][["predictedPerformancePlot"]][["data"]]
	testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
	jaspTools::expect_equal_plots(testPlot, "predictive-performance-plot")
})

test_that("Linear Regression table results match", {
	table <- results[["results"]][["regressionTable"]]
	jaspTools::expect_snapshot_table(table, "linear-regression")
})

test_that("Additive Explanations for Predictions of Test Set Cases table results match", {
	table <- results[["results"]][["tableShap"]]
	jaspTools::expect_snapshot_table(table, "additive-explanations-for-predictions-of-test-set-cases")
})

test_that("Model Performance Metrics table results match", {
	table <- results[["results"]][["validationMeasures"]]
	jaspTools::expect_snapshot_table(table, "model-performance-metrics")
})
