context("Machine Learning Neural Network Regression")

# Test fixed model #############################################################
options <- initMlOptions("mlRegressionNeuralNetwork", "iris.csv")
options$addIndicator <- FALSE
options$addPredictions <- FALSE
options$algorithm <- "rprop+"
options$coefficientsTable <- TRUE
options$dataSplitPlot <- FALSE
options$holdoutData <- "holdoutManual"
options$layers <- list(list(nodes = 1, value = "#"))
options$modelOptimization <- "manual"
options$modelValid <- "validationManual"
options$predictionsColumn <- ""
options$predictors <- c("Sepal.Width", "Petal.Length", "Petal.Width")
options$predictors.types <- rep("scale", 3)
options$saveModel <- FALSE
options$savePath <- ""
options$setSeed <- TRUE
options$target <- "Sepal.Length"
options$target.types <- "scale"
options$testDataManual <- 0.2
options$testIndicatorColumn <- ""
options$testSetIndicatorVariable <- ""
options$threshold <- 0.05
options$validationDataManual <- 0.2
options$validationMeasures <- TRUE
options$tableShap <- TRUE
options$fromIndex <- 1
options$toIndex <- 5
options$featureImportanceTable <- TRUE
set.seed(1)
results <- jaspTools::runAnalysis("mlRegressionNeuralNetwork", "iris.csv", options)


test_that("Network Weights table results match", {
	table <- results[["results"]][["coefficientsTable"]]
	jaspTools::expect_snapshot_table(table, "network-weights")
})

test_that("Neural Network Regression table results match", {
	table <- results[["results"]][["regressionTable"]]
	jaspTools::expect_snapshot_table(table, "neural-network-regression")
})

test_that("Model Performance Metrics table results match", {
	table <- results[["results"]][["validationMeasures"]]
	jaspTools::expect_snapshot_table(table, "model-performance-metrics")
})

test_that("Additive Explanations for Predictions of Test Set Cases table results match", {
	table <- results[["results"]][["tableShap"]]
	jaspTools::expect_snapshot_table(table, "additive-explanations-for-predictions-of-test-set-cases")
})

test_that("Feature Importance Metrics table results match", {
	table <- results[["results"]][["featureImportanceTable"]]
	jaspTools::expect_snapshot_table(table, "feature-importance-metrics")
})
