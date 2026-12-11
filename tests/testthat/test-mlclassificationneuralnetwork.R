context("Machine Learning Neural Network Classification")

# Test fixed model #############################################################
options <- initMlOptions("mlClassificationNeuralNetwork", "iris.csv")
options$addIndicator <- FALSE
options$addPredictions <- FALSE
options$algorithm <- "backprop"
options$classProportionsTable <- TRUE
options$coefficientsTable <- TRUE
options$dataSplitPlot <- FALSE
options$holdoutData <- "holdoutManual"
options$layers <- list(list(nodes = 1, value = "#"))
options$modelOptimization <- "manual"
options$modelValid <- "validationManual"
options$predictionsColumn <- ""
options$predictors <- c("Sepal.Length", "Sepal.Width", "Petal.Length", "Petal.Width")
options$predictors.types <- rep("scale", 4)
options$saveModel <- FALSE
options$savePath <- ""
options$setSeed <- TRUE
options$target <- "Species"
options$target.types <- "nominal"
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
results <- jaspTools::runAnalysis("mlClassificationNeuralNetwork", "iris.csv", options)


test_that("Class Proportions table results match", {
	table <- results[["results"]][["classProportionsTable"]]
	jaspTools::expect_snapshot_table(table, "class-proportions")
})

test_that("Neural Network Classification table results match", {
	table <- results[["results"]][["classificationTable"]]
	jaspTools::expect_snapshot_table(table, "neural-network-classification")
})

test_that("Network Weights table results match", {
	table <- results[["results"]][["coefficientsTable"]]
	jaspTools::expect_snapshot_table(table, "network-weights")
})

test_that("Confusion Matrix table results match", {
	table <- results[["results"]][["confusionTable"]]
	jaspTools::expect_snapshot_table(table, "confusion-matrix")
})

test_that("Evaluation Metrics table results match", {
  table <- results[["results"]][["validationMeasures"]]
  jaspTools::expect_snapshot_table(table, "evaluation-metrics")
})

test_that("Additive Explanations for Predictions of Test Set Cases table results match", {
	table <- results[["results"]][["tableShap"]]
	jaspTools::expect_snapshot_table(table, "additive-explanations-for-predictions-of-test-set-cases")
})

test_that("Feature Importance Metrics table results match", {
	table <- results[["results"]][["featureImportanceTable"]]
	jaspTools::expect_snapshot_table(table, "feature-importance-metrics")
})
