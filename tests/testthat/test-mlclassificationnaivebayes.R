context("Machine Learning Naive Bayes Classification")

# Test fixed model #############################################################
options <- initMlOptions("mlClassificationNaiveBayes", "iris.csv")
options$addIndicator <- FALSE
options$addPredictions <- FALSE
options$classProportionsTable <- TRUE
options$holdoutData <- "holdoutManual"
options$modelOptimization <- "manual"
options$modelValid <- "validationManual"
options$noOfFolds <- 5
options$predictionsColumn <- ""
options$predictors <- c("Sepal.Length", "Sepal.Width", "Petal.Length", "Petal.Width")
options$predictors.types <- rep("scale", 4)
options$saveModel <- FALSE
options$savePath <- ""
options$setSeed <- TRUE
options$supportVectorsTable <- TRUE
options$target <- "Species"
options$target.types <- "nominal"
options$testDataManual <- 0.2
options$testIndicatorColumn <- ""
options$testSetIndicatorVariable <- ""
options$validationDataManual <- 0.2
options$validationMeasures <- TRUE
options$tableShap <- TRUE
options$fromIndex <- 1
options$toIndex <- 5
options$featureImportanceTable <- TRUE
options$tablePosterior <- TRUE
set.seed(1)
results <- jaspTools::runAnalysis("mlClassificationNaiveBayes", "iris.csv", options)

test_that("Class Proportions table results match", {
	table <- results[["results"]][["classProportionsTable"]]
	jaspTools::expect_snapshot_table(table, "class-proportions")
})

test_that("Naive Bayes Classification table results match", {
	table <- results[["results"]][["classificationTable"]]
	jaspTools::expect_snapshot_table(table, "naive-bayes-classification")
})

test_that("Confusion Matrix table results match", {
	table <- results[["results"]][["confusionTable"]]
	jaspTools::expect_snapshot_table(table, "confusion-matrix")
})

test_that("Feature Importance Metrics table results match", {
	table <- results[["results"]][["featureImportanceTable"]]
	jaspTools::expect_snapshot_table(table, "feature-importance-metrics")
})

test_that("Data Split plot matches", {
	plotName <- results[["results"]][["plotDataSplit"]][["data"]]
	testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
	jaspTools::expect_equal_plots(testPlot, "data-split")
})

test_that("Feature: Sepal.Length table results match", {
	table <- results[["results"]][["tablePosterior"]][["collection"]][["tablePosterior_feature1"]]
	jaspTools::expect_snapshot_table(table, "feature-sepal-length")
})

test_that("Feature: Sepal.Width table results match", {
	table <- results[["results"]][["tablePosterior"]][["collection"]][["tablePosterior_feature2"]]
	jaspTools::expect_snapshot_table(table, "feature-sepal-width")
})

test_that("Feature: Petal.Length table results match", {
	table <- results[["results"]][["tablePosterior"]][["collection"]][["tablePosterior_feature3"]]
	jaspTools::expect_snapshot_table(table, "feature-petal-length")
})

test_that("Feature: Petal.Width table results match", {
	table <- results[["results"]][["tablePosterior"]][["collection"]][["tablePosterior_feature4"]]
	jaspTools::expect_snapshot_table(table, "feature-petal-width")
})

test_that("Additive Explanations for Predictions of Test Set Cases table results match", {
	table <- results[["results"]][["tableShap"]]
	jaspTools::expect_snapshot_table(table, "additive-explanations-for-predictions-of-test-set-cases")
})

test_that("Model Performance Metrics table results match", {
	table <- results[["results"]][["validationMeasures"]]
	jaspTools::expect_snapshot_table(table, "model-performance-metrics")
})
