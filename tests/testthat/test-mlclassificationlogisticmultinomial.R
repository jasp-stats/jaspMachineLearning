context("Machine Learning Logistic / Multinomial Regression Classification")

# Test logistic regression model ############################################
options <- initMlOptions("mlClassificationLogisticMultinomial", "spiral.csv")
options$addIndicator <- FALSE
options$addPredictions <- FALSE
options$coefTable <- TRUE
options$coefTableConfInt <- TRUE
options$classProportionsTable <- TRUE
options$holdoutData <- "holdoutManual"
options$link <- "logit"
options$modelOptimization <- "manual"
options$modelValid <- "validationManual"
options$predictionsColumn <- ""
options$predictors <- c("x", "y")
options$predictors.types <- rep("scale", 2)
options$saveModel <- FALSE
options$savePath <- ""
options$setSeed <- TRUE
options$target <- "color"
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
options$seed <- 2
set.seed(1)
results <- jaspTools::runAnalysis("mlClassificationLogisticMultinomial", "spiral.csv", options)

test_that("Class Proportions table results match", {
	table <- results[["results"]][["classProportionsTable"]]
	jaspTools::expect_snapshot_table(table, "class-proportions")
})

test_that("Model Summary: Logistic Regression Classification table results match", {
	table <- results[["results"]][["classificationTable"]]
	jaspTools::expect_snapshot_table(table, "model-summary-logistic-regression-classification")
})

test_that("Regression Coefficients table results match", {
	table <- results[["results"]][["coefTable"]]
	jaspTools::expect_snapshot_table(table, "regression-coefficients")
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
	jaspTools::expect_equal_plots(testPlot, "data-split-1")
})

test_that("Additive Explanations for Predictions of Test Set Cases table results match", {
	table <- results[["results"]][["tableShap"]]
	jaspTools::expect_snapshot_table(table, "additive-explanations-for-predictions-of-test-set-cases")
})

test_that("Model Performance Metrics table results match", {
	table <- results[["results"]][["validationMeasures"]]
	jaspTools::expect_snapshot_table(table, "model-performance-metrics")
})

# Test multinomial regression model ############################################
options <- initMlOptions("mlClassificationLogisticMultinomial", "iris.csv")
options$addIndicator <- FALSE
options$addPredictions <- FALSE
options$coefTable <- TRUE
options$coefTableConfInt <- TRUE
options$classProportionsTable <- TRUE
options$holdoutData <- "holdoutManual"
options$link <- "logit"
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
options$validationDataManual <- 0.2
options$validationMeasures <- TRUE
options$tableShap <- TRUE
options$fromIndex <- 1
options$toIndex <- 5
options$featureImportanceTable <- TRUE
set.seed(1)
results <- jaspTools::runAnalysis("mlClassificationLogisticMultinomial", "iris.csv", options)

test_that("Class Proportions table results match", {
	table <- results[["results"]][["classProportionsTable"]]
	jaspTools::expect_snapshot_table(table, "class-proportions-2")
})

test_that("Model Summary: Multinomial Regression Classification table results match", {
	table <- results[["results"]][["classificationTable"]]
	jaspTools::expect_snapshot_table(table, "model-summary-multinomial-regression-classification")
})

test_that("Regression Coefficients table results match", {
	table <- results[["results"]][["coefTable"]]
	jaspTools::expect_snapshot_table(table, "regression-coefficients-2")
})

test_that("Confusion Matrix table results match", {
	table <- results[["results"]][["confusionTable"]]
	jaspTools::expect_snapshot_table(table, "confusion-matrix-2")
})

test_that("Feature Importance Metrics table results match", {
	table <- results[["results"]][["featureImportanceTable"]]
	jaspTools::expect_snapshot_table(table, "feature-importance-metrics-2")
})

test_that("Data Split plot matches", {
	plotName <- results[["results"]][["plotDataSplit"]][["data"]]
	testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
	jaspTools::expect_equal_plots(testPlot, "data-split-2")
})

test_that("Additive Explanations for Predictions of Test Set Cases table results match", {
	table <- results[["results"]][["tableShap"]]
	jaspTools::expect_snapshot_table(table, "additive-explanations-for-predictions-of-test-set-cases-2")
})

test_that("Model Performance Metrics table results match", {
	table <- results[["results"]][["validationMeasures"]]
	jaspTools::expect_snapshot_table(table, "model-performance-metrics-2")
})
