context("Machine Learning KNN Classification")

# Test fixed model #########################################################
options <- initMlOptions("mlClassificationKnn", "iris.csv")
options$holdoutData <- "holdoutManual"
options$modelOptimization <- "manual"
options$modelValid <- "validationManual"
options$predictionsColumn <- ""
options$predictors <- c("Sepal.Length", "Sepal.Width", "Petal.Length", "Petal.Width")
options$predictors.types <- rep("scale", 4)
options$savePath <- ""
options$setSeed <- TRUE
options$target <- "Species"
options$target.types <- "nominal"
options$testIndicatorColumn <- ""
options$testSetIndicatorVariable <- ""
options$dataSplitPlot <- FALSE
options$confusionTable <- FALSE
set.seed(1)
results <- jaspTools::runAnalysis("mlClassificationKnn", "iris.csv", options)

table <- results[["results"]][["classificationTable"]][["data"]]
jaspTools::expect_equal_tables(table,
		list("Euclidean", 30, 120, 3, 0.933333333333333, "rectangular"))

# Test optimized model #########################################################
options <- initMlOptions("mlClassificationKnn", "wine.csv")
options$addPredictions <- FALSE
options$addIndicator <- FALSE
options$andrewsCurve <- TRUE
options$predictionsColumn <- ""
options$classProportionsTable <- TRUE
options$savePath <- ""
options$saveModel <- FALSE
options$holdoutData <- "holdoutManual"
options$modelOptimization <- "optimized"
options$modelValid <- "validationManual"
options$noOfFolds <- 5
options$errorVsKPlot <- TRUE
options$weightsPlot <- TRUE
options$predictors <- c("Alcohol", "Malic", "Ash", "Alcalinity", "Magnesium", "Phenols",
                           "Flavanoids", "Nonflavanoids", "Proanthocyanins", "Color",
                           "Hue", "Dilution", "Proline")
options$predictors.types <- rep("scale", length(options$predictors))
options$rocCurve <- TRUE
options$setSeed <- TRUE
options$target <- "Type"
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
results <- jaspTools::runAnalysis("mlClassificationKnn", "wine.csv", options)


test_that("Andrews Curves Plot matches", {
  plotName <- results[["results"]][["andrewsCurve"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "andrews-curves-plot")
})

test_that("Class Proportions table results match", {
  table <- results[["results"]][["classProportionsTable"]]
  jaspTools::expect_snapshot_table(table, "class-proportions")
})

test_that("K-Nearest Neighbors Classification table results match", {
  table <- results[["results"]][["classificationTable"]]
  jaspTools::expect_snapshot_table(table, "k-nearest-neighbors-classification")
})

test_that("Confusion Matrix table results match", {
  table <- results[["results"]][["confusionTable"]]
  jaspTools::expect_snapshot_table(table, "confusion-matrix")
})

test_that("Data Split plot matches", {
  plotName <- results[["results"]][["plotDataSplit"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "data-split")
})

test_that("Classification Accuracy Plot matches", {
  plotName <- results[["results"]][["errorVsKPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "classification-accuracy-plot")
})

test_that("Rectangular Weight Function plot matches", {
	plotName <- results[["results"]][["weightsPlot"]][["data"]]
	testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
	jaspTools::expect_equal_plots(testPlot, "rectangular-weight-function")
})

test_that("ROC Curves Plot matches", {
  plotName <- results[["results"]][["rocCurve"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "roc-curves-plot")
})

test_that("Evaluation Metrics table results match", {
  table <- results[["results"]][["validationMeasures"]]
  jaspTools::expect_snapshot_table(table, "evaluation-metrics")
})

test_that("Additive Explanations for Predictions of Test Set Cases table results match", {
	table <- results[["results"]][["tableShap"]]
	jaspTools::expect_snapshot_table(table, "additive-explanations-for-predictions-of-test-set-cases")
})

# Tests specific for windows and linux
test_that("Feature Importance Metrics table results match", {
	testthat::skip_on_os("mac")
	snapshotTableNode <- results[["results"]][["featureImportanceTable"]]
	table <- snapshotTableNode[["data"]]
	jaspTools::expect_snapshot_table(snapshotTableNode, "feature-importance-metrics")
})

# Tests specific for mac
test_that("Feature Importance Metrics table results match", {
	testthat::skip_on_os(c("windows", "linux"))
	table <- results[["results"]][["featureImportanceTable"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(21.9206100853033, "Proline", 14.1839241728433, "Color",
			 12.1576492910086, "Alcohol", 9.76296079429475, "Alcalinity",
			 9.02613356453666, "Ash", 7.36827229758094, "Flavanoids",
			 7.18406549014142, "Proanthocyanins", 6.2630314529438, "Magnesium",
			 6.07882464550428, "Malic", 4.05254976366952, "Hue", 2.57889530415333,
			 "Nonflavanoids", 0.552620422318571, "Dilution", 0, "Phenols"))
})
