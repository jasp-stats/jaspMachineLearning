context("Machine Learning KNN Regression")

# Test fixed model #############################################################
options <- initMlOptions("mlRegressionKnn", "iris.csv")
options$target <- "Sepal.Length"
options$target.types <- "scale"
options$predictors <- c("Sepal.Width", "Petal.Length", "Petal.Width")
options$predictors.types <- rep("scale", 3)
options$modelOptimization <- "manual"
options$holdoutData <- "holdoutManual"
options$modelValid <- "validationManual"
options$savePath <- ""
options$predictionsColumn <- ""
options$testIndicatorColumn <- ""
options$testSetIndicatorVariable <- ""
options$dataSplitPlot <- FALSE
options$setSeed <- TRUE
set.seed(1)
results <- jaspTools::runAnalysis("mlRegressionKnn", "iris.csv", options)

# Tests specific for windows and linux
test_that("K-Nearest Neighbors Regression table results match", {
  testthat::skip_on_os("mac")
  snapshotTableNode <- results[["results"]][["regressionTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "k-nearest-neighbors-regression")
})

# Tests specific for windows and linux
test_that("K-Nearest Neighbors Regression table results match", {
  testthat::skip_on_os(c("windows", "linux"))
  table <- results[["results"]][["regressionTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
		list("Euclidean", 30, 120, 3, 0.14537037037037, "rectangular"))
})

# Test optimized model #########################################################
options <- initMlOptions("mlRegressionKnn", "wine.csv")
options$addIndicator <- FALSE
options$addPredictions <- FALSE
options$savePath <- ""
options$saveModel <- FALSE
options$holdoutData <- "holdoutManual"
options$modelOptimization <- "optimized"
options$modelValid <- "validationManual"
options$noOfFolds <- 5
options$errorVsKPlot <- TRUE
options$predictedPerformancePlot <- TRUE
options$predictors <- c("Malic", "Ash", "Alcalinity", "Magnesium", "Phenols", "Flavanoids",
                           "Nonflavanoids", "Proanthocyanins", "Color", "Hue", "Dilution",
                           "Proline")
options$predictors.types <- rep("scale", length(options$predictors))
options$setSeed <- TRUE
options$target <- "Alcohol"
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
options$featureImportanceTable <- TRUE
set.seed(1)
results <- jaspTools::runAnalysis("mlRegressionKnn", "wine.csv", options)


test_that("Data Split plot matches", {
  plotName <- results[["results"]][["plotDataSplit"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "data-split")
})

test_that("Mean Squared Error Plot matches", {
  plotName <- results[["results"]][["errorVsKPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "mean-squared-error-plot")
})

test_that("Predictive Performance Plot matches", {
  plotName <- results[["results"]][["predictedPerformancePlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "predictive-performance-plot")
})

test_that("K-Nearest Neighbors Regression table results match", {
	table <- results[["results"]][["regressionTable"]]
	jaspTools::expect_snapshot_table(table, "k-nearest-neighbors-regression-2")
})

test_that("Model Performance Metrics table results match", {
	table <- results[["results"]][["validationMeasures"]]
	jaspTools::expect_snapshot_table(table, "model-performance-metrics")
})

test_that("Feature Importance Metrics table results match", {
	table <- results[["results"]][["featureImportanceTable"]]
	jaspTools::expect_snapshot_table(table, "feature-importance-metrics")
})

# Tests specific for windows and linux
test_that("Additive Explanations for Predictions of Test Set Cases table results match", {
	testthat::skip_on_os("mac")
	snapshotTableNode <- results[["results"]][["tableShap"]]
	table <- snapshotTableNode[["data"]]
	jaspTools::expect_snapshot_table(snapshotTableNode, "additive-explanations-for-predictions-of-test-set-cases")
})

# Tests specific for mac
test_that("Additive Explanations for Predictions of Test Set Cases table results match", {
	testthat::skip_on_os(c("windows", "linux"))
	table <- results[["results"]][["tableShap"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(-0.00166666666666337, 0.090131578947366, 0.0173464912280767,
			 0.0586403508771873, 0.15866228070176, 0.0119298245614132,
			 0.0350000000000001, 0.0165131578947317, 0.0139254385964893,
			 0.0441885964912228, 0.219342105263161, 0.197302631578951,
			 13.0036842105263, 1, 13.865, -0.079342105263164, -0.0274342105263319,
			 0.123640350877189, 0.115438596491225, 0.0999780701754442,
			 -0.0200877192982407, 0.0936842105263143, -0.0321491228070219,
			 -0.0424122807017344, 0.165307017543856, 0.07493421052631,
			 0.344758771929834, 13.0036842105263, 2, 13.82, 0.00559210526314757,
			 0.106951754385966, -0.0613596491228101, -0.0133333333333319,
			 -0.0182675438596505, 0.0903947368421125, 0.215811403508772,
			 -0.00984649122806225, 0.0166008771929782, -0.0763157894736803,
			 0.0595175438596538, 0.2355701754386, 13.0036842105263, 3, 13.555,
			 -0.0131578947368443, 0.00249999999998174, 0.1319298245614,
			 0.0221710526315793, 0.160767543859652, 0.0144517543859539,
			 0.0625657894736804, -0.019122807017542, 0.000811403508775399,
			 0.0878289473684131, 0.0114692982456184, 0.331600877192992,
			 13.0036842105263, 4, 13.7975, -0.074078947368438, 0.0461403508771987,
			 0.0341228070175443, 0.0393421052631631, 0.0970394736842088,
			 -0.177236842105275, 0.2155701754386, 0.0780701754385937,
			 -0.0117105263157935, 0.105921052631581, -0.0604824561403525,
			 0.25361842105263, 13.0036842105263, 5, 13.55))
})
