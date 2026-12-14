context("Machine Learning SVM Regression")

# Test fixed model #############################################################
options <- initMlOptions("mlRegressionSvm", "iris.csv")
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
results <- jaspTools::runAnalysis("mlRegressionSvm", "iris.csv", options)

table <- results[["results"]][["regressionTable"]][["data"]]
jaspTools::expect_equal_tables(table,
		list(1, 30, 120, 0.0909054981006285, 116))

# Test optimized model #########################################################
options <- initMlOptions("mlRegressionSvm", "iris.csv")
options$target <- "Sepal.Length"
options$target.types <- "scale"
options$predictors <- c("Sepal.Width", "Petal.Length", "Petal.Width")
options$predictors.types <- rep("scale", 3)
options$validationMeasures <- TRUE
options$supportVectorsTable <- TRUE
options$predictedPerformancePlot <- TRUE
options$modelOptimization <- "optimized"
options$addIndicator <- FALSE
options$addPredictions <- FALSE
options$holdoutData <- "holdoutManual"
options$modelValid <- "validationManual"
options$noOfFolds <- 5
options$predictionsColumn <- ""
options$saveModel <- FALSE
options$savePath <- ""
options$setSeed <- TRUE
options$testDataManual <- 0.2
options$testIndicatorColumn <- ""
options$testSetIndicatorVariable <- ""
options$validationDataManual <- 0.2
options$tableShap <- TRUE
options$fromIndex <- 1
options$toIndex <- 5
options$featureImportanceTable <- TRUE
options$optimPlot <- TRUE
set.seed(1)
results <- jaspTools::runAnalysis("mlRegressionSvm", "iris.csv", options)


test_that("Feature Importance Metrics table results match", {
	testthat::skip_on_os("mac")
	snapshotTableNode <- results[["results"]][["featureImportanceTable"]]
	table <- snapshotTableNode[["data"]]
	jaspTools::expect_snapshot_table(snapshotTableNode, "feature-importance-metrics")
})

test_that("Feature Importance Metrics table results match", {
	testthat::skip_on_os(c("windows", "linux"))
	table <- results[["results"]][["featureImportanceTable"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(1.78300763780649, "Petal.Length", 0.621068128868184, "Petal.Width",
			 0.515232867047621, "Sepal.Width"))
})

test_that("Mean Squared Error Plot matches", {
	skip("Does not reproduce on machine KD <-> GitHub Actions")
	plotName <- results[["results"]][["optimPlot"]][["data"]]
	testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
	jaspTools::expect_equal_plots(testPlot, "mean-squared-error-plot")
})

test_that("Data Split plot matches", {
	plotName <- results[["results"]][["plotDataSplit"]][["data"]]
	testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
	jaspTools::expect_equal_plots(testPlot, "data-split")
})

test_that("Predictive Performance Plot matches", {
	testthat::skip_on_os("mac")
	plotName <- results[["results"]][["predictedPerformancePlot"]][["data"]]
	testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
	jaspTools::expect_equal_plots(testPlot, "predictive-performance-plot")
})

test_that("Predictive Performance Plot matches", {
	testthat::skip_on_os(c("windows", "linux"))
	plotName <- results[["results"]][["predictedPerformancePlot"]][["data"]]
	testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
	jaspTools::expect_equal_plots(testPlot, "predictive-performance-plot-mac")
})

test_that("Support Vector Machine Regression table results match", {
	testthat::skip_on_os("mac")
	snapshotTableNode <- results[["results"]][["regressionTable"]]
	table <- snapshotTableNode[["data"]]
	jaspTools::expect_snapshot_table(snapshotTableNode, "support-vector-machine-regression")
})

test_that("Support Vector Machine Regression table results match", {
	testthat::skip_on_os(c("windows", "linux"))
	table <- results[["results"]][["regressionTable"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(3.14, 30, 96, 24, 0.0910777664859424, 0.09643691032302, 91))
})

test_that("Support Vectors table results match", {
	table <- results[["results"]][["supportVectorsTable"]]
	jaspTools::expect_snapshot_table(table, "support-vectors")
})

test_that("Additive Explanations for Predictions of Test Set Cases table results match", {
	testthat::skip_on_os("mac")
	snapshotTableNode <- results[["results"]][["tableShap"]]
	table <- snapshotTableNode[["data"]]
	jaspTools::expect_snapshot_table(snapshotTableNode, "additive-explanations-for-predictions-of-test-set-cases")
})

test_that("Additive Explanations for Predictions of Test Set Cases table results match", {
	testthat::skip_on_os(c("windows", "linux"))
	table <- results[["results"]][["tableShap"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(-1.5532850309289, 0.503973734318523, 0.0318957853857311,
			 5.85717255743813, 1, 4.83975704621348, -1.62248009495172,
			 0.503973734318508, 0.364721372019836, 5.85717255743813, 2,
			 5.10338756882475, -1.5532850309289, 0.503973734318523,
			 0.231591137366183, 5.85717255743813, 3, 5.03945239819395,
			 -1.62248009495172, 0.503973734318508, -0.101234449267856,
			 5.85717255743813, 4, 4.63743174753707, -1.5532850309289,
			 0.503973734318523, 0.431286489346652, 5.85717255743813, 5,
			 5.2391477501744))
})

test_that("Model Performance Metrics table results match", {
	testthat::skip_on_os("mac")
	snapshotTableNode <- results[["results"]][["validationMeasures"]]
	table <- snapshotTableNode[["data"]]
	jaspTools::expect_snapshot_table(snapshotTableNode, "model-performance-metrics")
})

test_that("Model Performance Metrics table results match", {
	testthat::skip_on_os(c("windows", "linux"))
	table <- results[["results"]][["validationMeasures"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list("Values", 0.24078056701911, 0.0436122900358218, 0.0910777664859424,
			 0.185238064764224, 0.817554506894867, 0.301790931749021))
})
