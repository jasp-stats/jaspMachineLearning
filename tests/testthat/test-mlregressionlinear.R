context("Machine Learning Linear Regression")

# Test fixed model #############################################################
options <- initMlOptions("mlRegressionLinear")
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
	table <- results[["results"]][["coefTable"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(2.52840877350135, 6.33199113540036e-31, 0.158000724489908,
			 16.0025137964658, "(Intercept)", 0.403301115898048,
			 0.000136926600816391, 0.102161065920616, 3.94769878587047,
			 "Petal.Width", 0.504715700229568, 4.75415794788578e-19,
			 0.0469258244272566, 10.7556064574202, "Sepal.Length",
			 -0.0671145292375027, 0.107826460860425, 0.0414086404617853,
			 -1.62078562563387, "Sepal.Width", 1.589543174675, 1.03829622319276e-12,
			 0.19823728207231, 8.01838664280715, "Species (versicolor)",
			 2.11904610764088, 9.60424452268395e-12, 0.279273513165217,
			 7.5877088508113, "Species (virginica)"))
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
	table <- results[["results"]][["regressionTable"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(0.977572417244947, 30, 120, 0.978514752654823, 0.0588086073726731))
})

test_that("Additive Explanations for Predictions of Test Set Cases table results match", {
	table <- results[["results"]][["tableShap"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(-0.546297328407681, -0.793380602025683, -0.00654413427046485,
			 -1.26268019388507, 3.84416666666666, 1, 1.23526440807777,
			 -0.54629732840768, -0.549576063631107, -0.0835339492170981,
			 -1.26268019388507, 3.84416666666666, 2, 1.40207913152572,
			 -0.54629732840768, -0.549576063631107, -0.0527380232384467,
			 -1.26268019388507, 3.84416666666666, 3, 1.43287505750437,
			 -0.54629732840768, -0.915282871222973, 0.0242517917081932,
			 -1.26268019388507, 3.84416666666666, 4, 1.14415806485913,
			 -0.54629732840768, -0.305771525236531, -0.0989319122064227,
			 -1.26268019388507, 3.84416666666666, 5, 1.63048570693097))
})

test_that("Model Performance Metrics table results match", {
	table <- results[["results"]][["validationMeasures"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list("Values", 0.189056757659493, 0.074364825704638, 0.0588086073726731,
			 0.0216754650697143, 0.977702801654217, 0.242504860513502))
})
