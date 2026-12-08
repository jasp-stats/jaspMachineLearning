context("Machine Learning Regularized Linear Regression")

# Test fixed model #############################################################
options <- initMlOptions("mlRegressionRegularized")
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
options$setSeed <- TRUE
options$dataSplitPlot <- FALSE
set.seed(1)
results <- jaspTools::runAnalysis("mlRegressionRegularized", "iris.csv", options)

table <- results[["results"]][["regressionTable"]][["data"]]
jaspTools::expect_equal_tables(table,
		list(1, 30, 120, "L1 (Lasso)", 0.523302777777778))

# Test optimized model #########################################################
options <- initMlOptions("mlRegressionRegularized")
options$addIndicator <- FALSE
options$addPredictions <- FALSE
options$coefTable <- TRUE
options$savePath <- ""
options$saveModel <- FALSE
options$holdoutData <- "holdoutManual"
options$lambdaEvaluation <- TRUE
options$modelOptimization <- "optMin"
options$modelValid <- "validationManual"
options$noOfFolds <- 5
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
options$convergenceThreshold <- 1e-07
options$validationDataManual <- 0.2
options$validationMeasures <- TRUE
options$predictionsColumn <- ""
options$variableTrace <- TRUE
options$tableShap <- TRUE
options$fromIndex <- 1
options$toIndex <- 5
options$featureImportanceTable <- TRUE
set.seed(1)
results <- jaspTools::runAnalysis("mlRegressionRegularized", "wine.csv", options)


test_that("Regression Coefficients table results match", {
	table <- results[["results"]][["coefTable"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(12.9459323491312, "(Intercept)", 0.118921832633801, "Malic", 0, "Ash",
			 -0.0911210004065837, "Alcalinity", 0, "Magnesium", 0, "Phenols", 0,
			 "Flavanoids", 0, "Nonflavanoids", 0, "Proanthocyanins",
			 0.223311950946432, "Color", 0, "Hue", 0, "Dilution", 0.385291001485055,
			 "Proline"))
})

test_that("Data Split plot matches", {
  plotName <- results[["results"]][["plotDataSplit"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "data-split")
})

test_that("Lambda Evaluation Plot matches", {
  plotName <- results[["results"]][["lambdaEvaluation"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "lambda-evaluation-plot")
})

test_that("Predictive Performance Plot matches", {
  plotName <- results[["results"]][["predictedPerformancePlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "predictive-performance-plot")
})

test_that("Regularized Linear Regression table results match", {
	table <- results[["results"]][["regressionTable"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(0.0478001474808403, 35, 114, 29, "L1 (Lasso)", 0.381412235435271,
			 0.300036825045287))
})

test_that("Model Performance Metrics table results match", {
	table <- results[["results"]][["validationMeasures"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list("Values", 0.50327938251882, 0.0375875547943612, 0.381412235435271,
			 0.529849559303919, 0.528941020370713, 0.617585812203674))
})

test_that("Variable Trace Plot matches", {
  plotName <- results[["results"]][["variableTrace"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "variable-trace-plot")
})

test_that("Additive Explanations for Predictions of Test Set Cases table results match", {
	table <- results[["results"]][["tableShap"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(0.024054146356244, 0, 0.0536470023535767, 0, 0, 0, 0,
			 -0.0122139043075489, 0, 0, 0, 0.566998169502655, 12.9363157894737, 1,
			 13.5688012033787, 0.0731676869761486, 0, 0.257858804599646, 0, 0, 0, 0,
			 -0.0558590027274946, 0, 0, 0, 0.927932268317234, 12.9363157894737, 2,
			 14.1394155466392, -0.0414305744703007, 0, -0.07735679531371, 0, 0, 0, 0,
			 0.0122699313914669, 0, 0, 0, 0.0164207306329569, 12.9363157894737, 3,
			 12.8462190817141, 0.11682416752717, 0, 0.156716166694768, 0, 0, 0, 0,
			 -0.0760847800440025, 0, 0, 0, 0.891227105725919, 12.9363157894737, 4,
			 14.0249984493775, 0.051339446700629, 0, -0.00703858038934158, 0, 0, 0,
			 0, -0.0345687108152859, 0, 0, 0, 0.701583765670803, 12.9363157894737, 5,
			 13.6476317106405))
})

test_that("Feature Importance Metrics table results match", {
	table <- results[["results"]][["featureImportanceTable"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(0.756830909383654, "Proline", 0.622668352175553, "Color",
			 0.550871294119347, "Malic", 0.53328095194824, "Alcalinity",
			 0.509622494916518, "Ash", 0.509622494916518, "Magnesium",
			 0.509622494916518, "Phenols", 0.509622494916518, "Flavanoids",
			 0.509622494916518, "Nonflavanoids", 0.509622494916518,
			 "Proanthocyanins", 0.509622494916518, "Hue", 0.509622494916518,
			 "Dilution"))
})
