context("Machine Learning KNN Regression")

# Test fixed model #############################################################
options <- initMlOptions("mlRegressionKnn")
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
  table <- results[["results"]][["regressionTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
		list("Euclidean", 30, 120, 3, 0.186888888888889, "rectangular"))
})

# Tests specific for windows and linux
test_that("K-Nearest Neighbors Regression table results match", {
  testthat::skip_on_os(c("windows", "linux"))
  table <- results[["results"]][["regressionTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
		list("Euclidean", 30, 120, 3, 0.14537037037037, "rectangular"))
})

# Test optimized model #########################################################
options <- initMlOptions("mlRegressionKnn")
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
	table <- results[["results"]][["regressionTable"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list("Euclidean", 35, 114, 29, 4, 0.409699642857143, 0.32346151724138,
			 "rectangular"))
})

test_that("Model Performance Metrics table results match", {
	table <- results[["results"]][["validationMeasures"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list("Values", 0.535, 0.0401501431955442, 0.409699642857143,
			 0.629910233784575, 0.456680632115685, 0.640077841248346))
})

test_that("Feature Importance Metrics table results match", {
	table <- results[["results"]][["featureImportanceTable"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(0.564312912412822, "Proline", 0.508414947830138, "Color",
			 0.484477190893602, "Alcalinity", 0.480905089415962, "Malic",
			 0.468826241959087, "Hue", 0.462042454537614, "Ash", 0.458701391043278,
			 "Phenols", 0.457866927810676, "Nonflavanoids", 0.453239829752073,
			 "Dilution", 0.451809826236106, "Flavanoids", 0.450693171046631,
			 "Proanthocyanins", 0.434721424821384, "Magnesium"))
})

# Tests specific for windows and linux
test_that("Additive Explanations for Predictions of Test Set Cases table results match", {
	testthat::skip_on_os("mac")
	table <- results[["results"]][["tableShap"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(-0.0864035087719248, 0.0501973684210526, -0.077017543859645, -0.0187500000000025,
			 0.0237938596491336, 0.128684210526309, 0.191820175438606, 0.0370614035087691,
			 0.0243640350877179, 0.0652850877192943, 0.0411622807017551,
			 -0.0553508771929838, 13.1026535087719, 1, 13.4275, -0.00848684210526152,
			 0.011228070175445, -0.0341228070175461, 0.0382456140350929,
			 0.0517763157894535, 0.0712061403508759, 0.060570175438599, -0.0117982456140471,
			 0.024276315789475, 0.0358333333333309, -0.0710964912280705,
			 0.277214912280701, 13.1026535087719, 2, 13.5475, 0.206074561403501,
			 0.0446929824561373, 0.0288596491228024, 0.082061403508769, -0.0530921052631665,
			 -0.092807017543846, 0.0501973684210597, -0.0188596491227973,
			 0.0681140350877278, 0.14436403508773, 0.291008771929823, 0.191732456140352,
			 13.1026535087719, 3, 14.045, 0.104144736842107, 0.0335964912280708,
			 0.0816228070175367, 0.059473684210527, -0.0963596491227783,
			 -0.0229385964912296, 0.0222587719298168, 0.00550438596491176,
			 -0.00664473684210876, 0.264758771929833, -0.0450877192982251,
			 0.387017543859656, 13.1026535087719, 4, 13.89, -0.0373026315789442,
			 0.0040131578947431, 0.0603728070175489, -0.0179824561403539,
			 0.101052631578945, -0.0175657894736609, 0.0355482456140326,
			 -0.0255701754386042, 0.0128728070175406, 0.0723684210526265,
			 0.0514912280701711, 0.275548245614035, 13.1026535087719, 5,
			 13.6175))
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
