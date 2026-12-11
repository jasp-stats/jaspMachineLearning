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
  table <- results[["results"]][["regressionTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
		list("Euclidean", 30, 120, 3, 0.14537037037037, "rectangular"))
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
		list(-0.00166666666666693, 0.0901315789473678, 0.0173464912280696,
			 0.0586403508771927, 0.158662280701755, 0.0119298245614043,
			 0.0350000000000001, 0.0165131578947371, 0.0139254385964911,
			 0.0441885964912281, 0.219342105263157, 0.197302631578948,
			 13.0036842105263, 1, 13.865, -0.0793421052631569, -0.0274342105263159,
			 0.123640350877194, 0.115438596491229, 0.0999780701754389,
			 -0.020087719298246, 0.093684210526316, -0.0321491228070165,
			 -0.0424122807017557, 0.165307017543858, 0.0749342105263153,
			 0.344758771929824, 13.0036842105263, 2, 13.82, 0.00559210526315823,
			 0.106951754385966, -0.0613596491228083, -0.0133333333333319,
			 -0.0182675438596505, 0.0903947368421054, 0.215811403508772,
			 -0.00984649122806935, 0.0166008771929818, -0.0763157894736839,
			 0.0595175438596485, 0.235570175438596, 13.0036842105263, 3, 13.555,
			 -0.0131578947368425, 0.0024999999999995, 0.131929824561404,
			 0.0221710526315793, 0.160767543859649, 0.0144517543859646,
			 0.062565789473684, -0.0191228070175438, 0.000811403508771846,
			 0.0878289473684202, 0.0114692982456148, 0.331600877192983,
			 13.0036842105263, 4, 13.7975, -0.074078947368422, 0.0461403508771934,
			 0.0341228070175443, 0.0393421052631577, 0.0970394736842106,
			 -0.177236842105263, 0.215570175438597, 0.0780701754385973,
			 -0.0117105263157899, 0.105921052631578, -0.0604824561403507,
			 0.253618421052632, 13.0036842105263, 5, 13.55))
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
