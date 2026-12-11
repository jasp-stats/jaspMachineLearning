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
  table <- results[["results"]][["classProportionsTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
                      list(0.331460674157303, 1, 0.4, 0.289473684210526, 0.413793103448276,
                      	 0.398876404494382, 2, 0.428571428571429,
                      	 0.412280701754386, 0.310344827586207,
                      	 0.269662921348315, 3, 0.171428571428571,
                      	 0.298245614035088, 0.275862068965517))
})

test_that("K-Nearest Neighbors Classification table results match", {
  table <- results[["results"]][["classificationTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
                      list("Euclidean", 35, 114, 29, 1, 0.942857142857143, 0.96551724137931,
                      	 "rectangular"))
})

test_that("Confusion Matrix table results match", {
  table <- results[["results"]][["confusionTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
                      list("Observed", 1, 14, 0, 0, "", 2, 2, 13, 0, "", 3, 0, 0, 6))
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
  table <- results[["results"]][["validationMeasures"]][["data"]]
  jaspTools::expect_equal_tables(table,
   list(0.942857142857143, 0.952380952380952, 0.933333333333333, 0.125, 0, 0,
   	 0.0952380952380952, 1, 0.889756521002609, 1, 0.875, 1,
   	 0.457142857142857, 14, 0.904761904761905, 0.875, 0.942857142857143,
   	 0.933333333333333, 0.928571428571429, 0, 0.133333333333333,
   	 0.0909090909090909, 0, 2, 0.887625364598595, 0.909090909090909, 1,
   	 0.866666666666667, 0.371428571428571, 15, 1, 0.866666666666667, 1, 1,
   	 1, 0, 0, 0, 0, 3, 1, 1, 1, 1, 0.171428571428571, 6, 1, 1,
   	 0.961904761904762, 0.961904761904762, 0.942721088435374,
   	 0.0416666666666667, 0.0444444444444444, 0.0303030303030303,
   	 0.0317460317460317, "Average / Total", 0.925793961867068,
   	 0.96969696969697, 0.95, 0.942857142857143, 1, 35, 0.968253968253968,
   	 0.913888888888889))
})

test_that("Additive Explanations for Predictions of Test Set Cases table results match", {
	table <- results[["results"]][["tableShap"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(0.0701754385964912, 0.166666666666667, 0.0526315789473685,
			 0.0263157894736842, 0, 0.114035087719298, 0, 0, 0.043859649122807,
			 0.0789473684210527, 0.0614035087719298, 0, 0.0964912280701754,
			 0.289473684210526, 1, "1 (1)", 0.0175438596491228, 0.201754385964912,
			 0.00877192982456143, 0, 0, 0.192982456140351, 0, 0.00877192982456143,
			 0.0350877192982456, 0, 0, 0.087719298245614, 0.157894736842105,
			 0.289473684210526, 2, "1 (1)", 0.0175438596491228, 0.105263157894737,
			 0.00877192982456138, 0.201754385964912, 0, 0.0175438596491228,
			 0.140350877192982, 0.0350877192982456, 0.00877192982456143,
			 0.0175438596491228, 0.0350877192982457, 0.12280701754386, 0,
			 0.289473684210526, 3, "1 (1)", 0.0263157894736842, 0.201754385964912,
			 -0.00877192982456143, 0, 0, 0.18421052631579, 0, -0.00877192982456143,
			 0.0350877192982456, 0, 0.0350877192982456, 0.0964912280701755,
			 0.149122807017544, 0.289473684210526, 4, "1 (1)", 0.043859649122807,
			 0.201754385964912, 0.0175438596491229, 0.00877192982456143, 0,
			 0.219298245614035, 0, 0.00877192982456132, -0.00877192982456132,
			 0.0701754385964912, 0.0438596491228069, 0, 0.105263157894737,
			 0.289473684210526, 5, "1 (1)"))
})

# Tests specific for windows and linux
test_that("Feature Importance Metrics table results match", {
	testthat::skip_on_os("mac")
	table <- results[["results"]][["featureImportanceTable"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(21.9206100853033, "Proline", 14.1839241728433, "Color",
			 12.1576492910086, "Alcohol", 9.76296079429475, "Alcalinity",
			 9.02613356453666, "Ash", 7.36827229758095, "Flavanoids",
			 7.18406549014142, "Proanthocyanins", 6.2630314529438, "Magnesium",
			 6.07882464550428, "Malic", 4.05254976366952, "Hue", 2.57889530415333,
			 "Nonflavanoids", 0.552620422318571, "Dilution", 0, "Phenols"))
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
