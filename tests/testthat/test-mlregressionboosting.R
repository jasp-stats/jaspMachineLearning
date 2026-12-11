context("Machine Learning Boosting Regression")

# Test fixed model #############################################################
options <- initMlOptions("mlRegressionBoosting", "iris.csv")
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
results <- jaspTools::runAnalysis("mlRegressionBoosting", "iris.csv", options)

# Tests specific for windows and linux
test_that("Boosting Regression table results match", {
  testthat::skip_on_os("mac")
  table <- results[["results"]][["regressionTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
		list("Gaussian", 30, 120, 0.1, 0.102173798312874, 100))
})

# Tests specific for mac
test_that("Boosting Regression table results match", {
  testthat::skip_on_os(c("windows", "linux"))
  table <- results[["results"]][["regressionTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
		list("Gaussian", 30, 120, 0.1, 0.102173798312874, 100))
})

# Test optimized model #########################################################
options <- initMlOptions("mlRegressionBoosting", "wine.csv")
options$addIndicator <- FALSE
options$addPredictions <- FALSE
options$featureImportanceTable <- TRUE
options$savePath <- ""
options$saveModel <- FALSE
options$holdoutData <- "holdoutManual"
options$modelOptimization <- "optimized"
options$modelValid <- "validationManual"
options$noOfFolds <- 5
options$deviancePlot <- TRUE
options$outOfBagImprovementPlot <- TRUE
options$relativeInfluencePlot <- TRUE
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
set.seed(1)
results <- jaspTools::runAnalysis("mlRegressionBoosting", "wine.csv", options)


test_that("Feature Importance Metrics table results match", {
  table <- results[["results"]][["featureImportanceTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
                      list(0.726034655453254, "Color", 56.3374659933119, 0.60427128321625,
                      	 "Proline", 33.637301699025, 0.467765676635238,
                      	 "Malic", 3.11112490045746, 0.463851070930653,
                      	 "Alcalinity", 2.61212424235614, 0.465513766904581,
                      	 "Ash", 2.31808069045886, 0.461135204573884,
                      	 "Nonflavanoids", 1.98390247439059,
                      	 0.456644357341719, "Magnesium", 0,
                      	 0.456644357341719, "Phenols", 0, 0.456644357341719,
                      	 "Flavanoids", 0, 0.456644357341719,
                      	 "Proanthocyanins", 0, 0.456644357341719, "Hue", 0,
                      	 0.456644357341719, "Dilution", 0))
})

test_that("Data Split plot matches", {
  plotName <- results[["results"]][["plotDataSplit"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "data-split")
})

test_that("Deviance Plot matches", {
  plotName <- results[["results"]][["deviancePlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "deviance-plot")
})

test_that("Out-of-bag Improvement Plot matches", {
  plotName <- results[["results"]][["outOfBagImprovementPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "out-of-bag-improvement-plot")
})

test_that("Relative Influence Plot matches", {
  plotName <- results[["results"]][["relativeInfluencePlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "relative-influence-plot")
})

test_that("Predictive Performance Plot matches", {
  plotName <- results[["results"]][["predictedPerformancePlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "predictive-performance-plot")
})

test_that("Boosting Regression table results match", {
  table <- results[["results"]][["regressionTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
                      list("Gaussian", 35, 114, 29, 0.1, 0.330497309516494, 27, 0.285171711560838))
})

test_that("Evaluation Metrics table results match", {
  table <- results[["results"]][["validationMeasures"]][["data"]]
  jaspTools::expect_equal_tables(table,
                      list("Values", 0.468953353066626, 0.0349238730429426, 0.330497309516494,
                      	 0.419450439986695, 0.614822832694528,
                      	 0.57488895407417))
})

test_that("Feature Contributions to Predictions for Test Set Cases table results match", {
	skip("Does not reproduce on machine KD <-> GitHub Actions")
	table <- results[["results"]][["tableShap"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(-0.00670014251730083, 0, 0.12999822317264, 0, -0.0163668300906356,
			 0.0294712645212337, 0, 0.00731990826097717, 0, 0.0855713316980962,
			 -0.0133417280043384, 0.0313569607532998, 0.0313047600892007,
			 1, 0.278613747883173, -0.00670014251730122, 0, 0.356808234264028,
			 0, -0.0163668300906357, 0.029471264521234, 0, 0.00731990826097728,
			 0, 0.0298161593778583, -0.0133417280043382, 0.351720295929325,
			 0.0313047600892007, 2, 0.770031921830347, 0.0314906698313151,
			 0, 0.356808234264028, 0, 0.0582659151226618, 0.0294712645212338,
			 0, 0.00731990826097739, 0, 0.0855713316980959, 0.0357214007858095,
			 0.351720295929325, 0.0313047600892007, 3, 0.987673780502648,
			 0.0314906698313151, 0, 0.356808234264028, 0, 0.0582659151226618,
			 0.0294712645212338, 0, 0.00731990826097739, 0, 0.0855713316980959,
			 0.0357214007858095, 0.351720295929325, 0.0313047600892007, 4,
			 0.987673780502648, -0.00670014251730122, 0, 0.356808234264028,
			 0, 0.0582659151226618, 0.0294712645212337, 0, 0.00731990826097684,
			 0, 0.0855713316980959, 0.0357214007858095, 0.351720295929325,
			 0.0313047600892007, 5, 0.949482968154031))
})

# Test saving the predictions and the test set indicator #######################
# JASP adds the (empty) columns for the saved predictions and the test set indicator to the data of the analysis,
# and they can come before the target and the predictors. jaspTools orders the columns by the order of the options.
data <- iris
data$predictions <- NA_real_
data$testSet <- NA_real_
options <- initMlOptions("mlRegressionBoosting", data)
options$target <- "Sepal.Length"
options$target.types <- "scale"
options$predictors <- c("Sepal.Width", "Petal.Length", "Petal.Width")
options$predictors.types <- rep("scale", 3)
options$modelOptimization <- "manual"
options$holdoutData <- "holdoutManual"
options$modelValid <- "validationManual"
options$addPredictions <- TRUE
options$predictionsColumn <- "predictions"
options$addIndicator <- TRUE
options$testIndicatorColumn <- "testSet"
options$testSetIndicatorVariable <- ""
options$savePath <- ""
options$dataSplitPlot <- FALSE
options$setSeed <- TRUE
options <- c(options[c("predictionsColumn", "testIndicatorColumn", "predictors", "target")],
             options[!names(options) %in% c("predictionsColumn", "testIndicatorColumn", "predictors", "target")])
set.seed(1)
results <- jaspTools::runAnalysis("mlRegressionBoosting", data, options)

test_that("Boosting Regression runs when the predictions and the test set indicator are added to the data", {
  expect_equal(results[["status"]], "complete")
  expect_equal(results[["results"]][["predictionsColumn"]][["columnName"]], "predictions")
  expect_equal(results[["results"]][["testIndicatorColumn"]][["columnName"]], "testSet")
  expect_length(results[["results"]][["regressionTable"]][["data"]], 1)
})
