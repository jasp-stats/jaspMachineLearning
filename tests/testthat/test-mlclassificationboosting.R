context("Machine Learning Boosting Classification")

# Test fixed model #########################################################
options <- initMlOptions("mlClassificationBoosting", "iris.csv")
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
results <- jaspTools::runAnalysis("mlClassificationBoosting", "iris.csv", options)

table <- results[["results"]][["classificationTable"]][["data"]]
jaspTools::expect_equal_tables(table,
		list(30, 120, 0.1, 0.933333333333333, 100))

# Test optimized model #########################################################
options <- initMlOptions("mlClassificationBoosting", "wine.csv")
options$addPredictions <- FALSE
options$addIndicator <- FALSE
options$andrewsCurve <- TRUE
options$featureImportanceTable <- TRUE
options$predictionsColumn <- ""
options$classProportionsTable <- TRUE
options$savePath <- ""
options$saveModel <- FALSE
options$holdoutData <- "holdoutManual"
options$modelOptimization <- "optimized"
options$modelValid <- "validationManual"
options$noOfFolds <- 5
options$deviancePlot <- TRUE
options$outOfBagImprovementPlot <- TRUE
options$relativeInfluencePlot <- TRUE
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
set.seed(1)
results <- jaspTools::runAnalysis("mlClassificationBoosting", "wine.csv", options)

test_that("Class Proportions table results match", {
  table <- results[["results"]][["classProportionsTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
                      list(0.331460674157303, 1, 0.4, 0.289473684210526, 0.413793103448276,
                      	 0.398876404494382, 2, 0.428571428571429,
                      	 0.412280701754386, 0.310344827586207,
                      	 0.269662921348315, 3, 0.171428571428571,
                      	 0.298245614035088, 0.275862068965517))
})

test_that("Confusion Matrix table results match", {
  table <- results[["results"]][["confusionTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
                      list("Observed", 1, 14, 0, 0, "", 2, 0, 15, 0, "", 3, 0, 0, 6))
})

test_that("Evaluation Metrics table results match", {
  table <- results[["results"]][["validationMeasures"]][["data"]]
  jaspTools::expect_equal_tables(table,
   list(1, 0.989795918367347, 1, 0, 0, 0, 0, 1, 1, 1, 1, 1, 0.4, 14, 1, 1, 1, 1,
   	 1, 0, 0, 0, 0, 2, 1, 1, 1, 1, 0.428571428571429, 15, 1, 1, 1, 1, 1, 0, 0,
   	 0, 0, 3, 1, 1, 1, 1, 0.171428571428571, 6, 1, 1, 1, 0.996598639455782, 1,
   	 0, 0, 0, 0, "Average / Total", 1, 1, 1, 1, 1, 35, 1, 1))
})

test_that("Feature Contributions to Predictions for Test Set Cases table results match", {
	skip("Does not reproduce on machine KD <-> GitHub Actions")
	table <- results[["results"]][["tableShap"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(-0.0150822123508907, 0.159929656349742, 0.0417039066834324, 0.0319091531835033,
			 0.0507163099941813, 0.013427306659579, 0.116594538544877, 0.105521840234203,
			 0.0999814923383288, 0.00284520779706354, 0.0167544051680328,
			 0, -0.0336486168114327, 0.324584764525254, 1, "1 (0.915)", 5.37876421069505e-07,
			 0.0181252669779804, 1.10340389214425e-06, 0.184912951717921,
			 0.000536054987528733, 0.293751186421069, 0.0546718264256107,
			 7.1285765782525e-06, 5.00288138793881e-05, 1.42973015537784e-07,
			 1.65533451035316e-06, 0, 0.123354284265876, 0.324584764525254,
			 2, "1 (1)", 2.42044409766162e-05, 0.0123209555645536, 5.6333492063354e-06,
			 0.156003257147095, 7.45997318882807e-05, 0.353846301230481,
			 0.0295431352261265, 4.00556964907928e-06, 0.000222745823264647,
			 5.76329424184507e-07, 3.64201702562905e-06, 0, 0.123354284265876,
			 0.324584764525254, 3, "1 (1)", 2.42044409766162e-05, 0.0123209555645536,
			 5.6333492063354e-06, 0.156003257147095, 7.45997318882807e-05,
			 0.353846301230481, 0.0295431352261265, 4.00556964907928e-06,
			 0.000222745823264647, 5.76329424184507e-07, 3.64201702562905e-06,
			 0, 0.123354284265876, 0.324584764525254, 4, "1 (1)", -2.09319118182894e-06,
			 0.00968685617741993, 5.69083017809557e-06, 0.156003257147095,
			 7.54586161424431e-05, 0.353846301230481, 0.0322349904847964,
			 2.13704773278645e-05, 0.000173208048563356, 6.39177424877069e-07,
			 4.23279087402584e-06, 0, 0.123354284265876, 0.324584764525254,
			 5, "1 (1)"))
})

test_that("Data Split plot matches", {
  plotName <- results[["results"]][["plotDataSplit"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "data-split")
})

test_that("Andrews Curves Plot matches", {
  plotName <- results[["results"]][["andrewsCurve"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "andrews-curves-plot")
})

test_that("Boosting Classification table results match", {
  table <- results[["results"]][["classificationTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
   list(35, 114, 29, 0.1, 1, 37, 1))
})

# Tests specific for windows and linux
test_that("Relative Influence table results match", {
  testthat::skip_on_os("mac")
  table <- results[["results"]][["featureImportanceTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
   list(21.4684229860115, "Proline", 29.5932400467341, 15.6343238010218,
   	 "Flavanoids", 22.2402862239123, 10.5930091966071, "Color",
   	 18.1859793176053, 7.62411521522484, "Alcohol", 11.3696233469182,
   	 4.0615176920658, "Dilution", 7.8530352998027, 6.00779839512275, "Hue",
   	 6.44567758092844, 4.70268858213815, "Alcalinity", 1.95644097584882,
   	 4.22207659424387, "Malic", 1.09818499126916, 3.41438532531419, "Ash",
   	 0.539066635381255, 3.59393806804732, "Magnesium", 0.40333626609041,
   	 3.71376375864298, "Phenols", 0.269195786679968, 3.30121524268066,
   	 "Proanthocyanins", 0.0459335288292677, 3.25041213166829, "Nonflavanoids",
   	 0))
})

test_that("Deviance Plot matches", {
  testthat::skip_on_os("mac")
  plotName <- results[["results"]][["deviancePlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "deviance-plot")
})

test_that("Out-of-bag Improvement Plot matches", {
  testthat::skip_on_os("mac")
  plotName <- results[["results"]][["outOfBagImprovementPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "out-of-bag-improvement-plot")
})

test_that("Relative Influence Plot matches", {
  testthat::skip_on_os("mac")
  plotName <- results[["results"]][["relativeInfluencePlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "relative-influence-plot")
})

test_that("ROC Curves Plot matches", {
  testthat::skip_on_os("mac")
  plotName <- results[["results"]][["rocCurve"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "roc-curves-plot")
})

# Tests specific for mac
test_that("Relative Influence table results match", {
  testthat::skip_on_os(c("windows", "linux"))
  table <- results[["results"]][["featureImportanceTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
   list(21.3997563227487, "Proline", 29.5961484987575, 15.6199185197088,
   	 "Flavanoids", 22.2398071540161, 10.5859602010927, "Color",
   	 18.1892054860962, 7.61553130596101, "Alcohol", 11.3679460751185,
   	 4.05813085204088, "Dilution", 7.85296065107014, 6.00368210719023, "Hue",
   	 6.44441438082148, 4.70243878546607, "Alcalinity", 1.95638427688373,
   	 4.21813146653957, "Malic", 1.09673598526802, 3.41184402918288, "Ash",
   	 0.538116793848285, 3.59080880317585, "Magnesium", 0.403277190074695,
   	 3.7105817679555, "Phenols", 0.269139658479032, 3.29818777718397,
   	 "Proanthocyanins", 0.0458638495662933, 3.2474220391152, "Nonflavanoids", 0))
})

test_that("Deviance Plot matches", {
  testthat::skip_on_os(c("windows", "linux"))
  plotName <- results[["results"]][["deviancePlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "deviance-plot-mac")
})

test_that("Out-of-bag Improvement Plot matches", {
  testthat::skip_on_os(c("windows", "linux"))
  plotName <- results[["results"]][["outOfBagImprovementPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "out-of-bag-improvement-plot-mac")
})

test_that("Relative Influence Plot matches", {
  testthat::skip_on_os(c("windows", "linux"))
  plotName <- results[["results"]][["relativeInfluencePlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "relative-influence-plot-mac")
})

test_that("ROC Curves Plot matches", {
  testthat::skip_on_os(c("windows", "linux"))
  plotName <- results[["results"]][["rocCurve"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "roc-curves-plot-mac")
})

# Test saving the predictions and the test set indicator #######################
# JASP adds the (empty) columns for the saved predictions and the test set indicator to the data of the analysis,
# and they can come before the target and the predictors. jaspTools orders the columns by the order of the options.
data <- iris
data$predictions <- NA_real_
data$testSet <- NA_real_
options <- initMlOptions("mlClassificationBoosting", data)
options$target <- "Species"
options$target.types <- "nominal"
options$predictors <- c("Sepal.Length", "Sepal.Width", "Petal.Length", "Petal.Width")
options$predictors.types <- rep("scale", 4)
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
options$confusionTable <- FALSE
options$setSeed <- TRUE
options <- c(options[c("predictionsColumn", "testIndicatorColumn", "predictors", "target")],
             options[!names(options) %in% c("predictionsColumn", "testIndicatorColumn", "predictors", "target")])
# jaspTools does not provide the column type helpers of JASP that are used to create the predictions column
columnTypeHelpers <- list(.columnIsScale = function(...) FALSE, .columnIsOrdinal = function(...) FALSE, .columnIsNominal = function(...) TRUE)
list2env(columnTypeHelpers, envir = globalenv())
set.seed(1)
results <- jaspTools::runAnalysis("mlClassificationBoosting", data, options)
rm(list = names(columnTypeHelpers), envir = globalenv())

test_that("Boosting Classification runs when the predictions and the test set indicator are added to the data", {
  expect_equal(results[["status"]], "complete")
  expect_equal(results[["results"]][["predictionsColumn"]][["columnName"]], "predictions")
  expect_equal(results[["results"]][["testIndicatorColumn"]][["columnName"]], "testSet")
  expect_length(results[["results"]][["classificationTable"]][["data"]], 1)
})
