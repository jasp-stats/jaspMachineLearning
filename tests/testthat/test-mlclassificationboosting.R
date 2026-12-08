context("Machine Learning Boosting Classification")

# Test fixed model #########################################################
options <- initMlOptions("mlClassificationBoosting")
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
options <- initMlOptions("mlClassificationBoosting")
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
                      list("Observed", 1, 13, 1, 0, "", 2, 0, 15, 0, "", 3, 0, 0, 6))
})

test_that("Evaluation Metrics table results match", {
  testthat::skip_on_os("mac")
  table <- results[["results"]][["validationMeasures"]][["data"]]
  jaspTools::expect_equal_tables(table,
   list(0.971428571428571, 0.982993197278912, 0.962962962962963, 0,
   	 0.0714285714285714, 0.0454545454545455, 0, 1, 0.941468871691272,
   	 0.954545454545455, 1, 0.928571428571429, 0.371428571428571, 14, 1,
   	 0.928571428571429, 0.971428571428571, 1, 0.967741935483871, 0.0625, 0,
   	 0, 0.05, 2, 0.943729304408844, 1, 0.9375, 1, 0.457142857142857, 15,
   	 0.95, 0.9375, 1, 0.994252873563218, 1, 0, 0, 0, 0, 3, 1, 1, 1, 1,
   	 0.171428571428571, 6, 1, 1, 0.980952380952381, 0.992415356947377,
   	 0.971360300392558, 0.0208333333333333, 0.0238095238095238,
   	 0.0151515151515152, 0.0166666666666667, "Average / Total",
   	 0.961732725366705, 0.984848484848485, 0.973214285714286,
   	 0.971428571428571, 1, 35, 0.983333333333333, 0.955357142857143))
})

test_that("Evaluation Metrics table results match", {
  testthat::skip_on_os(c("windows", "linux"))
  table <- results[["results"]][["validationMeasures"]][["data"]]
  jaspTools::expect_equal_tables(table,
   list(0.971428571428571, 0.979591836734694, 0.962962962962963, 0,
   	 0.0714285714285714, 0.0454545454545455, 0, 1, 0.941468871691272,
   	 0.954545454545455, 1, 0.928571428571429, 0.371428571428571, 14, 1,
   	 0.928571428571429, 0.971428571428571, 1, 0.967741935483871, 0.0625, 0,
   	 0, 0.05, 2, 0.943729304408844, 1, 0.9375, 1, 0.457142857142857, 15,
   	 0.95, 0.9375, 1, 0.994252873563218, 1, 0, 0, 0, 0, 3, 1, 1, 1, 1,
   	 0.171428571428571, 6, 1, 1, 0.980952380952381, 0.991281570099304,
   	 0.971360300392558, 0.0208333333333333, 0.0238095238095238,
   	 0.0151515151515152, 0.0166666666666667, "Average / Total",
   	 0.961732725366705, 0.984848484848485, 0.973214285714286,
   	 0.971428571428571, 1, 35, 0.983333333333333, 0.955357142857143))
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

# Tests specific for windows and linux
test_that("Andrews Curves Plot matches", {
  testthat::skip_on_os("mac")
  plotName <- results[["results"]][["andrewsCurve"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "andrews-curves-plot")
})

test_that("Relative Influence table results match", {
  testthat::skip_on_os("mac")
  table <- results[["results"]][["featureImportanceTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
                      list(31.0304077690553, "Proline", 29.7513483247929, 20.9408245023983,
                      	 "Flavanoids", 22.3505635793912, 21.3127214914771,
                      	 "Color", 18.3557794452505, 11.769475101845,
                      	 "Alcohol", 11.3411888149021, 9.43924362190758,
                      	 "Dilution", 7.91070486626258, 11.30011178862, "Hue",
                      	 6.42204236436262, 9.29538162257142, "Alcalinity",
                      	 1.92446563410781, 8.15714882744936, "Malic",
                      	 0.905862779995528, 7.68908397453392, "Ash",
                      	 0.529468149170422, 7.65318529571083, "Magnesium",
                      	 0.27955966733983, 7.62617306601871, "Phenols",
                      	 0.182653970200504, 7.57014984513371,
                      	 "Proanthocyanins", 0.0463624042239985,
                      	 7.43681131593159, "Nonflavanoids", 0))
})

test_that("Boosting Classification table results match", {
  testthat::skip_on_os("mac")
  table <- results[["results"]][["classificationTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
                      list(35, 114, 29, 0.1, 0.971428571428571, 25, 0.931034482758621))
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
test_that("Andrews Curves Plot matches", {
  testthat::skip_on_os(c("windows", "linux"))
  plotName <- results[["results"]][["andrewsCurve"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "andrews-curves-plot-mac")
})

test_that("Feature Importance Metrics table results match", {
	testthat::skip_on_os(c("windows", "linux"))
	table <- results[["results"]][["featureImportanceTable"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(30.9547163144805, "Proline", 29.7542505300219, 20.9241463096684,
			 "Flavanoids", 22.3501618395947, 21.2975349710639, "Color",
			 18.3590274524742, 11.7582174357287, "Alcohol", 11.3395283045738,
			 9.43143696867324, "Dilution", 7.91060626713434, 11.2916617801872, "Hue",
			 6.42075903176714, 9.29678530505918, "Alcalinity", 1.92431631934135,
			 8.1494762300374, "Malic", 0.904471147665013, 7.6822913847769, "Ash",
			 0.52841793484369, 7.64655080497338, "Magnesium", 0.279508388262846,
			 7.61952710522232, "Phenols", 0.18266073083311, 7.56343342175464,
			 "Proanthocyanins", 0.0462920534878427, 7.4302020787864, "Nonflavanoids",
			 0))
})

test_that("Boosting Classification table results match", {
  testthat::skip_on_os(c("windows", "linux"))
  table <- results[["results"]][["classificationTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
                      list(35, 114, 29, 0.1, 0.971428571428572, 25, 0.931034482758621))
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
options <- initMlOptions("mlClassificationBoosting")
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
