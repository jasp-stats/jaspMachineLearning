context("Machine Learning Neural Network Regression")

# Test fixed model #############################################################
options <- initMlOptions("mlRegressionNeuralNetwork")
options$addIndicator <- FALSE
options$addPredictions <- FALSE
options$algorithm <- "rprop+"
options$coefficientsTable <- TRUE
options$dataSplitPlot <- FALSE
options$holdoutData <- "holdoutManual"
options$layers <- list(list(nodes = 1, value = "#"))
options$modelOptimization <- "manual"
options$modelValid <- "validationManual"
options$predictionsColumn <- ""
options$predictors <- c("Sepal.Width", "Petal.Length", "Petal.Width")
options$predictors.types <- rep("scale", 3)
options$saveModel <- FALSE
options$savePath <- ""
options$setSeed <- TRUE
options$target <- "Sepal.Length"
options$target.types <- "scale"
options$testDataManual <- 0.2
options$testIndicatorColumn <- ""
options$testSetIndicatorVariable <- ""
options$threshold <- 0.05
options$validationDataManual <- 0.2
options$validationMeasures <- TRUE
options$tableShap <- TRUE
options$fromIndex <- 1
options$toIndex <- 5
options$featureImportanceTable <- TRUE
set.seed(1)
results <- jaspTools::runAnalysis("mlRegressionNeuralNetwork", "iris.csv", options)


test_that("Network Weights table results match", {
	table <- results[["results"]][["coefficientsTable"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list("", "Intercept", "<unicode>", 1, "Hidden 1", -0.435968996056864,
			 "input", "Sepal.Width", "<unicode>", 1, "Hidden 1", 0.253387128762741,
			 "input", "Petal.Length", "<unicode>", 1, "Hidden 1", 1.10120771893425,
			 "input", "Petal.Width", "<unicode>", 1, "Hidden 1", -0.365683856778646,
			 "", "Intercept", "<unicode>", "output", "Sepal.Length",
			 3.81660459155841, 1, "Hidden 1", "<unicode>", "output", "Sepal.Length",
			 5.06776807200628))
})

test_that("Neural Network Regression table results match", {
	table <- results[["results"]][["regressionTable"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(1, 30, 120, 1, 0.0890396252095527))
})

test_that("Model Performance Metrics table results match", {
	table <- results[["results"]][["validationMeasures"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list("Values", 0.239061267639396, 0.0432559413418919, 0.0890396252095527,
			 0.188372909682949, 0.814624908470725, 0.298395082415164))
})

test_that("Additive Explanations for Predictions of Test Set Cases table results match", {
	table <- results[["results"]][["tableShap"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(-1.34521219980786, 0.305776415750342, 0.00584599116391793,
			 5.90156251439807, 1, 4.86797272150446, -1.38237927511369,
			 0.292624930331516, 0.259056400284383, 5.90156251439807, 2,
			 5.07086456990027, -1.34521219980786, 0.305776415750342,
			 0.158571775732012, 5.90156251439807, 3, 5.02069850607256,
			 -1.38237927511369, 0.292624930331516, -0.0849450009394754,
			 5.90156251439807, 4, 4.72686316867642, -1.34521219980786,
			 0.305776415750342, 0.325907678863142, 5.90156251439807, 5,
			 5.18803440920368))
})

test_that("Feature Importance Metrics table results match", {
	table <- results[["results"]][["featureImportanceTable"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(1.67429855298069, "Petal.Length", 0.601739291961012, "Petal.Width",
			 0.480848470696346, "Sepal.Width"))
})
