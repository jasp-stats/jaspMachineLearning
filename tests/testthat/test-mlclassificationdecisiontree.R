context("Machine Learning Decision Tree Classification")

# Test fixed model #########################################################
options <- initMlOptions("mlClassificationDecisionTree")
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
results <- jaspTools::runAnalysis("mlClassificationDecisionTree", "iris.csv", options)

table <- results[["results"]][["classificationTable"]][["data"]]
jaspTools::expect_equal_tables(table,
		list(30, 120, 0.01, 14, 0.966666666666667))

# Test optimized model #########################################################
options <- initMlOptions("mlClassificationDecisionTree")
options$addIndicator <- FALSE
options$addPredictions <- FALSE
options$classProportionsTable <- TRUE
options$holdoutData <- "holdoutManual"
options$modelOptimization <- "optimized"
options$modelValid <- "validationManual"
options$noOfFolds <- 5
options$decisionTreePlot <- TRUE
options$predictionsColumn <- ""
options$predictors <- c("Sepal.Length", "Sepal.Width", "Petal.Length", "Petal.Width")
options$predictors.types <- rep("scale", 4)
options$saveModel <- FALSE
options$savePath <- ""
options$setSeed <- TRUE
options$featureImportanceTable <- TRUE
options$target <- "Species"
options$target.types <- "nominal"
options$testDataManual <- 0.2
options$testIndicatorColumn <- ""
options$testSetIndicatorVariable <- ""
options$validationDataManual <- 0.2
options$validationMeasures <- TRUE
options$tableShap <- TRUE
options$fromIndex <- 1
options$toIndex <- 5
options$optimPlot <- TRUE
set.seed(1)
results <- jaspTools::runAnalysis("mlClassificationDecisionTree", "iris.csv", options)


test_that("Class Proportions table results match", {
	table <- results[["results"]][["classProportionsTable"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(0.333333333333333, "setosa", 0.366666666666667, 0.34375, 0.25,
			 0.333333333333333, "versicolor", 0.4, 0.3125, 0.333333333333333,
			 0.333333333333333, "virginica", 0.233333333333333, 0.34375,
			 0.416666666666667))
})

test_that("Decision Tree Classification table results match", {
	table <- results[["results"]][["classificationTable"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(30, 96, 24, 0, 14, 0.966666666666667, 0.875))
})

test_that("Confusion Matrix table results match", {
	table <- results[["results"]][["confusionTable"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list("Observed", "setosa", 11, 0, 0, "", "versicolor", 0, 12, 0, "",
			 "virginica", 0, 1, 6))
})

test_that("Decision Tree Plot matches", {
	plotName <- results[["results"]][["decisionTreePlot"]][["data"]]
	testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
	jaspTools::expect_equal_plots(testPlot, "decision-tree-plot")
})

test_that("Feature Importance Metrics table results match", {
	table <- results[["results"]][["featureImportanceTable"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(510.353448831453, 34.2271934921557, "Petal.Length", 10.3260953900218,
			 30.8524113887275, "Petal.Width", 10.3260953900218, 22.3137710633353,
			 "Sepal.Length", 10.3260953900218, 12.6066240557815, "Sepal.Width"))
})

test_that("Classification Accuracy Plot matches", {
	plotName <- results[["results"]][["optimPlot"]][["data"]]
	testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
	jaspTools::expect_equal_plots(testPlot, "classification-accuracy-plot")
})

test_that("Data Split plot matches", {
	plotName <- results[["results"]][["plotDataSplit"]][["data"]]
	testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
	jaspTools::expect_equal_plots(testPlot, "data-split")
})

test_that("Additive Explanations for Predictions of Test Set Cases table results match", {
	table <- results[["results"]][["tableShap"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(0.65625, 0, 0, 0, 0.34375, 1, "setosa (1)", 0.65625, 0, 0, 0, 0.34375,
			 2, "setosa (1)", 0.65625, 0, 0, 0, 0.34375, 3, "setosa (1)", 0.65625, 0,
			 0, 0, 0.34375, 4, "setosa (1)", 0.65625, 0, 0, 0, 0.34375, 5,
			 "setosa (1)"))
})

test_that("Model Performance Metrics table results match", {
	table <- results[["results"]][["validationMeasures"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(1, 1, 1, 0, 0, 0, 0, "setosa", 1, 1, 1, 1, 0.366666666666667, 11, 1, 1,
			 0.966666666666667, 0.944444444444444, 0.96, 0.0769230769230769, 0, 0,
			 0.0555555555555556, "versicolor", 0.933699561847853, 1,
			 0.923076923076923, 1, 0.433333333333333, 12, 0.944444444444444,
			 0.923076923076923, 0.966666666666667, 0.928571428571429,
			 0.923076923076923, 0, 0.142857142857143, 0.0416666666666667, 0,
			 "virginica", 0.906326967174966, 0.958333333333333, 1, 0.857142857142857,
			 0.2, 7, 1, 0.857142857142857, 0.977777777777778, 0.957671957671958,
			 0.966051282051282, 0.0256410256410256, 0.0476190476190476,
			 0.0138888888888889, 0.0185185185185185, "Average / Total",
			 0.946675509674273, 0.986111111111111, 0.969230769230769,
			 0.966666666666667, 1, 30, 0.981481481481482, 0.926739926739927))
})
