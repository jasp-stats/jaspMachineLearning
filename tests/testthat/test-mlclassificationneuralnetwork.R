context("Machine Learning Neural Network Classification")

# Test fixed model #############################################################
options <- initMlOptions("mlClassificationNeuralNetwork")
options$addIndicator <- FALSE
options$addPredictions <- FALSE
options$algorithm <- "backprop"
options$classProportionsTable <- TRUE
options$coefficientsTable <- TRUE
options$dataSplitPlot <- FALSE
options$holdoutData <- "holdoutManual"
options$layers <- list(list(nodes = 1, value = "#"))
options$modelOptimization <- "manual"
options$modelValid <- "validationManual"
options$predictionsColumn <- ""
options$predictors <- c("Sepal.Length", "Sepal.Width", "Petal.Length", "Petal.Width")
options$predictors.types <- rep("scale", 4)
options$saveModel <- FALSE
options$savePath <- ""
options$setSeed <- TRUE
options$target <- "Species"
options$target.types <- "nominal"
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
results <- jaspTools::runAnalysis("mlClassificationNeuralNetwork", "iris.csv", options)


test_that("Class Proportions table results match", {
	table <- results[["results"]][["classProportionsTable"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(0.333333333333333, "setosa", 0.366666666666667, 0.325,
			 0.333333333333333, "versicolor", 0.4, 0.316666666666667,
			 0.333333333333333, "virginica", 0.233333333333333, 0.358333333333333))
})

test_that("Neural Network Classification table results match", {
	table <- results[["results"]][["classificationTable"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(1, 30, 120, 1, 0.9))
})

test_that("Network Weights table results match", {
	table <- results[["results"]][["coefficientsTable"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list("", "Intercept", "<unicode>", 1, "Hidden 1", -1.23001378201693,
			 "input", "Sepal.Length", "<unicode>", 1, "Hidden 1", -0.293766066381566,
			 "input", "Sepal.Width", "<unicode>", 1, "Hidden 1", -0.496683423808208,
			 "input", "Petal.Length", "<unicode>", 1, "Hidden 1", 1.85692217353848,
			 "input", "Petal.Width", "<unicode>", 1, "Hidden 1", 1.41987111015422,
			 "", "Intercept", "<unicode>", "output", "versicolor", 2.67221807484301,
			 1, "Hidden 1", "<unicode>", "output", "versicolor", -14.5939474871754,
			 "", "Intercept", "<unicode>", "output", "virginica", -0.778344430378736,
			 1, "Hidden 1", "<unicode>", "output", "virginica", 0.019825474927178,
			 "", "Intercept", "<unicode>", "output", "setosa", -9.27821154004151, 1,
			 "Hidden 1", "<unicode>", "output", "setosa", 13.2691825056904))
})

test_that("Confusion Matrix table results match", {
	table <- results[["results"]][["confusionTable"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list("Observed", "setosa", 11, 0, 0, "", "versicolor", 2, 9, 1, "",
			 "virginica", 0, 0, 7))
})

test_that("Evaluation Metrics table results match", {
  table <- results[["results"]][["validationMeasures"]][["data"]]
  jaspTools::expect_equal_tables(table,
     list(0.933333333333333, 1, 0.916666666666667, 0.153846153846154, 0, 0,
     	 0.105263157894737, "setosa", 0.870106326975569, 1, 0.846153846153846,
     	 1, 0.433333333333333, 11, 0.894736842105263, 0.846153846153846, 0.9,
     	 0.736111111111111, 0.857142857142857, 0, 0.25, 0.142857142857143, 0,
     	 "versicolor", 0.801783725737273, 0.857142857142857, 1, 0.75, 0.3, 12,
     	 1, 0.75, 0.966666666666667, 0.928571428571429, 0.933333333333333,
     	 0.125, 0, 0, 0.0434782608695652, "virginica", 0.914853278804383, 1,
     	 0.875, 1, 0.266666666666667, 7, 0.956521739130435, 0.875,
     	 0.933333333333333, 0.888227513227513, 0.896746031746032,
     	 0.092948717948718, 0.0833333333333333, 0.0476190476190476,
     	 0.049580472921434, "Average / Total", 0.862247777172408,
     	 0.952380952380952, 0.914423076923077, 0.9, 1, 30, 0.950419527078566,
     	 0.823717948717949))
})

test_that("Additive Explanations for Predictions of Test Set Cases table results match", {
	table <- results[["results"]][["tableShap"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(0.581331269588671, 0.0906337618336949, -0.00172658630396227,
			 0.00558372755270808, 0.324177827328888, 1, "setosa (1)",
			 0.593545448266396, 0.0788192955688853, 0.00106746914085032,
			 0.00238995969498024, 0.324177827328888, 2, "setosa (1)",
			 0.581331269588671, 0.0906337618336949, 0.00150071821161057,
			 0.00235642303713524, 0.324177827328888, 3, "setosa (1)",
			 0.593545448266396, 0.0788192955688853, -0.00192715416047418,
			 0.00538458299630473, 0.324177827328888, 4, "setosa (1)",
			 0.581331269588671, 0.0906337618336949, 0.00105797920592487,
			 0.00279916204282094, 0.324177827328888, 5, "setosa (1)"))
})

test_that("Feature Importance Metrics table results match", {
	table <- results[["results"]][["featureImportanceTable"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(200.68829886733, "Petal.Length", 148.429184261887, "Petal.Width",
			 54.571390449757, "Sepal.Width", 48.4814742561401, "Sepal.Length"))
})
