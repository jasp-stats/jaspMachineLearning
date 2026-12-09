context("Machine Learning Naive Bayes Classification")

# Test fixed model #############################################################
options <- initMlOptions("mlClassificationNaiveBayes")
options$addIndicator <- FALSE
options$addPredictions <- FALSE
options$classProportionsTable <- TRUE
options$holdoutData <- "holdoutManual"
options$modelOptimization <- "manual"
options$modelValid <- "validationManual"
options$noOfFolds <- 5
options$predictionsColumn <- ""
options$predictors <- c("Sepal.Length", "Sepal.Width", "Petal.Length", "Petal.Width")
options$predictors.types <- rep("scale", 4)
options$saveModel <- FALSE
options$savePath <- ""
options$setSeed <- TRUE
options$supportVectorsTable <- TRUE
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
options$featureImportanceTable <- TRUE
options$tablePosterior <- TRUE
set.seed(1)
results <- jaspTools::runAnalysis("mlClassificationNaiveBayes", "iris.csv", options)

test_that("Class Proportions table results match", {
	table <- results[["results"]][["classProportionsTable"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(0.333333333333333, "setosa", 0.366666666666667, 0.325,
			 0.333333333333333, "versicolor", 0.4, 0.316666666666667,
			 0.333333333333333, "virginica", 0.233333333333333, 0.358333333333333))
})

test_that("Naive Bayes Classification table results match", {
	table <- results[["results"]][["classificationTable"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(30, 120, 0, 0.966666666666667))
})

test_that("Confusion Matrix table results match", {
	table <- results[["results"]][["confusionTable"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list("Observed", "setosa", 11, 0, 0, "", "versicolor", 0, 12, 0, "",
			 "virginica", 0, 1, 6))
})

test_that("Feature Importance Metrics table results match", {
	table <- results[["results"]][["featureImportanceTable"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(344.143406831158, "Petal.Width", 330.653842731091, "Petal.Length",
			 13.9105392813405, "Sepal.Length", 10.9109794294602, "Sepal.Width"))
})

test_that("Data Split plot matches", {
	plotName <- results[["results"]][["plotDataSplit"]][["data"]]
	testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
	jaspTools::expect_equal_plots(testPlot, "data-split")
})

test_that("Feature: Sepal.Length table results match", {
	table <- results[["results"]][["tablePosterior"]][["collection"]][["tablePosterior_feature1"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list("setosa", -1.00914769655132, 0.424153182829955, "versicolor",
			 0.160594005294109, 0.66408493161004, "virginica", 0.969944630551431,
			 0.742262341355637))
})

test_that("Feature: Sepal.Width table results match", {
	table <- results[["results"]][["tablePosterior"]][["collection"]][["tablePosterior_feature2"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list("setosa", 0.833236016940911, 0.84080019326853, "versicolor",
			 -0.662846131225118, 0.701804252151708, "virginica", -0.168887582372807,
			 0.747517837409444))
})

test_that("Feature: Petal.Length table results match", {
	table <- results[["results"]][["tablePosterior"]][["collection"]][["tablePosterior_feature3"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list("setosa", -1.30089154070093, 0.106863126041659, "versicolor",
			 0.311502456911641, 0.263202532720013, "virginica", 1.04081497539189,
			 0.309767609829058))
})

test_that("Feature: Petal.Width table results match", {
	table <- results[["results"]][["tablePosterior"]][["collection"]][["tablePosterior_feature4"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list("setosa", -1.2437738525103, 0.150101957444835, "versicolor",
			 0.159686805313141, 0.26792541565672, "virginica", 1.10838488778786,
			 0.363596973628121))
})

test_that("Additive Explanations for Predictions of Test Set Cases table results match", {
	table <- results[["results"]][["tableShap"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(0.674996226833178, 3.00703906219724e-13, 3.77316682032003e-06,
			 1.11022302462516e-16, 0.324999999999701, 1, "setosa (1)",
			 0.674998962650222, 3.00703906219724e-13, 5.5616113603385e-08,
			 9.8173366269716e-07, 0.324999999999701, 2, "setosa (1)",
			 0.674996226833178, 3.00703906219724e-13, 3.77316682009798e-06,
			 3.33066907387547e-16, 0.324999999999701, 3, "setosa (1)",
			 0.674998962650222, 3.00703906219724e-13, 1.03734977630054e-06, 0,
			 0.324999999999701, 4, "setosa (1)", 0.674996226833178,
			 3.00703906219724e-13, 9.35586238481889e-08, 3.67960819658286e-06,
			 0.324999999999701, 5, "setosa (1)"))
})

test_that("Model Performance Metrics table results match", {
	table <- results[["results"]][["validationMeasures"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(1, 1, 1, 0, 0, 0, 0, "setosa", 1, 1, 1, 1, 0.366666666666667, 11, 1, 1,
			 0.966666666666667, 0.930555555555555, 0.96, 0.0769230769230769, 0, 0,
			 0.0555555555555556, "versicolor", 0.933699561847853, 1,
			 0.923076923076923, 1, 0.433333333333333, 12, 0.944444444444444,
			 0.923076923076923, 0.966666666666667, 0.906832298136646,
			 0.923076923076923, 0, 0.142857142857143, 0.0416666666666667, 0,
			 "virginica", 0.906326967174966, 0.958333333333333, 1, 0.857142857142857,
			 0.2, 7, 1, 0.857142857142857, 0.977777777777778, 0.945795951230734,
			 0.966051282051282, 0.0256410256410256, 0.0476190476190476,
			 0.0138888888888889, 0.0185185185185185, "Average / Total",
			 0.946675509674273, 0.986111111111111, 0.969230769230769,
			 0.966666666666667, 1, 30, 0.981481481481482, 0.926739926739927))
})
