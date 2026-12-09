context("Machine Learning Logistic / Multinomial Regression Classification")

# Test logistic regression model ############################################
options <- initMlOptions("mlClassificationLogisticMultinomial")
options$addIndicator <- FALSE
options$addPredictions <- FALSE
options$coefTable <- TRUE
options$coefTableConfInt <- TRUE
options$classProportionsTable <- TRUE
options$holdoutData <- "holdoutManual"
options$link <- "logit"
options$modelOptimization <- "manual"
options$modelValid <- "validationManual"
options$predictionsColumn <- ""
options$predictors <- c("x", "y")
options$predictors.types <- rep("scale", 2)
options$saveModel <- FALSE
options$savePath <- ""
options$setSeed <- TRUE
options$target <- "color"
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
options$seed <- 2
set.seed(1)
results <- jaspTools::runAnalysis("mlClassificationLogisticMultinomial", "spiral.csv", options)

test_that("Class Proportions table results match", {
	table <- results[["results"]][["classProportionsTable"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(0.5, "Black", 0.425, 0.51875, 0.5, "Red", 0.575, 0.48125))
})

test_that("Model Summary: Logistic Regression Classification table results match", {
	table <- results[["results"]][["classificationTable"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list("Binomial", "Logit", 40, 160, 0.5))
})

test_that("Regression Coefficients table results match", {
	table <- results[["results"]][["coefTable"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(-0.137791207122759, -0.474825553166215, 0.418139848438391,
			 0.170185585037227, 0.194401885486534, "(Intercept)", -0.809652633580087,
			 -0.0112827592022808, -0.335690828965477, 0.945457751489364,
			 0.164923933960843, 0.313775694575771, "x", -0.0684118971171256,
			 -0.781641103446629, -1.15726303248557, 2.1107771274741e-05,
			 0.183792797477185, -0.433651979545484, "y", -4.25283859963913))
})

test_that("Confusion Matrix table results match", {
	table <- results[["results"]][["confusionTable"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list("Observed", "Black", 11, 6, "", "Red", 14, 9))
})

test_that("Feature Importance Metrics table results match", {
	table <- results[["results"]][["featureImportanceTable"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(0.49171491159443, "y", 0.314363949303708, "x"))
})

test_that("Data Split plot matches", {
	plotName <- results[["results"]][["plotDataSplit"]][["data"]]
	testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
	jaspTools::expect_equal_plots(testPlot, "data-split-1")
})

test_that("Additive Explanations for Predictions of Test Set Cases table results match", {
	table <- results[["results"]][["tableShap"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(0.518749999999956, 1, "Black (0.551)", 0.00128478415113387,
			 0.0307599452477871, 0.518749999999956, 2, "Black (0.774)",
			 0.00117128071412909, 0.254062350020907, 0.481250000000044, 3,
			 "Red (0.753)", -0.00298106374074325, 0.274584977940034,
			 0.518749999999956, 4, "Black (0.598)", 0.00131602859389113,
			 0.0782368177744329, 0.518749999999956, 5, "Black (0.722)",
			 5.46104427544547e-05, 0.203089493143388))
})

test_that("Model Performance Metrics table results match", {
	table <- results[["results"]][["validationMeasures"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(0.5, 0.519181585677749, 0.523809523809524, 0.56, 0.352941176470588,
			 0.4, 0.608695652173913, "Black", 0.0391730373371781, 0.6, 0.44,
			 0.647058823529412, 0.625, 17, 0.391304347826087, 0.354838709677419, 0.5,
			 0.519181585677749, 0.473684210526316, 0.4, 0.608695652173913, 0.56,
			 0.352941176470588, "Red", 0.0391730373371781, 0.44, 0.6,
			 0.391304347826087, 0.375, 23, 0.647058823529412, 0.310344827586207, 0.5,
			 0.519181585677749, 0.494987468671679, 0.48, 0.480818414322251, 0.48,
			 0.480818414322251, "Average / Total", 0.0391730373371781, 0.52, 0.532,
			 0.5, 1, 40, 0.519181585677749, 0.332591768631813))
})

# Test multinomial regression model ############################################
options <- initMlOptions("mlClassificationLogisticMultinomial")
options$addIndicator <- FALSE
options$addPredictions <- FALSE
options$coefTable <- TRUE
options$coefTableConfInt <- TRUE
options$classProportionsTable <- TRUE
options$holdoutData <- "holdoutManual"
options$link <- "logit"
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
options$validationDataManual <- 0.2
options$validationMeasures <- TRUE
options$tableShap <- TRUE
options$fromIndex <- 1
options$toIndex <- 5
options$featureImportanceTable <- TRUE
set.seed(1)
results <- jaspTools::runAnalysis("mlClassificationLogisticMultinomial", "iris.csv", options)

test_that("Class Proportions table results match", {
	table <- results[["results"]][["classProportionsTable"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(0.333333333333333, "setosa", 0.366666666666667, 0.325,
			 0.333333333333333, "versicolor", 0.4, 0.316666666666667,
			 0.333333333333333, "virginica", 0.233333333333333, 0.358333333333333))
})

test_that("Model Summary: Multinomial Regression Classification table results match", {
	table <- results[["results"]][["classificationTable"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list("Multinomial", "Logit", 30, 120, 0.933333333333333))
})

test_that("Regression Coefficients table results match", {
	table <- results[["results"]][["coefTable"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(7.76061912223262, -3861.8910769698, 0.996863743839699,
			 1974.34836895747, 3877.41231521427, "(Intercept) : setosa",
			 0.00393072430592911, 21.9245075195437, -1.86964625638498,
			 0.0709248822041631, 12.1400974526134, 45.7186612954724,
			 "(Intercept) : versicolor", 1.80595811566768, 7.04838836393843,
			 -7594.80948374584, 0.998550033416445, 3878.57018397902,
			 7608.90626047371, "Sepal.Length : setosa", 0.00181726461804218,
			 0.044704415222404, -5.59990378961468, 0.987615247621582,
			 2.87995506517519, 5.68931262005948, "Sepal.Length : versicolor",
			 0.0155226085861463, 5.28379910960002, -2451.28617577846,
			 0.996636402476449, 1253.37505906495, 2461.85377399766,
			 "Sepal.Width : setosa", 0.00421565681508125, 3.28802061905877,
			 -1.13438407276888, 0.145056570758115, 2.25637038573719,
			 7.71042531088642, "Sepal.Width : versicolor", 1.45721670513085,
			 -42.6874091121374, -11364.583648183, 0.994103900202664,
			 5776.58381907858, 11279.2088299587, "Petal.Length : setosa",
			 -0.00738973248707165, -18.0666127607053, -40.701379164742,
			 0.117722812851606, 11.5485624136856, 4.56815364333131,
			 "Petal.Length : versicolor", -1.56440361263456, -21.2297365394716,
			 -11095.7104230182, 0.997002160585672, 5650.34907469365,
			 11053.2509499393, "Petal.Width : setosa", -0.00375724335945078,
			 -12.6384119081101, -26.6596959146232, 0.0772852989094492,
			 7.15384778348539, 1.38287209840296, "Petal.Width : versicolor",
			 -1.76665932664737))
})

test_that("Confusion Matrix table results match", {
	table <- results[["results"]][["confusionTable"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list("Observed", "setosa", 11, 0, 0, "", "versicolor", 0, 12, 0, "",
			 "virginica", 0, 2, 5))
})

test_that("Feature Importance Metrics table results match", {
	table <- results[["results"]][["featureImportanceTable"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(558.032302511168, "Petal.Length", 202.699736619289, "Petal.Width",
			 18.8456832028827, "Sepal.Width", 6.60464902499331, "Sepal.Length"))
})

test_that("Data Split plot matches", {
	plotName <- results[["results"]][["plotDataSplit"]][["data"]]
	testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
	jaspTools::expect_equal_plots(testPlot, "data-split-2")
})

test_that("Additive Explanations for Predictions of Test Set Cases table results match", {
	table <- results[["results"]][["tableShap"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(0.674039082345927, 0.000960905003493329, -8.63017712848801e-09,
			 9.94846549584594e-09, 0.324999999726319, 1, "setosa (1)",
			 0.674746355486185, 0.000253641583507269, 6.48536779834785e-11,
			 3.12924142154003e-09, 0.324999999726319, 2, "setosa (1)",
			 0.674039082345927, 0.000960905003493329, 6.53674003814331e-10,
			 1.21708562117462e-08, 0.324999999726319, 3, "setosa (1)",
			 0.674746355486185, 0.000253641583507269, -3.71800409348921e-08,
			 1.36065303468769e-09, 0.324999999726319, 4, "setosa (1)",
			 0.674039082345927, 0.000960905003493329, 1.8988999261893e-10,
			 1.27335155752917e-08, 0.324999999726319, 5, "setosa (1)"))
})

test_that("Model Performance Metrics table results match", {
	table <- results[["results"]][["validationMeasures"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(1, 1, 1, 0, 0, 0, 0, "setosa", 1, 1, 1, 1, 0.366666666666667, 11, 1, 1,
			 0.933333333333333, 0.611111111111111, 0.923076923076923,
			 0.142857142857143, 0, 0, 0.111111111111111, "versicolor",
			 0.87287156094397, 1, 0.857142857142857, 1, 0.466666666666667, 12,
			 0.888888888888889, 0.857142857142857, 0.933333333333333,
			 0.857142857142857, 0.833333333333333, 0, 0.285714285714286, 0.08, 0,
			 "virginica", 0.810643483377778, 0.92, 1, 0.714285714285714,
			 0.166666666666667, 7, 1, 0.714285714285714, 0.955555555555556,
			 0.822751322751323, 0.93034188034188, 0.0476190476190476,
			 0.0952380952380952, 0.0266666666666667, 0.037037037037037,
			 "Average / Total", 0.894505014773916, 0.973333333333333,
			 0.942857142857143, 0.933333333333333, 1, 30, 0.962962962962963,
			 0.857142857142857))
})
