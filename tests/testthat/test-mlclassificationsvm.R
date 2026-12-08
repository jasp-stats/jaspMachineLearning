context("Machine Learning SVM Classification")

# Test fixed model #########################################################
options <- initMlOptions("mlClassificationSvm")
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
results <- jaspTools::runAnalysis("mlClassificationSvm", "iris.csv", options)

table <- results[["results"]][["classificationTable"]][["data"]]
jaspTools::expect_equal_tables(table,
		list(1, 30, 120, 1, 23))

# Test optimized model #########################################################
options <- initMlOptions("mlClassificationSvm")
options$addIndicator <- FALSE
options$addPredictions <- FALSE
options$classProportionsTable <- TRUE
options$holdoutData <- "holdoutManual"
options$modelOptimization <- "optimized"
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
options$optimPlot <- TRUE
set.seed(1)
results <- jaspTools::runAnalysis("mlClassificationSvm", "iris.csv", options)

test_that("Class Proportions table results match", {
	table <- results[["results"]][["classProportionsTable"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(0.333333333333333, "setosa", 0.366666666666667, 0.34375, 0.25,
			 0.333333333333333, "versicolor", 0.4, 0.3125, 0.333333333333333,
			 0.333333333333333, "virginica", 0.233333333333333, 0.34375,
			 0.416666666666667))
})

test_that("Support Vector Machine Classification table results match", {
	table <- results[["results"]][["classificationTable"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(0.1, 30, 96, 24, 0.966666666666667, 0.958333333333333, 45))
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
		list(229.132148116961, "Petal.Width", 216.195772878691, "Sepal.Length",
			 192.811401693829, "Sepal.Width", 191.710927121269, "Petal.Length"))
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

test_that("Support Vectors table results match", {
	table <- results[["results"]][["supportVectorsTable"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(0.193734969851822, -0.261510735365801, -0.0523307642581091,
			 -0.819823293708598, 1, 0.533620881872565, 0.263259971053864,
			 1.39682886135102, 0.327317509055296, 4, 0.420325577865651,
			 0.394452647658781, -0.535383972794484, -0.131538812050262, 5,
			 0.533620881872565, 0.000874617844031805, 0.309959142144173,
			 -0.59039513315582, 8, 0.646916185879479, 0.394452647658781,
			 0.551485746412361, -1.27867961481416, 10, 0.420325577865651,
			 0.394452647658781, 0.189195840010079, -0.360966972603041, 11,
			 1.27004035791751, 0.78803067747353, 1.63835546561921, 0.327317509055296,
			 15, 0.760211489886393, 0.525645324263697, 0.189195840010079,
			 -0.819823293708598, 17, -1.39239928624498, -1.17985947160021,
			 -1.62225369200133, -1.73753593591971, 20, 0.760211489886393,
			 1.05041603068336, 0.793012350680549, 0.327317509055296, 22,
			 0.646916185879479, 0.78803067747353, 0.551485746412361,
			 -0.819823293708598, 25, 0.930154445896765, 1.44399406049811,
			 0.430722444278267, 0.786173830160854, 27, 0.590268533876022,
			 0.78803067747353, 0.430722444278267, -0.59039513315582, 32,
			 -1.16580867823115, -0.917474118390382, -0.897673879196767,
			 0.556745669608074, 34, -1.27910398223806, -1.0486667949953,
			 -0.535383972794484, 0.786173830160854, 35, 0.703563837882936,
			 0.919223354078446, 0.551485746412361, -1.27867961481416, 36,
			 0.760211489886393, 0.919223354078446, -0.0523307642581091,
			 -0.819823293708598, 39, -0.0895032901654638, 0.132067294448948,
			 -0.293857368526297, -0.360966972603041, 40, 0.703563837882936,
			 0.394452647658781, 0.189195840010079, -1.96696409647249, 41,
			 0.307030273858736, 0.132067294448948, 0.672249048546455,
			 -0.360966972603041, 42, 1.15674505391059, 0.525645324263697,
			 1.63835546561921, -0.131538812050262, 50, 0.250382621855279,
			 0.132067294448948, -0.293857368526297, -0.819823293708598, 52,
			 0.476973229869108, 0.263259971053864, 0.309959142144173,
			 -0.131538812050262, 53, 0.760211489886393, 0.394452647658781,
			 0.551485746412361, -0.59039513315582, 55, -1.22245633023461,
			 -1.31105214820513, -1.25996378559905, 0.0978893485025174, 57,
			 0.930154445896765, 1.18160870728828, 1.27606555921693,
			 0.0978893485025174, 59, 1.04344974990368, 0.263259971053864,
			 0.309959142144173, -1.04925145426138, 62, 0.816859141889851,
			 1.05041603068336, 0.793012350680549, -0.131538812050262, 65,
			 0.476973229869108, 0.132067294448948, 0.913775652814643,
			 -0.360966972603041, 66, -0.259446246175835, -0.261510735365801,
			 -1.13920048346495, -1.50810777536693, 68, 0.363677925862194,
			 0.132067294448948, 0.551485746412361, -1.73753593591971, 69,
			 0.873506793893308, 0.919223354078446, 0.672249048546455,
			 -0.819823293708598, 71, 0.590268533876022, 0.263259971053864,
			 1.15530225708283, -0.59039513315582, 72, 0.703563837882936,
			 1.05041603068336, -0.173094066392203, -1.27867961481416, 74,
			 0.363677925862194, 0.263259971053864, 0.913775652814643,
			 -0.131538812050262, 75, 0.420325577865651, 0.525645324263697,
			 0.189195840010079, 0.786173830160854, 78, -0.259446246175835,
			 -0.261510735365801, -1.01843718133086, -1.73753593591971, 79,
			 -1.27910398223806, -1.31105214820513, -1.13920048346495,
			 0.0978893485025174, 80, 0.307030273858736, 0.132067294448948,
			 0.430722444278267, -0.360966972603041, 81, 0.476973229869108,
			 0.394452647658781, 0.793012350680549, -0.59039513315582, 83,
			 1.10009740190714, 1.18160870728828, 1.03453895494874, 0.556745669608074,
			 84, 0.420325577865651, 0.132067294448948, -0.173094066392203,
			 -0.59039513315582, 85, 0.646916185879479, 1.05041603068336,
			 -0.293857368526297, -0.59039513315582, 94, 0.873506793893308,
			 1.44399406049811, 0.672249048546455, 0.327317509055296, 95,
			 0.363677925862194, 0.263259971053864, 1.03453895494874,
			 0.0978893485025174, 96))
})

test_that("Additive Explanations for Predictions of Test Set Cases table results match", {
	table <- results[["results"]][["tableShap"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(0.386654446745295, 0.0632913572908009, 0.137035284232315,
			 0.0259816855833332, 0.3426753930052, 1, "versicolor (0.956)",
			 0.399223923063151, 0.0632913572908009, 0.0405598935501055,
			 0.13168975757607, 0.3426753930052, 2, "versicolor (0.977)",
			 0.386654446745295, 0.0632913572908009, 0.110759689871514,
			 0.0612076724819308, 0.3426753930052, 3, "versicolor (0.965)",
			 0.399223923063151, 0.0632913572908009, 0.139794711407494,
			 0.00400587517103412, 0.3426753930052, 4, "versicolor (0.949)",
			 0.386654446745295, 0.0632913572908009, 0.0284452227392926,
			 0.149607908174539, 0.3426753930052, 5, "versicolor (0.971)"))
})

test_that("Model Performance Metrics table results match", {
	table <- results[["results"]][["validationMeasures"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(1, 1, 1, 0, 0, 0, 0, "setosa", 1, 1, 1, 1, 0.366666666666667, 11, 1, 1,
			 0.966666666666667, 0.652777777777778, 0.96, 0.0769230769230769, 0, 0,
			 0.0555555555555556, "versicolor", 0.933699561847853, 1,
			 0.923076923076923, 1, 0.433333333333333, 12, 0.944444444444444,
			 0.923076923076923, 0.966666666666667, 0.928571428571429,
			 0.923076923076923, 0, 0.142857142857143, 0.0416666666666667, 0,
			 "virginica", 0.906326967174966, 0.958333333333333, 1, 0.857142857142857,
			 0.2, 7, 1, 0.857142857142857, 0.977777777777778, 0.860449735449735,
			 0.966051282051282, 0.0256410256410256, 0.0476190476190476,
			 0.0138888888888889, 0.0185185185185185, "Average / Total",
			 0.946675509674273, 0.986111111111111, 0.969230769230769,
			 0.966666666666667, 1, 30, 0.981481481481482, 0.926739926739927))
})
