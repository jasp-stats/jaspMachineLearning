context("Machine Learning SVM Regression")

# Test fixed model #############################################################
options <- initMlOptions("mlRegressionSvm", "iris.csv")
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
results <- jaspTools::runAnalysis("mlRegressionSvm", "iris.csv", options)

table <- results[["results"]][["regressionTable"]][["data"]]
jaspTools::expect_equal_tables(table,
		list(1, 30, 120, 0.0909054981006285, 116))

# Test optimized model #########################################################
options <- initMlOptions("mlRegressionSvm", "iris.csv")
options$target <- "Sepal.Length"
options$target.types <- "scale"
options$predictors <- c("Sepal.Width", "Petal.Length", "Petal.Width")
options$predictors.types <- rep("scale", 3)
options$validationMeasures <- TRUE
options$supportVectorsTable <- TRUE
options$predictedPerformancePlot <- TRUE
options$modelOptimization <- "optimized"
options$addIndicator <- FALSE
options$addPredictions <- FALSE
options$holdoutData <- "holdoutManual"
options$modelValid <- "validationManual"
options$noOfFolds <- 5
options$predictionsColumn <- ""
options$saveModel <- FALSE
options$savePath <- ""
options$setSeed <- TRUE
options$testDataManual <- 0.2
options$testIndicatorColumn <- ""
options$testSetIndicatorVariable <- ""
options$validationDataManual <- 0.2
options$tableShap <- TRUE
options$fromIndex <- 1
options$toIndex <- 5
options$featureImportanceTable <- TRUE
options$optimPlot <- TRUE
set.seed(1)
results <- jaspTools::runAnalysis("mlRegressionSvm", "iris.csv", options)


test_that("Feature Importance Metrics table results match", {
	testthat::skip_on_os("mac")
	table <- results[["results"]][["featureImportanceTable"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(1.78204889114819, "Petal.Length", 0.620257746506727, "Petal.Width",
			 0.515128987684211, "Sepal.Width"))
})

test_that("Feature Importance Metrics table results match", {
	testthat::skip_on_os(c("windows", "linux"))
	table <- results[["results"]][["featureImportanceTable"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(1.78300763780649, "Petal.Length", 0.621068128868184, "Petal.Width",
			 0.515232867047621, "Sepal.Width"))
})

test_that("Mean Squared Error Plot matches", {
	skip("Does not reproduce on machine KD <-> GitHub Actions")
	plotName <- results[["results"]][["optimPlot"]][["data"]]
	testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
	jaspTools::expect_equal_plots(testPlot, "mean-squared-error-plot")
})

test_that("Data Split plot matches", {
	plotName <- results[["results"]][["plotDataSplit"]][["data"]]
	testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
	jaspTools::expect_equal_plots(testPlot, "data-split")
})

test_that("Predictive Performance Plot matches", {
	testthat::skip_on_os("mac")
	plotName <- results[["results"]][["predictedPerformancePlot"]][["data"]]
	testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
	jaspTools::expect_equal_plots(testPlot, "predictive-performance-plot")
})

test_that("Predictive Performance Plot matches", {
	testthat::skip_on_os(c("windows", "linux"))
	plotName <- results[["results"]][["predictedPerformancePlot"]][["data"]]
	testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
	jaspTools::expect_equal_plots(testPlot, "predictive-performance-plot-mac")
})

test_that("Support Vector Machine Regression table results match", {
	testthat::skip_on_os("mac")
	table <- results[["results"]][["regressionTable"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(3.6, 30, 96, 24, 0.0910818897356608, 0.0964392839853405, 91))
})

test_that("Support Vector Machine Regression table results match", {
	testthat::skip_on_os(c("windows", "linux"))
	table <- results[["results"]][["regressionTable"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(3.14, 30, 96, 24, 0.0910777664859424, 0.09643691032302, 91))
})

test_that("Support Vectors table results match", {
	table <- results[["results"]][["supportVectorsTable"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(0.193734969851822, -0.261510735365801, -0.819823293708598, 1,
			 -1.39239928624498, -1.31105214820513, 0.327317509055296, 2,
			 -1.50569459025189, -1.44224482481005, -0.131538812050262, 3,
			 0.533620881872565, 0.263259971053864, 0.327317509055296, 4,
			 0.420325577865651, 0.394452647658781, -0.131538812050262, 5,
			 -1.16580867823115, -1.31105214820513, 0.786173830160854, 6,
			 1.60992626993825, 1.18160870728828, -0.131538812050262, 7,
			 0.533620881872565, 0.000874617844031805, -0.59039513315582, 8,
			 -1.33575163424152, -1.17985947160021, 0.786173830160854, 9,
			 0.646916185879479, 0.394452647658781, -1.27867961481416, 10,
			 0.420325577865651, 0.394452647658781, -0.360966972603041, 11,
			 -1.39239928624498, -1.31105214820513, 1.01560199071363, 12,
			 1.15674505391059, 1.3128013838932, -0.131538812050262, 13,
			 1.27004035791751, 0.78803067747353, 0.327317509055296, 15,
			 -1.27910398223806, -1.44224482481005, 2.3921709540303, 16,
			 0.760211489886393, 0.525645324263697, -0.819823293708598, 17,
			 0.0804396658449076, -0.130318058760884, -1.27867961481416, 18,
			 0.760211489886393, 1.44399406049811, 0.0978893485025174, 19,
			 -1.39239928624498, -1.17985947160021, -1.73753593591971, 20,
			 -1.33575163424152, -1.44224482481005, 1.24503015126641, 21,
			 0.760211489886393, 1.05041603068336, 0.327317509055296, 22,
			 -1.27910398223806, -1.17985947160021, 1.70388647237197, 23,
			 -1.27910398223806, -1.31105214820513, 1.01560199071363, 24,
			 0.646916185879479, 0.78803067747353, -0.819823293708598, 25,
			 -1.22245633023461, -0.786281441785466, 1.01560199071363, 26,
			 0.930154445896765, 1.44399406049811, 0.786173830160854, 27,
			 -1.27910398223806, -1.31105214820513, 0.786173830160854, 28,
			 1.77986922594862, 1.44399406049811, -1.04925145426138, 29,
			 -1.39239928624498, -1.31105214820513, -0.131538812050262, 30,
			 0.816859141889851, 1.44399406049811, -0.131538812050262, 31,
			 0.590268533876022, 0.78803067747353, -0.59039513315582, 32,
			 -1.16580867823115, -1.0486667949953, 1.93331463292475, 33,
			 -1.16580867823115, -0.917474118390382, 0.556745669608074, 34,
			 -1.27910398223806, -1.0486667949953, 0.786173830160854, 35,
			 0.703563837882936, 0.919223354078446, -1.27867961481416, 36,
			 -1.05251337422424, -1.0486667949953, 1.70388647237197, 37,
			 -1.27910398223806, -1.0486667949953, 1.47445831181919, 38,
			 0.760211489886393, 0.919223354078446, -0.819823293708598, 39,
			 0.307030273858736, 0.132067294448948, -0.360966972603041, 42,
			 0.0237920138414504, -0.130318058760884, -1.50810777536693, 43,
			 -1.33575163424152, -1.44224482481005, -0.131538812050262, 44,
			 1.66657392194171, 1.3128013838932, 1.70388647237197, 45,
			 1.49663096593134, 1.05041603068336, 1.70388647237197, 46,
			 -1.33575163424152, -1.31105214820513, 0.327317509055296, 47,
			 0.137087317848365, 0.000874617844031805, -1.04925145426138, 48,
			 -1.56234224225535, -1.31105214820513, 1.24503015126641, 49,
			 1.15674505391059, 0.525645324263697, -0.131538812050262, 50,
			 -1.33575163424152, -1.31105214820513, 0.786173830160854, 51,
			 0.250382621855279, 0.132067294448948, -0.819823293708598, 52,
			 0.476973229869108, 0.263259971053864, -0.131538812050262, 53,
			 1.32668800992096, 0.919223354078446, -0.59039513315582, 54,
			 0.760211489886393, 0.394452647658781, -0.59039513315582, 55,
			 1.21339270591405, 1.44399406049811, 0.327317509055296, 56,
			 -1.22245633023461, -1.31105214820513, 0.0978893485025174, 57,
			 -1.39239928624498, -1.0486667949953, 1.93331463292475, 58,
			 0.930154445896765, 1.18160870728828, 0.0978893485025174, 59,
			 0.363677925862194, 0.000874617844031805, -1.04925145426138, 60,
			 0.0804396658449076, 0.263259971053864, -0.819823293708598, 61,
			 1.04344974990368, 0.263259971053864, -1.04925145426138, 62,
			 -1.27910398223806, -1.44224482481005, 0.0978893485025174, 63,
			 -1.33575163424152, -1.31105214820513, 1.01560199071363, 64,
			 0.816859141889851, 1.05041603068336, -0.131538812050262, 65,
			 0.476973229869108, 0.132067294448948, -0.360966972603041, 66,
			 -1.44904693824844, -1.31105214820513, 2.16274279347753, 67,
			 -0.259446246175835, -0.261510735365801, -1.50810777536693, 68,
			 0.363677925862194, 0.132067294448948, -1.73753593591971, 69,
			 1.32668800992096, 1.44399406049811, -0.131538812050262, 70,
			 0.873506793893308, 0.919223354078446, -0.819823293708598, 71,
			 0.590268533876022, 0.263259971053864, -0.59039513315582, 72,
			 -1.22245633023461, -1.31105214820513, 0.786173830160854, 73,
			 0.703563837882936, 1.05041603068336, -1.27867961481416, 74,
			 0.363677925862194, 0.263259971053864, -0.131538812050262, 75,
			 -0.146150942168921, -0.261510735365801, -2.42582041757805, 76,
			 1.10009740190714, 1.70637941370794, 0.556745669608074, 77,
			 0.420325577865651, 0.525645324263697, 0.786173830160854, 78,
			 -0.259446246175835, -0.261510735365801, -1.73753593591971, 79,
			 -1.27910398223806, -1.31105214820513, 0.0978893485025174, 80,
			 0.307030273858736, 0.132067294448948, -0.360966972603041, 81,
			 1.27004035791751, 1.70637941370794, 0.556745669608074, 82,
			 0.476973229869108, 0.394452647658781, -0.59039513315582, 83,
			 1.10009740190714, 1.18160870728828, 0.556745669608074, 84,
			 0.420325577865651, 0.132067294448948, -0.59039513315582, 85,
			 -1.39239928624498, -1.17985947160021, 1.01560199071363, 86,
			 -1.39239928624498, -1.31105214820513, 0.327317509055296, 87,
			 -1.33575163424152, -1.31105214820513, 0.556745669608074, 89,
			 1.04344974990368, 1.57518673710303, 0.0978893485025174, 90,
			 1.04344974990368, 1.3128013838932, -0.59039513315582, 91,
			 0.137087317848365, -0.261510735365801, -1.96696409647249, 93,
			 0.646916185879479, 1.05041603068336, -0.59039513315582, 94,
			 0.873506793893308, 1.44399406049811, 0.327317509055296, 95,
			 0.363677925862194, 0.263259971053864, 0.0978893485025174, 96))
})

test_that("Additive Explanations for Predictions of Test Set Cases table results match", {
	testthat::skip_on_os("mac")
	table <- results[["results"]][["tableShap"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(-1.55227461449194, 0.503220687665081, 0.0318902687240037,
			 5.85722258464213, 1, 4.84005892653927, -1.62142466692407,
			 0.503220687665084, 0.36465829019156, 5.85722258464213, 2,
			 5.1036768955747, -1.55227461449194, 0.503220687665081,
			 0.231551081604494, 5.85722258464213, 3, 5.03971973941976,
			 -1.62142466692407, 0.503220687665084, -0.10121693986309,
			 5.85722258464213, 4, 4.63780166552005, -1.55227461449194,
			 0.503220687665081, 0.431211894485083, 5.85722258464213, 5,
			 5.23938055230035))
})

test_that("Additive Explanations for Predictions of Test Set Cases table results match", {
	testthat::skip_on_os(c("windows", "linux"))
	table <- results[["results"]][["tableShap"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(-1.5532850309289, 0.503973734318523, 0.0318957853857311,
			 5.85717255743813, 1, 4.83975704621348, -1.62248009495172,
			 0.503973734318508, 0.364721372019836, 5.85717255743813, 2,
			 5.10338756882475, -1.5532850309289, 0.503973734318523,
			 0.231591137366183, 5.85717255743813, 3, 5.03945239819395,
			 -1.62248009495172, 0.503973734318508, -0.101234449267856,
			 5.85717255743813, 4, 4.63743174753707, -1.5532850309289,
			 0.503973734318523, 0.431286489346652, 5.85717255743813, 5,
			 5.2391477501744))
})

test_that("Model Performance Metrics table results match", {
	testthat::skip_on_os("mac")
	table <- results[["results"]][["validationMeasures"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list("Values", 0.240775666239324, 0.0436118445656458, 0.0910818897356608,
			 0.185257669029602, 0.817536169832889, 0.301797762973255))
})

test_that("Model Performance Metrics table results match", {
	testthat::skip_on_os(c("windows", "linux"))
	table <- results[["results"]][["validationMeasures"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list("Values", 0.24078056701911, 0.0436122900358218, 0.0910777664859424,
			 0.185238064764224, 0.817554506894867, 0.301790931749021))
})
