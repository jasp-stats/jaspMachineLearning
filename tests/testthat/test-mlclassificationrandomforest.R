context("Machine Learning Random Forest Classification")

# Test fixed model #########################################################
options <- initMlOptions("mlClassificationRandomForest")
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
results <- jaspTools::runAnalysis("mlClassificationRandomForest", "iris.csv", options)

table <- results[["results"]][["classificationTable"]][["data"]]
jaspTools::expect_equal_tables(table,
		list(30, 120, 0.906976744186047, 2, 0.966666666666667, 100))

# Test optimized model #########################################################
options <- initMlOptions("mlClassificationRandomForest")
options$addPredictions <- FALSE
options$addIndicator <- FALSE
options$andrewsCurve <- TRUE
options$predictionsColumn <- ""
options$classProportionsTable <- TRUE
options$savePath <- ""
options$saveModel <- FALSE
options$holdoutData <- "holdoutManual"
options$modelOptimization <- "optimized"
options$modelValid <- "validationManual"
options$noOfFolds <- 5
options$accuracyDecreasePlot <- TRUE
options$purityIncreasePlot <- TRUE
options$treesVsModelErrorPlot <- TRUE
options$predictors <- c("Alcohol", "Malic", "Ash", "Alcalinity", "Magnesium", "Phenols",
                           "Flavanoids", "Nonflavanoids", "Proanthocyanins", "Color",
                           "Hue", "Dilution", "Proline")
options$predictors.types <- rep("scale", length(options$predictors))
options$rocCurve <- TRUE
options$setSeed <- TRUE
options$featureImportanceTable <- TRUE
options$target <- "Type"
options$target.types <- "scale"
options$testDataManual <- 0.2
options$testIndicatorColumn <- ""
options$testSetIndicatorVariable <- ""
options$validationDataManual <- 0.2
options$validationMeasures <- TRUE
options$tableShap <- TRUE
options$fromIndex <- 1
options$toIndex <- 5
set.seed(1)
results <- jaspTools::runAnalysis("mlClassificationRandomForest", "wine.csv", options)


test_that("Andrews Curves Plot matches", {
  plotName <- results[["results"]][["andrewsCurve"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "andrews-curves-plot")
})

test_that("Class Proportions table results match", {
  table <- results[["results"]][["classProportionsTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
                      list(0.331460674157303, 1, 0.4, 0.289473684210526, 0.413793103448276,
                      	 0.398876404494382, 2, 0.428571428571429,
                      	 0.412280701754386, 0.310344827586207,
                      	 0.269662921348315, 3, 0.171428571428571,
                      	 0.298245614035088, 0.275862068965517))
})

test_that("Random Forest Classification table results match", {
  table <- results[["results"]][["classificationTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
                      list(35, 114, 29, 1, 3, 1, 38, 1))
})

test_that("Confusion Matrix table results match", {
  table <- results[["results"]][["confusionTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
                      list("Observed", 1, 14, 0, 0, "", 2, 0, 15, 0, "", 3, 0, 0, 6))
})

test_that("Data Split plot matches", {
  plotName <- results[["results"]][["plotDataSplit"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "data-split")
})

test_that("ROC Curves Plot matches", {
  plotName <- results[["results"]][["rocCurve"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "roc-curves-plot")
})

test_that("Feature Contributions to Predictions for Test Set Cases table results match", {
	skip("Does not reproduce on machine KD <-> GitHub Actions")
	table <- results[["results"]][["tableShap"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(-0.0211810012836975, 0.0641848523748396, 0.0203252032520327, 0.045143346170304,
			 0.0303808301240908, 0.0740265297389816, 0.0248181429182713,
			 0.0211810012836967, 0.0117672229353872, -0.00813008130081316,
			 0.0761660248181432, 0.0102695763799739, -0.0160462130937101,
			 0.325631151048352, 1, "1 (0.659)", 0.0273855370132654, 0.0823705605477109,
			 0.0203252032520325, 0.042789901583226, 0.0605477107402651, 0.0791613179289691,
			 0.0590500641848525, 0.0346598202824133, 0.0203252032520326,
			 0.0162601626016248, 0.0667522464698331, -0.0192554557124522,
			 0.110825845100556, 0.325631151048352, 2, "1 (0.927)", 0.0280273855370136,
			 0.0982028241335046, 0.00556268720581932, 0.0425759520753094,
			 0.0243902439024392, 0.104835258878904, 0.0744544287548139, 0.0308087291399228,
			 0.0117672229353879, -0.00534873769790212, 0.0890029952931112,
			 0.0104835258878905, 0.110825845100556, 0.325631151048352, 3,
			 "1 (0.951)", 0.0280273855370133, 0.100342319212666, 0.00556268720581965,
			 0.0577663671373557, 0.0303808301240908, 0.10397946084724, 0.0744544287548137,
			 0.0258878904578513, 0.011767222935387, 0.0162601626016267, 0.0890029952931107,
			 0.0104835258878905, 0.120453572956782, 0.325631151048352, 4,
			 "1 (1)", -0.00706033376123194, 0.0982028241335046, 0.0029952931108258,
			 0.053701326486949, 0.0243902439024392, 0.104835258878904, 0.0744544287548139,
			 0.0269576379974326, 0.0117672229353872, 0.0162601626016248,
			 0.0708172871202396, 0.0130509199828839, 0.110825845100556, 0.325631151048352,
			 5, "1 (0.927)"))
})

# Tests specific for windows and linux
test_that("Feature Importance Metrics table results match", {
  testthat::skip_on_os("mac")
  table <- results[["results"]][["featureImportanceTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
                      list(0.0929184156013314, 0.11584466455711, 29.0446670701016, "Color", 0.0746170330176111,
                           0.0740156345749835, 19.927599580684, "Alcohol", 0.227882931822773, 0.0519798563590929,
                           26.8189670072834, "Proline", 0.104210419210419, 0.038220702722991, 27.495970316115, "Dilution",
                           0.0392152459372139, 0.0269934390675145, 19.8737978605998, "Hue", 0.148036748647974,
                           0.00844623148177441, 26.4871008430248, "Flavanoids", 0.0192297690867485, 0.00698621553884712,
                           13.2710842179351, "Alcalinity", 0.00674978530241688, 0.00569058515854854, 11.8569069244843, "Ash",
                           0.0214415086298743, 0.00440369101163704, 13.4040073524482, "Malic", 0.00579683474420317,
                           0.0025062656641604, 11.4280484404123, "Magnesium", 0.0831850839152417, -0.000437779601050258,
                           18.2480024771556, "Phenols", 0.0194222905441742, -0.000592846851428087, 12.9792724571009, "Proanthocyanins",
                           0.0238594357587493, -0.00457882900654936, 13.0577114743169, "Nonflavanoids"))
})

test_that("Evaluation Metrics table results match", {
  testthat::skip_on_os("mac")
  table <- results[["results"]][["validationMeasures"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(1, 0.993006993006993, 1, 0, 0, 0, 0, 1, 1, 1, 1, 1, 0.371428571428571,
        13, 1, 1, 0.971428571428571, 0.998299319727891,
        0.962962962962963, 0, 0.0714285714285714, 0.0454545454545455,
        0, 2, 0.941468871691272, 0.954545454545455, 1, 0.928571428571429,
        0.371428571428571, 14, 1, 0.928571428571429, 0.971428571428571, 1, 0.941176470588235,
        0.111111111111111, 0, 0, 0.037037037037037, 3, 0.925184888651615,
        1, 0.888888888888889, 1, 0.257142857142857, 8, 0.962962962962963,
        0.888888888888889, 0.980952380952381, 0.997102104244961, 0.971739807033925,
        0.037037037037037, 0.0238095238095238, 0.0151515151515152, 0.0123456790123457,
        "Average / Total", 0.955551253447629, 0.984848484848485, 0.974603174603175,
        0.971428571428571, 1, 35, 0.987654320987654, 0.939153439153439))
})

test_that("Mean Decrease in Accuracy plot matches", {
  testthat::skip_on_os("mac")
  plotName <- results[["results"]][["accuracyDecreasePlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "mean-decrease-in-accuracy")
})

test_that("Total Increase in Node Purity plot matches", {
  testthat::skip_on_os("mac")
  plotName <- results[["results"]][["purityIncreasePlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "total-increase-in-node-purity")
})

test_that("Out-of-bag Classification Accuracy Plot matches", {
  testthat::skip_on_os("mac")
  plotName <- results[["results"]][["treesVsModelErrorPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "out-of-bag-classification-accuracy-plot")
})

# Tests specific for mac
test_that("Feature Importance Metrics table results match", {
	testthat::skip_on_os(c("windows", "linux"))
	table <- results[["results"]][["featureImportanceTable"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(0.0801469383186835, 0.0886006224627181, 25.6431396933927, "Color",
			 0.117447702915925, 0.0746759571237613, 25.3144135600995, "Alcohol",
			 0.183682083047125, 0.0599205021919703, 25.2738942231448, "Proline",
			 0.159039272087143, 0.0318177559942427, 34.274525177312, "Flavanoids",
			 0.0390655796623519, 0.0275248734397875, 22.2272157256655, "Hue",
			 0.0587441648946704, 0.0189132614106273, 25.6256452754921, "Dilution",
			 0.0073008608477716, 0.0104164731492051, 14.6093295877028, "Ash",
			 0.0132866751859887, 0.00935034708855036, 14.7372918287323,
			 "Proanthocyanins", 0.0303077211745942, 0.00659967934542238,
			 14.8940150164232, "Magnesium", 0.0828826786901827, 0.00609448214571253,
			 20.1132406505848, "Alcalinity", 0.00795036791062324,
			 0.00220576554120309, 13.7426412468289, "Malic", 0.0937785640572018,
			 0.000413690191904444, 17.2810144742996, "Phenols", 0.00249307479224377,
			 -0.00178646087314818, 14.0064061884997, "Nonflavanoids"))
})

test_that("Model Performance Metrics table results match", {
	testthat::skip_on_os(c("windows", "linux"))
	table <- results[["results"]][["validationMeasures"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(1, 1, 1, 0, 0, 0, 0, 1, 1, 1, 1, 1, 0.4, 14, 1, 1, 1, 1, 1, 0, 0, 0, 0,
			 2, 1, 1, 1, 1, 0.428571428571429, 15, 1, 1, 1, 1, 1, 0, 0, 0, 0, 3, 1,
			 1, 1, 1, 0.171428571428571, 6, 1, 1, 1, 1, 1, 0, 0, 0, 0,
			 "Average / Total", 1, 1, 1, 1, 1, 35, 1, 1))
})

test_that("Mean Decrease in Accuracy plot matches", {
  testthat::skip_on_os(c("windows", "linux"))
  plotName <- results[["results"]][["accuracyDecreasePlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "mean-decrease-in-accuracy-mac")
})

test_that("Total Increase in Node Purity plot matches", {
  testthat::skip_on_os(c("windows", "linux"))
  plotName <- results[["results"]][["purityIncreasePlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "total-increase-in-node-purity-mac")
})

test_that("Out-of-bag Classification Accuracy Plot matches", {
  testthat::skip_on_os(c("windows", "linux"))
  plotName <- results[["results"]][["treesVsModelErrorPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "out-of-bag-classification-accuracy-plot-mac")
})
