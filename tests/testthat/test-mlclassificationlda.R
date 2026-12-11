context("Machine Learning LDA Classification")

# Test fixed model #############################################################
options <- initMlOptions("mlClassificationLda", "wine.csv")
options$addPredictions <- FALSE
options$addIndicator <- FALSE
options$andrewsCurve <- TRUE
options$boxTest <- TRUE
options$predictionsColumn <- ""
options$classProportionsTable <- TRUE
options$coefficientsTable <- TRUE
options$savePath <- ""
options$saveModel <- FALSE
options$holdoutData <- "holdoutManual"
options$manovaTable <- TRUE
options$matrixPlot <- TRUE
options$meanTable <- TRUE
options$modelOptimization <- "manual"
options$modelValid <- "validationManual"
options$multicolTable <- TRUE
options$noOfFolds <- 5
options$predictors <- c("Alcohol", "Malic", "Ash", "Alcalinity", "Magnesium", "Phenols",
                           "Flavanoids", "Nonflavanoids", "Proanthocyanins", "Color",
                           "Hue", "Dilution", "Proline")
options$predictors.types <- rep("scale", length(options$predictors))
options$priorTable <- TRUE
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
options$featureImportanceTable <- TRUE
options$multinormalTable <- TRUE
set.seed(1)
results <- jaspTools::runAnalysis("mlClassificationLda", "wine.csv", options)


test_that("Andrews Curves Plot matches", {
  plotName <- results[["results"]][["andrewsCurve"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "andrews-curves-plot")
})

test_that("Tests of Equality of Covariance Matrices table results match", {
  table <- results[["results"]][["boxTest"]]
  jaspTools::expect_snapshot_table(table, "tests-of-equality-of-covariance-matrices")
})

test_that("Class Proportions table results match", {
  table <- results[["results"]][["classProportionsTable"]]
  jaspTools::expect_snapshot_table(table, "class-proportions")
})

test_that("Linear Discriminant Classification table results match", {
  table <- results[["results"]][["classificationTable"]]
  jaspTools::expect_snapshot_table(table, "linear-discriminant-classification")
})

test_that("Linear Discriminant Coefficients table results match", {
  table <- results[["results"]][["coefficientsTable"]]
  jaspTools::expect_snapshot_table(table, "linear-discriminant-coefficients")
})

test_that("Confusion Matrix table results match", {
  table <- results[["results"]][["confusionTable"]]
  jaspTools::expect_snapshot_table(table, "confusion-matrix")
})

test_that("Data Split plot matches", {
  plotName <- results[["results"]][["plotDataSplit"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "data-split")
})

test_that("Tests of Equality of Class Means table results match", {
  table <- results[["results"]][["manovaTable"]]
  jaspTools::expect_snapshot_table(table, "tests-of-equality-of-class-means")
})

test_that("Linear Discriminant Matrix plot matches", {
  plotName <- results[["results"]][["matrixPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "linear-discriminant-matrix")
})

test_that("Class Means in Training Data table results match", {
  table <- results[["results"]][["meanTable"]]
  jaspTools::expect_snapshot_table(table, "class-means-in-training-data")
})

test_that("Pooled Within-Class Matrices Correlations table results match", {
  table <- results[["results"]][["multicolTable"]]
  jaspTools::expect_snapshot_table(table, "pooled-within-class-matrices-correlations")
})

test_that("Prior and Posterior Class Probabilities table results match", {
  table <- results[["results"]][["priorTable"]]
  jaspTools::expect_snapshot_table(table, "prior-and-posterior-class-probabilities")
})

test_that("ROC Curves Plot matches", {
  plotName <- results[["results"]][["rocCurve"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "roc-curves-plot")
})

test_that("Evaluation Metrics table results match", {
  table <- results[["results"]][["validationMeasures"]]
  jaspTools::expect_snapshot_table(table, "evaluation-metrics")
})

test_that("Additive Explanations for Predictions of Test Set Cases table results match", {
	table <- results[["results"]][["tableShap"]]
	jaspTools::expect_snapshot_table(table, "additive-explanations-for-predictions-of-test-set-cases")
})

test_that("Feature Importance Metrics table results match", {
	table <- results[["results"]][["featureImportanceTable"]]
	jaspTools::expect_snapshot_table(table, "feature-importance-metrics")
})

test_that("Tests for Multivariate Normality table results match", {
	table <- results[["results"]][["multinormalTable"]]
	jaspTools::expect_snapshot_table(table, "tests-for-multivariate-normality")
})
