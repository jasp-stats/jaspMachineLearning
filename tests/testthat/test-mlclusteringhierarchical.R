context("Machine Learning Hierarchical Clustering")

# Test fixed model #############################################################
options <- initMlOptions("mlClusteringHierarchical", "iris.csv")
options$predictors <- c("Sepal.Length", "Sepal.Width", "Petal.Length", "Petal.Width")
options$predictors.types <- rep("scale", length(options$predictors))
options$modelOptimization <- "manual"
options$predictionsColumn <- ""
options$setSeed <- TRUE
options$tableClusterInformation <- FALSE
set.seed(1)
results <- jaspTools::runAnalysis("mlClusteringHierarchical", "iris.csv", options)

table <- results[["results"]][["clusteringTable"]][["data"]]
jaspTools::expect_equal_tables(table,
		list(3, 150, 0.669701219735835, 220.86, 256.99, 0.48))

# Test optimized model #########################################################
options <- initMlOptions("mlClusteringHierarchical", "wine.csv")
options$addPredictions <- FALSE
options$predictionsColumn <- ""
options$validationMeasures <- TRUE
options$dendrogram <- TRUE
options$modelOptimization <- "optimized"
options$tsneClusterPlot <- TRUE
options$predictors <- c("Alcohol", "Malic", "Ash", "Alcalinity", "Magnesium", "Phenols",
                           "Flavanoids", "Nonflavanoids", "Proanthocyanins", "Color",
                           "Hue", "Dilution", "Proline")
options$predictors.types <- rep("scale", length(options$predictors))
options$setSeed <- TRUE
options$tableClusterInformationBetweenSumOfSquares <- TRUE
options$tableClusterInformationSilhouetteScore <- TRUE
options$tableClusterInformationTotalSumOfSquares <- TRUE
options$elbowMethodPlot <- TRUE
options$clusterMeanPlot <- TRUE
options$clusterMeanPlotBarPlot <- TRUE
options$clusterMeanPlotSingleFigure <- TRUE
set.seed(1)
results <- jaspTools::runAnalysis("mlClusteringHierarchical", "wine.csv", options)


test_that("Evaluation Metrics table results match", {
	table <- results[["results"]][["clusterEvaluationMetrics"]]
	jaspTools::expect_snapshot_table(table, "evaluation-metrics")
})

test_that("Cluster Information table results match", {
	table <- results[["results"]][["clusterInfoTable"]]
	jaspTools::expect_snapshot_table(table, "cluster-information")
})

test_that("All predictors plot matches", {
	plotName <- results[["results"]][["clusterMeans"]][["collection"]][["clusterMeans_oneFigure"]][["data"]]
	testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
	jaspTools::expect_equal_plots(testPlot, "all-predictors")
})

test_that("Hierarchical Clustering table results match", {
	table <- results[["results"]][["clusteringTable"]]
	jaspTools::expect_snapshot_table(table, "hierarchical-clustering")
})

test_that("Dendogram plot matches", {
	plotName <- results[["results"]][["dendrogram"]][["data"]]
	testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
	jaspTools::expect_equal_plots(testPlot, "dendogram")
})

test_that("Elbow Method Plot matches", {
	plotName <- results[["results"]][["optimPlot"]][["data"]]
	testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
	jaspTools::expect_equal_plots(testPlot, "elbow-method-plot")
})

test_that("t-SNE Cluster Plot matches", {
  skip("Does not reproduce on windows <-> osx")
	plotName <- results[["results"]][["plot2dCluster"]][["data"]]
	testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
	jaspTools::expect_equal_plots(testPlot, "t-sne-cluster-plot")
})

# Ward.D linkage
options <- initMlOptions("mlClusteringHierarchical", "wine.csv")
options$addPredictions <- FALSE
options$predictionsColumn <- ""
options$validationMeasures <- TRUE
options$linkage <- "wardD"
options$modelOptimization <- "optimized"
options$predictors <- c("Alcohol", "Malic", "Ash", "Alcalinity", "Magnesium", "Phenols", "Flavanoids", "Nonflavanoids", "Proanthocyanins", "Color", "Hue", "Dilution", "Proline")
options$predictors.types <- rep("scale", length(options$predictors))
options$setSeed <- TRUE
options$tableClusterMeans <- TRUE
set.seed(1)
results <- jaspTools::runAnalysis("mlClusteringHierarchical", "wine.csv", options)

test_that("Evaluation Metrics table results match", {
	table <- results[["results"]][["clusterEvaluationMetrics"]]
	jaspTools::expect_snapshot_table(table, "evaluation-metrics-2")
})

test_that("Cluster Information table results match", {
	table <- results[["results"]][["clusterInfoTable"]]
	jaspTools::expect_snapshot_table(table, "cluster-information-2")
})

test_that("Cluster Means table results match", {
	table <- results[["results"]][["clusterMeansTable"]]
	jaspTools::expect_snapshot_table(table, "cluster-means")
})

test_that("Hierarchical Clustering table results match", {
	table <- results[["results"]][["clusteringTable"]]
	jaspTools::expect_snapshot_table(table, "hierarchical-clustering-2")
})

# ward.D2 linkage
options <- initMlOptions("mlClusteringHierarchical", "wine.csv")
options$addPredictions <- FALSE
options$predictionsColumn <- ""
options$validationMeasures <- TRUE
options$linkage <- "wardD2"
options$modelOptimization <- "optimized"
options$predictors <- c("Alcohol", "Malic", "Ash", "Alcalinity", "Magnesium", "Phenols", "Flavanoids", "Nonflavanoids", "Proanthocyanins", "Color", "Hue", "Dilution", "Proline")
options$predictors.types <- rep("scale", length(options$predictors))
options$setSeed <- TRUE
options$tableClusterMeans <- TRUE
set.seed(1)
results <- jaspTools::runAnalysis("mlClusteringHierarchical", "wine.csv", options)

test_that("Model Performance Metrics table results match", {
	table <- results[["results"]][["clusterEvaluationMetrics"]]
	jaspTools::expect_snapshot_table(table, "model-performance-metrics")
})

test_that("Cluster Information table results match", {
	table <- results[["results"]][["clusterInfoTable"]]
	jaspTools::expect_snapshot_table(table, "cluster-information-3")
})

test_that("Cluster Means table results match", {
	table <- results[["results"]][["clusterMeansTable"]]
	jaspTools::expect_snapshot_table(table, "cluster-means-2")
})

test_that("Model Summary: Hierarchical Clustering table results match", {
	table <- results[["results"]][["clusteringTable"]]
	jaspTools::expect_snapshot_table(table, "model-summary-hierarchical-clustering")
})

# Median linkage
options <- initMlOptions("mlClusteringHierarchical", "wine.csv")
options$addPredictions <- FALSE
options$predictionsColumn <- ""
options$validationMeasures <- TRUE
options$linkage <- "median"
options$modelOptimization <- "optimized"
options$predictors <- c("Alcohol", "Malic", "Ash", "Alcalinity", "Magnesium", "Phenols", "Flavanoids", "Nonflavanoids", "Proanthocyanins", "Color", "Hue", "Dilution", "Proline")
options$predictors.types <- rep("scale", length(options$predictors))
options$setSeed <- TRUE
options$tableClusterMeans <- TRUE
set.seed(1)
results <- jaspTools::runAnalysis("mlClusteringHierarchical", "wine.csv", options)

test_that("Evaluation Metrics table results match", {
	table <- results[["results"]][["clusterEvaluationMetrics"]]
	jaspTools::expect_snapshot_table(table, "evaluation-metrics-3")
})

test_that("Cluster Information table results match", {
	table <- results[["results"]][["clusterInfoTable"]]
	jaspTools::expect_snapshot_table(table, "cluster-information-4")
})

test_that("Cluster Means table results match", {
	table <- results[["results"]][["clusterMeansTable"]]
	jaspTools::expect_snapshot_table(table, "cluster-means-3")
})

test_that("Hierarchical Clustering table results match", {
	table <- results[["results"]][["clusteringTable"]]
	jaspTools::expect_snapshot_table(table, "hierarchical-clustering-3")
})

# McQuitty linkage
options <- initMlOptions("mlClusteringHierarchical", "wine.csv")
options$addPredictions <- FALSE
options$predictionsColumn <- ""
options$validationMeasures <- TRUE
options$linkage <- "mcquitty"
options$modelOptimization <- "optimized"
options$predictors <- c("Alcohol", "Malic", "Ash", "Alcalinity", "Magnesium", "Phenols", "Flavanoids", "Nonflavanoids", "Proanthocyanins", "Color", "Hue", "Dilution", "Proline")
options$predictors.types <- rep("scale", length(options$predictors))
options$setSeed <- TRUE
options$tableClusterMeans <- TRUE
set.seed(1)
results <- jaspTools::runAnalysis("mlClusteringHierarchical", "wine.csv", options)

test_that("Evaluation Metrics table results match", {
	table <- results[["results"]][["clusterEvaluationMetrics"]]
	jaspTools::expect_snapshot_table(table, "evaluation-metrics-4")
})

test_that("Cluster Information table results match", {
	table <- results[["results"]][["clusterInfoTable"]]
	jaspTools::expect_snapshot_table(table, "cluster-information-5")
})

test_that("Cluster Means table results match", {
	table <- results[["results"]][["clusterMeansTable"]]
	jaspTools::expect_snapshot_table(table, "cluster-means-4")
})

test_that("Hierarchical Clustering table results match", {
	table <- results[["results"]][["clusteringTable"]]
	jaspTools::expect_snapshot_table(table, "hierarchical-clustering-4")
})
