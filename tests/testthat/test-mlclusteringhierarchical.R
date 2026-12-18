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

# Dendrogram with Ward.D2 linkage (https://github.com/jasp-stats/jasp-issues/issues/4750)
dendrogramMergeHeights <- function(results) {
	plotName <- results[["results"]][["dendrogram"]][["data"]]
	testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
	# the segments as drawn: each horizontal segment joins two branches at their merge height
	isSegment <- sapply(testPlot$layers, function(layer) inherits(layer$geom, "GeomSegment"))
	segments <- ggplot2::ggplot_build(testPlot)$data[[which(isSegment)]]
	sort(unique(segments$y[segments$y == segments$yend & segments$y > 0]))
}

dendrogramOptions <- function() {
	options <- initMlOptions("mlClusteringHierarchical")
	options$predictors <- c("x1", "x2")
	options$predictors.types <- rep("scale", length(options$predictors))
	options$modelOptimization <- "manual"
	options$manualNumberOfClusters <- 2
	options$predictionsColumn <- ""
	options$setSeed <- TRUE
	options$dendrogram <- TRUE
	options$linkage <- "wardD2"
	return(options)
}

dendrogramData <- data.frame(x1 = c(0, 0, 4, 4, 10, 11), x2 = c(0, 1, 0, 2, 0, 3))

test_that("Dendrogram with Ward.D2 linkage is drawn at the Ward.D2 merge heights", {
	options <- dendrogramOptions()
	options$scaleVariables <- FALSE
	set.seed(1)
	results <- jaspTools::runAnalysis("mlClusteringHierarchical", dendrogramData, options)
	# Ward.D2 joins clusters A and B at sqrt(2 * nA * nB / (nA + nB)) * (distance between their centroids):
	# rows 1-2 at 1, rows 3-4 at 2, rows 5-6 at sqrt(10), rows 1-2 with rows 3-4 (centroids (0, 0.5) and (4, 1))
	# and rows 1-4 with rows 5-6 (centroids (2, 0.75) and (10.5, 1.5))
	expect_equal(dendrogramMergeHeights(results),
		c(1, 2, sqrt(10), sqrt(2 * (4^2 + 0.5^2)), sqrt(8 / 3 * (8.5^2 + 0.75^2))))
})

test_that("Dendrogram with Ward.D2 linkage matches hclust() with method ward.D2 on the scaled features", {
	options <- dendrogramOptions()
	set.seed(1)
	results <- jaspTools::runAnalysis("mlClusteringHierarchical", dendrogramData, options)
	expected <- hclust(dist(scale(dendrogramData)), method = "ward.D2")
	expect_equal(dendrogramMergeHeights(results), sort(expected[["height"]]))
})
