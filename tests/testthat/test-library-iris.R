context("Library: iris")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in the module's inst/examples/ folder.

test_that("mlClusteringKMeans results match", {

  # Run the R syntax of analysis 1 of the JASP example file on the data of the file
  jaspFile <- testthat::test_path("..", "..", "inst", "examples", "iris.jasp")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspMachineLearning::mlClusteringKMeans(
          data = NULL,
          version = "0.96.5",
          clusterDensityPlot = TRUE,
          modelOptimization = "manual",
          predictors = ~ Sepal.Length + Sepal.Width + Petal.Length + Petal.Width,
          setSeed = TRUE,
          tableClusterInformationBetweenSumOfSquares = TRUE,
          tableClusterInformationCentroids = TRUE,
          tableClusterInformationSilhouetteScore = TRUE,
          tableClusterInformationTotalSumOfSquares = TRUE,
          tsneClusterPlot = TRUE))

  plotName <- results[["results"]][["clusterDensities"]][["collection"]][["clusterDensities_oneFigure"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_all-features")

  snapshotTableNode <- results[["results"]][["clusterInfoTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "cluster-info")

  snapshotTableNode <- results[["results"]][["clusteringTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "clustering")

  # The t-SNE cluster plot is not checked: Rtsne gives a different plot on every machine

})

