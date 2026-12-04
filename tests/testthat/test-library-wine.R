context("Library: wine")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in the module's inst/examples/ folder.

test_that("mlClusteringRandomForest results match", {

  # Run the R syntax of analysis 1 of the JASP example file on the data of the file
  jaspFile <- testthat::test_path("..", "..", "inst", "examples", "wine.jasp")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspMachineLearning::mlClusteringRandomForest(
          data = NULL,
          version = "0.96.5",
          elbowMethodPlot = TRUE,
          featureImportanceTable = TRUE,
          predictors = ~ Alcohol + Malic + Ash + Alcalinity + Magnesium + Phenols + Flavanoids + Nonflavanoids + Proanthocyanins + Color + Hue + Dilution + Proline,
          setSeed = TRUE,
          tableClusterInformationBetweenSumOfSquares = TRUE,
          tableClusterInformationSilhouetteScore = TRUE,
          tsneClusterPlot = TRUE))

  table <- results[["results"]][["clusterInfoTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(1, 0.199425939703478, 0.411069251367668, 57, 267.166873258102,
     2, 0.612907360221033, 0.0747428309831974, 76, 821.0995183004,
     3, 0.187666700075488, 0.39282044191035, 45, 251.413259219857
    ))

  table <- results[["results"]][["clusteringTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(0.26, 1417.68, 1541.77, 3, 0.417783724129353, 178))

  table <- results[["results"]][["importanceTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(20.3865617163522, "Flavanoids", 16.7221375429735, "Dilution",
     16.5937155443686, "Phenols", 15.1922351110861, "Proline", 14.7701748175345,
     "Color", 13.763257093803, "Proanthocyanins", 13.6109822805815,
     "Hue", 13.4924520858126, "Alcohol", 12.0407649461782, "Malic",
     10.9165824200026, "Alcalinity", 10.6695338188, "Nonflavanoids",
     9.6982366053581, "Magnesium", 9.64091096096958, "Ash"))

  plotName <- results[["results"]][["optimPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_elbow-method-plot")

  plotName <- results[["results"]][["plot2dCluster"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-2_t-sne-cluster-plot")

})

