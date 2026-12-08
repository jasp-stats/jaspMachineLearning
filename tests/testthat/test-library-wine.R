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

  # The random forest clustering gives other results on macOS than on Linux and Windows
  onMac <- identical(Sys.info()[["sysname"]], "Darwin")

  table <- results[["results"]][["clusterInfoTable"]][["data"]]
  if (onMac) {
    jaspTools::expect_equal_tables(table,
      list(1, 0.199425939703478, 0.411069251367668, 57, 267.166873258102,
       2, 0.612907360221033, 0.0747428309831974, 76, 821.0995183004,
       3, 0.187666700075488, 0.39282044191035, 45, 251.413259219857
      ))
  } else {
    jaspTools::expect_equal_tables(table,
      list(1, 0.201146634109287, 0.409774198440774, 57, 267.166873258102,
       2, 0.605247626150293, 0.0820430005029718, 75, 803.901673729259,
       3, 0.19360573974042, 0.394537832399485, 46, 257.15091062954))
  }

  table <- results[["results"]][["clusteringTable"]][["data"]]
  if (onMac) {
    jaspTools::expect_equal_tables(table,
      list(0.26, 1417.68, 1541.77, 3, 0.417783724129353, 178))
  } else {
    jaspTools::expect_equal_tables(table,
      list(0.27, 1406.22, 1530.31, 3, 0.422764251361625, 178))
  }

  table <- results[["results"]][["importanceTable"]][["data"]]
  if (onMac) {
    jaspTools::expect_equal_tables(table,
      list(20.3865617163522, "Flavanoids", 16.7221375429735, "Dilution",
       16.5937155443686, "Phenols", 15.1922351110861, "Proline", 14.7701748175345,
       "Color", 13.763257093803, "Proanthocyanins", 13.6109822805815,
       "Hue", 13.4924520858126, "Alcohol", 12.0407649461782, "Malic",
       10.9165824200026, "Alcalinity", 10.6695338188, "Nonflavanoids",
       9.6982366053581, "Magnesium", 9.64091096096958, "Ash"))
  } else {
    jaspTools::expect_equal_tables(table,
      list(20.9122039237879, "Flavanoids", 16.7564424183852, "Phenols",
       16.1286527609624, "Dilution", 14.8508385264296, "Proline",
       14.5421300011253, "Color", 13.6772809549555, "Hue", 13.4601315432519,
       "Alcohol", 13.4314873093631, "Proanthocyanins", 11.6570120327778,
       "Malic", 11.0596207822425, "Alcalinity", 10.9112870469843,
       "Nonflavanoids", 10.058673972256, "Magnesium", 10.0524690645575, "Ash"))
  }

  plotName <- results[["results"]][["optimPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, if (onMac) "analysis-1_figure-1_elbow-method-plot-mac" else "analysis-1_figure-1_elbow-method-plot")

  # The t-SNE cluster plot is not checked: Rtsne gives a different plot on every machine

})

