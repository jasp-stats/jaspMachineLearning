context("Machine Learning Fuzzy C-Means Clustering")

# Test fixed model #############################################################
options <- initMlOptions("mlClusteringFuzzyCMeans")
options$predictors <- c("Sepal.Length", "Sepal.Width", "Petal.Length", "Petal.Width")
options$predictors.types <- rep("scale", length(options$predictors))
options$modelOptimization <- "manual"
options$predictionsColumn <- ""
options$setSeed <- TRUE
options$tableClusterInformation <- FALSE
set.seed(1)
results <- jaspTools::runAnalysis("mlClusteringFuzzyCMeans", "iris.csv", options)

table <- results[["results"]][["clusteringTable"]][["data"]]
jaspTools::expect_equal_tables(table,
		list(0.44, 167.14, 203.26, 3, 0.764176445643931, 150))

# Test optimized model #########################################################
options <- initMlOptions("mlClusteringFuzzyCMeans")
options$addPredictions <- FALSE
options$predictionsColumn <- ""
options$validationMeasures <- TRUE
options$modelOptimization <- "optimized"
options$tsneClusterPlot <- TRUE
options$predictors <- c("Alcohol", "Malic", "Ash", "Alcalinity", "Magnesium", "Phenols",
                           "Flavanoids", "Nonflavanoids", "Proanthocyanins", "Color",
                           "Hue", "Dilution", "Proline")
options$predictors.types <- rep("scale", length(options$predictors))
options$setSeed <- TRUE
options$tableClusterInformationBetweenSumOfSquares <- TRUE
options$tableClusterInformationCentroids <- TRUE
options$tableClusterInformationSilhouetteScore <- TRUE
options$tableClusterInformationTotalSumOfSquares <- TRUE
options$elbowMethodPlot <- TRUE
options$clusterMeanPlot <- TRUE
options$clusterMeanPlotBarPlot <- TRUE
options$clusterMeanPlotSingleFigure <- TRUE
set.seed(1)
results <- jaspTools::runAnalysis("mlClusteringFuzzyCMeans", "wine.csv", options)


test_that("Evaluation Metrics table results match", {
	table <- results[["results"]][["clusterEvaluationMetrics"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list("Maximum diameter", 8.89867697123259, "Minimum separation",
			 1.28427039044568, "Pearson's <unicode>", 0.287829856613692,
			 "Dunn index", 0.144321497970702, "Entropy", 1.55799114425962,
			 "Calinski-Harabasz index", 13.7463832282607))
})

test_that("Cluster Information table results match", {
	table <- results[["results"]][["clusterInfoTable"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(-0.752330575134325, -0.238369139058271, 0.332473437611419,
			 0.206375212121819, -0.288923605579399, -1.05452347758644,
			 -0.91510362199939, -0.263051691503412, -0.778854386085495,
			 1.81626978158582, 1.59193259137268, -0.911588906985848,
			 0.58490830437271, 1, 0.034544710839589, 0.197070622640759, 9,
			 56.792757344152, 0.356442261465165, 0.394628078758233,
			 0.438392880895904, 0.286700286735092, 1.52972433855141,
			 -0.291537254002021, 1.05289563562499, -0.724310451052326,
			 0.175153583722025, 1.02372220402207, 1.08854227413507,
			 -0.374649835090789, 0.114901999647367, 2, 0.29130533459227,
			 -0.105771650226125, 43, 478.916533919745, 0.979687442934531,
			 -0.212588931528813, 1.16158210095428, 1.00511051631931,
			 0.491833742416926, -0.344749111101379, 1.47709808975517,
			 0.00158762358785818, 0.490265643092179, 0.951868282001962,
			 0.856515068425108, 0.0729222010124121, 0.26790559358956, 3,
			 0.165920483288383, -0.0333858697359976, 23, 272.779291439965,
			 -0.846117005911566, -0.87409372243293, 1.0557327770381,
			 0.154879576355868, -0.964617392006147, -0.743346907518903,
			 -1.29857382649753, -0.889370179617193, -0.953006957065211,
			 0.301390237956694, 0.367315309125303, -0.488379737692377,
			 0.236442247872964, 4, 0.371482043830972, 0.0770321321620099, 68,
			 610.729951423529, 1.60461355293002, 0.098560560499485,
			 0.247996441594821, 1.2533656798067, 1.61513115967757,
			 -0.377373920517311, 0.285063220155721, -1.36290169247157,
			 -0.226784351490368, 0.311624296977111, 0.462734027707933,
			 -0.464330073134898, 0.634134476010736, 5, 0.0242620406985401,
			 0.17933940372981, 9, 39.8876747431626, 1.14713806288638,
			 -0.127013293862544, 0.317992263012317, 1.24262340022842,
			 0.838792121145856, -0.523105428228133, -0.519786898111743,
			 -0.955847738446945, -0.223771244653096, 0.514977407177054,
			 0.282357069877384, -0.747880925787124, 0.614721838186864, 6,
			 0.112485386750246, -0.0542959402804454, 26, 184.930054969476))
})

test_that("All Predictors plot matches", {
	plotName <- results[["results"]][["clusterMeans"]][["collection"]][["clusterMeans_oneFigure"]][["data"]]
	testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
	jaspTools::expect_equal_plots(testPlot, "all-predictors")
})

test_that("Fuzzy C-Means Clustering table results match", {
	table <- results[["results"]][["clusteringTable"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(0.01, 1800.04, 2048.22, 6, 0.333832557715536, 178))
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
