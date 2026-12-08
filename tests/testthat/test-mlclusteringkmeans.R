context("Machine Learning K-Means Clustering")

# Test fixed model #############################################################
options <- initMlOptions("mlClusteringKMeans")
options$predictors <- c("Sepal.Length", "Sepal.Width", "Petal.Length", "Petal.Width")
options$predictors.types <- rep("scale", length(options$predictors))
options$modelOptimization <- "manual"
options$predictionsColumn <- ""
options$setSeed <- TRUE
options$tableClusterInformation <- FALSE
options$algorithm <- "Hartigan-Wong"
set.seed(1)
results <- jaspTools::runAnalysis("mlClusteringKMeans", "iris.csv", options)

table <- results[["results"]][["clusteringTable"]][["data"]]
jaspTools::expect_equal_tables(table,
		list(3, 150, 0.766965839400417, 162.89, 199.02, 0.46))

# Test optimized model #########################################################
options <- initMlOptions("mlClusteringKMeans")
options$predictors <- c("Alcohol", "Malic", "Ash", "Alcalinity", "Magnesium", "Phenols",
    "Flavanoids", "Nonflavanoids", "Proanthocyanins", "Color",
    "Hue", "Dilution", "Proline")
options$predictors.types <- rep("scale", length(options$predictors))
options$tableClusterInformationSilhouetteScore <- TRUE
options$tableClusterInformationCentroids <- TRUE
options$tableClusterInformationBetweenSumOfSquares <- TRUE
options$tableClusterInformationTotalSumOfSquares <- TRUE
options$validationMeasures <- TRUE
options$elbowMethodPlot <- TRUE
options$clusterMeanPlot <- TRUE
options$tsneClusterPlot <- TRUE
options$algorithm <- "Hartigan-Wong"
options$setSeed <- TRUE
options$modelOptimization <- "optimized"
options$addPredictions <- FALSE
options$predictionsColumn <- ""
set.seed(1)
results <- jaspTools::runAnalysis("mlClusteringKMeans", "wine.csv", options)


test_that("Evaluation Metrics table results match", {
	table <- results[["results"]][["clusterEvaluationMetrics"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list("Maximum diameter", 7.70274400035575, "Minimum separation",
			 1.36147055656936, "Pearson's <unicode>", 0.595470754875382,
			 "Dunn index", 0.176751370226829, "Entropy", 1.54561525093592,
			 "Calinski-Harabasz index", 47.6215537095885))
})

test_that("Cluster Information table results match", {
	table <- results[["results"]][["clusterInfoTable"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(-0.977665626150398, -0.860057483430343, 0.441254596735522,
			 -0.228812414147932, -0.718064975043876, -0.472187265288764,
			 -0.013940695309406, 0.478315128396224, -0.700914780837497,
			 -0.603050921719182, -0.3962603823714, 0.955501056873874,
			 -0.527061126936977, 1, 0.146876949077423, 0.150202826138961, 26,
			 160.852723881422, -0.731996693067158, -0.743848521593461,
			 0.128488176161862, 0.668569918514058, -0.470506411573561,
			 0.24943173143449, 0.562768757025348, 0.630338668920501,
			 0.399998530698064, 0.653475855480801, 0.625990243668451,
			 -0.387434912015717, 0.902979633979148, 2, 0.209644864157642,
			 -0.0204968997390902, 22, 229.593191166652, -0.772389814327714,
			 -0.837695849789403, 0.636158325848611, 0.397027937127706,
			 -0.745118098469397, -0.685987550100376, -1.39455672392396,
			 -0.427327272919665, -0.469516295314608, -0.000179530817709998,
			 0.0747442151999283, -0.577356400503032, -0.0190420330936477, 3,
			 0.151610575522377, 0.16882925639859, 28, 166.036768840762,
			 0.202484169679521, 1.00273156935997, -1.19378849192497,
			 -1.2925907487533, -0.380460722212973, 0.941671837705906,
			 0.262534665803893, 0.606632977942284, -0.0300419064547391,
			 -0.996489543924463, -1.22817139333432, 0.689852120838209,
			 -0.750663446350162, 4, 0.267746814568886, 0.288122659860931, 48,
			 293.223713486022, 0.989461262665707, 0.26019500942722,
			 0.466482501813947, 0.780891819650369, 1.26196762646528,
			 -0.355615296317107, 0.267175365458705, -0.804756728778368,
			 0.444671933426926, 0.909988520655393, 0.988710619174072,
			 -0.616044111120818, 0.563019624152773, 5, 0.224120796673671,
			 0.360204741632268, 54, 245.446551347081))
})

test_that("All predictors plot matches", {
	plotName <- results[["results"]][["clusterMeans"]][["collection"]][["clusterMeans_oneFigure"]][["data"]]
	testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
	jaspTools::expect_equal_plots(testPlot, "all-predictors")
})

test_that("K-Means Clustering table results match", {
	table <- results[["results"]][["clusteringTable"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(0.23, 1225.15, 1431.97, 5, 0.524053477304674, 178))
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

context("Machine Learning K-Medians Clustering")

options <- initMlOptions("mlClusteringKMeans")
options$predictors <- c("Alcohol", "Malic", "Ash", "Alcalinity", "Magnesium", "Phenols",
    "Flavanoids", "Nonflavanoids", "Proanthocyanins", "Color",
    "Hue", "Dilution", "Proline")
options$predictors.types <- rep("scale", length(options$predictors))
options$tableClusterInformationSilhouetteScore <- TRUE
options$tableClusterInformationCentroids <- TRUE
options$tableClusterInformationBetweenSumOfSquares <- TRUE
options$tableClusterInformationTotalSumOfSquares <- TRUE
options$validationMeasures <- TRUE
options$elbowMethodPlot <- TRUE
options$clusterMeanPlot <- TRUE
options$centers <- "medians"
options$setSeed <- TRUE
options$modelOptimization <- "optimized"
options$addPredictions <- FALSE
options$predictionsColumn <- ""
set.seed(1)
results <- jaspTools::runAnalysis("mlClusteringKMeans", "wine.csv", options)


test_that("Evaluation Metrics table results match", {
	table <- results[["results"]][["clusterEvaluationMetrics"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list("Maximum diameter", 8.51516001364652, "Minimum separation",
			 1.35885471534964, "Pearson's <unicode>", 0.574597927637192,
			 "Dunn index", 0.159580643601755, "Entropy", 1.36890230024026,
			 "Calinski-Harabasz index", 54.2923708466813))
})

test_that("Cluster Information table results match", {
	table <- results[["results"]][["clusterInfoTable"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(1.02745248440516, 0.249845412093623, 0.564833897354553,
			 0.793968318549169, 1.29169601999936, -0.359064665254152,
			 0.518069790994306, -0.661859729155305, 0.523233331824324,
			 0.88268399256473, 0.985929552774124, -0.525129108509889,
			 0.583466255615196, 1, 0.246004245316864, 0.2931639476198, 52,
			 292.372797225238, -0.789930252681387, -0.784811080570285,
			 0.462411834808116, -0.105724233737107, -0.76415826342349,
			 -0.634115501644711, -0.697703320952328, 0.0751187389827061,
			 -0.629011759520563, -0.567033327630202, -0.385413875502238,
			 0.435735056659505, -0.574847587503005, 2, 0.278168141104386,
			 0.166291475709858, 47, 330.599162664365, -0.26537387363864,
			 -0.426640245454592, 0.394846116232234, 0.561563657603045,
			 0.085468997671298, -0.308757581128881, -0.692678192284533,
			 -0.681877365353861, 0.00605977665035533, 0.572746044717846,
			 0.56349930349299, -0.799564840180728, 0.589736476896498, 3,
			 0.229107402157827, 0.0210309641519361, 31, 272.291122243083,
			 0.124177286594192, 0.781329564969929, -1.16119684094016,
			 -1.3194604428709, -0.419190756877794, 0.901305073201902,
			 0.241213910156466, 0.595687175284774, -0.0132205548388033,
			 -1.04931678082679, -1.20967774260151, 0.511166582225764,
			 -0.881754862174404, 4, 0.246720211420923, 0.322347231587012, 48,
			 293.223713486022))
})

test_that("All predictors plot matches", {
	plotName <- results[["results"]][["clusterMeans"]][["collection"]][["clusterMeans_oneFigure"]][["data"]]
	testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
	jaspTools::expect_equal_plots(testPlot, "all-predictors-2")
})

test_that("K-Medians Clustering table results match", {
	table <- results[["results"]][["clusteringTable"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(0.22, 1292.49, 1457.94, 4, 0.478346940354802, 178))
})

test_that("Elbow Method Plot matches", {
	plotName <- results[["results"]][["optimPlot"]][["data"]]
	testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
	jaspTools::expect_equal_plots(testPlot, "elbow-method-plot-2")
})

context("Machine Learning K-Medoids Clustering")

options <- initMlOptions("mlClusteringKMeans")
options$predictors <- c("Alcohol", "Malic", "Ash", "Alcalinity", "Magnesium", "Phenols",
    "Flavanoids", "Nonflavanoids", "Proanthocyanins", "Color",
    "Hue", "Dilution", "Proline")
options$predictors.types <- rep("scale", length(options$predictors))
options$tableClusterInformationSilhouetteScore <- TRUE
options$tableClusterInformationCentroids <- TRUE
options$tableClusterInformationBetweenSumOfSquares <- TRUE
options$tableClusterInformationTotalSumOfSquares <- TRUE
options$validationMeasures <- TRUE
options$elbowMethodPlot <- TRUE
options$clusterMeanPlot <- TRUE
options$centers <- "medoids"
options$algorithm <- "clara"
options$setSeed <- TRUE
options$modelOptimization <- "optimized"
options$addPredictions <- FALSE
options$predictionsColumn <- ""
set.seed(1)
results <- jaspTools::runAnalysis("mlClusteringKMeans", "wine.csv", options)


test_that("Evaluation Metrics table results match", {
	table <- results[["results"]][["clusterEvaluationMetrics"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list("Maximum diameter", 8.32828431318771, "Minimum separation", 1.3319097118158,
			 "Pearson's <unicode><unicode>", 0.506782138443401, "Dunn index",
			 0.159926061806841, "Entropy", 1.58843873936718, "Calinski-Harabasz index",
			 43.9303597205423))
})

test_that("Cluster Information table results match", {
	table <- results[["results"]][["clusterInfoTable"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(1.50202286496714, 0.570210142780351, -0.076341246291495, 0.983554958559391,
			 0.708483474663071, -0.569619601201303, -0.242457832996962, -0.956694958673843,
			 1.278378998074, 1.44585144042711, 0.971839512074906, -0.818410597429238,
			 0.767177993092458, 1, 0.1238408435686, 0.217986939183351, 29,
			 141.366978410927, 0.627451799892053, -0.370139805643522, 0.623658333354924,
			 0.363828294405156, 1.10542546623392, -0.480105794355861, 1.03331269028942,
			 -0.148206129522007, 0.718252323225578, 0.0877008044513121, 0.501302481111386,
			 -0.577356400503032, -0.0889282576435221, 2, 0.235432859140199,
			 0.0239752948508857, 38, 268.751657015799, -0.87533228375809,
			 -0.930898949199043, 1.19240799181764, 0.180727234541404, -1.01265700078815,
			 -0.829209641053084, -1.40887659714451, -1.04652705080182, -1.03214353567575,
			 0.407265659975028, 0.471268202539246, -0.577356400503032, 0.312917533518265,
			 3, 0.198290738977986, 0.0761447463431758, 29, 226.353130424698,
			 -1.67599593488317, -0.974034267934083, 0.186158596075912, 0.194811931454,
			 -0.212421945781311, -0.247369896557712, 0.340751549076813, 0.630338668920501,
			 -1.1021593700318, -0.55142890659612, -0.339657318908522, 0.949320180029613,
			 -0.420887824255433, 4, 0.178926950604445, 0.164662146424061,
			 33, 204.248950785128, 0.393411655717031, 1.45017064497517, -1.78259022167964,
			 -1.39675881966938, -0.307688023758316, 0.8088930242185, 0.0491468580399253,
			 0.600394638211174, -0.542032695183377, -0.583385392148492, -1.27071995464485,
			 0.708265983103406, -0.595603385630123, 5, 0.26350860770877,
			 0.299304347024917, 49, 300.800726025614))
})

test_that("All predictors plot matches", {
	plotName <- results[["results"]][["clusterMeans"]][["collection"]][["clusterMeans_oneFigure"]][["data"]]
	testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
	jaspTools::expect_equal_plots(testPlot, "all-predictors-3")
})

test_that("K-Medoids Clustering table results match", {
	table <- results[["results"]][["clusteringTable"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(0.17, 1271.52, 1478.34, 5, 0.579748312323366, 178))
})

test_that("Elbow Method Plot matches", {
	plotName <- results[["results"]][["optimPlot"]][["data"]]
	testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
	jaspTools::expect_equal_plots(testPlot, "elbow-method-plot-3")
})
