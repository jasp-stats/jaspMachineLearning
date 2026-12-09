context("Machine Learning LDA Classification")

# Test fixed model #############################################################
options <- initMlOptions("mlClassificationLda")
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
  table <- results[["results"]][["boxTest"]][["data"]]
  jaspTools::expect_equal_tables(table,
                      list(182, 2.89185053268131e-59, "Box's M", 684.203088594673))
})

test_that("Class Proportions table results match", {
  table <- results[["results"]][["classProportionsTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
                      list(0.331460674157303, 1, 0.4, 0.314685314685315, 0.398876404494382, 2,
                      	 0.428571428571429, 0.391608391608392,
                      	 0.269662921348315, 3, 0.171428571428571,
                      	 0.293706293706294))
})

test_that("Linear Discriminant Classification table results match", {
  table <- results[["results"]][["classificationTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
                      list(2, "Moment", 35, 143, 1))
})

test_that("Linear Discriminant Coefficients table results match", {
  table <- results[["results"]][["coefficientsTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
                      list(0.191198270162496, -0.0607991681576036, "(Constant)",
                      	 -0.346083133760134, 0.815285239938268, "Alcohol",
                      	 0.124893372153101, 0.247304175203396, "Malic",
                      	 -0.0869032940216824, 0.630943591223666, "Ash",
                      	 0.533456177469682, -0.470302894387173, "Alcalinity",
                      	 -0.0512402834908173, 0.00265965868084607,
                      	 "Magnesium", 0.411214632591484, 0.0799214167645867,
                      	 "Phenols", -1.55443800060372, -0.555753748448409,
                      	 "Flavanoids", -0.152841072694266,
                      	 -0.204345842373963, "Nonflavanoids",
                      	 0.0603999457011082, -0.107250826181617,
                      	 "Proanthocyanins", 0.775414596391013,
                      	 0.494064336308067, "Color", -0.247363699185426,
                      	 -0.356350601941675, "Hue", -0.879294818461321,
                      	 -0.053462397515684, "Dilution", -0.830551269973068,
                      	 0.919471103566899, "Proline"))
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

test_that("Tests of Equality of Class Means table results match", {
  table <- results[["results"]][["manovaTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
                      list(1, 176, 21.2496323754348, "Alcohol", 7.72325331461668e-06, 1,
                           176, 41.7269323301623, "Malic", 9.91770325689756e-10, 1, 176,
                           0.434814672036439, "Ash", 0.510497749646086, 1, 176, 64.4956585871677,
                           "Alcalinity", 1.3353947853313e-13, 1, 176, 8.05344576130258,
                           "Magnesium", 0.00507541577210749, 1, 176, 188.537094424012,
                           "Phenols", 1.23405114169271e-29, 1, 176, 448.671871016041, "Flavanoids",
                           2.73665226170043e-50, 1, 176, 55.3438804591477, "Nonflavanoids",
                           4.2867390397641e-12, 1, 176, 58.3949501230074, "Proanthocyanins",
                           1.32725091814432e-12, 1, 176, 13.3652593667787, "Color", 0.000338241649326902,
                           1, 176, 108.396064621733, "Hue", 4.40539946338208e-20, 1, 176,
                           288.755043155589, "Dilution", 5.88616358195603e-39, 1, 176,
                           118.11615464263, "Proline", 2.23131916940365e-21))
})

test_that("Linear Discriminant Matrix plot matches", {
  plotName <- results[["results"]][["matrixPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "linear-discriminant-matrix")
})

test_that("Class Means in Training Data table results match", {
  table <- results[["results"]][["meanTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
                      list(-0.776365351513228, 0.856838514299861, 0.312401093003778,
                      	 0.178062167346908, 0.805461790931231,
                      	 0.962273038159337, 0.435047335505751,
                      	 0.461527597253383, -0.248762333553085,
                      	 -0.566642880639645, 0.868504268114259,
                      	 0.508598962257916, 1.07381124183859, 1,
                      	 0.183851782451068, -0.96243745019916,
                      	 -0.528204394079989, -0.853871594315043,
                      	 0.253162818663329, 0.0438160592893322,
                      	 0.371314734888638, -0.418254702303926,
                      	 -0.339601086825247, 0.0123654741200102,
                      	 -0.0281414556760351, 0.000613467561004924,
                      	 -0.756912946218931, 2, 0.550487920362295,
                      	 0.137375257390229, 0.205363656809682,
                      	 0.953395547272976, -1.33136558400375,
                      	 -1.24902853123164, -1.2159238952992,
                      	 -0.0185809811881233, 0.935917378694413,
                      	 0.545650056605567, -1.03800444256616,
                      	 -0.8243975731446, -0.36401598256218, 3))
})

test_that("Pooled Within-Class Matrices Correlations table results match", {
  table <- results[["results"]][["multicolTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
                      list("Alcohol", 1, "Malic", -0.15543140098941, 1, "Ash", -0.5077707223394,
                           0.10089679874801, 1, "Alcalinity", -0.467611905093725, 0.222285564619173,
                           0.884023520091301, 1, "Magnesium", -0.140413384091464, -0.256626215005153,
                           0.130223015503791, 0.00888175472723472, 1, "Phenols", 0.0451478948674465,
                           -0.243018700145123, -0.111235085964553, -0.117466569301758,
                           0.0775775713281924, 1, "Flavanoids", -0.0104179089218085, -0.200727294690442,
                           0.00488737317210032, 0.0179766449407254, 0.118742990766646,
                           0.91895865528287, 1, "Nonflavanoids", -0.196055464438605, 0.166861804099441,
                           0.335406465283413, 0.254504190909519, -0.429087861871871, -0.5753262491195,
                           -0.647943360372001, 1, "Proanthocyanins", 0.0253016108188158,
                           -0.122957793855602, -0.245943017246018, -0.18402137363758, 0.227431825623563,
                           0.654068699036149, 0.721189091877098, -0.545676586525786, 1,
                           "Color", 0.451413493469851, 1, -0.443474535624877, -0.277497844424914,
                           -0.324035265260096, 0.0803406024773737, 0.448676707247801, 0.474021656042198,
                           -0.27791501003148, 0.461086184605623, "Hue", -0.116736513331207,
                           -0.31605549855032, 1, -0.547694221367693, -0.0186379576416076,
                           -0.134150256351639, 0.0485210936837518, -0.25296286007992, -0.310674164048376,
                           0.104702433435255, -0.319965463375162, "Dilution", -0.216100482480972,
                           -0.194429688410647, -0.278041430079757, 1, 0.178453920345921,
                           0.0552302903464611, 0.206854858646108, -0.13003396618442, 0.51557569149584,
                           0.549699740766929, -0.488152463473658, 0.339741954938867, "Proline",
                           0.205948558920481, 0.419941021344394, 0.263379222194261, -0.448302974733637,
                           1, -0.611025813341785, -0.31960994842826, -0.425043376452818,
                           0.330321645062641, 0.0517339721463955, -0.015508474529089, -0.251298231606317,
                           0.13998283266291))
})

test_that("Prior and Posterior Class Probabilities table results match", {
  table <- results[["results"]][["priorTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
                      list(0.399889373008252, 0.314685314685315, 1, 0.428238608855426,
                      	 0.391608391608392, 2, 0.171872018136322,
                      	 0.293706293706294, 3))
})

test_that("ROC Curves Plot matches", {
  plotName <- results[["results"]][["rocCurve"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "roc-curves-plot")
})

test_that("Evaluation Metrics table results match", {
  table <- results[["results"]][["validationMeasures"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(1, 1, 1, 0, 0, 0, 0, 1, 1, 1, 1, 1, 0.4, 14, 1, 1, 1, 1, 1, 0, 0, 0, 0,
    	 2, 1, 1, 1, 1, 0.428571428571429, 15, 1, 1, 1, 1, 1, 0, 0, 0, 0, 3, 1,
    	 1, 1, 1, 0.171428571428571, 6, 1, 1, 1, 1, 1, 0, 0, 0, 0,
    	 "Average / Total", 1, 1, 1, 1, 1, 35, 1, 1))
})

test_that("Additive Explanations for Predictions of Test Set Cases table results match", {
	table <- results[["results"]][["tableShap"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(0.00161194608548976, 0.0163535906895821, 0.0368952863918095,
			 -0.000780379213653926, 0.0555882058983658, 0.0367534048604633,
			 7.35195430090485e-08, 3.35991443556338e-08, 1.49077694633348e-07,
			 6.90236477973727e-08, 0.00131510905939125, -7.54845532524584e-07,
			 0.539046790286365, 0.313215578869704, 1, "1 (1)", 1.24037563553614e-08,
			 0.00910574722762958, 8.57013349175872e-10, 8.24871199900379e-07,
			 3.33396857898904e-08, 0.296486577058325, 3.81916720471054e-13,
			 1.10134124042816e-13, -9.88098491916389e-15, 2.89213097914853e-13,
			 -8.99472163418125e-09, -2.6434410216325e-13, 0.381191234366363,
			 0.313215578869704, 2, "1 (1)", 0.0290108177038165, 0.141916609381538,
			 0.0964942137974475, 0.0980704508002391, 0.164875525734812,
			 0.0128583998119539, 0.00458964157154162, 0.0113885196072648,
			 0.0155060091693173, -0.00647664491567912, -0.0957720508885581,
			 -0.0065923702151417, 0.179849013776874, 0.313215578869704, 3,
			 "1 (0.959)", 1.05441230602299e-05, 0.0122410230276683,
			 2.81965617521251e-09, 9.3046457276813e-06, 1.01616048131525e-07,
			 0.306453985006563, 7.6483264166427e-13, 1.21957999255073e-12,
			 -7.03215263797574e-13, 2.75890421619351e-13, -1.05778259146261e-05,
			 -1.82376336255174e-12, 0.36808003771157, 0.313215578869704, 4, "1 (1)",
			 2.48451644069281e-06, 0.117991871643967, -4.58366392619425e-08,
			 2.53278054085371e-09, 0.0462041780515142, 0.255791258652187,
			 1.58966173557928e-11, 1.76236802928997e-11, 1.04339870077297e-11,
			 2.0454526961089e-11, 3.00155143972969e-06, 5.02966557291984e-11,
			 0.266791669852997, 0.313215578869704, 5, "1 (1)"))
})

test_that("Feature Importance Metrics table results match", {
	table <- results[["results"]][["featureImportanceTable"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(114.30131069308, "Flavanoids", 55.2815244920418, "Proline",
			 20.5035011381379, "Alcohol", 18.5148372106082, "Color",
			 16.6437399205717, "Alcalinity", 13.194551005143, "Dilution",
			 11.642585542986, "Ash", 4.51068338514194, "Phenols", 3.02792128553919,
			 "Nonflavanoids", 2.41157610647522, "Hue", 1.46681738079036, "Malic",
			 0.762422571564906, "Magnesium", 0.684514366122907, "Proanthocyanins"))
})

test_that("Tests for Multivariate Normality table results match", {
	table <- results[["results"]][["multinormalTable"]][["data"]]
	jaspTools::expect_equal_tables(table,
		list(0, 1290.7639, "Skewness", 0, 10.9082, "Kurtosis"))
})
