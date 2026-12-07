#
# Copyright (C) 2013-2025 University of Amsterdam
#
# This program is free software: you can redistribute it and/or modify
# it under the terms of the GNU General Public License as published by
# the Free Software Foundation, either version 2 of the License, or
# (at your option) any later version.
#
# This program is distributed in the hope that it will be useful,
# but WITHOUT ANY WARRANTY; without even the implied warranty of
# MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
# GNU General Public License for more details.
#
# You should have received a copy of the GNU General Public License
# along with this program.  If not, see <http://www.gnu.org/licenses/>.
#

# This is a generated file. Don't change it!

#' Neural Network Classification
#'
#' Feedforward neural networks are predictive algorithms inspired by the biological neural networks that constitute brains. A neuron (node) that receives a signal then processes it and can send signals to neurons connected to it. The signal at a node is a real number, and the output of each node is computed by sending the signal trough the activation function. The number of layers and nodes in the network is intrinsincly linked to model complexity, as high numbers increase the flexibility of the model.
#' ### Assumptions
#' - The target is a nominal or ordinal variable.
#' - The feature variables consist of continuous variables.
#'
#' @param actfct, Sets the activation function for the signal in each hidden layer. Available options are:
#' - linear: *f(x) = x*
#' - Binary: *f(x) = 0 if x < 0, 1 if x > 0
#' - Logistic sigmoid: *f(x) = 1 / (1 + e^(-x))*
#' - Sine: *f(x) = sin(x)*
#' - Cosine: *f(x) = cos(x)*
#' - Inverse tangent: *f(x) = arctan(x)*
#' - Hyperbolic tangent: *f(x) = tanh(x)*
#' - ReLU: *f(x) =  0 if x < 0, x if x > 0*
#' - Softplus: *f(x) = log(1 + e^x)*
#' - Softsign: *f(x) = x / (abs(x) + 1)*
#' - ELU: *f(x) = e^x - 1 if x <= 0, x if x > 0*
#' - LReLU: *f(x) = 0.01 * x if x < 0, x if x > 0*
#' - SiLU: *f(x) = x / (1 + e^(-x))*
#' - Mish: *f(x) = x * tanh(log(1 + e^x))*
#' - Gaussian: *f(x) = e * (-x^2)*
#' - GeLU: *f(x) = 0.5 * x * (1 + tanh(sqrt(2 / pi) * (x + 0.044715 * x^3)))*
#' @param activationFunctionPlot, Creates a plot of the activation function.
#'    Defaults to \code{FALSE}.
#' @param addIndicator, Add the generated test set indicator from the option above to your data set.
#'    Defaults to \code{FALSE}.
#' @param addPredictions, Adds a column with the predicted cluster membership (clustering) or predicted values (regression/classification) to the dataset.
#'    Defaults to \code{FALSE}.
#' @param addProbabilities, In classification analyses, append the predicted probabilities for each class to the data. For neural networks, this option provides the output of the final layer.
#'    Defaults to \code{FALSE}.
#' @param addSoftMemberships, Adds one column per cluster with the soft membership or posterior probability of each observation. The column name is used as a prefix (e.g., membership_1, membership_2).
#'    Defaults to \code{FALSE}.
#' @param addTsneCoordinates, Adds the two-dimensional t-SNE embedding (dimension 1 and 2) for each observation. These are the same coordinates used in the t-SNE cluster plot. The column name is used as a prefix (e.g., tsne_1, tsne_2).
#'    Defaults to \code{FALSE}.
#' @param algorithm, Sets the algorithm for the network training. The backpropagation option is standard for training neural networks, but other options are `rprop+` (default) for resilient backpropagation with backtracing, `rprop-` for resilient backpropagation without backtracing, `gprop-sag` for the globally convergent algorithm that modifies the learning rate associated with the smallest absolute gradient, or `gprop-slr` for the globally convergent algorithm that modifies the learning rate associated with the smallest learning rate itself.
#' @param andrewsCurve, Is a way to visualize structure in high-dimensional data. Lines that cluster are observations that are more alike.
#'    Defaults to \code{FALSE}.
#' @param candidates, Number of candidates for tournament selection
#' @param classProportionsTable, Displays a table that shows the proportions of each class in the data set, training (and validaton), and test set.
#'    Defaults to \code{FALSE}.
#' @param coefficientsTable, Shows the connections in the neural network together with their weights.
#'    Defaults to \code{FALSE}.
#' @param confusionProportions, Displays proportions in the confusion matrix instead of counts.
#'    Defaults to \code{FALSE}.
#' @param confusionTable, Displays a table that shows the observed classes against the predicted classes. Used to assess model accuracy.
#'    Defaults to \code{TRUE}.
#' @param confusionTranspose, Transposes the confusion matrix.
#'    Defaults to \code{FALSE}.
#' @param crossoverMethod, How to crossover two candidate networks.
#' @param dataSplitPlot, Shows how the data is split into training (and validation), and test set.
#'    Defaults to \code{TRUE}.
#' @param decisionBoundary, Creates a *n* x *n* plot that visualizes how every observation would be classified if predicted through the current model. Boundaries between classes are visualized. Can only be made for numeric features.
#'    Defaults to \code{FALSE}.
#' @param elitism, Keep top networks from dying out.
#'    Defaults to \code{TRUE}.
#' @param elitismProportion, Percentage of top networks to keep.
#' @param featureImportancePermutations, Sets the number of permutations on which the mean dropout loss is based.
#' @param featureImportanceTable, Shows the available feature importance metrics for the fitted model.
#'    Defaults to \code{FALSE}.
#' @param fromIndex, The test set index of the first row to be displayed in the table.
#' @param holdoutData, Choose how to create the test set.
#' \itemize{
#'   \item \code{"holdoutManual"}: Choose a percentage to randomly sample from your data to derive prediction error. Generates an internal indicator variable that indicates whether the observation is included (1) or excluded (0) from the test set.
#'   \item \code{"testSetIndicator"}: Use an indicator variable to select data for the test set. This indicator should be a column of type scale in your data that consists of only 0 (excluded from the test set) and 1 (included in the test set). The data will then be split into a training (and validation if requested) set (0), and a test set (1) according to your indicator.
#' }
#' @param learningRate, The learning rate used by the backpropagation algorithm.
#' @param legendShown, Show a legend next to the figure.
#'    Defaults to \code{TRUE}.
#' @param lossFunction, The loss function used.
#' @param maxGenerations, Number of generations used in genetic optimization.
#' @param maxTrainingRepetitions, The maximum number of repetitions used in training the network.
#' @param meanSquaredErrorPlot, For regression, plots the average mean squared error of the population of neural networks against the number of generations in the evoluationary optimization algorithm. For classification, plots the average classification accuracy of the population of neural networks against the number of generations in the evoluationary optimization algorithm. Accuracy is assessed for the training (and validation) set.
#'    Defaults to \code{FALSE}.
#' @param modelOptimization, Choose how to optimize the model.
#' \itemize{
#'   \item \code{"manual"}: Specify the nodes in each hidden layer of the neural network.
#'   \item \code{"optimized"}: Optimize the topology of the network using a genetic algorithm.
#' }
#' @param modelValid, Choose how to create the validation set.
#' \itemize{
#'   \item \code{"validationManual"}: Randomly sample a percentage from the remaining training data (after selecting the test set).
#'   \item \code{"validationKFold"}: Partition the remaining data in *k* parts.
#'   \item \code{"validationLeaveOneOut"}: Partition the remaining data in *n* parts.
#' }
#' @param mutationMethod, How to mutate a network.
#' @param mutationRate, The mutation probability of a random network in each generation.
#' @param networkGraph, Creates a plot that visualizes the structure (nodes and edges) of the network.
#'    Defaults to \code{FALSE}.
#' @param noOfFolds, The number of folds to be used.
#' @param pointsShown, Show the observations in the data set as points in the plot.
#'    Defaults to \code{TRUE}.
#' @param populationSize, Size of population used in genetic optimization.
#' @param predictionsColumn, The column name for the predicted values.
#' @param predictors, In this box, the variables that provide information about the target variable should be entered.
#' @param rocCurve, Displays ROC curves for each class predicted against all other classes.
#'    Defaults to \code{FALSE}.
#' @param saveModel, When clicked, the model is exported to the specified file path.
#'    Defaults to \code{FALSE}.
#' @param savePath, The file path for the saved model.
#' @param scaleVariables, Standardizes the continuous features in the dataset. Standardization ensures that values of features from different scales range into a specific similar scale. As a result, standardizing provides numerical stability. JASP uses the Z-score standardization of a mean of 0 and a standard deviation of 1. This option is selected by default.
#'    Defaults to \code{TRUE}.
#' @param seed, The value of the seed.
#' @param selectionMethod, How to select suviving networks.
#' @param setSeed, Gives the option to set a seed for your analysis. Setting a seed will exclude random processes influencing an analysis. For example, setting a seed makes it possible to re-run analyses with the same data splits.
#'    Defaults to \code{FALSE}.
#' @param softMembershipsColumn, Prefix for the soft membership columns. One column is created per cluster.
#' @param survivalMethod, How to choose which networks survive and die in a generation.
#' @param tableShap, Shows a decomposition of the predictions of the model into contributions that can be attributed to individual model features. This feature uses the breakdown algoritm from the `ibreakdown` R package. For more details about this method, see Gosiewska and Biecek (2019).
#'    Defaults to \code{FALSE}.
#' @param target, In this box, the variable that needs to be predicted should be entered.
#' @param testDataManual, The percentage of observations to use for the test set.
#' @param testIndicatorColumn, The column name for the generated test set indicator.
#' @param testSetIndicatorVariable, The variable in the data set that is used as the test set indicator.
#' @param threshold, The threshold for the partial derivatives of the error function as stopping criteria.
#' @param toIndex, The test set index of the last row to be displayed in the table.
#' @param tsneCoordinatesColumn, Prefix for the t-SNE coordinate columns (suffixes _1 and _2 are added).
#' @param validationDataManual, The percentage of observations to use for the validation set.
#' @param validationMeasures, Displays available model performance metrics. For regression, these metrics include mean squared error (MSE), root mean squared error (RMSE), R<sup>2</sup> and more. For classification, these metrics include precision, recall, the F1-score, support, AUC (area under the ROC curve) and more. For clustering, these metrics include entropy, Dunn index and more.
#'    Defaults to \code{FALSE}.
#' @param ... options that are not an argument of this function: the options of an older version of the
#'   analysis, to be used together with `version`. They are upgraded to the options of this version.
#' @export
mlClassificationNeuralNetwork <- function(
          data = NULL,
          version = "1",
          actfct = "sigmoid",
          activationFunctionPlot = FALSE,
          addIndicator = FALSE,
          addPredictions = FALSE,
          addProbabilities = FALSE,
          addSoftMemberships = FALSE,
          addTsneCoordinates = FALSE,
          algorithm = "rprop+",
          andrewsCurve = FALSE,
          candidates = 5,
          classProportionsTable = FALSE,
          coefficientsTable = FALSE,
          confusionProportions = FALSE,
          confusionTable = TRUE,
          confusionTranspose = FALSE,
          crossoverMethod = "uniform",
          dataSplitPlot = TRUE,
          decisionBoundary = FALSE,
          elitism = TRUE,
          elitismProportion = 0.1,
          featureImportancePermutations = 50,
          featureImportanceTable = FALSE,
          fromIndex = 1,
          holdoutData = "holdoutManual",
          layers = list(list(value = "#")),
          learningRate = 0.05,
          legendShown = TRUE,
          lossFunction = "sumOfSquares",
          maxGenerations = 10,
          maxLayers = 10,
          maxNodes = 10,
          maxTrainingRepetitions = 100000,
          meanSquaredErrorPlot = FALSE,
          modelOptimization = "optimized",
          modelValid = "validationManual",
          mutationMethod = "random",
          mutationRate = 0.1,
          networkGraph = FALSE,
          noOfFolds = 5,
          plotHeight = 320,
          plotWidth = 480,
          pointsShown = TRUE,
          populationSize = 20,
          predictionsColumn = "",
          predictors = list(types = list(), value = list()),
          rocCurve = FALSE,
          saveModel = FALSE,
          savePath = "",
          scaleVariables = TRUE,
          seed = 1,
          selectionMethod = "roulette",
          setSeed = FALSE,
          softMembershipsColumn = "",
          survivalMethod = "fitness",
          tableShap = FALSE,
          target = list(types = list(), value = ""),
          testDataManual = 0.2,
          testIndicatorColumn = "",
          testSetIndicatorVariable = list(types = "unknown", value = ""),
          threshold = 1,
          toIndex = 5,
          tsneCoordinatesColumn = "",
          validationDataManual = 0.2,
          validationMeasures = FALSE,
          ...) {

   options <- mget(setdiff(names(formals(sys.function())), "..."), envir = environment(), inherits = FALSE)
   options <- c(options, list(...))
   if (!all(nzchar(names(options))) || anyDuplicated(names(options)))
      stop("The extra options given to mlClassificationNeuralNetwork must be named, each name once.")
   if (...length() > 0L && missing(version))
      stop("mlClassificationNeuralNetwork has no option ", paste(names(list(...)), collapse = ", "), ". Options of an older version need the `version` they were written for.")
   options[["data"]] <- NULL
   options[["version"]] <- NULL


   if (!jaspBase::jaspResultsCalledFromJasp() && !is.null(data)) {
      jaspBase::storeDataSet(data)
   }

   optionsWithFormula <- c("actfct", "algorithm", "crossoverMethod", "layers", "lossFunction", "mutationMethod", "predictors", "selectionMethod", "survivalMethod", "target", "testSetIndicatorVariable")
   for (name in optionsWithFormula) {
      if ((name %in% optionsWithFormula) && inherits(options[[name]], "formula")) options[[name]] = jaspBase::jaspFormula(options[[name]], data)   }

   # Options not given in the call get their default from the form, which can depend on the other options.
   options <- options[names(options) %in% names(match.call())[-1L]]
   return(jaspBase::runWrappedAnalysis("jaspMachineLearning", "mlClassificationNeuralNetwork", "mlClassificationNeuralNetwork.qml", options, version, TRUE))
}