initMlOptions <- function(analysis, dataset) {
  # The form uses the number of dataset rows to bound prediction indices.
  jaspSyntax::loadDataSet(jaspTools:::loadCorrectDataset(dataset))
  jaspTools::analysisOptions(analysis)
}
