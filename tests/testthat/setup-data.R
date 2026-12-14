# Keep named CSVs on the same jaspTools data loader as the original Data Library.
local({
  oldDirs <- jaspTools:::getPkgOption("data.dirs")
  examples <- testthat::test_path("..", "..", "inst", "examples")
  if (!dir.exists(examples))
    examples <- system.file("examples", package = "jaspMachineLearning", mustWork = TRUE)
  jaspTools::setPkgOption("data.dirs", c(examples, oldDirs))
  withr::defer(jaspTools::setPkgOption("data.dirs", oldDirs), envir = testthat::teardown_env())
})
