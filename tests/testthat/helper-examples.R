# The Data Library files are in inst/examples/ of the source tree, and in examples/ of the
# installed package (covr::package_coverage runs the tests from the installed package).
exampleFile <- function(fileName) {
  path <- testthat::test_path("..", "..", "inst", "examples", fileName)
  if (!file.exists(path))
    path <- system.file("examples", fileName, package = "jaspRegression", mustWork = TRUE)
  path
}

exampleJaspFile <- exampleFile
