initClassicalRegressionOptions <- function(analysis = c("RegressionLinear", "RegressionLogistic")) {
  analysis <- match.arg(analysis)
  options <- c(
    jaspTools::analysisOptions(analysis),
    classicalRegressionCommonOptions()
  )

  return(options)
}

classicalRegressionCommonOptions <- function() {
  path <- testthat::test_path("..", "..", "inst", "qml", "common")
  files <- list.files(path, full.names = TRUE)
  options <- lapply(files, jaspTools:::readQML) |>
    lapply(function(x) {x$plotWidth <- NULL; x$plotHeight <- NULL; return(x)}) |>
    (function(x) { do.call(c, x)})()

  return(options)
}


# A variables list with `minNumericLevels` refuses a variable with too few distinct numeric values, in JASP as
# well as in jaspTools (the options go through the QML form), so the analysis never runs.
expectRejectedByForm <- function(expr, variable) {
  testthat::expect_error(expr, paste0("Minimum number of numeric values is [0-9]+\\. Variable ", variable, " has only"))
}
