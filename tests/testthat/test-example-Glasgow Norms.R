context("Example: Glasgow Norms")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in the module's inst/examples/ folder.

test_that("CorrelationBayesian results match", {

  # Run the R syntax of analysis 1 of the JASP example file on the data of the file
  jaspFile <- jaspTools::examplePath("Glasgow Norms.jasp", source = "library")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspRegression::CorrelationBayesian(
          data = NULL,
          version = "0.96.5",
          ci = TRUE,
          matrixPlot = TRUE,
          matrixPlotDensity = TRUE,
          matrixPlotPosterior = TRUE,
          pairwiseDisplay = FALSE,
          variablePairs = NULL,
          variables = ~ `M AROU` + `M VAL` + `M DOM` + `M CNC` + `M IMAG` + `M FAM` + `M AOA` + `M SIZE` + `M GEND`))

  snapshotTableNode <- results[["results"]][["corBayesTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "cor-bayes")

  plotName <- results[["results"]][["matrixPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_bayesian-correlation-matrix-plot")

})

