context("Example: Presidents' Height")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in the module's inst/examples/ folder.

test_that("CorrelationBayesian (analysis 1) results match", {

  # Run the R syntax of analysis 1 of the JASP example file on the data of the file
  jaspFile <- jaspTools::examplePath("Presidents' Height.jasp", source = "library")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspRegression::CorrelationBayesian(
          data = NULL,
          version = "0.96.5",
          bfRobustnessPlotAdditionalInfo = FALSE,
          bfSequentialPlotAdditionalInfo = FALSE,
          plotHeight = 240,
          plotWidth = 320,
          priorPosteriorPlot = TRUE,
          variablePairs = list(c("Height Ratio", "Popular Vote")),
          variables = ~ `Height Ratio` + `Popular Vote`))

  snapshotTableNode <- results[["results"]][["corBayesTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-1-cor-bayes")

  plotName <- results[["results"]][["pairsPlotCollection"]][["collection"]][["pairsPlotCollection_Height Ratio-Popular Vote"]][["collection"]][["pairsPlotCollection_Height Ratio-Popular Vote_priorPosteriorPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_prior-and-posterior")

  plotName <- results[["results"]][["pairsPlotCollection"]][["collection"]][["pairsPlotCollection_Height Ratio-Popular Vote"]][["collection"]][["pairsPlotCollection_Height Ratio-Popular Vote_scatterPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-2_scatterplot")

})

test_that("CorrelationBayesian (analysis 2) results match", {

  # Run the R syntax of analysis 2 of the JASP example file on the data of the file
  jaspFile <- jaspTools::examplePath("Presidents' Height.jasp", source = "library")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspRegression::CorrelationBayesian(
          data = NULL,
          version = "0.96.5",
          bfRobustnessPlotAdditionalInfo = FALSE,
          bfSequentialPlotAdditionalInfo = FALSE,
          plotHeight = 240,
          plotWidth = 320,
          priorPosteriorPlot = TRUE,
          priorWidth = 0.005,
          scatterPlot = FALSE,
          variablePairs = list(c("Height Ratio", "Popular Vote")),
          variables = ~ `Height Ratio` + `Popular Vote`))

  snapshotTableNode <- results[["results"]][["corBayesTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-cor-bayes")

  plotName <- results[["results"]][["pairsPlotCollection"]][["collection"]][["pairsPlotCollection_Height Ratio-Popular Vote"]][["collection"]][["pairsPlotCollection_Height Ratio-Popular Vote_priorPosteriorPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-2_figure-1_prior-and-posterior")

})

