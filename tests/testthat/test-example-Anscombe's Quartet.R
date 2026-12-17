context("Example: Anscombe's Quartet")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in the module's inst/examples/ folder.

test_that("CorrelationBayesian (analysis 2) results match", {

  # Run the R syntax of analysis 2 of the JASP example file on the data of the file
  jaspFile <- jaspTools::examplePath("Anscombe's Quartet.jasp", source = "library")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspRegression::CorrelationBayesian(
          data = NULL,
          version = "0.96.5",
          bfSequentialPlotAdditionalInfo = FALSE,
          plotHeight = 240,
          plotWidth = 320,
          variablePairs = list(c("x1", "y1"), c("x2", "y2"), c("x3", "y3"), c("x4", "y4")),
          variables = ~ x1 + y1 + x2 + y2 + x3 + y3 + x4 + y4))

  snapshotTableNode <- results[["results"]][["corBayesTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-cor-bayes")

  plotName <- results[["results"]][["pairsPlotCollection"]][["collection"]][["pairsPlotCollection_x4-y4"]][["collection"]][["pairsPlotCollection_x4-y4_scatterPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-2_figure-1_scatterplot")

  plotName <- results[["results"]][["pairsPlotCollection"]][["collection"]][["pairsPlotCollection_y1-x1"]][["collection"]][["pairsPlotCollection_y1-x1_scatterPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-2_figure-2_scatterplot")

  plotName <- results[["results"]][["pairsPlotCollection"]][["collection"]][["pairsPlotCollection_x2-y2"]][["collection"]][["pairsPlotCollection_x2-y2_scatterPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-2_figure-3_scatterplot")

  plotName <- results[["results"]][["pairsPlotCollection"]][["collection"]][["pairsPlotCollection_x3-y3"]][["collection"]][["pairsPlotCollection_x3-y3_scatterPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-2_figure-4_scatterplot")

})

