context("Example: Anscombe's Quartet")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in the module's inst/examples/ folder.

test_that("CorrelationBayesian (analysis 2) results match", {

  # Run the R syntax of analysis 2 of the JASP example file on the data of the file
  jaspFile <- testthat::test_path("..", "..", "inst", "examples", "Anscombe's Quartet.jasp")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspRegression::CorrelationBayesian(
          data = NULL,
          version = "0.96.5",
          bfSequentialPlotAdditionalInfo = FALSE,
          plotHeight = 240,
          plotWidth = 320,
          variablePairs = list(c("x1", "y1"), c("x2", "y2"), c("x3", "y3"), c("x4", "y4")),
          variables = ~ x1 + y1 + x2 + y2 + x3 + y3 + x4 + y4))

  table <- results[["results"]][["corBayesTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(22.9025954467743, 0.81642051634484, "-", "x1", "y1", 0, "<unicode>",
     1, "-", "x1", "x2", 22.8268218261782, 0.816236506000243, "-",
     "x1", "y2", 0, "<unicode>", 1, "-", "x1", "x3", 22.8474743277184,
     0.816286739489598, "-", "x1", "y3", 1.10897422744007, -0.5,
     "-", "x1", "x4", 0.550218711747279, -0.314046706495578, "-",
     "x1", "y4", 22.9025954467743, 0.81642051634484, "-", "y1", "x2",
     8.39214034888378, 0.75000539695839, "-", "y1", "y2", 22.9025954467743,
     0.81642051634484, "-", "y1", "x3", 0.954000136982356, 0.468716678659489,
     "-", "y1", "y3", 1.29430253602401, -0.529092736006063, "-",
     "y1", "x4", 1.05054324267784, -0.489116223765691, "-", "y1",
     "y4", 22.8268218261782, 0.816236506000243, "-", "x2", "y2",
     0, "<unicode>", 1, "-", "x2", "x3", 22.8474743277184, 0.816286739489598,
     "-", "x2", "y3", 1.10897422744007, -0.5, "-", "x2", "x4", 0.550218711747279,
     -0.314046706495578, "-", "x2", "y4", 22.8268218261782, 0.816236506000243,
     "-", "y2", "x3", 1.85877620560015, 0.587919327108177, "-", "y2",
     "y3", 5.7685419681688, -0.718436531917668, "-", "y2", "x4",
     0.996432353578992, -0.478094850884099, "-", "y2", "y4", 22.8474743277184,
     0.816286739489598, "-", "x3", "y3", 1.10897422744007, -0.5,
     "-", "x3", "x4", 0.550218711747279, -0.314046706495578, "-",
     "x3", "y4", 0.599972671595903, -0.344661000974233, "-", "y3",
     "x4", 0.405839969048705, -0.155471787096919, "-", "y3", "y4",
     22.9442956848711, 0.816521436888503, "-", "x4", "y4"))

  plotName <- results[["results"]][["pairsPlotCollection"]][["collection"]][["pairsPlotCollection_x4-y4"]][["collection"]][["pairsPlotCollection_x4-y4_scatterPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-2_figure-1_scatterplot")

  plotName <- results[["results"]][["pairsPlotCollection"]][["collection"]][["pairsPlotCollection_y1-x1"]][["collection"]][["pairsPlotCollection_y1-x1_scatterPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-2_figure-2_scatterplot")

  plotName <- results[["results"]][["pairsPlotCollection"]][["collection"]][["pairsPlotCollection_y2-x2"]][["collection"]][["pairsPlotCollection_y2-x2_scatterPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-2_figure-3_scatterplot")

  plotName <- results[["results"]][["pairsPlotCollection"]][["collection"]][["pairsPlotCollection_y3-x3"]][["collection"]][["pairsPlotCollection_y3-x3_scatterPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-2_figure-4_scatterplot")

})

