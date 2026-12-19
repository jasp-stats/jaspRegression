context("Example: The Biggest Liar")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in the module's inst/examples/ folder.

test_that("Correlation (analysis 2) results match", {

  # Run the R syntax of analysis 2 of the JASP example file on the data of the file
  jaspFile <- jaspTools::examplePath("The Biggest Liar.jasp", source = "library")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspRegression::Correlation(
          data = NULL,
          version = "0.96.5",
          kendallsTauB = TRUE,
          pairwiseDisplay = FALSE,
          pearson = FALSE,
          scatterPlot = TRUE,
          spearman = TRUE,
          variables = ~ Position + Creativity))

  plotName <- results[["results"]][["corrPlot"]][["collection"]][["corrPlot_Position_Creativity"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-2_figure-1_position-vs-creativity")

  snapshotTableNode <- results[["results"]][["mainTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-main")

})

