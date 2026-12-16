context("Example: Auction")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in the module's inst/examples/ folder.

test_that("RegressionLinearBayesian (analysis 2) results match", {

  # Run the R syntax of analysis 2 of the JASP example file on the data of the file
  jaspFile <- jaspTools::examplePath("Auction.jasp", source = "library")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspRegression::RegressionLinearBayesian(
          data = NULL,
          version = "0.96.5",
          formula = Price ~ Age + Bidders,
          bayesFactorType = "BF01",
          modelPrior = "betaBinomial",
          modelsShown = "unlimited",
          posteriorSummaryPlot = TRUE,
          posteriorSummaryPlotWithoutIntercept = TRUE,
          posteriorSummaryTable = TRUE,
          summaryType = "best"))

  snapshotTableNode <- results[["results"]][["basreg"]][["collection"]][["basreg_modelComparisonTable"]]
  table <- snapshotTableNode[["data"]]
  # The best model's Bayes factor against its complement differed by 2.1e-8 relative on macOS.
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-basreg-model-comparison",
                                  columns = list(BFM = list(rtol = 2.5e-8)))

  plotName <- results[["results"]][["basreg"]][["collection"]][["basreg_postSumContainer"]][["collection"]][["basreg_postSumContainer_postSumPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-2_figure-1_posterior-coefficients-with-95-credible-interval")

  snapshotTableNode <- results[["results"]][["basreg"]][["collection"]][["basreg_postSumContainer"]][["collection"]][["basreg_postSumContainer_postSumTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-basreg-post-sum")

})

