context("Example: Titanic")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in the module's inst/examples/ folder.

test_that("RegressionLogistic results match", {

  # Run the R syntax of analysis 1 of the JASP example file on the data of the file
  jaspFile <- jaspTools::examplePath("Titanic.jasp", source = "library")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspRegression::RegressionLogistic(
          data = NULL,
          version = "0.96.5",
          coefficientCiAsOddsRatio = FALSE,
          conditionalEstimatePlot = TRUE,
          confusionMatrix = TRUE,
          covariates = ~ Age,
          dependent = ~ Survived,
          factors = ~ PClass,
          modelTerms = list(list(components = list(types = list(), value = list()), name = "model0", title = "Model 0"), list(components = list(types = list("scale", "nominal"), value = list("Age", "PClass")), name = "model1", title = "Model 1")),
          residualCasewiseDiagnosticCooksDistanceThreshold = 0,
          sensitivity = TRUE,
          specificity = TRUE,
          squaredPearsonResidualVsFittedPlot = TRUE))

  plotName <- results[["results"]][["diagnosticPlots"]][["collection"]][["diagnosticPlots_squaredPearson"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_squared-pearson-residuals-plot")

  plotName <- results[["results"]][["estimatesPlot"]][["collection"]][["estimatesPlot_Age"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-2_age")

  plotName <- results[["results"]][["estimatesPlot"]][["collection"]][["estimatesPlot_PClass"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-3_pclass")

  snapshotTableNode <- results[["results"]][["estimatesTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "estimates")

  snapshotTableNode <- results[["results"]][["modelSummary"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "model-summary")

  snapshotTableNode <- results[["results"]][["perfDiag"]][["collection"]][["perfDiag_confusionMatrix"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "perf-diag-confusion-matrix")

  snapshotTableNode <- results[["results"]][["perfDiag"]][["collection"]][["perfDiag_performanceMetrics"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "perf-diag-performance-metrics")

})

