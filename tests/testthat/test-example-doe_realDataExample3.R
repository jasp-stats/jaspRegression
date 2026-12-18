context("Example: doe_realDataExample3")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in the module's inst/examples/ folder.

test_that("RegressionLinear results match", {

  # Run the R syntax of analysis 1 of the JASP example file on the data of the file
  jaspFile <- jaspTools::examplePath("doe_realDataExample3.jasp", source = "library")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspRegression::RegressionLinear(
          data = NULL,
          version = "0.96.5",
          covariates = ~ Speed + Pressure,
          dependent = ~ Syruploss,
          factors = ~ Nozzle,
          modelTerms = list(list(components = list(types = list(), value = list()), name = "model0", title = "Model 0"), list(components = list(types = list("scale", "scale", "nominal", list("scale", "scale"), list("scale", "nominal"), list("scale", "nominal")), value = list("Speed", "Pressure", "Nozzle", list("Speed", "Pressure"), list("Speed", "Nozzle"), list("Pressure", "Nozzle"))), name = "model1", title = "Model 1")),
          optimizationPlot = TRUE,
          optimizationPlotCustomParameterValues = list(optionKey = "variable", types = list("scale", "scale", "nominal"), value = list(list(value = 40, variable = "Speed"), list(value = 1, variable = "Pressure"), list(value = 1, variable = "Nozzle"))),
          optimizationPlotCustomParameters = TRUE,
          optimizationSolutionTable = TRUE,
          quadraticTerms = TRUE,
          responseOptimizerGoal = "minimize",
          responseOptimizerManualBounds = TRUE,
          responseOptimizerManualTarget = TRUE))

  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_anovaTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "anova")

  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_coeffTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "coeff")

  plotName <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_responseOptimizer"]][["collection"]][["modelContainer_responseOptimizer_optimizationPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_optimization-plot")

  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_responseOptimizer"]][["collection"]][["modelContainer_responseOptimizer_optimizationPlotTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "response-optimizer-optimization-plot")

  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_responseOptimizer"]][["collection"]][["modelContainer_responseOptimizer_settingsTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "response-optimizer-settings")

  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_responseOptimizer"]][["collection"]][["modelContainer_responseOptimizer_solutionTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "response-optimizer-solution")

  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_summaryTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "summary")

})

