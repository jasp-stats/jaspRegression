context("Example: Physical Activity and BMI")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in the module's inst/examples/ folder.

test_that("RegressionLinear (analysis 2) results match", {

  # Run the R syntax of analysis 2 of the JASP example file on the data of the file
  jaspFile <- jaspTools::examplePath("Physical Activity and BMI.jasp", source = "library")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspRegression::RegressionLinear(
          data = NULL,
          version = "0.96.5",
          coefficientCi = TRUE,
          covariates = ~ PA,
          dependent = ~ BMI,
          modelTerms = list(list(components = list(types = list(), value = list()), name = "model0", title = "Model 0"), list(components = list(types = "scale", value = list("PA")), name = "model1", title = "Model 1")),
          optimizationPlotCustomParameterValues = list(optionKey = "variable", types = "scale", value = list(list(variable = "PA"))),
          rSquaredChange = FALSE,
          residualCasewiseDiagnosticCooksDistanceThreshold = 0,
          residualCasewiseDiagnosticType = "allCases",
          residualHistogramStandardizedPlot = FALSE))

  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_anovaTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-anova")

  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_coeffTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-coeff")

  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_summaryTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-summary")

})

