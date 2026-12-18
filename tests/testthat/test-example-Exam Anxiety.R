context("Example: Exam Anxiety")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in the module's inst/examples/ folder.

test_that("Correlation (analysis 1) results match", {

  # Run the R syntax of analysis 1 of the JASP example file on the data of the file
  jaspFile <- jaspTools::examplePath("Exam Anxiety.jasp", source = "library")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspRegression::Correlation(
          data = NULL,
          version = "0.96.5",
          ci = TRUE,
          scatterPlot = TRUE,
          scatterPlotDensity = TRUE,
          scatterPlotStatistic = TRUE,
          variables = ~ Revise + Exam + Anxiety))

  plotName <- results[["results"]][["corrPlot"]][["collection"]][["corrPlot_Exam_Anxiety"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_exam-vs-anxiety")

  plotName <- results[["results"]][["corrPlot"]][["collection"]][["corrPlot_Revise_Anxiety"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-2_revise-vs-anxiety")

  plotName <- results[["results"]][["corrPlot"]][["collection"]][["corrPlot_Revise_Exam"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-3_revise-vs-exam")

  snapshotTableNode <- results[["results"]][["mainTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-1-main")

})

test_that("RegressionLinear (analysis 2) results match", {

  # Run the R syntax of analysis 2 of the JASP example file on the data of the file
  jaspFile <- jaspTools::examplePath("Exam Anxiety.jasp", source = "library")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspRegression::RegressionLinear(
          data = NULL,
          version = "0.96.5",
          covarianceRatio = TRUE,
          covariates = ~ Revise + Exam,
          dependent = ~ Anxiety,
          dfbetas = TRUE,
          dffits = TRUE,
          equationTable = TRUE,
          factors = ~ Gender,
          leverage = TRUE,
          mahalanobis = TRUE,
          modelTerms = list(list(components = list(types = list(), value = list()), name = "model0", title = "Model 0"), list(components = list(types = list("scale", "scale", "nominal"), value = list("Revise", "Exam", "Gender")), name = "model1", title = "Model 1")),
          optimizationPlotCustomParameterValues = list(optionKey = "variable", types = list("scale", "scale", "nominal"), value = list(list(variable = "Revise"), list(variable = "Exam"), list(variable = "Gender"))),
          qqPlotCi = TRUE,
          residualCasewiseDiagnostic = TRUE,
          residualCasewiseDiagnosticZThreshold = 1.5,
          residualStatistic = TRUE))

  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_anovaTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-anova")

  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_coeffTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-coeff")

  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_equationTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-equation")

  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_influenceTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-influence")

  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_residualsTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-residuals")

  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_summaryTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-summary")

})

