context("Example: College Success")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in the module's inst/examples/ folder.

test_that("Correlation (analysis 2) results match", {

  # Run the R syntax of analysis 2 of the JASP example file on the data of the file
  jaspFile <- jaspTools::examplePath("College Success.jasp", source = "library")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspRegression::Correlation(
          data = NULL,
          version = "0.96.5",
          pairwiseDisplay = FALSE,
          scatterPlot = TRUE,
          scatterPlotDensity = TRUE,
          scatterPlotStatistic = TRUE,
          spearman = TRUE,
          variables = ~ gpa + hsm + hss + hse + satm + satv))

  plotName <- results[["results"]][["corrPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-2_figure-1_correlation-plot")

  snapshotTableNode <- results[["results"]][["mainTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-main")

})

test_that("RegressionLinear (analysis 3) results match", {

  # Run the R syntax of analysis 3 of the JASP example file on the data of the file
  jaspFile <- jaspTools::examplePath("College Success.jasp", source = "library")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspRegression::RegressionLinear(
          data = NULL,
          version = "0.96.5",
          collinearityDiagnostic = TRUE,
          covariates = ~ hsm + hss + hse,
          dependent = ~ gpa,
          modelTerms = list(list(components = list(types = list(), value = list()), name = "model0", title = "Model 0"), list(components = list(types = list("scale", "scale", "scale"), value = list("hsm", "hss", "hse")), name = "model1", title = "Model 1")),
          optimizationPlotCustomParameterValues = list(optionKey = "variable", types = list("scale", "scale", "scale"), value = list(list(variable = "hsm"), list(variable = "hss"), list(variable = "hse"))),
          rSquaredChange = FALSE,
          residualCasewiseDiagnosticCooksDistanceThreshold = 0,
          residualCasewiseDiagnosticZThreshold = 2,
          residualHistogramPlot = TRUE,
          residualHistogramStandardizedPlot = FALSE,
          residualQqPlot = TRUE,
          residualVsCovariatePlot = TRUE,
          residualVsFittedPlot = TRUE))

  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_anovaTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-3-anova")

  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_coeffTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-3-coeff")

  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_collinearityTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-3-collinearity")

  plotName <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_residualsQQPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-3_figure-1_q-q-plot-standardized-residuals")

  plotName <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_residualsVsCovContainer"]][["collection"]][["modelContainer_residualsVsCovContainer_hse"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-3_figure-2_residuals-vs-hse")

  plotName <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_residualsVsCovContainer"]][["collection"]][["modelContainer_residualsVsCovContainer_hsm"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-3_figure-3_residuals-vs-hsm")

  plotName <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_residualsVsCovContainer"]][["collection"]][["modelContainer_residualsVsCovContainer_hss"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-3_figure-4_residuals-vs-hss")

  plotName <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_residualsVsHistPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-3_figure-5_residuals-histogram")

  plotName <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_residualsVsPredPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-3_figure-6_residuals-vs-predicted")

  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_summaryTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-3-summary")

})

test_that("RegressionLinear (analysis 4) results match", {

  # Run the R syntax of analysis 4 of the JASP example file on the data of the file
  jaspFile <- jaspTools::examplePath("College Success.jasp", source = "library")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspRegression::RegressionLinear(
          data = NULL,
          version = "0.96.5",
          collinearityDiagnostic = TRUE,
          covariates = ~ hsm + hss + hse + satm + satv,
          dependent = ~ gpa,
          modelTerms = list(list(components = list(types = list("scale", "scale", "scale"), value = list("hsm", "hss", "hse")), name = "model0", title = "Model 0"), list(components = list(types = list("scale", "scale", "scale", "scale", "scale"), value = list("hsm", "hss", "hse", "satm", "satv")), name = "model1", title = "Model 1")),
          optimizationPlotCustomParameterValues = list(optionKey = "variable", types = list("scale", "scale", "scale", "scale", "scale"), value = list(list(variable = "hsm"), list(variable = "hss"), list(variable = "hse"), list(variable = "satm"), list(variable = "satv"))),
          residualCasewiseDiagnosticCooksDistanceThreshold = 0,
          residualHistogramPlot = TRUE,
          residualHistogramStandardizedPlot = FALSE,
          residualQqPlot = TRUE,
          residualVsCovariatePlot = TRUE,
          residualVsFittedPlot = TRUE))

  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_anovaTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-4-anova")

  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_coeffTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-4-coeff")

  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_collinearityTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-4-collinearity")

  plotName <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_residualsQQPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-4_figure-1_q-q-plot-standardized-residuals")

  plotName <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_residualsVsCovContainer"]][["collection"]][["modelContainer_residualsVsCovContainer_hse"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-4_figure-2_residuals-vs-hse")

  plotName <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_residualsVsCovContainer"]][["collection"]][["modelContainer_residualsVsCovContainer_hsm"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-4_figure-3_residuals-vs-hsm")

  plotName <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_residualsVsCovContainer"]][["collection"]][["modelContainer_residualsVsCovContainer_hss"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-4_figure-4_residuals-vs-hss")

  plotName <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_residualsVsCovContainer"]][["collection"]][["modelContainer_residualsVsCovContainer_satm"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-4_figure-5_residuals-vs-satm")

  plotName <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_residualsVsCovContainer"]][["collection"]][["modelContainer_residualsVsCovContainer_satv"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-4_figure-6_residuals-vs-satv")

  plotName <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_residualsVsHistPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-4_figure-7_residuals-histogram")

  plotName <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_residualsVsPredPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-4_figure-8_residuals-vs-predicted")

  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_summaryTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-4-summary")

})

