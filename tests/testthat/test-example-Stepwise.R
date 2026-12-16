context("Example: Stepwise")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in the module's inst/examples/ folder.

test_that("RegressionLinear (analysis 1) results match", {

  # Run the R syntax of analysis 1 of the JASP example file on the data of the file
  jaspFile <- jaspTools::examplePath("Stepwise.jasp", source = "library")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspRegression::RegressionLinear(
          data = NULL,
          version = "0.96.5",
          covariates = ~ x1 + x2 + x3 + x4,
          dependent = ~ y,
          method = "backward",
          modelTerms = list(list(components = list(types = list(), value = list()), name = "model0", title = "Model 0"), list(components = list(types = list("scale", "scale", "scale", "scale"), value = list("x1", "x2", "x3", "x4")), name = "model1", title = "Model 1")),
          optimizationPlotCustomParameterValues = list(optionKey = "variable", types = list("scale", "scale", "scale", "scale"), value = list(list(variable = "x1"), list(variable = "x2"), list(variable = "x3"), list(variable = "x4")))))

  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_anovaTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-1-anova")

  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_coeffTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-1-coeff")

  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_summaryTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-1-summary")

})

test_that("RegressionLinear (analysis 2) results match", {

  # Run the R syntax of analysis 2 of the JASP example file on the data of the file
  jaspFile <- jaspTools::examplePath("Stepwise.jasp", source = "library")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspRegression::RegressionLinear(
          data = NULL,
          version = "0.96.5",
          covariates = ~ x1 + x2 + x3 + x4,
          dependent = ~ y,
          method = "forward",
          modelTerms = list(list(components = list(types = list(), value = list()), name = "model0", title = "Model 0"), list(components = list(types = list("scale", "scale", "scale", "scale"), value = list("x1", "x2", "x3", "x4")), name = "model1", title = "Model 1")),
          optimizationPlotCustomParameterValues = list(optionKey = "variable", types = list("scale", "scale", "scale", "scale"), value = list(list(variable = "x1"), list(variable = "x2"), list(variable = "x3"), list(variable = "x4")))))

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

test_that("RegressionLinear (analysis 3) results match", {

  # Run the R syntax of analysis 3 of the JASP example file on the data of the file
  jaspFile <- jaspTools::examplePath("Stepwise.jasp", source = "library")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspRegression::RegressionLinear(
          data = NULL,
          version = "0.96.5",
          covariates = ~ x1 + x2 + x3 + x4,
          dependent = ~ y,
          method = "stepwise",
          modelTerms = list(list(components = list(types = list(), value = list()), name = "model0", title = "Model 0"), list(components = list(types = list("scale", "scale", "scale", "scale"), value = list("x1", "x2", "x3", "x4")), name = "model1", title = "Model 1")),
          optimizationPlotCustomParameterValues = list(optionKey = "variable", types = list("scale", "scale", "scale", "scale"), value = list(list(variable = "x1"), list(variable = "x2"), list(variable = "x3"), list(variable = "x4")))))

  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_anovaTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-3-anova")

  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_coeffTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-3-coeff")

  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_summaryTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-3-summary")

})

test_that("RegressionLinear (analysis 4) results match", {

  # Run the R syntax of analysis 4 of the JASP example file on the data of the file
  jaspFile <- jaspTools::examplePath("Stepwise.jasp", source = "library")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspRegression::RegressionLinear(
          data = NULL,
          version = "0.96.5",
          covariates = ~ x1 + x2 + x3 + x4,
          dependent = ~ y,
          factors = ~ gender,
          method = "backward",
          modelTerms = list(list(components = list(types = list("scale", "scale", "nominal"), value = list("x2", "x1", "gender")), name = "model0", title = "Model 0"), list(components = list(types = list("scale", "scale", "nominal", "scale", "scale", list("scale", "scale"), list("scale", "scale"), list("scale", "scale")), value = list("x2", "x1", "gender", "x3", "x4", list("x2", "x3"), list("x3", "x4"), list("x1", "x2"))), name = "model1", title = "Model 1")),
          optimizationPlotCustomParameterValues = list(optionKey = "variable", types = list("scale", "scale", "scale", "scale", "nominal"), value = list(list(variable = "x1"), list(variable = "x2"), list(variable = "x3"), list(variable = "x4"), list(variable = "gender")))))

  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_anovaTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-4-anova")

  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_coeffTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-4-coeff")

  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_summaryTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-4-summary")

})

