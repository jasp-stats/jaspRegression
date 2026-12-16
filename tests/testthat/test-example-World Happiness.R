context("Example: World Happiness")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in the module's inst/examples/ folder.

test_that("RegressionLinearBayesian results match", {

  # Run the R syntax of analysis 1 of the JASP example file on the data of the file
  jaspFile <- jaspTools::examplePath("World Happiness.jasp", source = "library")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspRegression::RegressionLinearBayesian(
          data = NULL,
          version = "0.96.5",
          formula = `Happiness Score` ~ `GDP per Capita` + Family + `Life Expectancy` + Freedom + Generosity + `Government Corruption`,
          bayesFactorType = "BF01",
          modelPrior = "betaBinomial"))

  snapshotTableNode <- results[["results"]][["basreg"]][["collection"]][["basreg_modelComparisonTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "basreg-model-comparison")

})

