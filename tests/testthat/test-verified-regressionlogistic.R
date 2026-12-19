context("Logistic Regression -- Verification project")

# Below are the unit tests for Andy Field's book

## Testing Titanice

options <- initClassicalRegressionOptions("RegressionLogistic")
options$dependent <- "Survived"
options$factors <- c("PClass", "Sex")
options$covariates <- "Age"

options$modelTerms <- list(
  list(components= NULL, name="model0", title = "Model 0"),
  list(components=c("Age", "PClass", "Sex"), name="model1", title = "Model 1")
)

options$method <- "enter"
options$coefficientEstimate <- TRUE
options$oddsRatio <- FALSE
options$coefficientCiAsOddsRatio <- FALSE

results <- jaspTools::runAnalysis("RegressionLogistic", dataset = testthat::test_path("LogReg.csv"), options)

# https://jasp-stats.github.io/jasp-verification-project/regression.html#logistic-regression
test_that("Main table results match R, SPSS, SAS and MiniTab", {
  # Main table
  resultTable <- results$results$modelSummary

  jaspTools::expect_snapshot_table(resultTable, "logistic-regression")
})

# https://jasp-stats.github.io/jasp-verification-project/regression.html#logistic-regression
test_that("Estimates table results match R, SPSS, SAS and MiniTab", {
  # Main table
  resultTable <- results$results$estimatesTable

  jaspTools::expect_snapshot_table(resultTable, "estimates-table-results-match-r-spss-sas-and-mini-tab")
})
