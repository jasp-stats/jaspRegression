context("Linear Regression -- Verification project")

# Some of the sample files used in this file below are distributed under the following license restrictions:
# This data set comes from Field, A. P. (2017). {Discovering Statistics Using IBM SPSS Statistics} (5th ed.). London: Sage. The data set was constructed by Andy Field who therefore owns the copyright. Andy Field generously agreed that we can include the data set in the JASP data library. This data set is also publicly available on the website that accompanies Andy Field`s book, {https://edge.sagepub.com/field5e}. Without Andy Field`s explicit consent, this data set may not be distributed for commercial purposes, this data set may not be edited, and this data set may not be presented without acknowledging its source (i.e., the terms of a CC BY-NC-ND license see https://creativecommons.org/licenses/by-nc-nd/3.0/).

# does not test
# - stepwise methods (currently gives an error if I set p entry too high)
# - plots handle errors

## Testing linear regression standard

options <- jaspTools::analysisOptions("RegressionLinear")
options$dependent <- "Y"
options$covariates <- "MeanCenteredX"

options$modelTerms <- list(
  list(components=NULL,  name="model0", title = "Model 0"),
  list(components=list("MeanCenteredX"),  name="model1", title = "Model 1")
)
options$descriptives <- TRUE
options$residualDurbinWatson <- FALSE
options$residualCasewiseDiagnostic <- FALSE
options$residualsSavedToData <- FALSE
options$residualsSavedToDataColumn <- FALSE
options$residualStatistic <- FALSE
options$rSquaredChange <- FALSE

results <- jaspTools::runAnalysis("RegressionLinear", test_path("Regression.csv"), options)

# https://jasp-stats.github.io/jasp-verification-project/regression.html#linear-regression
test_that("Main table results match R, SPSS, SAS and MiniTab", {
  # Main table
  resultTable <- results$results$modelContainer$collection$modelContainer_summaryTable

  jaspTools::expect_snapshot_table(resultTable, "linear-regression")
})

# https://jasp-stats.github.io/jasp-verification-project/regression.html#linear-regression
test_that("ANOVA table results match R, SPSS, SAS and MiniTab", {
  # ANOVA table
  resultTable <- results$results$modelContainer$collection$modelContainer_anovaTable

  jaspTools::expect_snapshot_table(resultTable, "anova-table-results-match-r-spss-sas-and-mini-tab")
})

# https://jasp-stats.github.io/jasp-verification-project/regression.html#linear-regression
test_that("Coefficient table results match R, SPSS, SAS and MiniTab", {
  # Coefficient table
  resultTable <- results$results$modelContainer$collection$modelContainer_coeffTable

  jaspTools::expect_snapshot_table(resultTable, "coefficient-table-results-match-r-spss-sas-and-mini-tab")
})

# https://jasp-stats.github.io/jasp-verification-project/regression.html#linear-regression
test_that("Descriptive table results match R, SPSS, SAS and MiniTab", {
  # Descriptives table
  resultTable <- results$results$modelContainer$collection$modelContainer_descriptivesTable

  jaspTools::expect_snapshot_table(resultTable, "descriptive-table-results-match-r-spss-sas-and-mini-tab")
})
