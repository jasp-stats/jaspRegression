context("Correlation -- Verification project")

# https://jasp-stats.github.io/jasp-verification-project/regression.html#correlation
test_that("Correlation Table results match R, SPSS, SAS and MiniTab", {
  options <- jaspTools::analysisOptions("Correlation")
  options$variables <- c("X", "Y")
  options$pearson <- TRUE
  options$kendallsTauB <- TRUE
  options$spearman <- TRUE
  options$ci <- TRUE
  options$significanceFlagged <- FALSE
  options$pairwiseDisplay <- FALSE

  results <- jaspTools::runAnalysis("Correlation", "Correlation.csv", options)

  # Main table
  resultTable <- results$results$mainTable

  jaspTools::expect_snapshot_table(resultTable, "correlation-table-results-match-r-spss-sas-and-mini-tab")
})
