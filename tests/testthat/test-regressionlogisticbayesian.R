context("Bayesian Logistic Regression")

# Currently does not implement anything
#options <- jaspTools::analysisOptions("~/Downloads/santas_log.jasp")

#jaspTools::runAnalysis("RegressionLogisticBayesian", "tests/testthat/santas_log.csv", options, makeTests = TRUE)

## Get some typed example data
santas_log <- read.csv(testthat::test_path("santas_log.csv"))
santas_log$treat <- as.factor(santas_log$treat)

options <- jaspTools::analysisOptions("RegressionLogisticBayesian")
options$covariates <- "quantity"
options$dependent <- "delivered"
options$factors <- "treat"
options$modelPrior <- "betaBinomial"
options$modelTerms <- list(list(components = "treat", isNuisance = FALSE), list(components = "quantity",
                                                                                isNuisance = FALSE))
options$posteriorSummaryPlot <- TRUE
options$posteriorSummaryTable <- TRUE
options$priorRegressionCoefficients <- "cch"
options$residualsSavedToData <- FALSE
options$residualSdsSavedToData <- FALSE
options$residualSdsSavedToDataColumn <- ""
options$residualsSavedToDataColumn <- ""
set.seed(1)
results <- jaspTools::runAnalysis("RegressionLogisticBayesian", santas_log, options)

test_that("Logistic g-prior runs with either g setting", {
  gOptions <- options
  gOptions$priorRegressionCoefficients <- "gPrior"
  gOptions$posteriorSummaryPlot <- FALSE
  gOptions$posteriorSummaryTable <- FALSE

  for (gType in c("n", "userDefined")) {
    gOptions$gPriorType <- gType
    gOptions$gPriorAlpha <- 3
    gResults <- jaspTools::runAnalysis("RegressionLogisticBayesian", santas_log, gOptions)
    expect_equal(gResults[["status"]], "complete")
  }
})

test_that("Logistic median-model summary runs after MCMC sampling", {
  medianOptions <- options
  medianOptions$samplingMethod <- "mcmc"
  medianOptions$summaryType <- "median"
  medianOptions$posteriorSummaryPlot <- FALSE
  medianResults <- jaspTools::runAnalysis("RegressionLogisticBayesian", santas_log, medianOptions)
  expect_equal(medianResults[["status"]], "complete")
})

test_that("Model Comparison - delivered table results match", {
  table <- results[["results"]][["bayesianLogisticReg"]][["collection"]][["bayesianLogisticReg_modelComparisonTable"]]
  jaspTools::expect_snapshot_table(table, "model-comparison-delivered")
})

test_that("Posterior Coefficients with 95% Credible Interval plot matches", {
  plotName <- results[["results"]][["bayesianLogisticReg"]][["collection"]][["bayesianLogisticReg_postSumContainer"]][["collection"]][["bayesianLogisticReg_postSumContainer_postSumPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "posterior-coefficients-with-95-credible-interval")
})

test_that("Posterior Summaries of Coefficients table results match", {
  table <- results[["results"]][["bayesianLogisticReg"]][["collection"]][["bayesianLogisticReg_postSumContainer"]][["collection"]][["bayesianLogisticReg_postSumContainer_postSumTable"]]
  jaspTools::expect_snapshot_table(table, "posterior-summaries-of-coefficients")
})
