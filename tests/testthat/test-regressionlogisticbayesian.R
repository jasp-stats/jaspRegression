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

test_that("Multi-level factor Bayesian logistic regression yields finite posterior probabilities and MPM", {
  set.seed(42)
  n <- 120
  f <- factor(sample(c("A", "B", "C", "D"), n, replace = TRUE))
  x <- rnorm(n)
  eta <- -0.5 + ifelse(f == "B", 1.2, ifelse(f == "C", -1.0, ifelse(f == "D", 1.8, 0))) + 0.8 * x
  df <- data.frame(y = factor(rbinom(n, 1, plogis(eta))), f = f, x = x)

  # Factor + covariate (force.heredity.bas() path)
  opts <- options
  opts$dependent <- "y"
  opts$factors <- "f"
  opts$covariates <- "x"
  opts$modelTerms <- list(
    list(components = "f", isNuisance = FALSE),
    list(components = "x", isNuisance = FALSE)
  )
  opts$summaryType <- "median"
  opts$posteriorSummaryPlot <- FALSE
  set.seed(1)
  res <- jaspTools::runAnalysis("RegressionLogisticBayesian", df, opts)
  expect_equal(res[["status"]], "complete")

  mc <- res[["results"]][["bayesianLogisticReg"]][["collection"]][["bayesianLogisticReg_modelComparisonTable"]][["data"]]
  postProbs <- vapply(mc, `[[`, numeric(1), "postProbModel")
  expect_true(all(is.finite(postProbs)))
  expect_equal(sum(postProbs), 1, tolerance = 1e-6)

  ps <- res[["results"]][["bayesianLogisticReg"]][["collection"]][["bayesianLogisticReg_postSumContainer"]][["collection"]][["bayesianLogisticReg_postSumContainer_postSumTable"]][["data"]]
  coefNames <- vapply(ps, `[[`, character(1), "coefficient")
  pIncl <- vapply(ps, `[[`, numeric(1), "pIncl")
  expect_true(length(coefNames) > 1L)
  expect_true(all(is.finite(pIncl)))

  # Compare against MCMC sampling across the models visited by MCMC (MCMC may omit near-zero-mass models)
  optsMcmc <- opts
  optsMcmc$samplingMethod <- "mcmc"
  set.seed(1)
  resMcmc <- jaspTools::runAnalysis("RegressionLogisticBayesian", df, optsMcmc)
  mcMcmc <- resMcmc[["results"]][["bayesianLogisticReg"]][["collection"]][["bayesianLogisticReg_modelComparisonTable"]][["data"]]
  basByModel <- setNames(postProbs, vapply(mc, `[[`, character(1), "Models"))
  mcmcByModel <- setNames(vapply(mcMcmc, `[[`, numeric(1), "postProbModel"),
                          vapply(mcMcmc, `[[`, character(1), "Models"))
  sharedModels <- names(mcmcByModel)
  expect_true(length(sharedModels) >= 2L)
  expect_equal(basByModel[sharedModels] / sum(basByModel[sharedModels]),
               mcmcByModel[sharedModels] / sum(mcmcByModel[sharedModels]),
               tolerance = 1e-6)

  # Single multi-level factor (force.heredity.bas() skipped because nPreds == 1)
  optsSingle <- opts
  optsSingle$covariates <- character(0)
  optsSingle$modelTerms <- list(list(components = "f", isNuisance = FALSE))
  set.seed(1)
  resSingle <- jaspTools::runAnalysis("RegressionLogisticBayesian", df, optsSingle)
  expect_equal(resSingle[["status"]], "complete")
  mcSingle <- resSingle[["results"]][["bayesianLogisticReg"]][["collection"]][["bayesianLogisticReg_modelComparisonTable"]][["data"]]
  postProbsSingle <- vapply(mcSingle, `[[`, numeric(1), "postProbModel")
  expect_true(all(is.finite(postProbsSingle)))
  expect_equal(sum(postProbsSingle), 1, tolerance = 1e-6)

  # Factor * covariate interaction
  optsInt <- opts
  optsInt$modelTerms <- list(
    list(components = "f", isNuisance = FALSE),
    list(components = "x", isNuisance = FALSE),
    list(components = c("f", "x"), isNuisance = FALSE)
  )
  set.seed(1)
  resInt <- jaspTools::runAnalysis("RegressionLogisticBayesian", df, optsInt)
  expect_equal(resInt[["status"]], "complete")
  mcInt <- resInt[["results"]][["bayesianLogisticReg"]][["collection"]][["bayesianLogisticReg_modelComparisonTable"]][["data"]]
  postProbsInt <- vapply(mcInt, `[[`, numeric(1), "postProbModel")
  expect_true(all(is.finite(postProbsInt)))
  expect_equal(sum(postProbsInt), 1, tolerance = 1e-6)
})
