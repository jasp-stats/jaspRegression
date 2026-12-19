context("Linear Regression")

# Some of the sample files used in this file below are distributed under the following license restrictions:
# This data set comes from Field, A. P. (2017). {Discovering Statistics Using IBM SPSS Statistics} (5th ed.). London: Sage. The data set was constructed by Andy Field who therefore owns the copyright. Andy Field generously agreed that we can include the data set in the JASP data library. This data set is also publicly available on the website that accompanies Andy Field`s book, {https://edge.sagepub.com/field5e}. Without Andy Field`s explicit consent, this data set may not be distributed for commercial purposes, this data set may not be edited, and this data set may not be presented without acknowledging its source (i.e., the terms of a CC BY-NC-ND license see https://creativecommons.org/licenses/by-nc-nd/3.0/).

# does not test
# - stepwise methods (currently gives an error if I set p entry too high)
# - plots handle errors

## Load some typed test data:
testData <- readRDS(testthat::test_path("testData.rds"))

initOptsLinReg <- function() {
  options <-  jaspTools::analysisOptions("RegressionLinear")

  options$dependent <- "contNormal"
  options$covariates <- "contGamma"
  options$modelTerms <- list(
    list(components= NULL, name = "model0", title = "Model 0"),
    list(components= "contGamma", name = "model1", title = "Model 1")
  )

  options$rSquaredChange <- TRUE
  options$fChange <- TRUE
  options$residualDurbinWatson <- FALSE
  options$residualCasewiseDiagnostic <- FALSE
  options$residualsSavedToData <- FALSE
  options$residualsSavedToDataColumn <- FALSE
  options$residualStatistic <- FALSE

  return(options)
}

test_that("Main table results match", {
  options <- initOptsLinReg()

  options$weights <- "facFifty"
  options$residualDurbinWatson <- TRUE

  results <- jaspTools::runAnalysis("RegressionLinear", "test.csv", options)
  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_summaryTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "linear-regression")
})

test_that("Coefficients table results match", {
  options <- initOptsLinReg()

  options$coefficientEstimate <- TRUE
  options$coefficientCi <- TRUE
  options$coefficientCiLevel <- 0.9
  options$collinearityDiagnostic <- TRUE
  options$collinearityStatistic <- TRUE
  options$vovkSellke <- TRUE

  results <- jaspTools::runAnalysis("RegressionLinear", "test.csv", options)
  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_coeffTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "coefficients")
})

test_that("ANOVA table results match", {
  options <- initOptsLinReg()

  options$dependent <- "debCollin1"
  options$modelFit <- TRUE
  options$vovkSellke <- TRUE

  results <- jaspTools::runAnalysis("RegressionLinear", "test.csv", options)
  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_anovaTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "anova")
})

test_that("Coefficients Covariance table results match", {
  options <- initOptsLinReg()
  options$covariates <- c("contGamma", "contcor1")
  options$modelTerms <- list(
    list(components=list("contGamma"), name="model0", title = "Model 0"),
    list(components=list("contGamma", "contcor1"), name="model1", title = "Model 1")
  )
  options$covarianceMatrix <- TRUE
  results <- jaspTools::runAnalysis("RegressionLinear", "test.csv", options)
  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_coeffCovMatrixTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "coefficients-covariance")
})

test_that("Descriptive table results match", {
  options <- initOptsLinReg()

  options$descriptives <- TRUE

  results <- jaspTools::runAnalysis("RegressionLinear", "test.csv", options)
  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_descriptivesTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "descriptive")
})

test_that("Part and Partial Correlations table results match", {
  options <- initOptsLinReg()

  options$covariates <- c("debCollin2", "contGamma")
  options$modelTerms <- list(
    list(components=list("debCollin2"), name="model0", title = "Model 0"),
    # the models are nested: a model starts with the terms of the previous one
    list(components=list("debCollin2", "contGamma"), name="model1", title = "Model 1")
  )
  options$partAndPartialCorrelation <- TRUE

  results <- jaspTools::runAnalysis("RegressionLinear", "test.csv", options)
  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_partialCorTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "part-and-partial-correlations")
})

test_that("Collinearity Diagonistic table results match", {
  options <- initOptsLinReg()

  options$covariates <- "contcor1"
  options$modelTerms <- list(
    list(components=NULL, name="model0", title = "Model 0"),
    list(components="contcor1", name="model1", title = "Model 1")
  )
  options$collinearityDiagnostic <- TRUE
  results <- jaspTools::runAnalysis("RegressionLinear", "test.csv", options)
  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_collinearityTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "collinearity-diagonistic")
})

test_that("Residuals Statistics table results match", {
  options <- initOptsLinReg()
  options$dependent <- "contNormal"
  options$covariates <- "contcor1"
  options$modelTerms <- list(
    list(components=NULL, name="model0", title = "Model 0"),
    list(components="contcor1", name="model1", title = "Model 1")
  )
  options$residualStatistic <- TRUE
  results <- jaspTools::runAnalysis("RegressionLinear", "test.csv", options)
  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_residualsTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "residuals-statistics")
})

test_that("Casewise Diagnostics table results match", {
  options <- initOptsLinReg()
  options$dependent <- "contNormal"
  options$covariates <- "contOutlier"
  options$modelTerms <- list(
    list(components=NULL, name="model0", title = "Model 0"),
    list(components="contOutlier", name="model1", title = "Model 1")
  )
  options$residualCasewiseDiagnostic <- TRUE
  options$residualCasewiseDiagnosticType <- "outliersOutside"
  options$residualCasewiseDiagnosticZThreshold <- 3
  results <- jaspTools::runAnalysis("RegressionLinear", "test.csv", options)
  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_influenceTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "casewise-diagnostics")
})

test_that("Residuals vs. Dependent plot matches", {
  options <- initOptsLinReg()

  options$residualVsDependentPlot <- TRUE

  results <- jaspTools::runAnalysis("RegressionLinear", "test.csv", options)

  testPlot <- results[["state"]][["figures"]][[1]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "residuals-dependent")
})

test_that("Residuals vs. Covariates plot matches", {
  options <- initOptsLinReg()

  options$residualVsCovariatePlot <- TRUE

  results <- jaspTools::runAnalysis("RegressionLinear", "test.csv", options)
  testPlot <- results[["state"]][["figures"]][[1]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "residuals-covariates")
})

test_that("Residuals vs. Predicted plot matches", {
  options <- initOptsLinReg()

  options$residualVsFittedPlot <- TRUE

  results <- jaspTools::runAnalysis("RegressionLinear", "test.csv", options)
  testPlot <- results[["state"]][["figures"]][[1]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "residuals-predicted")
})

test_that("Standardized Residuals Histogram matches", {
  options <- initOptsLinReg()

  options$residualHistogramPlot <- TRUE
  options$residualHistogramStandardizedPlot <- TRUE

  results <- jaspTools::runAnalysis("RegressionLinear", "test.csv", options)
  testPlot <- results[["state"]][["figures"]][[1]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "residuals-histogram")
})

test_that("Q-Q Plot Standardized Residuals matches", {
  options <- initOptsLinReg()
  options$qqPlotCi <- TRUE
  options$residualQqPlot <- TRUE
  results <- jaspTools::runAnalysis("RegressionLinear", "test.csv", options)
  testPlot <- results[["state"]][["figures"]][[1]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "residuals-q-q")
})

test_that("Marginal effects plot matches", {
  options <- initOptsLinReg()

  options$covariates <- "contcor1"
  options$modelTerms <- list(
    list(components=NULL, name="model0", title = "Model 0"),
    list(components="contcor1", name="model1", title = "Model 1")
  )
  options$marginalPlot <- TRUE
  options$marginalPlotCi <- TRUE
  options$marginalPlotCiLevel <- 0.95
  options$marginalPlotPredictionInterval <- TRUE
  options$marginalPlotPredictionIntervalLevel <- 0.95

  results <- jaspTools::runAnalysis("RegressionLinear", "test.csv", options)
  testPlot <- results[["state"]][["figures"]][[1]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "marginal-plot")
})

test_that("Descriptives plot with categorical predictor matches", {
  options <- initOptsLinReg()

  options$factors    <- "facGender"
  options$modelTerms <- list(
    list(components = NULL,        name = "model0", title = "Model 0"),
    list(components = "facGender", name = "model1", title = "Model 1")
  )
  options$covariates <- list()
  options$descriptivePlotHorizontalAxis <- "facGender"

  results  <- jaspTools::runAnalysis("RegressionLinear", "test.csv", options)
  testPlot <- results[["state"]][["figures"]][[1]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "descriptives-categorical")
})

test_that("Descriptives plot with separate lines matches", {
  options <- initOptsLinReg()

  options$factors    <- c("facGender", "facExperim")
  options$modelTerms <- list(
    list(components = NULL,         name = "model0", title = "Model 0"),
    list(components = "facGender",  name = "model1", title = "Model 1")
  )
  options$covariates <- list()
  options$descriptivePlotHorizontalAxis <- "facGender"
  options$descriptivePlotSeparateLines  <- "facExperim"

  results  <- jaspTools::runAnalysis("RegressionLinear", "test.csv", options)
  testPlot <- results[["state"]][["figures"]][[1]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "descriptives-separate-lines")
})

test_that("Descriptives plot with continuous separate lines (binned) matches", {
  options <- initOptsLinReg()

  options$factors    <- "facGender"
  options$modelTerms <- list(
    list(components = NULL,        name = "model0", title = "Model 0"),
    list(components = "contGamma", name = "model1", title = "Model 1")
  )
  # contGamma stays a covariate so it is treated as scale and binned into groups
  options$descriptivePlotHorizontalAxis      <- "facGender"
  options$descriptivePlotSeparateLines       <- "contGamma"
  options$descriptivePlotScaleGroupingMethod <- "sd"
  options$descriptivePlotScaleGroups         <- 3

  results  <- jaspTools::runAnalysis("RegressionLinear", "test.csv", options)
  testPlot <- results[["state"]][["figures"]][[1]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "descriptives-separate-lines-continuous")
})

test_that("Descriptives plot with continuous predictor (scatter) matches", {
  options <- initOptsLinReg()

  options$descriptivePlotHorizontalAxis <- "contGamma"

  results  <- jaspTools::runAnalysis("RegressionLinear", "test.csv", options)
  testPlot <- results[["state"]][["figures"]][[1]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "descriptives-scatter")
})

test_that("Descriptives plot with continuous predictor without data points matches", {
  options <- initOptsLinReg()

  options$factors    <- "facExperim"
  options$descriptivePlotHorizontalAxis <- "contGamma"
  options$descriptivePlotSeparateLines  <- "facExperim"
  options$descriptivePlotDataPoints     <- FALSE

  results  <- jaspTools::runAnalysis("RegressionLinear", "test.csv", options)
  testPlot <- results[["state"]][["figures"]][[1]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "descriptives-scatter-no-points")
})

test_that("Descriptives plot with duplicate group labels gives an error", {
  options <- initOptsLinReg()

  options$factors    <- "facGender"
  options$descriptivePlotHorizontalAxis   <- "facGender"
  options$descriptivePlotSeparateLines    <- "contGamma"
  options$descriptivePlotScaleGroups      <- 3
  options$descriptivePlotScaleGroupLabels <- list(
    list(label = "Same", value = "1"), list(label = "Same", value = "2"), list(label = "", value = "3")
  )

  results <- jaspTools::runAnalysis("RegressionLinear", "test.csv", options)
  plotContainer <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_descriptivePlotsContainer"]]
  errorPlot     <- plotContainer[["collection"]][["modelContainer_descriptivePlotsContainer_descriptivesPlot"]]
  expect_identical(errorPlot[["error"]][["errorMessage"]], "The group labels for covariates must be unique.")
})

test_that("Analysis handles errors", {
  options <- initOptsLinReg()

  options$dependent <- "debInf"
  options$covariates <- "contGamma"
  options$modelTerms <- list(
    list(components=NULL, name="model0", title = "Model 0"),
    list(components="contGamma", name="model1", title = "Model 1")
  )
  results <- jaspTools::runAnalysis("RegressionLinear", "test.csv", options)
  expect_identical(results[["status"]], "validationError", label="Inf dependent check")

  options$dependent <- "contNormal"
  options$covariates <- "debInf"
  options$modelTerms <- list(
    list(components=NULL, name="model0", title = "Model 0"),
    list(components=list(options$covariates), name="model1", title = "Model 1")
  )
  options$modelTerms <- list(list(components="debInf", name="model0", title = "Model 0"))
  # the form does not accept a covariate with fewer than 2 numeric values (debInf has 1 apart from Inf)
  expectRejectedByForm(jaspTools::runAnalysis("RegressionLinear", "test.csv", options), "debInf")

  options$covariates <- "contGamma"
  options$weights <- "debInf"
  options$modelTerms <- list(
    list(components=NULL, name="model0", title = "Model 0"),
    list(components=list(options$covariates), name="model1", title = "Model 1")
  )
  results <- jaspTools::runAnalysis("RegressionLinear", "test.csv", options)
  expect_identical(results[["status"]], "validationError", label="Inf weights check")

  options$dependent <- "debSame"
  options$covariates <- "contGamma"
  options$weights <- ""
  options$modelTerms <- list(
    list(components=NULL, name="model0", title = "Model 0"),
    list(components=list(options$covariates), name="model1", title = "Model 1")
  )
  results <- jaspTools::runAnalysis("RegressionLinear", "test.csv", options)
  expect_identical(results[["status"]], "validationError", label="No variance dependent check")

  options$dependent <- "contNormal"
  options$covariates <- "debSame"
  options$modelTerms <- list(
    list(components=NULL, name="model0", title = "Model 0"),
    list(components=list(options$covariates), name="model1", title = "Model 1")
  )
  expectRejectedByForm(jaspTools::runAnalysis("RegressionLinear", "test.csv", options), "debSame")

  options$dependent <- "contGamma"
  options$covariates <- "contcor1"
  options$weights <- "contNormal"
  options$modelTerms <- list(
    list(components=NULL, name="model0", title = "Model 0"),
    list(components=list(options$covariates), name="model1", title = "Model 1")
  )
  results <- jaspTools::runAnalysis("RegressionLinear", "test.csv", options)
  expect_identical(results[["status"]], "validationError", label="Negative weights check")

  options$dependent <- "debNaN"
  options$covariates <- "contcor1"
  options$weights <- ""
  options$modelTerms <- list(
    list(components=NULL, name="model0", title = "Model 0"),
    list(components=list(options$covariates), name="model1", title = "Model 1")
  )
  # debNaN has no numeric value at all: the form rejects it as dependent, covariate and weights
  expectRejectedByForm(jaspTools::runAnalysis("RegressionLinear", "test.csv", options), "debNaN")

  options$dependent <- "contGamma"
  options$covariates <- "debNaN"
  options$modelTerms <- list(
    list(components=NULL, name="model0", title = "Model 0"),
    list(components=list(options$covariates), name="model1", title = "Model 1")
  )
  expectRejectedByForm(jaspTools::runAnalysis("RegressionLinear", "test.csv", options), "debNaN")

  options$dependent <- "contGamma"
  options$covariates <- "contNormal"
  options$weights <- "debNaN"
  options$modelTerms <- list(
    list(components=NULL, name="model0", title = "Model 0"),
    list(components=list(options$covariates), name="model1", title = "Model 1")
  )
  expectRejectedByForm(jaspTools::runAnalysis("RegressionLinear", "test.csv", options), "debNaN")

  options <- jaspTools::analysisOptions("RegressionLinear")
  options$dependent <- "contNormal"
  options$covariates <- c("debCollin2", "debCollin3")
  options$modelTerms <- list(
    list(components=list("debCollin2"), name="model0", title = "Model 0"),
    list(components=list("debCollin2", "debCollin3"), name="model1", title = "Model 1")
  )
  results <- jaspTools::runAnalysis("RegressionLinear", "test.csv", options)
  results$results$errorMessage
  expect_identical(results[["status"]], "validationError", label="Perfect correlation check")
})

test_that("Analysis handles categorical predictors in model summary table", {
  options <- initOptsLinReg()
  options$dependent <- "contNormal"
  options$covariates <- "contcor1"
  options$factors <- "facFive"
  options$modelTerms <- list(
    list(components = list("contcor1"), name ="model0", title = "Model 0"),
    list(components = list("contcor1", "facFive"), name="model1", title = "Model 1")
  )
  options$rSquaredChange <- TRUE
  options$fChange <- TRUE

  results <- jaspTools::runAnalysis("RegressionLinear", testData, options)

  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_summaryTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-handles-categorical-predictors-in-model-summary-table")
})

test_that("Part And Partial Correlations table results match", {
  # Part and partial correlations, including categorical predictors, verified with SPSS,
  # see pdf doc in https://github.com/jasp-stats/jasp-issues/issues/1638
  options <- initOptsLinReg()
  options$covariates <- c("education", "prestige")
  options$dependent <- "income"
  options$factors <- "occup_type"
  options$modelTerms <- list(
    list(components=list("education", "prestige", "occup_type"), name="model0", title = "Model 0")
  )
  options$partAndPartialCorrelation <- TRUE
  set.seed(1)
  results <- jaspTools::runAnalysis("RegressionLinear", testthat::test_path("Duncan.csv"), options)

  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_partialCorTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "part-and-partial-correlations-2")
})

test_that("Bootstrapping runs", {
  options <- initOptsLinReg()
  options$dependent <- "contNormal"
  options$covariates <- "contcor1"
  options$factors <- "facFive"
  options$modelTerms <- list(
    list(components=list("contcor1"), name="model0", title = "Model 0"),
    list(components=list("contcor1", "facFive"), name="model1", title = "Model 1")
  )
  options$coefficientBootstrap <- TRUE
  options$coefficientBootstrapSamples <- 100
  options$coefficientCi <- TRUE

  # jaspBase before jasp-stats/jaspBase#230 ran analyses with the legacy sample.kind "Rounding" unless this option
  # is FALSE; newer jaspBase ignores it. This way the bootstrap samples are the same with both.
  withr::local_options(jaspLegacyRngKind = FALSE)
  set.seed(1)
  results <- jaspTools::runAnalysis("RegressionLinear", testData, options)

  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_bootstrapCoeffTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "bootstrapping-runs")
})

test_that("Marginal effects plots works with interactions", {
  options <- initOptsLinReg()
  options$.meta <- list(covariates = list(shouldEncode = TRUE), dependent = list(
    shouldEncode = TRUE), factors = list(shouldEncode = TRUE),
    modelTerms = list(shouldEncode = TRUE), weights = list(shouldEncode = TRUE))
  options$covariates <- c("contGamma", "contcor1")
  options$dependent <- "contNormal"
  options$marginalPlot <- TRUE
  options$modelTerms <- list(
    list(components=NULL, name="model0", title = "Model 0"),
    list(components=list("contGamma", "contcor1", list("contGamma", "contcor1")), name="model1", title = "Model 1")
  )
  set.seed(1)
  results <- runAnalysis("RegressionLinear", "test.csv", options)

  testthat::expect_equal(results[["status"]], "complete")

  plotName <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_marginalPlotsContainer"]][["collection"]][["modelContainer_marginalPlotsContainer_contGamma"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "marginal-effect-of-contgamma-on-contnormal")

  plotName <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_marginalPlotsContainer"]][["collection"]][["modelContainer_marginalPlotsContainer_contcor1"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "marginal-effect-of-contcor1-on-contnormal")
})

# Below are the unit tests for Andy Field's book ----

# Chapter 1
test_that("Fields Book - Chapter 1 results match", {
  options <- initOptsLinReg()
  options$dependent <- "sales"
  options$covariates <- "adverts"
  options$modelTerms <- list(
    list(components=NULL, name="model0", title = "Model 0"),
    list(components=list("adverts"), name="model1", title = "Model 1")
  )
  options$fChange <- FALSE
  options$rSquaredChange <- FALSE

  results <- jaspTools::runAnalysis("RegressionLinear", dataset = testthat::test_path("Album Sales.csv"), options)
  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_summaryTable"]]
  output1 <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "fields-book-chapter-1-summary")
  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_anovaTable"]]
  output2 <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "fields-book-chapter-1-anova")
  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_coeffTable"]]
  output3 <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "fields-book-chapter-1-coeff")

  options$covariates <- c("adverts", "airplay", "attract")
  options$modelTerms <- list(
    list(components=list("adverts"), name="model0", title = "Model 0"),
    list(components=list("adverts", "airplay", "attract"), name="model1", title = "Model 1")
  )
  results <- jaspTools::runAnalysis("RegressionLinear", dataset = testthat::test_path("Album Sales.csv"), options)
  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_summaryTable"]]
  output4 <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "fields-book-chapter-1-summary-2")
  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_anovaTable"]]
  output5 <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "fields-book-chapter-1-anova-2")
  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_coeffTable"]]
  output6 <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "fields-book-chapter-1-coeff-2")
})

# Chapter 2
test_that("Fields Book - Chapter 2 results match", {
  options <- initOptsLinReg()
  options$dependent <- "sales"
  options$covariates <- c("adverts", "airplay", "attract")
  options$modelTerms <- list(
    list(components=list("adverts"), name="model0", title = "Model 0"),
    list(components=list("adverts", "airplay", "attract"), name="model1", title = "Model 1")
  )
  options$rSquaredChange <- TRUE
  options$fChange <- TRUE

  options$coefficientCi <- TRUE
  results <- jaspTools::runAnalysis("RegressionLinear", dataset = testthat::test_path("Album Sales.csv"), options)
  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_summaryTable"]]
  output4 <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "fields-book-chapter-2")
  # needs investigating
  # output6 <- results[["results"]][["regression"]][["data"]]
  # expect_equal_tables(output6,
  #                     list(0, "(Intercept)", 134.1399, 7.536575, "", 17.79853, 5.967817e-43, 119.2777, 149.0022, "TRUE",
  #                          "", "adverts", 0.09612449, 0.009632366, 0.5784877, 9.979322, 2.94198e-19, 0.07712929, 0.1151197,
  #                          1, "(Intercept)", -26.61296, 17.35, "", -1.533888, 0.1266698, -60.82961, 7.603693, "TRUE",
  #                          "", "adverts", 0.08488483, 0.006923017, 0.5108462, 12.26125, 5.054937e-26, 0.07123166, 0.09853799,
  #                          "", "airplay", 3.367425, 0.2777708, 0.5119881, 12.12303, 1.326307e-25, 2.819622, 3.915228,
  #                          "", "attract", 11.08634, 2.437849, 0.1916834, 4.547588, 9.492121e-06, 6.278552, 15.89412)
  # )
})

# Chapter 3
test_that("Fields Book - Chapter 3 results match", {
  options <- initOptsLinReg()
  options$dependent <- "sales"
  options$covariates <- c("adverts", "airplay", "attract")
  options$modelTerms <- list(
    list(components=list("adverts"), name="model0", title = "Model 0"),
    list(components=list("adverts", "airplay", "attract"), name="model1", title = "Model 1")
  )
  options$residualVsFittedPlot <- TRUE
  options$partialResidualPlot <- TRUE
  options$residualHistogramPlot <- TRUE
  options$residualHistogramStandardizedPlot <- TRUE
  options$residualQqPlot <- TRUE
  options$qqPlotCi <- FALSE
  options$residualCasewiseDiagnostic <- TRUE
  options$residualCasewiseDiagnosticType <- "outliersOutside"
  options$residualCasewiseDiagnosticZThreshold <- 2
  options$coefficientCi <- TRUE

  results <- jaspTools::runAnalysis("RegressionLinear", dataset = testthat::test_path("Album Sales.csv"), options)
  figure3 <- results[["state"]][["figures"]][[1]][["obj"]] # Residuals vs. Predicted
  jaspTools::expect_equal_plots(figure3, "field-residuals-predicted")
  figure4a <- results[["state"]][["figures"]][[4]][["obj"]] # Partial Plot Adverts
  jaspTools::expect_equal_plots(figure4a, "field-partial-adverts")
  figure4b <- results[["state"]][["figures"]][[5]][["obj"]] # Partial Plot Airplay
  jaspTools::expect_equal_plots(figure4b, "field-partial-airplay")
  figure4c <- results[["state"]][["figures"]][[6]][["obj"]] # Partial Plot Image
  jaspTools::expect_equal_plots(figure4c, "field-partial-attract")
  figure5a <- results[["state"]][["figures"]][[2]][["obj"]] # Standardized Residuals Histogram
  jaspTools::expect_equal_plots(figure5a, "field-residuals-histogram")
  figure5b <- results[["state"]][["figures"]][[3]][["obj"]] # Q-Q-Plot
  jaspTools::expect_equal_plots(figure5b, "field-qq")
  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_influenceTable"]]
  output1 <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "fields-book-chapter-3-influence")

  options <- initOptsLinReg()
  options$dependent <- "sales"
  options$covariates <- c("adverts", "airplay", "attract")
  options$modelTerms <- list(
    list(components=list("adverts"), name="model0", title = "Model 0"),
    list(components=list("adverts", "airplay", "attract"), name="model1", title = "Model 1")
  )
  options$residualCasewiseDiagnostic <- TRUE
  options$residualCasewiseDiagnosticType <- "allCases"
  options$coefficientBootstrap <- TRUE
  options$coefficientBootstrapSamples <- 1000
  set.seed(1) # For Bootstrapping Unit Tests
  options$coefficientCi <- TRUE
  results <- jaspTools::runAnalysis("RegressionLinear", dataset = testthat::test_path("Album Sales.csv"), options)
  figure10 <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_influenceTable"]][["data"]]
  figure10 <- list(figure10[[1]]$cooksD, figure10[[2]]$cooksD, figure10[[3]]$cooksD, figure10[[4]]$cooksD,
                   figure10[[5]]$cooksD, figure10[[6]]$cooksD, figure10[[7]]$cooksD, figure10[[8]]$cooksD,
                   figure10[[9]]$cooksD, figure10[[10]]$cooksD, figure10[[11]]$cooksD, figure10[[12]]$cooksD,
                   figure10[[13]]$cooksD, figure10[[14]]$cooksD, figure10[[15]]$cooksD, figure10[[16]]$cooksD,
                   figure10[[17]]$cooksD, figure10[[18]]$cooksD, figure10[[19]]$cooksD, figure10[[20]]$cooksD,
                   figure10[[21]]$cooksD, figure10[[22]]$cooksD)
  jaspTools::expect_equal_tables(figure10,
                      list(0.05870388, 0.01088943, 0.01140066, 7.166478e-05, 0.0001025423,
                           0.001377347, 0.00594368, 0.0007230228, 0.0009490373, 0.01775647,
                           0.000822629, 0.01657069, 0.0003049181, 0.0003904011, 0.004041096,
                           0.002207233, 0.0002713418, 0.0001776211, 0.0004687904, 0.008795957,
                           0.0002810147, 0.0002291055)
  )
  # needs investigating
  # output2 <- results[["results"]][["bootstrap.regression"]][["data"]]
  # expect_equal_tables(output2,
  #                     list(0, "(Intercept)", -0.08265759, 134.1399, 8.228444, 118.874, 151.0766, "TRUE",
  #                          "", "adverts", 0.0002069432, 0.09612449, 0.008855503, 0.07704638, 0.1127528,
  #                          1, "(Intercept)", 1.258855, -26.61296, 15.91686, -54.69175, 8.180507, "TRUE",
  #                          "", "adverts", -6.543211e-05, 0.08488483, 0.007137828, 0.07036585, 0.09968162,
  #                          "", "airplay", 0.0128862, 3.367425, 0.3070985, 2.732326, 3.918479,
  #                          "", "attract", -0.2110928, 11.08634, 2.234141, 6.502079, 15.13605)
  # )

  options <- initOptsLinReg()
  options$dependent <- "spai"
  options$covariates <- c("tosca", "obq")
  options$modelTerms <- list(
    list(components="tosca", name="model0", title = "Model 0"),
    list(components="obq", name="model0", title = "Model 0")
  )
  options$modelTerms <- list(
    list(components=NULL, name="model0", title = "Model 0"),
    list(components=list("tosca", "obq"), name="model1", title = "Model 1")
  )
  options$residualVsFittedPlot <- TRUE
  options$partialResidualPlot <- TRUE
  options$residualQqPlot <- TRUE
  set.seed(1)
  results <- jaspTools::runAnalysis("RegressionLinear", dataset = testthat::test_path("SocialAnxietyRegression.csv"), options)
  figure11a <- results[["state"]][["figures"]][[1]][["obj"]] # Residuals vs. Predicted
  jaspTools::expect_equal_plots(figure11a, "socialAnxiety-residuals-vs.-predicted") # This command needs to be updated
  figure11b <- results[["state"]][["figures"]][[3]][["obj"]] # Partial Plot tosca
  jaspTools::expect_equal_plots(figure11b, "socialAnxiety-partialplot-tosca") # This command needs to be updated
  figure11c <- results[["state"]][["figures"]][[4]][["obj"]] # Partial Plot obq
  jaspTools::expect_equal_plots(figure11c, "socialAnxiety-partialplot-obq") # This command needs to be updated
  figure11d <- results[["state"]][["figures"]][[2]][["obj"]] # Q-Q-Plot
  jaspTools::expect_equal_plots(figure11d, "socialAnxiety-QQ-plot") # This command needs to be updated
})


# Chapter 4
test_that("Fields Book - Chapter 4 results match", {
  options <- initOptsLinReg()
  options$dependent <- "Happiness"
  options$covariates <- c("dummy1", "dummy2")
  options$modelTerms <- list(
    list(components=NULL, name="model0", title = "Model 0"),
    list(components=list("dummy1", "dummy2"), name="model1", title = "Model 1")
  )
  options$coefficientCi <- TRUE
  results <- jaspTools::runAnalysis("RegressionLinear", dataset = testthat::test_path("Puppies Dummy.csv"), options)
  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_anovaTable"]]
  output1a <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "fields-book-chapter-4")
  # needs investigating
  # output1b <- results[["results"]][["regression"]][["data"]]
  # expect_equal_tables(output1b,
  #                     list(1, "(Intercept)", 2.2, 0.6271629, "", 3.50786, 0.00431889, 0.8335294, 3.566471, "TRUE",
  #                          "", "dummy1", 2.8, 0.8869423, 0.7730207, 3.156913, 0.008268103, 0.8675187, 4.732481,
  #                          "", "dummy2", 1, 0.8869423, 0.2760788, 1.127469, 0.2815839, -0.9324813, 2.932481)
  # )
})


# Chapter 5
test_that("Fields Book - Chapter 5 results match", {
  options <- initOptsLinReg()
  options$dependent <- "Happiness"
  options$covariates <- c("Dummy1", "Dummy2")
  options$modelTerms <- list(
    list(components=NULL, name="model0", title = "Model 0"),
    list(components=list("Dummy1", "Dummy2"), name="model1", title = "Model 1")
  )
  options$coefficientCi <- TRUE
  results <- jaspTools::runAnalysis("RegressionLinear", dataset = testthat::test_path("Puppies Contrast.csv"), options)
  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_anovaTable"]]
  output1a <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "fields-book-chapter-5")
  # needs investigating
  # output1b <- results[["results"]][["regression"]][["data"]]
  # expect_equal_tables(output1b,
  #                     list(1, "(Intercept)", 3.466667, 0.3620927, "", 9.573976, 5.720565e-07, 2.677734, 4.255599, "TRUE",
  #                          "", "Dummy1", 0.6333333, 0.2560382, 0.5245497, 2.473589, 0.02930022, 0.07547404, 1.191193,
  #                          "", "Dummy2", 0.9, 0.4434712, 0.4303643, 2.029444, 0.06519221, -0.06624065, 1.866241)
  # )
})

test_that("VIF is correct when the model contains factors", {
# test issue reported in https://forum.cogsci.nl/discussion/comment/27675
# previously, we computed the variance inflation factor (vif) in an incorrect manner when categorical variables were in play.

  options <- initOptsLinReg()
  options$collinearityDiagnostic <- TRUE
  options$collinearityStatistic <- TRUE
  options$covariates <- c("contcor1", "contcor2", "contGamma")
  options$dependent <- "contNormal"
  options$factors <- c("contBinom", "facFive")
  options$modelTerms <- list(
    list(components=NULL, name="model0", title = "Model 0"),
    list(components=list("contcor1", "contcor2", "contGamma", "contBinom", "facFive",
                         list("contBinom", "facFive"),
                         list("contcor1", "facFive")),
         name="model1", title = "Model 1")
  )
  testData$contBinom <- as.factor(testData$contBinom)
  set.seed(1)
  results <- runAnalysis("RegressionLinear", testData, options)

  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_coeffTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "vif-is-correct-when-the-model-contains-factors-coeff")

  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_collinearityTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "vif-is-correct-when-the-model-contains-factors-collinearity")

  # Verify 1-df covariates report exact VIF = 1 / (1 - R^2) rather than sqrt(VIF),
  # and multi-df terms report GVIF matching car::vif()[, 1L], RegressionLinear.md, RegressionLogistic, and GLM.
  fit <- lm(contNormal ~ contcor1 + contcor2 + contGamma + contBinom + facFive + contBinom:facFive + contcor1:facFive, data = testData)
  expectedVif <- car::vif(fit)[, 1L]
  coeffRows <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_coeffTable"]][["data"]]
  vifs <- setNames(vapply(coeffRows, function(r) if (is.null(r[["VIF"]])) NA_real_ else r[["VIF"]], numeric(1)),
                   vapply(coeffRows, `[[`, character(1), "name"))
  tols <- setNames(vapply(coeffRows, function(r) if (is.null(r[["tolerance"]])) NA_real_ else r[["tolerance"]], numeric(1)),
                   vapply(coeffRows, `[[`, character(1), "name"))
  expect_equal(vifs[["contcor2"]], 1 / (1 - summary(lm(contcor2 ~ contcor1 + contGamma + contBinom + facFive + contBinom:facFive + contcor1:facFive, data = testData))$r.squared), tolerance = 1e-10)
  expect_equal(vifs[["contGamma"]], 1 / (1 - summary(lm(contGamma ~ contcor1 + contcor2 + contBinom + facFive + contBinom:facFive + contcor1:facFive, data = testData))$r.squared), tolerance = 1e-10)
  expect_equal(unname(vifs[c("contcor1", "contcor2", "contGamma", "contBinom (1)", "facFive (2)")]),
               unname(expectedVif[c("contcor1", "contcor2", "contGamma", "contBinom", "facFive")]),
               tolerance = 1e-10)
  expect_equal(unname(tols[c("contcor1", "contcor2", "contGamma", "contBinom (1)", "facFive (2)")]),
               unname(1 / expectedVif[c("contcor1", "contcor2", "contGamma", "contBinom", "facFive")]),
               tolerance = 1e-10)
})

test_that("Durbin-Watson exact p-value converges for N in [60, 99] near DW = 2", {
  set.seed(1)
  x <- rnorm(60)
  y <- 1 + 0.5 * x + rnorm(60)
  df <- data.frame(x = x, y = y)
  expectedP <- lmtest::dwtest(lm(y ~ x, data = df), alternative = "two.sided", iterations = 500)$p.value

  options <- initOptsLinReg()
  options$dependent <- "y"
  options$covariates <- "x"
  options$modelTerms <- list(
    list(components = NULL, name = "model0", title = "Model 0"),
    list(components = "x", name = "model1", title = "Model 1")
  )
  options$residualDurbinWatson <- TRUE

  results <- jaspTools::runAnalysis("RegressionLinear", df, options)
  summaryRows <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_summaryTable"]][["data"]]
  expect_equal(summaryRows[[2]][["DW_p"]], expectedP, tolerance = 1e-4)
})

test_that("Standardized coefficients use the WLS weights", {
  # https://github.com/jasp-stats/jasp-issues/issues/4727
  # with one predictor the standardized coefficient equals the weighted correlation, which is R:
  # cov.wt(cbind(x, y), wt = w, cor = TRUE)$cor[1, 2] = sqrt(summary(lm(y ~ x, weights = w))$r.squared) = 0.788771149090996
  dataset <- data.frame(y = c(4, 7, 1, 8, 4, 7, 8, 8),
                        x = c(3, 9, 4, 8, 6, 7, 7, 6),
                        w = c(1, 1, 4, 4, 4, 4, 4, 4))
  options <- initOptsLinReg()
  options$dependent <- "y"
  options$covariates <- "x"
  options$weights <- "w"
  options$modelTerms <- list(
    list(components = NULL, name = "model0", title = "Model 0"),
    list(components = "x", name = "model1", title = "Model 1")
  )
  results <- jaspTools::runAnalysis("RegressionLinear", dataset, options)
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_coeffTable"]][["data"]]
  expect_equal(table[[3]][["standCoeff"]], 0.788771149090996, tolerance = 1e-8)

  # with several predictors and an interaction: coef(lm(z(y) ~ z(x1) + z(x2) + z(x1 * x2), weights = w))
  # where z() standardises with the weighted mean and the weighted standard deviation
  dataset <- data.frame(y  = c(3, 6, 5, 9, 6, 9, 10, 2, 11, 8),
                        x1 = c(2, 4, 3, 7, 5, 6, 8, 1, 9, 5),
                        x2 = c(5, 3, 6, 2, 4, 7, 3, 6, 2, 8),
                        w  = c(1, 2, 1, 3, 2, 1, 4, 2, 1, 3))
  options$covariates <- c("x1", "x2")
  options$modelTerms <- list(
    list(components = NULL, name = "model0", title = "Model 0"),
    list(components = list("x1", "x2", list("x1", "x2")), name = "model1", title = "Model 1")
  )
  results <- jaspTools::runAnalysis("RegressionLinear", dataset, options)
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_coeffTable"]][["data"]]
  standCoeffs <- vapply(table[3:5], `[[`, numeric(1), "standCoeff")
  expect_equal(standCoeffs, c(0.900633217756624, -0.00672368862837408, 0.199000668687073), tolerance = 1e-8)
})
