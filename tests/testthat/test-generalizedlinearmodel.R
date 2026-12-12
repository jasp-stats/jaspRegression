context("GeneralizedLinearModel")

## Load some typed test data:
testData <- readRDS(testthat::test_path("testData.rds"))

getOptions <- function(analysisName) {
  options <- jaspTools::analysisOptions(analysisName)
  options <- addCommonQmlOptions(options)
  return(options)
}

addCommonQmlOptions <- function(options) {
  # jaspTools doesn't recognize common QML elements so this function adds the defaults manually
  # Try development path first (for regular testing)
  root <- testthat::test_path("..", "..", "inst", "qml", "common")

  # If development path doesn't exist, try installed package path (for coverage testing)
  if (!dir.exists(root)) {
    root <- system.file("qml", "common", package = "jaspRegression")
  }

  if (!dir.exists(root) || root == "") {
    stop("Could not find QML common directory")
  }

  c(
    options,
    jaspTools:::readQML(file.path(root, "GlmInputComponent.qml")),
    jaspTools:::readQML(file.path(root, "GlmResidualAnalysisPlotsComponent.qml")),
    jaspTools:::readQML(file.path(root, "EmmComponent.qml")),
    jaspTools:::readQML(file.path(root, "OutlierComponent.qml"))
  )
}

#### Test the binomial distribution with different links ####
# Specifically, the model coefficients, based on the GLM book (Dunn and Smyth, 2018) (page 337)
test_that("Binomial regression results match", {
  options <- getOptions("GeneralizedLinearModel")
  options$covariates <- c("Hours")
  options$weights    <- "Turbines"
  options$dependent  <- "DV"
  options$modelTerms <- list(
    list(components="Hours", isNuisance=FALSE)
  )
  options$family     <- "binomial"
  options$coefficientCi <- TRUE
  options$coefficientCiLevel <- 0.95

  #test logit link
  options$link       <- "logit"
  results <- jaspTools::runAnalysis("GeneralizedLinearModel", testthat::test_path("turbines.csv"), options)
  snapshotTableNode <- results[["results"]][["estimatesTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "binomial-regression-estimates")

  #test probit
  options$link       <- "probit"
  results <- jaspTools::runAnalysis("GeneralizedLinearModel", testthat::test_path("turbines.csv"), options)
  snapshotTableNode <- results[["results"]][["estimatesTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "binomial-regression-estimates-2")

  #test cloglog
  options$link       <- "cloglog"
  results <- jaspTools::runAnalysis("GeneralizedLinearModel", testthat::test_path("turbines.csv"), options)
  snapshotTableNode <- results[["results"]][["estimatesTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "binomial-regression-estimates-3")
})


#### test other aspects ####
options <- getOptions("GeneralizedLinearModel")
options$covariates <- c("Hours")
options$weights    <- "Turbines"
options$dependent  <- "DV"
options$modelTerms <- list(
  list(components="Hours", isNuisance=FALSE)
)
options$family     <- "binomial"
options$link       <- "logit"

options$devianceGoodnessOfFit <- TRUE
options$pearsonGoodnessOfFit  <- TRUE

options$devianceResidualVsFittedPlot  <- TRUE
options$pearsonResidualVsFittedPlot  <- TRUE
options$quantileResidualVsFittedPlot <- TRUE

options$devianceResidualVsPredictorPlot  <- TRUE
options$pearsonResidualVsPredictorPlot  <- TRUE
options$quantileResidualVsPredictorPlot <- TRUE

options$devianceResidualQqPlot   <- TRUE
options$pearsonResidualQqPlot   <- TRUE
options$quantileResidualQqPlot  <- TRUE

options$partialResidualPlot    <- TRUE

options$workingResponseVsLinearPredictorPlot     <- TRUE

options$quantileResidualOutlierTable     <- TRUE
options$quantileResidualOutlierTableTopN <- 3

options$standardizedResidualOutlierTable      <- TRUE
options$standardizedResidualOutlierTableTopN  <- 3

options$studentizedResidualOutlierTable      <- TRUE
options$studentizedResidualOutlierTableTopN  <- 3

options$residualCasewiseDiagnostic <- TRUE
options$residualCasewiseDiagnosticType <- "outliersOutside"
options$residualCasewiseDiagnosticZThreshold <- 1


options$dfbetas  <- TRUE
options$dffits   <- TRUE
options$covarianceRatio <- TRUE
options$leverage <- TRUE

options$setSeed  <- TRUE
options$seed     <- 123

results <- jaspTools::runAnalysis("GeneralizedLinearModel", testthat::test_path("turbines.csv"), options)

# model summary table
test_that("Model summary table results match", {
  table <- results[["results"]][["modelSummary"]]
  jaspTools::expect_snapshot_table(table, "model-summary")})


# model fit table
test_that("Model fit table results match", {
  table <- results[["results"]][["modelFitTable"]]
  jaspTools::expect_snapshot_table(table, "model-fit")})

# residual plots
test_that("The deviance residual vs. fitted plot matches", {
  plotName <- results[["results"]][["diagnosticsContainer"]][["collection"]][["diagnosticsContainer_glmPlotResVsFitted"]][["collection"]][["diagnosticsContainer_glmPlotResVsFitted_devianceResidualVsFittedPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]

  jaspTools::expect_equal_plots(testPlot, "devResVsYPlot")
})

test_that("The Pearson residual vs. fitted plot matches", {
  plotName <- results[["results"]][["diagnosticsContainer"]][["collection"]][["diagnosticsContainer_glmPlotResVsFitted"]][["collection"]][["diagnosticsContainer_glmPlotResVsFitted_pearsonResidualVsFittedPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]

  jaspTools::expect_equal_plots(testPlot, "prsResVsYPlot")
})

test_that("The quantile residual vs. fitted plot matches", {
  plotName <- results[["results"]][["diagnosticsContainer"]][["collection"]][["diagnosticsContainer_glmPlotResVsFitted"]][["collection"]][["diagnosticsContainer_glmPlotResVsFitted_quantileResidualVsFittedPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]

  jaspTools::expect_equal_plots(testPlot, "quanResVsYPlot")
})

test_that("The deviance residual vs. predictor plot matches", {
  plotName <- results[["results"]][["diagnosticsContainer"]][["collection"]][["diagnosticsContainer_devianceResidualVsPredictorPlot"]][["collection"]][["diagnosticsContainer_devianceResidualVsPredictorPlot_Hours"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]

  jaspTools::expect_equal_plots(testPlot, "devResVsXPlot")
})

test_that("The Pearson residual vs. predictor plot matches", {
  plotName <- results[["results"]][["diagnosticsContainer"]][["collection"]][["diagnosticsContainer_pearsonResidualVsPredictorPlot"]][["collection"]][["diagnosticsContainer_pearsonResidualVsPredictorPlot_Hours"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]

  jaspTools::expect_equal_plots(testPlot, "prsResVsXPlot")
})

test_that("The quantile residual vs. predictor plot matches", {
  plotName <- results[["results"]][["diagnosticsContainer"]][["collection"]][["diagnosticsContainer_quantileResidualVsPredictorPlot"]][["collection"]][["diagnosticsContainer_quantileResidualVsPredictorPlot_Hours"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]

  jaspTools::expect_equal_plots(testPlot, "quanResVsXPlot")
})

test_that("The deviance residual Q-Q plot matches", {
  plotName <- results[["results"]][["diagnosticsContainer"]][["collection"]][["diagnosticsContainer_glmPlotResQQ"]][["collection"]][["diagnosticsContainer_glmPlotResQQ_devianceResidualQqPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]

  jaspTools::expect_equal_plots(testPlot, "devResQqPlot")
})

test_that("The Pearson residual Q-Q plot matches", {
  plotName <- results[["results"]][["diagnosticsContainer"]][["collection"]][["diagnosticsContainer_glmPlotResQQ"]][["collection"]][["diagnosticsContainer_glmPlotResQQ_pearsonResidualQqPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]

  jaspTools::expect_equal_plots(testPlot, "prsResQqPlot")
})

test_that("The quantile residual Q-Q plot matches", {
  plotName <- results[["results"]][["diagnosticsContainer"]][["collection"]][["diagnosticsContainer_glmPlotResQQ"]][["collection"]][["diagnosticsContainer_glmPlotResQQ_quantileResidualQqPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]

  jaspTools::expect_equal_plots(testPlot, "quanResQqPlot")
})

test_that("The partial residual plot matches", {
  plotName <- results[["results"]][["diagnosticsContainer"]][["collection"]][["diagnosticsContainer_partialResidualPlot"]][["collection"]][["diagnosticsContainer_partialResidualPlot_Hours"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]

  jaspTools::expect_equal_plots(testPlot, "partialPlot")
})

test_that("The working response vs eta plot matches", {
  plotName <- results[["results"]][["diagnosticsContainer"]][["collection"]][["diagnosticsContainer_glmPlotZVsEta"]][["collection"]][["diagnosticsContainer_glmPlotZVsEta_glmPlotZVsEta"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]

  jaspTools::expect_equal_plots(testPlot, "zVsEtaPlot")
})

# outliers table
test_that("Outlier table based on quantile residuals matches", {
  table <- results[["results"]][["diagnosticsContainer"]][["collection"]][["diagnosticsContainer_outlierTables"]][["collection"]][["diagnosticsContainer_outlierTables_quantileResidualOutlierTable"]]
  jaspTools::expect_snapshot_table(table, "outlier-table-based-on-quantile-residuals")})

test_that("Outlier table based on standardized deviance residuals matches", {
  table <- results[["results"]][["diagnosticsContainer"]][["collection"]][["diagnosticsContainer_outlierTables"]][["collection"]][["diagnosticsContainer_outlierTables_standardizedResidualOutlierTable"]]
  jaspTools::expect_snapshot_table(table, "outlier-table-based-on-standardized-deviance-residuals")})

test_that("Outlier table based on studentized deviance residuals matches", {
  table <- results[["results"]][["diagnosticsContainer"]][["collection"]][["diagnosticsContainer_outlierTables"]][["collection"]][["diagnosticsContainer_outlierTables_studentizedResidualOutlierTable"]]
  jaspTools::expect_snapshot_table(table, "outlier-table-based-on-studentized-deviance-residuals")})

# influential cases table
test_that("Influential cases table matches", {
  table <- results[["results"]][["diagnosticsContainer"]][["collection"]][["diagnosticsContainer_influenceTable"]]
  jaspTools::expect_snapshot_table(table, "influential-cases")})


# multicollinearity table
test_that("Multicollinearity table matches", {
  options <- getOptions("GeneralizedLinearModel")

  options$family <- "bernoulli"
  options$link   <- "logit"
  options$covariates <- c("contNormal", "contOutlier")
  options$factors <- c("facFive")
  options$dependent <- "facGender"

  options$modelTerms <- list(
    list(components="contNormal",    isNuisance=FALSE),
    list(components="contOutlier",   isNuisance=FALSE),
    list(components="facFive", isNuisance=FALSE)
  )

  options$tolerance <- TRUE
  options$vif       <- TRUE
  results <- jaspTools::runAnalysis("GeneralizedLinearModel", testData, options)

  snapshotTableNode <- results[["results"]][["diagnosticsContainer"]][["collection"]][["diagnosticsContainer_multicolliTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "multicollinearity")})

# estimated marginal means table and contrast table
test_that("Estimated marginal means table matches", {
  options <- getOptions("GeneralizedLinearModel")

  options$family <- "bernoulli"
  options$link   <- "logit"
  options$covariates <- c("contNormal", "contOutlier")
  options$factors <- c("facFive")
  options$dependent <- "facGender"

  options$modelTerms <- list(
    list(components="contNormal",    isNuisance=FALSE),
    list(components="contOutlier",   isNuisance=FALSE),
    list(components="facFive", isNuisance=FALSE)
  )

  options$marginalMeansVars <- c("contNormal")
  options$marginalMeansComparison <- TRUE
  options$marginalMeansComparisonWith <- 0
  options$marginalMeansCi <- TRUE

  options$marginalMeansContrast <- TRUE
  options$contrasts <- list(list(isContrast = FALSE, levels = c("1", "2", "3"), name = "contNormal", values = c("-1", "0", "1")),
                            list(isContrast = TRUE,  levels = c("1", "2", "3"), name = "Contrast 1", values = c("1", "0", "-1")))

  results <- jaspTools::runAnalysis("GeneralizedLinearModel", testData, options)

  snapshotTableNode <- results[["results"]][["emmContainer"]][["collection"]][["emmContainer_emmSummary"]]
  emmTable <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "estimated-marginal-means-emm-summary")

  snapshotTableNode <- results[["results"]][["emmContainer"]][["collection"]][["emmContainer_contrastsTable"]]
  contrastsTable <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "estimated-marginal-means-contrasts")

})

# test error handling
test_that("Input error handling", {

  # check for bernoulli if dv is factor with two levels
  options <- getOptions("GeneralizedLinearModel")
  options$family <- "bernoulli"
  options$link   <- "logit"
  options$covariates <- c("contNormal", "contOutlier")
  options$dependent <- "facFive"
  options$modelTerms <- list(
    list(components="contNormal",    isNuisance=FALSE),
    list(components="contOutlier",   isNuisance=FALSE)
  )
  results <- jaspTools::runAnalysis("GeneralizedLinearModel", "debug.csv", options)
  expect_identical(results$status, "validationError", "Bernoulli dv factor check")

  # check if weights are non-negative
  options <- getOptions("GeneralizedLinearModel")
  options$family  <- "bernoulli"
  options$link    <- "logit"
  options$weights <- "contcor1"
  options$covariates <- c("contNormal", "contOutlier")
  options$dependent <- "facGender"
  options$modelTerms <- list(
    list(components="contNormal",    isNuisance=FALSE),
    list(components="contOutlier",   isNuisance=FALSE)
  )
  results <- jaspTools::runAnalysis("GeneralizedLinearModel", "debug.csv", options)
  expect_identical(results$status, "validationError", "Weights non-negative check")
})


# test offset (in gamma regression)
test_that("Gamma regression (with an offset term) results match", {
  options <- getOptions("GeneralizedLinearModel")
  options$covariates <- c("logOfHeight")
  options$dependent  <- "Volume"
  options$modelTerms <- list(
    list(components="logOfHeight", isNuisance=FALSE)
  )
  options$family     <- "gamma"
  options$link       <- "log"
  options$offset     <- "twoTimesLogOfGirth"

  results <- jaspTools::runAnalysis("GeneralizedLinearModel", testthat::test_path("trees.csv"), options)
  snapshotTableNode <- results[["results"]][["estimatesTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "gamma-regression-with-an-offset-term")

})

test_that("Model summary reports the F-test for families with an estimated dispersion", {
  trees <- read.csv(testthat::test_path("trees.csv"))
  options <- getOptions("GeneralizedLinearModel")
  options$covariates <- "Girth"
  options$dependent  <- "Volume"
  options$modelTerms <- list(list(components = "Girth", isNuisance = FALSE))

  options$family <- "gamma"
  options$link   <- "log"
  table <- jaspTools::runAnalysis("GeneralizedLinearModel", testthat::test_path("trees.csv"), options)[["results"]][["modelSummary"]]
  reference <- anova(glm(Volume ~ 1,     family = Gamma(link = "log"), data = trees),
                     glm(Volume ~ Girth, family = Gamma(link = "log"), data = trees), test = "F")
  expect_equal(table[["data"]][[2]][["chi"]], reference[["F"]][2])
  expect_equal(table[["data"]][[2]][["pvl"]], reference[["Pr(>F)"]][2])
  titles <- vapply(table[["schema"]][["fields"]], `[[`, character(1), "title")
  expect_true("F" %in% titles)
  expect_false("Χ²" %in% titles)

  # with the Gaussian family and identity link this is the F-test of linear regression
  options$family <- "gaussian"
  options$link   <- "identity"
  table <- jaspTools::runAnalysis("GeneralizedLinearModel", testthat::test_path("trees.csv"), options)[["results"]][["modelSummary"]]
  expect_equal(table[["data"]][[2]][["chi"]], anova(lm(Volume ~ Girth, data = trees))[["F value"]][1])
})

# test intercept-only model for confidence intervals
test_that("Intercept-only binomial regression results match", {
  options <- getOptions("GeneralizedLinearModel")
  options$weights    <- "Turbines"
  options$dependent  <- "DV"
  options$family     <- "binomial"
  options$coefficientCi <- TRUE
  options$coefficientCiLevel <- 0.95

  options$link       <- "logit"
  results <- jaspTools::runAnalysis("GeneralizedLinearModel", testthat::test_path("turbines.csv"), options)
  snapshotTableNode <- results[["results"]][["estimatesTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "intercept-only-binomial-regression")

})


# test multinomial logistic regression
test_that("Multinomial logistic regression results match", {
  options <- getOptions("GeneralizedLinearModel")
  options$covariates <- c("contNormal")
  options$dependent  <- "facFive"
  options$modelTerms <- list(
    list(components="contNormal", isNuisance=FALSE)
  )
  options$devianceGoodnessOfFit <- TRUE
  options$pearsonGoodnessOfFit  <- TRUE
  options$coefficientCi <- TRUE
  options$coefficientCiLevel <- 0.95
  options$family     <- "other"
  options$otherGlmModel <- "multinomialLogistic"

  results <- jaspTools::runAnalysis("GeneralizedLinearModel", testData, options)
  snapshotTableNode <- results[["results"]][["estimatesTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "multinomial-logistic-regression-estimates")

  # df of the model comparison is the difference in estimated parameters (4 = 1 predictor x 4 non-reference categories)
  snapshotTableNode <- results[["results"]][["modelSummary"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "multinomial-logistic-regression-model-summary")

})


# test ordinal logistic regression
test_that("Ordinal logistic regression results match", {
  options <- getOptions("GeneralizedLinearModel")
  options$covariates <- c("contNormal")
  options$dependent  <- "facFive"
  options$modelTerms <- list(
    list(components="contNormal", isNuisance=FALSE)
  )
  options$devianceGoodnessOfFit <- TRUE
  options$pearsonGoodnessOfFit  <- TRUE
  options$coefficientCi <- TRUE
  options$coefficientCiLevel <- 0.95
  options$family     <- "other"
  options$otherGlmModel <- "ordinalLogistic"

  results <- jaspTools::runAnalysis("GeneralizedLinearModel", testData, options)
  snapshotTableNode <- results[["results"]][["estimatesTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "ordinal-logistic-regression")

})

# tests for the brant test option for ordinal logistic regression
test_that("Brant test handles intercept-only models gracefully", {
  options <- getOptions("GeneralizedLinearModel")
  options$family <- "other"
  options$otherGlmModel <- "ordinalLogistic"
  options$dependent <- "facFive"
  options$covariates <- character(0) # Empty predictors
  options$factors <- character(0)
  options$brantTest <- TRUE

  results <- jaspTools::runAnalysis("GeneralizedLinearModel", testData, options)

  tableError <- results[["results"]][["brantTable"]][["error"]][["errorMessage"]]

  expect_identical(
    tableError,
    "The Brant test requires at least one predictor in the model.",
    "Brant test intercept-only check"
  )
})

test_that("Brant test runs successfully and matches STATA's brant output", {
  dataset <- as.data.frame(quakes)
  dataset$MagLevel <- cut(dataset$mag,
                          breaks = 3,
                          labels = c("Weak", "Moderate", "Strong"),
                          ordered_result = TRUE)

  options <- getOptions("GeneralizedLinearModel")
  options$family <- "other"
  options$otherGlmModel <- "ordinalLogistic"
  options$dependent <- "MagLevel"
  options$covariates <- c("depth", "stations")
  options$modelTerms <- list(
    list(components = "depth",    isNuisance = FALSE),
    list(components = "stations", isNuisance = FALSE)
  )
  options$brantTest <- TRUE

  results <- jaspTools::runAnalysis("GeneralizedLinearModel", dataset, options)
  snapshotTableNode <- results[["results"]][["brantTable"]]
  table <- snapshotTableNode[["data"]]
  # With VGAM 1.1-14, the threshold fits differ slightly across R platforms.
  jaspTools::expect_snapshot_table(
    snapshotTableNode, "brant-test-runs-successfully-and-matches-stata-s-brant-output",
    columns = list(chiSq = list(rtol = 4e-7), p = list(rtol = 3e-7, atol = 0))
  )
})

test_that("Brant test correctly identifies perfect separation", {
  dataset <- as.data.frame(mtcars)
  dataset$cyl <- as.ordered(dataset$cyl)

  #create a perfect separator
  dataset$is_8_cyl <- ifelse(dataset$cyl == 8, 1, 0)
  options <- getOptions("GeneralizedLinearModel")
  options$family <- "other"
  options$otherGlmModel <- "ordinalLogistic"
  options$dependent <- "cyl"
  options$covariates <- c("is_8_cyl")

  options$modelTerms <- list(
    list(components = "is_8_cyl", isNuisance = FALSE)
  )
  options$brantTest <- TRUE

  results <- jaspTools::runAnalysis("GeneralizedLinearModel", dataset, options)

  tableError <- results[["results"]][["brantTable"]][["error"]][["errorMessage"]]
  expect_identical(
    tableError,
    "Brant test failed: An underlying binary model exhibits perfect or near-perfect prediction."
  )
})

test_that("Brant test displays 'not supported' message on models with offset terms", {
  options <- getOptions("GeneralizedLinearModel")
  options$family <- "other"
  options$otherGlmModel <- "ordinalLogistic"
  options$dependent <- "facFive"
  options$covariates <- c("contNormal")
  options$modelTerms <- list(
    list(components = "contNormal", isNuisance = FALSE)
  )
  options$offset <- "contOutlier"
  options$brantTest <- TRUE

  results <- jaspTools::runAnalysis("GeneralizedLinearModel", testData, options)

  tableError <- results[["results"]][["brantTable"]][["error"]][["errorMessage"]]

  expect_identical(
    tableError,
    "The Brant test does not support offset terms."
  )
})

test_that("Brant test adds footnote for negative chi-square statistics", {
  # gear ~ hp in mtcars produces negative chi-square statistics
  dataset <- as.data.frame(mtcars)
  dataset$gear <- as.ordered(dataset$gear)

  options <- getOptions("GeneralizedLinearModel")
  options$family <- "other"
  options$otherGlmModel <- "ordinalLogistic"
  options$dependent <- "gear"
  options$covariates <- c("hp")
  options$modelTerms <- list(
    list(components = "hp", isNuisance = FALSE)
  )
  options$brantTest <- TRUE

  results <- jaspTools::runAnalysis("GeneralizedLinearModel", dataset, options)

  footnotes <- results[["results"]][["brantTable"]][["footnotes"]]
  footnote_texts <- sapply(footnotes, function(x) x$text)

  expect_true(
    any(grepl("Negative \u03A7\u00B2 statistics are computational artifacts", footnote_texts)),
    "Negative chi-square footnote was not generated."
  )
})

test_that("Brant test handles weighted models gracefully", {
  dataset <- as.data.frame(quakes)
  dataset$MagLevel <- cut(dataset$mag,
                          breaks = 3,
                          labels = c("Weak", "Moderate", "Strong"),
                          ordered_result = TRUE)

  options <- getOptions("GeneralizedLinearModel")
  options$family <- "other"
  options$otherGlmModel <- "ordinalLogistic"
  options$dependent <- "MagLevel"
  options$covariates <- c("depth")
  options$modelTerms <- list(
    list(components = "depth", isNuisance = FALSE)
  )
  options$weights <- "stations"
  options$brantTest <- TRUE

  results <- jaspTools::runAnalysis("GeneralizedLinearModel", dataset, options)

  tableError <- results[["results"]][["brantTable"]][["error"]][["errorMessage"]]

  expect_identical(
    tableError,
    "The Brant test does not support weighted models.",
    "Brant test weights check"
  )
})

# test firth logistic regression
test_that("Firth logistic regression results match", {
  options <- getOptions("GeneralizedLinearModel")
  options$covariates <- c("contNormal")
  options$dependent  <- "facGender"
  options$modelTerms <- list(
    list(components="contNormal", isNuisance=FALSE)
  )
  options$devianceGoodnessOfFit <- TRUE
  options$pearsonGoodnessOfFit  <- TRUE
  options$coefficientCi <- TRUE
  options$coefficientCiLevel <- 0.95
  options$family     <- "other"
  options$otherGlmModel <- "firthLogistic"

  results <- jaspTools::runAnalysis("GeneralizedLinearModel", "debug.csv", options)
  snapshotTableNode <- results[["results"]][["estimatesTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "firth-logistic-regression")

  # the model-comparison df is not reported for Firth logistic regression (yet)
  fields <- sapply(results[["results"]][["modelSummary"]][["schema"]][["fields"]], `[[`, "name")
  testthat::expect_false("ddf" %in% fields)

})
