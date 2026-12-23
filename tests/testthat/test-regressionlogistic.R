context("Logistic Regression")

# Below are the unit tests for Andy Field's book

## Get some typed example data
testData <- readRDS(testthat::test_path("testData.rds"))
santas_log <- read.csv(testthat::test_path("santas_log.csv"))
santas_log$treat <- as.factor(santas_log$treat)

# Chapter 10
test_that("Fields Book - Chapter 10 results match", {
  options <- initClassicalRegressionOptions("RegressionLogistic")
  options$dependent <- "delivered"
  options$factors <- c("treat")
  options$modelTerms <- list(
      list(components= NULL, name="model0", title = "Model 0"),
      list(components=c("treat"), name="model1", title = "Model 1")
  )
  options$descriptives <- TRUE
  options$oddsRatio <- TRUE
  options$coefficientCi <- TRUE
  options$coefficientCiAsOddsRatio <- TRUE

  results <- jaspTools::runAnalysis("RegressionLogistic", dataset = santas_log, options)
  snapshotTableNode <- results[["results"]][["factorDescriptives"]]
  output1 <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "fields-book-chapter-10-factor-descriptives")
  snapshotTableNode <- results[["results"]][["modelSummary"]]
  output2 <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "fields-book-chapter-10-model-summary")
  snapshotTableNode <- results[["results"]][["estimatesTable"]]
  output3 <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "fields-book-chapter-10-estimates")
  options <- initClassicalRegressionOptions("RegressionLogistic")
  options$dependent <- "delivered"
  options$factors <- c("treat")
  options$covariates <- c("quantity")
  options$modelTerms <- list(
    list(components = NULL, name="model0", title = "Model 0"),
    list(components=list("treat", "quantity", list("treat", "quantity")),
         name="model1", title = "Model 1")
  )
  options$residualCasewiseDiagnostic <- FALSE
  options$oddsRatio <- TRUE
  options$coefficientCi <- TRUE
  options$coefficientCiAsOddsRatio <- TRUE
  results <- jaspTools::runAnalysis("RegressionLogistic", dataset = santas_log, options)
  snapshotTableNode <- results[["results"]][["modelSummary"]]
  output4 <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "fields-book-chapter-10-model-summary-2")
  snapshotTableNode <- results[["results"]][["estimatesTable"]]
  output5 <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "fields-book-chapter-10-estimates-2")

  options <- initClassicalRegressionOptions("RegressionLogistic")
  options$dependent <- "delivered"
  options$covariates <- c("quantity")
  options$modelTerms <- list(
    list(components = NULL, name="model0", title = "Model 0"),
    list(components= list("quantity"), name="model1", title = "Model 1")
  )
  options$oddsRatio <- TRUE
  options$coefficientCi <- TRUE
  options$coefficientCiAsOddsRatio <- TRUE
  options$conditionalEstimatePlot <- TRUE
  options$conditionalEstimatePlotPoints <- FALSE
  options$residualCasewiseDiagnostic <- FALSE
  results <- jaspTools::runAnalysis("RegressionLogistic", dataset = testthat::test_path("santas_log_subset_treat0.csv"), options)
  snapshotTableNode <- results[["results"]][["estimatesTable"]]
  output6 <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "fields-book-chapter-10-estimates-3")
  unnumberedFigureA <- results[["state"]][["estimatesPlots"]][["collection"]][[1]]
  #expect_equal_plots(unnumberedFigureA, "?", dir="Ancova") # This command needs to be updated

  options <- initClassicalRegressionOptions("RegressionLogistic")
  options$dependent <- "delivered"
  options$covariates <- c("quantity")
  options$modelTerms <- list(
    list(components = NULL, name="model0", title = "Model 0"),
    list(components= list("quantity"), name="model1", title = "Model 1")
  )
  options$oddsRatio <- TRUE
  options$coefficientCi <- TRUE
  options$coefficientCiAsOddsRatio <- TRUE
  options$conditionalEstimatePlot <- TRUE
  options$conditionalEstimatePlotPoints <- FALSE
  options$residualCasewiseDiagnostic <- FALSE
  results <- jaspTools::runAnalysis("RegressionLogistic", dataset = testthat::test_path("santas_log_subset_treat1.csv"), options)
  snapshotTableNode <- results[["results"]][["estimatesTable"]]
  output7 <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "fields-book-chapter-10-estimates-4")
  unnumberedFigureB <- results[["state"]][["estimatesPlots"]][["collection"]][[1]]
  #expect_equal_plots(unnumberedFigureB, "?", dir="Ancova") # This command needs to be updated

  options <- initClassicalRegressionOptions("RegressionLogistic")
  options$dependent <- "delivered"
  options$factors <- c("treat")
  options$covariates <- c("quantity")
  options$modelTerms <- list(
    list(components = NULL, name="model0", title = "Model 0"),
    list(components=list("treat", "quantity", list("treat", "quantity")),
         name="model1", title = "Model 1")
  )
  options$residualCasewiseDiagnostic <- TRUE
  options$oddsRatio <- FALSE
  options$residualCasewiseDiagnosticType <- "outliersOutside"
  options$residualCasewiseDiagnosticZThreshold <- 2
  options$coefficientBootstrap <- TRUE
  options$coefficientBootstrapSamples <- 1000
  # jaspBase before jasp-stats/jaspBase#230 ran analyses with the legacy sample.kind "Rounding" unless this option
  # is FALSE; newer jaspBase ignores it. This way the bootstrap samples are the same with both.
  withr::local_options(jaspLegacyRngKind = FALSE)
  set.seed(1) # For Bootstrapping Unit Tests
  results <- jaspTools::runAnalysis("RegressionLogistic", dataset = santas_log, options)
  snapshotTableNode <- results[["results"]][["influenceTable"]]
  output9 <- snapshotTableNode[["data"]]
  # used to output pearson resdual, switched to deviance using rstandard for std residuals
  jaspTools::expect_snapshot_table(snapshotTableNode, "fields-book-chapter-10-influence")
  snapshotTableNode <- results[["results"]][["estimatesTableBootstrapping"]]
  output10 <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "fields-book-chapter-10-estimates-table-bootstrapping")
})

# test the methods for entering predictors
options <- initClassicalRegressionOptions("RegressionLogistic")
options$residualCasewiseDiagnostic <- FALSE
options$covariates <- list("contNormal")
options$dependent <- "contBinom"
options$modelTerms <- options$modelTerms <- list(
  list(components= NULL, name="model0", title = "Model 0"),
  list(components=c("contNormal"), name="model1", title = "Model 1")
)
#backward
test_that("Method=backward model summary table results match", {
  options$method <- "backward"
  results <- jaspTools::runAnalysis("RegressionLogistic", "debug.csv", options)
	table <- results[["results"]][["modelSummary"]]
	jaspTools::expect_snapshot_table(table, "method-backward-model-summary")
})

#forward
test_that("Method=forward model summary table results match", {
  options$method <- "forward"
  results <- jaspTools::runAnalysis("RegressionLogistic", "debug.csv", options)
	table <- results[["results"]][["modelSummary"]]
	jaspTools::expect_snapshot_table(table, "method-forward-model-summary")
})

#stepwise
test_that("Method=stepwise model summary table results match", {
  options$method <- "stepwise"
  results <- jaspTools::runAnalysis("RegressionLogistic", "debug.csv", options)
	table <- results[["results"]][["modelSummary"]]
	jaspTools::expect_snapshot_table(table, "method-stepwise-model-summary")
})

test_that("Confusion Matrix Table Matches", {
    options <- initClassicalRegressionOptions("RegressionLogistic")
  options$residualCasewiseDiagnostic <- FALSE

  options$covariates <- c("contNormal", "contOutlier")
  options$dependent  <- "facGender"
  options$modelTerms <- options$modelTerms <- list(
    list(components= NULL, name="model0", title = "Model 0"),
    list(components=c("contNormal", "contOutlier"), name="model1", title = "Model 1")
  )
  options$residualCasewiseDiagnostic <- FALSE
  options$confusionMatrix <- TRUE
  results <- jaspTools::runAnalysis("RegressionLogistic", "debug.csv", options)
  table <- results[["results"]][["perfDiag"]][["collection"]][["perfDiag_confusionMatrix"]]
  jaspTools::expect_snapshot_table(table, "confusion-matrix")

})

test_that("Performance Metrics Table Matches", {
    options <- initClassicalRegressionOptions("RegressionLogistic")
  options$covariates <- list("contNormal")
  options$dependent  <- "contBinom"
  options$modelTerms <- options$modelTerms <- list(
    list(components= NULL, name="model0", title = "Model 0"),
    list(components=c("contNormal"), name="model1", title = "Model 1")
  )
  options$residualCasewiseDiagnostic <- FALSE
  options$accuracy  <- TRUE
  options$auc  <- TRUE
  options$sensitivity <- TRUE
  options$specificity <- TRUE
  options$precision <- TRUE
  options$fMeasure <- TRUE
  options$brierScore  <- TRUE
  options$hMeasure <- TRUE
  results <- jaspTools::runAnalysis("RegressionLogistic", "debug.csv", options)
  table <- results[["results"]][["perfDiag"]][["collection"]][["perfDiag_performanceMetrics"]]
  jaspTools::expect_snapshot_table(table, "performance-metrics")
})

test_that("Confusion Matrix Table Matches", {
  options <- initClassicalRegressionOptions("RegressionLogistic")
  options$covariates <- c("contNormal", "contOutlier")
  options$factors <- c("facFive")
  options$dependent <- "facGender"
  options$residualCasewiseDiagnostic <- FALSE
  options$modelTerms <- options$modelTerms <- list(
    list(components= NULL, name="model0", title = "Model 0"),
    list(components=c("contNormal", "contOutlier", "facFive"), name="model1", title = "Model 1")
  )

  options$multicollinearity <- TRUE
  results <- jaspTools::runAnalysis("RegressionLogistic", testData, options)
  snapshotTableNode <- results[["results"]][["multicolliTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "confusion-matrix-multicolli")

  options <- initClassicalRegressionOptions("RegressionLogistic")
  options$covariates <- c("contNormal", "contOutlier")
  options$dependent <- "facGender"
  options$residualCasewiseDiagnostic <- FALSE
  options$modelTerms <- options$modelTerms <- list(
    list(components= NULL, name="model0", title = "Model 0"),
    list(components=c("contNormal", "contOutlier"), name="model1", title = "Model 1")
  )

  options$multicollinearity <- TRUE
  results <- jaspTools::runAnalysis("RegressionLogistic", "debug.csv", options)
  snapshotTableNode <- results[["results"]][["multicolliTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "confusion-matrix-multicolli-2")

})

test_that("Error Handling", {
  # factor levels not equal to 2
    options <- initClassicalRegressionOptions("RegressionLogistic")
  options$covariates <- list("contNormal")
  options$dependent <- "facFive"
  results <- jaspTools::runAnalysis("RegressionLogistic", "debug.csv", options)
  status <- results[["status"]]
  expect_identical(status, "validationError")

  # infinity, <2 observations and variance checks: the form does not accept a covariate with fewer than 2
  # numeric values
  for (covariate in c("debInf", "debMiss99", "debSame")) {
    options <- initClassicalRegressionOptions("RegressionLogistic")
    options$covariates <- list(covariate)
    options$dependent <- "contBinom"
    expectRejectedByForm(jaspTools::runAnalysis("RegressionLogistic", "debug.csv", options), covariate)
  }
})

test_that("Pseudo R-squared are correct", {
  # Specifically, tests McFadden, Nagelkerke, Tjur, and Cox & Snell coefficients
  # Example from Tjur (2008) http://dx.doi.org/10.1198/tast.2009.08210, page 370
  # Tjur's results for Tjur R2: 0.096231
  #.
  # Check against code from performance package
  # library(aplore3)     # version 0.9
  # library(performance) # version 0.4.6
  # data("lowbwt", package = "aplore3")
  # fit <- glm(low ~ age + lwt + race + smoke, data = lowbwt, family = binomial)
  #
  # performance::r2_mcfadden(fit)$R2 # McFadden's R2: 0.08562914
  #
  # performance::r2_nagelkerke(fit) # Nagelkerke's R2: 0.1418442
  #
  # performance::r2_tjur(fit) # Tjur's R2: 0.09623107
  #
  # performance::r2_coxsnell(fit) # Cox & Snell's R2: 0.1008645

  options <- initClassicalRegressionOptions("RegressionLogistic")
  options$dependent  <- "low"
  options$covariates <- c("age", "lwt")
  options$factors    <- c("race", "smoke")
  options$modelTerms <- options$modelTerms <- list(
    list(components= NULL, name="model0", title = "Model 0"),
    list(components=c("age", "lwt", "race", "smoke"), name="model1", title = "Model 1")
  )
  options$residualCasewiseDiagnostic <- FALSE
  results <- jaspTools::runAnalysis("RegressionLogistic", testthat::test_path("lowbwt.csv"), options)
  r_squared <- results$results$modelSummary$data[[2]][c("fad", "nag", "tju", "cas")]
  jaspTools::expect_equal_tables(r_squared,
                      list(0.0856291418878957, 0.141844242772774, 0.0962310669224921, 0.100864461712579)
                      )


  # Another test, inspired by the issue: https://github.com/jasp-stats/jasp-issues/issues/2368
  # That issue was caused by a numerical overflow for a somewhat large dataset
  set.seed(1)
  n <- 1e5
  x <- runif(n, min = 0, max = 1)
  y_hat <- 5 * x
  p <- plogis(y_hat)
  y <- rbinom(n, 1, p)

  df <- data.frame(x, y)

  # library(performance) # version 0.10.5
  # fit <- glm(y~x, data = df, family = binomial)
  # performance::r2_mcfadden(fit)$R2 # 0.2066583
  # performance::r2_nagelkerke(fit) # 0.2767422
  # performance::r2_tjur(fit) # 0.1713724
  # performance::r2_coxsnell(fit) # 0.1524201

  options <- initClassicalRegressionOptions("RegressionLogistic")
  options$dependent <- "y"
  options$covariates <- "x"
  options$modelTerms <-   options$modelTerms <- options$modelTerms <- list(
    list(components= NULL, name="model0", title = "Model 0"),
    list(components=c("x"), name="model1", title = "Model 1")
  )
  options$residualCasewiseDiagnostic <- FALSE
  results <- jaspTools::runAnalysis("RegressionLogistic", df, options)
  r_squared <- results$results$modelSummary$data[[2]][c("fad", "nag", "tju", "cas")]
  jaspTools::expect_equal_tables(r_squared,
                                 list(0.206658284548968, 0.276742170706529, 0.171372447470285, 0.152420076012601)
  )
})

test_that("Performance plots match", {
  options <- initClassicalRegressionOptions("RegressionLogistic")
  options$dependent  <- "low"
  options$covariates <- c("age", "lwt")
  options$factors    <- c("race", "smoke")
  options$modelTerms <- options$modelTerms <- list(
    list(components= NULL, name="model0", title = "Model 0"),
    list(components=c("age", "lwt", "race", "smoke"), name="model1", title = "Model 1")
  )
  options$residualCasewiseDiagnostic <- FALSE

  options$rocPlot <- TRUE
  options$precisionRecallPlot  <- TRUE

  results <- jaspTools::runAnalysis("RegressionLogistic", testthat::test_path("lowbwt.csv"), options)

  plotName <- results[["results"]][["performancePlots"]][["collection"]][["performancePlots_rocPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "rocPlot")

  plotName <- results[["results"]][["performancePlots"]][["collection"]][["performancePlots_prPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "prPlot")

})

test_that("The conditional estimates plot names the dependent variable after logistf is loaded", {
  # logistf (Firth logistic regression in the generalized linear model) imports formula.tools, whose
  # as.character() method gives a formula as one string
  loadNamespace("logistf")

  options <- initClassicalRegressionOptions("RegressionLogistic")
  options$dependent <- "facGender"
  options$covariates <- "contNormal"
  options$modelTerms <- list(
    list(components = NULL, name = "model0", title = "Model 0"),
    list(components = list("contNormal"), name = "model1", title = "Model 1")
  )
  options$conditionalEstimatePlot <- TRUE
  results <- jaspTools::runAnalysis("RegressionLogistic", "debug.csv", options)

  plotName <- results[["results"]][["estimatesPlot"]][["collection"]][["estimatesPlot_contNormal"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  expect_identical(deparse1(ggplot2::get_labs(testPlot)[["y"]]), deparse1(expression("P(" * "facGender" ~ "=" ~ "m" * ")")))
})

test_that("Robust Wald statistic uses robust standard errors", {
  # Multi-parameter model
  options <- initClassicalRegressionOptions("RegressionLogistic")
  options$dependent <- "delivered"
  options$factors <- "treat"
  options$covariates <- "quantity"
  options$modelTerms <- list(
    list(components = NULL, name = "model0", title = "Model 0"),
    list(components = list("treat", "quantity"), name = "model1", title = "Model 1")
  )
  options$residualCasewiseDiagnostic <- FALSE
  options$robustSe <- TRUE

  results <- jaspTools::runAnalysis("RegressionLogistic", dataset = santas_log, options)
  rows <- results[["results"]][["estimatesTable"]][["data"]]
  expect_length(rows, 4L)
  for (row in rows) {
    expect_equal(row[["waldsta"]], row[["zval"]]^2, tolerance = 1e-10)
    expect_equal(pchisq(row[["waldsta"]], df = row[["walddf"]], lower.tail = FALSE), row[["pval"]], tolerance = 1e-10)
  }

  # Verify the robust Wald statistic actually differs from the non-robust Wald statistic
  fit <- glm(delivered ~ treat + quantity, data = santas_log, family = binomial())
  nonRobustW <- vapply(1:3, function(i) mdscore::wald.test(fit, term = i)$W, numeric(1))
  robustW <- vapply(rows[2:4], `[[`, numeric(1), "waldsta")
  expect_false(isTRUE(all.equal(robustW, nonRobustW)))
})
