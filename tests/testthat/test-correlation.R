context("Correlation")

# test general results ----
options <- jaspTools::analysisOptions("Correlation")
options$vovkSellke <- TRUE
options$ci <- TRUE
options$significanceFlagged <- TRUE
options$kendallsTauB <- TRUE
options$pairwiseDisplay <- FALSE
options$assumptionCheckMultivariateShapiro <- TRUE
options$assumptionCheckPairwiseShapiro <- TRUE
options$scatterPlot <- TRUE
options$scatterPlotDensity <- TRUE
options$heatmapPlot <- TRUE
options$scatterPlotStatistic <- TRUE
options$sampleSize <- TRUE
options$spearman <- TRUE
options$effectSize <- TRUE
options$covariance <- TRUE
options$variables <- c("contNormal", "contGamma", "contcor1", "debMiss30")
set.seed(1)
results <- jaspTools::runAnalysis("Correlation", "debug.csv", options)


test_that("Shapiro-Wilk Test for Multivariate Normality table results match", {
  table <- results[["results"]][["assumptionsContainer"]][["collection"]][["assumptionsContainer_multivariateShapiro"]]
  jaspTools::expect_snapshot_table(table, "shapiro-wilk-test-for-multivariate-normality")
})

test_that("Shapiro-Wilk Test for Bivariate Normality table results match", {
  table <- results[["results"]][["assumptionsContainer"]][["collection"]][["assumptionsContainer_pairwiseShapiro"]]
  jaspTools::expect_snapshot_table(table, "shapiro-wilk-test-for-bivariate-normality")
})

test_that("Correlation plot matches", {
  plotName <- results[["results"]][["corrPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "correlation-plot")
})

test_that("Kendall's tau B heatmap matches", {
  plotName <- results[["results"]][["heatmaps"]][["collection"]][["heatmaps_kendall"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "kendall-s-tau-b")
})

test_that("Pearson's r heatmap matches", {
  plotName <- results[["results"]][["heatmaps"]][["collection"]][["heatmaps_pearson"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "pearson-s-r")
})

test_that("Spearman's rho heatmap matches", {
  plotName <- results[["results"]][["heatmaps"]][["collection"]][["heatmaps_spearman"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "spearman-s-rho")
})

test_that("Correlation Table results match", {
  table <- results[["results"]][["mainTable"]]
  jaspTools::expect_snapshot_table(table, "correlation")
})

test_that("Correlation Table hypothesis correlated positively match", {
  options <- jaspTools::analysisOptions("Correlation")
  options$ci <- TRUE
  options$pairwiseDisplay <- TRUE
  options$alternative <- "greater"
  options$kendallsTauB <- TRUE
  options$spearman <- TRUE
  options$variables <- c("contNormal", "contGamma", "contExpon")
  set.seed(1)
  results <- jaspTools::runAnalysis("Correlation", "debug.csv", options)
  table <- results[["results"]][["mainTable"]]
  jaspTools::expect_snapshot_table(table, "correlation-table-hypothesis-correlated-positively")
})

test_that("Correlation Table hypothesis correlated negatively match", {
  options <- jaspTools::analysisOptions("Correlation")
  options$ci <- TRUE
  options$pairwiseDisplay <- TRUE
  options$alternative <- "less"
  options$kendallsTauB <- TRUE
  options$spearman <- TRUE
  options$variables <- c("contNormal", "contGamma", "contExpon")
  set.seed(1)
  results <- jaspTools::runAnalysis("Correlation", "debug.csv", options)
  table <- results[["results"]][["mainTable"]]
  jaspTools::expect_snapshot_table(table, "correlation-table-hypothesis-correlated-negatively")
})

# test error handling
test_that("Analysis handles errors", {
  options <- jaspTools::analysisOptions("Correlation")
  options$pairwiseDisplay <- TRUE
  # the form does not accept a variable with fewer than 2 numeric values
  options$variables <- c("contNormal", "debMiss99")
  expectRejectedByForm(jaspTools::runAnalysis("Correlation", "debug.csv", options), "debMiss99")

  options$variables <- c("contNormal", "debSame")
  expectRejectedByForm(jaspTools::runAnalysis("Correlation", "debug.csv", options), "debSame")
})


test_that("Pearson's partial correlation correct", {
  # Validated against Field, A. Discovering Statistics (5th edition). Chapter 8.5
  options <- jaspTools::analysisOptions("Correlation")
  options$pairwiseDisplay <- TRUE
  options$variables <- c("Exam", "Anxiety")
  options$partialOutVariables <- c("Revise")

  results <- jaspTools::runAnalysis("Correlation", jaspTools::examplePath("Exam Anxiety.csv", source = "library"), options)
  table <- results[["results"]][["mainTable"]]
  jaspTools::expect_snapshot_table(table, "pearson-s-partial-correlation-correct")
})

test_that("Concordance function works", {
  # old r functions
  concordanceFunction <- function(i, j) {
    concordanceIndicator <- 0
    ij <- (j[2] - i[2]) * (j[1] - i[1])
    if (ij > 0) concordanceIndicator <- 1
    if (ij < 0) concordanceIndicator <- -1
    return(concordanceIndicator)
  }
  addConcordances <- function(x, y, i) {
    concordanceIndex <- 0
    for (k in 1:length(x)) {
      if (k != i) {
        concordanceIndex <- concordanceIndex + concordanceFunction(c(x[i], y[i]), c(x[k], y[k]))
      }
    }
    return(concordanceIndex)
  }
  concordanceVector <- function(x, y){
    n <- length(x)
    concordanceSumsVector <- numeric(n)
    for (i in 1:n) {
      concordanceSumsVector[i] <- addConcordances(x, y, i)
    }
    return(concordanceSumsVector)
  }

  x <- rnorm(10)
  y <- rnorm(10)

  testthat::expect_equal(
    concordanceVector(x, y),
    jaspRegression:::concordanceVector_cpp(x, y))
})

test_that("Bootstrapping results match", {
  options <- jaspTools::analysisOptions("Correlation")
  options$pearson <- options$spearman <- options$kendallsTauB <- TRUE
  options$ci <- TRUE
  options$ciLevel <- 0.9
  options$ciBootstrap <- TRUE
  options$ciBootstrapSamples <- 100
  options$pairwiseDisplay <- TRUE
  options$variables <- c("contNormal", "contcor1", "debMiss30")
  options$partialOutVariables <- c("contcor2", "contGamma")

  # jaspBase before jasp-stats/jaspBase#230 ran analyses with the legacy sample.kind "Rounding" unless this option
  # is FALSE; newer jaspBase ignores it. This way the bootstrap samples are the same with both.
  withr::local_options(jaspLegacyRngKind = FALSE)
  set.seed(1)
  results <- jaspTools::runAnalysis("Correlation", "debug.csv", options)

  snapshotTableNode <- results[["results"]][["mainTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "bootstrapping")
})

test_that("Bootstrapped correlation CIs respect one-sided alternatives", {
  baseOpts <- jaspTools::analysisOptions("Correlation")
  baseOpts$pearson <- baseOpts$spearman <- baseOpts$kendallsTauB <- TRUE
  baseOpts$ci <- TRUE
  baseOpts$ciBootstrap <- TRUE
  baseOpts$ciBootstrapSamples <- 100
  baseOpts$pairwiseDisplay <- TRUE
  baseOpts$variables <- c("contNormal", "contcor1")

  withr::local_options(jaspLegacyRngKind = FALSE)

  # A 90% one-sided CI bound equals the corresponding 80% two-sided CI bound under identical bootstrap draws.
  optsTwo <- baseOpts
  optsTwo$alternative <- "twoSided"
  optsTwo$ciLevel <- 0.8
  set.seed(1)
  resTwo <- jaspTools::runAnalysis("Correlation", "debug.csv", optsTwo)[["results"]][["mainTable"]][["data"]][[1]]

  optsGreater <- baseOpts
  optsGreater$alternative <- "greater"
  optsGreater$ciLevel <- 0.9
  set.seed(1)
  resGreater <- jaspTools::runAnalysis("Correlation", "debug.csv", optsGreater)[["results"]][["mainTable"]][["data"]][[1]]

  optsLess <- baseOpts
  optsLess$alternative <- "less"
  optsLess$ciLevel <- 0.9
  set.seed(1)
  resLess <- jaspTools::runAnalysis("Correlation", "debug.csv", optsLess)[["results"]][["mainTable"]][["data"]][[1]]

  for (prefix in c("pearson", "spearman", "kendall")) {
    loKey <- paste0(prefix, "_lower.ci")
    hiKey <- paste0(prefix, "_upper.ci")
    expect_equal(resGreater[[loKey]], resTwo[[loKey]], tolerance = 1e-12)
    expect_equal(resGreater[[hiKey]], 1)
    expect_equal(resLess[[loKey]], -1)
    expect_equal(resLess[[hiKey]], resTwo[[hiKey]], tolerance = 1e-12)
  }
})

