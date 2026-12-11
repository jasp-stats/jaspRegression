context("Logistic Regression (unit)")

# Unit tests for internal helper functions. These call the internal functions directly so they stay fast and do not
# require runAnalysis.

test_that("Test that .stdEst standardizes the covariates whatever the order of the predictors", {
  # jasp-stats/jasp-issues#4751: with a factor before a covariate, the standardized estimates came out in the wrong
  # order, so the table showed them in the rows of other predictors
  data    <- datasets::infert # outcome case, factor education, covariates age and spontaneous
  dataStd <- data
  dataStd$age         <- as.numeric(scale(data$age))
  dataStd$spontaneous <- as.numeric(scale(data$spontaneous))

  stdEst <- function(formula)
    jaspRegression:::.stdEst(stats::glm(formula, family = "binomial", data = data), type = "X")
  stdEstByHand <- function(formula)
    stats::coef(stats::glm(formula, family = "binomial", data = dataStd))

  expect_equal(stdEst(case ~ education + age + spontaneous), stdEstByHand(case ~ education + age + spontaneous))
  expect_equal(stdEst(case ~ age + education + spontaneous), stdEstByHand(case ~ age + education + spontaneous))
  expect_equal(stdEst(case ~ education * age),               stdEstByHand(case ~ education * age))
  expect_equal(stdEst(case ~ age + spontaneous + education), stdEstByHand(case ~ age + spontaneous + education))
})
