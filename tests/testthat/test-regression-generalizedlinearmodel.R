context("Generalized Linear Model (unit)")

# Unit tests for internal helper functions. These call the functions directly
# so they stay fast and do not require runAnalysis.

test_that("Test that .glmCheckDataErrors requires a positive dependent variable for the Gamma and Inverse Gaussian families", {
  options <- list(dependent = "y", covariates = list(), factors = list(), weights = "", interceptTerm = TRUE)

  for (family in c("gamma", "inverseGaussian")) {
    options$family <- family
    expect_error(
      jaspRegression:::.glmCheckDataErrors(data.frame(y = c(1.2, 0, 3.4)), options),
      "require the dependent variable to be positive",
      class = "validationError"
    )
    expect_no_error(jaspRegression:::.glmCheckDataErrors(data.frame(y = c(1.2, 0.5, 3.4)), options))
  }
})

test_that("residual labels translate complete phrases and preserve predictor names", {
  label <- jaspRegression:::.glmResidualLabel
  translations <- c(
    "Standardized deviance residual" = "deviance axis",
    "Standardized Pearson residual" = "Pearson axis",
    "Standardized quantile residual" = "quantile axis",
    "Standardized deviance residuals vs. %1$s" = "deviance versus %1$s",
    "Standardized Pearson residuals vs. %1$s" = "Pearson versus %1$s",
    "Standardized quantile residuals vs. %1$s" = "quantile versus %1$s"
  )
  lookup <- new.env(parent = environment(label))
  lookup$gettext <- function(message) {
    if (!message %in% names(translations)) stop("Unexpected fragmented translation key")
    unname(translations[[message]])
  }
  lookup$gettextf <- function(fmt, ...) sprintf(lookup$gettext(fmt), ...)
  environment(label) <- lookup

  for (type in c("deviance", "Pearson", "quantile")) {
    expect_identical(label(type, "axis"), paste(type, "axis"))
    for (predictor in c("Pearson", "Residual", "correlation", "column %1$s", "a:b"))
      expect_identical(label(type, "predictor", predictor), paste(type, "versus", predictor))
  }
})
