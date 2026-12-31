test_that("one-sided correlation footnotes translate complete sentences", {
  footnote <- jaspRegression:::.getBfTableSidedFootnote
  translations <- c(
    "For all tests, the alternative hypothesis specifies that the correlation is positive." = "positive correlation footnote",
    "For all tests, the alternative hypothesis specifies that the correlation is negative." = "negative correlation footnote"
  )
  lookup <- new.env(parent = environment(footnote))
  lookup$gettext <- function(message) {
    if (message %in% names(translations)) unname(translations[[message]]) else message
  }
  lookup$gettextf <- function(fmt, ...) sprintf(lookup$gettext(fmt), ...)
  environment(footnote) <- lookup

  expect_identical(footnote("greater", "correlation"), "positive correlation footnote")
  expect_identical(footnote("less", "correlation"), "negative correlation footnote")
})
