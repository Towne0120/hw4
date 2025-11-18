library(testthat)
library(hw4)

test_that("simple_lm returns correct results", {
  x <- 1:10
  y <- 2 + 3*x
  model <- simple_lm(x, y)
  lm_fit <- lm(y ~ x)

  # Coefficients
  expect_equal(model$coefficients, coef(lm_fit))

  # Fitted values
  expect_equal(model$fitted.values, fitted(lm_fit))

  # R-squared
  expect_equal(model$r_squared, summary(lm_fit)$r.squared)
})
