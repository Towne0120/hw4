library(Rcpp)

#' Simple Linear Regression
#'
#' Fits a simple linear regression model with one predictor.
#'
#' @param x Numeric vector of predictor values
#' @param y Numeric vector of response values
#' @return A list containing coefficients, fitted values, residuals, and R-squared
#' @examples
#' x <- 1:10
#' y <- 2 + 3*x + rnorm(10, 0, 0.5)
#' model <- simple_lm(x, y)
#' model$coefficients
#' @export
simple_lm <- function(x, y) {
  X <- cbind(1, x)
  beta <- solve(t(X) %*% X) %*% t(X) %*% y
  y_hat <- X %*% beta
  residuals <- y - y_hat
  ss_total <- sum((y - mean(y))^2)
  ss_res <- sum(residuals^2)
  r_squared <- 1 - ss_res / ss_total

  coef_names <- c("(Intercept)", "x")
  fitted_names <- paste0(1:length(y))

  list(
    coefficients = setNames(as.vector(beta), coef_names),
    fitted.values = setNames(as.vector(y_hat), fitted_names),
    residuals = setNames(as.vector(residuals), fitted_names),
    r_squared = r_squared
  )
}
