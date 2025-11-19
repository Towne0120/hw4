#include <Rcpp.h>
using namespace Rcpp;

// [[Rcpp::export]]
List simple_lm_cpp(NumericVector x, NumericVector y) {
  int n = x.size();
  if(n != y.size()) stop("x and y must have the same length");

  // Build design matrix X (column of 1s + x)
  NumericMatrix X(n, 2);
  for(int i = 0; i < n; i++) {
    X(i, 0) = 1.0;       // intercept
    X(i, 1) = x[i];      // predictor
  }

  // Compute t(X) %*% X
  NumericMatrix XtX(2, 2);
  for(int i = 0; i < 2; i++) {
    for(int j = 0; j < 2; j++) {
      double sum = 0.0;
      for(int k = 0; k < n; k++) {
        sum += X(k, i) * X(k, j);
      }
      XtX(i, j) = sum;
    }
  }

  // Compute t(X) %*% y
  NumericVector Xty(2);
  for(int i = 0; i < 2; i++) {
    double sum = 0.0;
    for(int k = 0; k < n; k++) {
      sum += X(k, i) * y[k];
    }
    Xty[i] = sum;
  }

  // Solve for beta: beta = solve(XtX) %*% Xty
  NumericMatrix XtX_inv = Rcpp::clone(XtX);
  Environment base("package:base");
  Function solve = base["solve"];
  NumericVector beta = as<NumericVector>(solve(XtX_inv, Xty));

  // Compute fitted values
  NumericVector y_hat(n);
  for(int i = 0; i < n; i++) {
    y_hat[i] = beta[0] + beta[1] * x[i];
  }

  // Compute residuals
  NumericVector residuals(n);
  for(int i = 0; i < n; i++) {
    residuals[i] = y[i] - y_hat[i];
  }

  // Compute R-squared
  double y_mean = mean(y);
  double ss_total = 0.0;
  double ss_res = 0.0;
  for(int i = 0; i < n; i++) {
    ss_total += pow(y[i] - y_mean, 2);
    ss_res += pow(residuals[i], 2);
  }
  double r_squared = 1.0 - ss_res / ss_total;

  // Return results as a named list
  return List::create(
    Named("coefficients") = beta,
    Named("fitted.values") = y_hat,
    Named("residuals") = residuals,
    Named("r_squared") = r_squared
  );
}

/*** R
# Example usage:
# x <- 1:10
# y <- 2 + 3*x + rnorm(10, 0, 0.5)
# model <- simple_lm_cpp(x, y)
# model$coefficients
***/


