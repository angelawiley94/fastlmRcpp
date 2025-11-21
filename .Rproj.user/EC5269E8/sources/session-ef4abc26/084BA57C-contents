#include <Rcpp.h>
using namespace Rcpp;

// [[Rcpp::export]]
NumericVector gauss_solve_cpp(NumericMatrix A, NumericVector b) {
  int n = A.nrow();
  
  // Work on copies so we don't modify the originals
  NumericMatrix M(clone(A));
  NumericVector x(clone(b));
  
  // Forward elimination
  for (int k = 0; k < n - 1; ++k) {
    
    // Pivoting (very simple: no row swaps, assume X'X is well-conditioned)
    double pivot = M(k, k);
    if (pivot == 0.0) {
      stop("Zero pivot encountered in gauss_solve_cpp");
    }
    
    for (int i = k + 1; i < n; ++i) {
      double factor = M(i, k) / pivot;
      
      // Update row i
      for (int j = k; j < n; ++j) {
        M(i, j) -= factor * M(k, j);
      }
      x[i] -= factor * x[k];
    }
  }
  
  // Back substitution
  NumericVector beta(n);
  for (int i = n - 1; i >= 0; --i) {
    double sum = x[i];
    for (int j = i + 1; j < n; ++j) {
      sum -= M(i, j) * beta[j];
    }
    if (M(i, i) == 0.0) {
      stop("Zero diagonal element in back substitution");
    }
    beta[i] = sum / M(i, i);
  }
  
  return beta;
}

// [[Rcpp::export]]
List fastlm_fit_cpp(NumericMatrix X, NumericVector y) {
  int n = X.nrow();
  int p = X.ncol();
  
  // Compute XtX = X'X and Xty = X'y
  NumericMatrix XtX(p, p);
  NumericVector Xty(p);
  
  for (int j = 0; j < p; ++j) {
    for (int k = 0; k < p; ++k) {
      double sum = 0.0;
      for (int i = 0; i < n; ++i) {
        sum += X(i, j) * X(i, k);
      }
      XtX(j, k) = sum;
    }
  }
  
  for (int j = 0; j < p; ++j) {
    double sum = 0.0;
    for (int i = 0; i < n; ++i) {
      sum += X(i, j) * y[i];
    }
    Xty[j] = sum;
  }
  
  // Solve XtX * beta = Xty
  NumericVector coef = gauss_solve_cpp(XtX, Xty);
  
  // Compute fitted values and residuals
  NumericVector fitted(n);
  NumericVector resid(n);
  
  for (int i = 0; i < n; ++i) {
    double mu = 0.0;
    for (int j = 0; j < p; ++j) {
      mu += X(i, j) * coef[j];
    }
    fitted[i] = mu;
    resid[i] = y[i] - mu;
  }
  
  // Residual sum of squares and sigma^2
  double rss = 0.0;
  for (int i = 0; i < n; ++i) {
    rss += resid[i] * resid[i];
  }
  double sigma2 = rss / (n - p);
  
  return List::create(
    _["coef"]        = coef,
    _["fitted"]      = fitted,
    _["resid"]       = resid,
    _["sigma2"]      = sigma2,
    _["df_residual"] = n - p
  );
}