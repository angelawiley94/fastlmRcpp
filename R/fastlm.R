#' Fast linear regression using a C++ backend
#'
#' @description
#' `fastlm()` fits a linear regression model using a C++ implementation of
#' the normal equations. The interface is intentionally similar to [stats::lm()].
#'
#' @param formula A model formula specifying the response and predictors.
#' @param data An optional `data.frame` containing the variables in the model.
#' @param ... Not used (included for future extensions).
#'
#' @return An object of class `"fastlm"` with components similar to `"lm"`:
#' \itemize{
#'   \item `coefficients` Estimated regression coefficients.
#'   \item `fitted.values` Fitted values.
#'   \item `residuals` Residuals.
#'   \item `sigma2` Residual variance estimate.
#'   \item `df.residual` Residual degrees of freedom.
#'   \item `X` Model matrix used in the fit.
#'   \item `terms` The model terms object (without response).
#'   \item `call` The matched call.
#' }
#'
#' @examples
#' set.seed(123)
#' n  <- 100
#' x1 <- rnorm(n)
#' x2 <- rnorm(n)
#' y  <- 1 + 2 * x1 - 3 * x2 + rnorm(n, sd = 0.5)
#' dat <- data.frame(y, x1, x2)
#'
#' fit_fast <- fastlm(y ~ x1 + x2, data = dat)
#' fit_lm   <- lm(y ~ x1 + x2, data = dat)
#'
#' coef(fit_fast)
#' all.equal(unname(coef(fit_fast)), unname(coef(fit_lm)), tolerance = 1e-6)
#'
#' @export
fastlm <- function(formula, data, ...) {
  call <- match.call()
  
  # Build terms object and model frame
  trms <- stats::terms(formula, data = data)
  mf   <- stats::model.frame(trms, data = data)
  
  y <- stats::model.response(mf)
  X <- stats::model.matrix(trms, mf)
  
  res_cpp <- fastlm_fit_cpp(X, as.numeric(y))
  
  out <- list(
    coefficients  = res_cpp$coef,
    fitted.values = res_cpp$fitted,
    residuals     = res_cpp$resid,
    sigma2        = res_cpp$sigma2,
    df.residual   = res_cpp$df_residual,
    X             = X,
    terms         = stats::delete.response(trms),  # predictors only
    call          = call
  )
  class(out) <- "fastlm"
  out
}

#' Print method for `fastlm` objects
#'
#' @param x An object of class `"fastlm"`.
#' @param ... Additional arguments (ignored).
#'
#' @export
print.fastlm <- function(x, ...) {
  cat("Call:\n")
  print(x$call)
  cat("\nCoefficients:\n")
  print(x$coefficients)
  invisible(x)
}

#' Summary method for `fastlm` objects
#'
#' @param object An object of class `"fastlm"`.
#' @param ... Additional arguments (ignored).
#'
#' @return An object of class `"summary.fastlm"`, containing
#'   coefficient table, residual variance, and degrees of freedom.
#' @export
summary.fastlm <- function(object, ...) {
  XtX_inv <- solve(crossprod(object$X))
  se      <- sqrt(diag(object$sigma2 * XtX_inv))
  tval    <- object$coefficients / se
  
  coef_tab <- cbind(
    Estimate     = object$coefficients,
    `Std. Error` = se,
    `t value`    = tval
  )
  
  ans <- list(
    coefficients = coef_tab,
    sigma2       = object$sigma2,
    df.residual  = object$df.residual,
    call         = object$call
  )
  class(ans) <- "summary.fastlm"
  ans
}

#' @importFrom stats printCoefmat
#' @export
print.summary.fastlm <- function(x, ...) {
  cat("Call:\n")
  print(x$call)
  cat("\nCoefficients:\n")
  printCoefmat(x$coefficients)
  cat("\nResidual variance:", format(x$sigma2, digits = 4),
      "on", x$df.residual, "degrees of freedom\n")
  invisible(x)
}
#' Predict method for `fastlm` objects
#'
#' @param object A `"fastlm"` fit object.
#' @param newdata Optional `data.frame` with predictors for prediction.
#' @param ... Additional arguments (ignored).
#'
#' @return A numeric vector of predictions.
#' @export
predict.fastlm <- function(object, newdata = NULL, ...) {
  if (is.null(newdata)) {
    return(object$fitted.values)
  }
  
  # Use stored terms without response
  Xnew <- stats::model.matrix(object$terms, newdata)
  as.vector(Xnew %*% object$coefficients)
}

#' Simulate data from a simple linear regression model
#'
#' @param n Sample size.
#' @param beta True coefficient vector (including intercept).
#' @param sigma Error standard deviation.
#'
#' @return A list with components `X`, `y`, and `data`, where
#'   `data` is a `data.frame` suitable for use with [fastlm()] or [stats::lm()].
#'
#' @examples
#' set.seed(1)
#' sim <- simulate_lm(n = 100, beta = c(1, 2, -3), sigma = 1)
#' head(sim$data)
#'
#' fit_fast <- fastlm(y ~ x1 + x2, data = sim$data)
#' fit_lm   <- lm(y ~ x1 + x2, data = sim$data)
#'
#' all.equal(unname(coef(fit_fast)), unname(coef(fit_lm)), tolerance = 1e-6)
#'
#' @export
simulate_lm <- function(n = 200, beta = c(1, 2, -3), sigma = 1) {
  p <- length(beta) - 1L
  X <- matrix(stats::rnorm(n * p), nrow = n, ncol = p)
  colnames(X) <- paste0("x", seq_len(p))
  eta <- beta[1] + X %*% beta[-1]
  y   <- as.numeric(eta + stats::rnorm(n, sd = sigma))
  dat <- data.frame(y, X)
  list(X = X, y = y, data = dat)
}