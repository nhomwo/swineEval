#' QR-Based Linear Regression Model for Swine Performance (S3)
#'
#' Fits an ordinary least squares linear model using QR decomposition and
#' provides standard S3 methods \code{summary()}, \code{print()}, and
#' \code{predict()}.
#'
#' @param x Numeric design matrix (including an intercept column if desired).
#' @param y Numeric response vector.
#' @param object An object of class \code{"lm2"}.
#' @param newdata A numeric matrix of predictor values for prediction.
#' @param ... Additional arguments passed to or from other methods.
#'
#' @return \code{lm2Est()} returns a list with \code{coefficients}, \code{vcov},
#'   \code{sigma}, and \code{df}. \code{lm2()} returns an S3 object of class
#'   \code{"lm2"}. \code{summary.lm2()} returns an object of class
#'   \code{"summary_lm2"}. \code{predict.lm2()} returns a numeric vector of
#'   predicted values.
#' @importFrom stats pt printCoefmat predict
#' @name lm2
#' @examples
#' set.seed(123)
#' n_pig <- 40
#' init_wt <- rnorm(n_pig, mean = 25, sd = 2.5)
#' adfi_kg <- rnorm(n_pig, mean = 2.25, sd = 0.20)
#' final_wt <- 15 + 1.15 * init_wt + 29.5 * adfi_kg + rnorm(n_pig, sd = 2.0)
#' X_mat <- cbind(Intercept = 1, InitialWt = init_wt, ADFI = adfi_kg)
#' fit <- lm2(X_mat, final_wt)
#' summary(fit)
#' predict(fit, newdata = cbind(Intercept = 1, InitialWt = 25, ADFI = 2.3))
NULL

#' @rdname lm2
#' @export
lm2Est <- function(x, y) {
  qx <- qr(x)
  coef <- solve.qr(qx, y)
  df <- nrow(x) - ncol(x)
  sigma2 <- sum((y - x %*% coef)^2) / df
  vcov <- sigma2 * chol2inv(qx$qr)
  colnames(vcov) <- rownames(vcov) <- colnames(x)
  list(coefficients = coef, vcov = vcov, sigma = sqrt(sigma2), df = df)
}

#' @rdname lm2
#' @export
lm2 <- function(x, y, ...) {
  UseMethod("lm2")
}

#' @rdname lm2
#' @export
lm2.default <- function(x, y, ...) {
  x <- as.matrix(x)
  if (is.null(colnames(x))) {
    colnames(x) <- paste0("X", seq_len(ncol(x)))
  }
  y <- as.numeric(y)
  est <- lm2Est(x, y)
  est$fitted.values <- as.vector(x %*% est$coefficients)
  est$residuals <- y - est$fitted.values
  est$r.squared <- 1 - sum(est$residuals^2) / sum((y - mean(y))^2)
  est$call <- match.call()
  class(est) <- "lm2"
  est
}

#' @rdname lm2
#' @export
summary.lm2 <- function(object, ...) {
  se <- sqrt(diag(object$vcov))
  tval <- object$coefficients / se
  tab <- cbind(
    Estimate = object$coefficients,
    StdErr   = se,
    t.value  = tval,
    p.value  = 2 * stats::pt(-abs(tval), df = object$df)
  )
  res <- list(
    call         = object$call,
    coefficients = tab,
    sigma        = object$sigma,
    r.squared    = object$r.squared,
    df           = object$df
  )
  class(res) <- "summary_lm2"
  res
}

#' @rdname lm2
#' @export
print.summary_lm2 <- function(x, ...) {
  cat("=== ผลการวิเคราะห์แบบจำลองเชิงเส้นฝูงสุกร (lm2) ===\n")
  cat("Call:\n")
  print(x$call)
  cat("\nCoefficients:\n")
  stats::printCoefmat(x$coefficients, P.value = TRUE, has.Pvalue = TRUE)
  cat(sprintf(
    "\nResidual Std. Error: %.4f (df = %d) | R-squared: %.4f\n",
    x$sigma, x$df, x$r.squared
  ))
  invisible(x)
}

#' @rdname lm2
#' @export
predict.lm2 <- function(object, newdata, ...) {
  x_new <- as.matrix(newdata)
  as.vector(x_new %*% object$coefficients)
}
