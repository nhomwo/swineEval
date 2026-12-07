#' Distribution-Aware Livestock Trait Constructors and Statistics (S3)
#'
#' Tags numeric observations with explicit distribution classes (\code{"binomial"}
#' or \code{"normal"}) so that \code{stats()} dispatches the appropriate
#' statistical formulas and prevents statistical misuse.
#'
#' @param x A numeric vector of observations. For \code{as.binomial()}, all
#'   values must be 0 or 1.
#' @param ... Additional arguments passed to methods.
#'
#' @return \code{as.binomial()} and \code{as.normal()} return \code{x} with S3
#'   class \code{"binomial"} or \code{"normal"}. \code{stats()} returns an S3
#'   object of class \code{"trait_stats"}.
#' @importFrom stats sd
#' @name trait_stats
#' @examples
#' set.seed(2026)
#' surv <- as.binomial(rbinom(100, size = 1, prob = 0.96))
#' adg  <- as.normal(rnorm(100, mean = 0.87, sd = 0.08))
#' stats(surv)
#' stats(adg)
NULL

#' @rdname trait_stats
#' @export
as.binomial <- function(x) {
  if (!is.numeric(x) || any(is.na(x)) || !all(x %in% c(0, 1))) {
    stop("ข้อมูลคลาส binomial ต้องมีค่าเป็น 0 หรือ 1 เท่านั้น")
  }
  class(x) <- "binomial"
  x
}

#' @rdname trait_stats
#' @export
as.normal <- function(x) {
  if (!is.numeric(x)) {
    stop("ข้อมูลคลาส normal ต้องเป็นตัวเลข (numeric) เท่านั้น")
  }
  class(x) <- "normal"
  x
}

#' @rdname trait_stats
#' @export
stats <- function(x, ...) {
  UseMethod("stats")
}

#' @rdname trait_stats
#' @export
stats.binomial <- function(x, ...) {
  n <- length(x)
  p <- mean(x)
  mu <- n * p
  sigma <- sqrt(n * p * (1 - p))
  res <- list(
    distribution = "Binomial",
    n = n,
    prob = p,
    mu = mu,
    sigma = sigma
  )
  class(res) <- "trait_stats"
  res
}

#' @rdname trait_stats
#' @export
stats.normal <- function(x, ...) {
  n <- length(x)
  mu <- mean(x)
  sigma <- stats::sd(x)
  res <- list(
    distribution = "Normal",
    n = n,
    mu = mu,
    sigma = sigma,
    cv_pct = if (mu != 0) (sigma / mu) * 100 else NA_real_
  )
  class(res) <- "trait_stats"
  res
}

#' @rdname trait_stats
#' @export
stats.default <- function(x, ...) {
  stop("Error: ไม่รองรับชนิดข้อมูลนี้ในการคำนวณสถิติ กรุณาระบุ as.binomial() หรือ as.normal()")
}

#' @rdname trait_stats
#' @export
print.trait_stats <- function(x, ...) {
  cat(sprintf("=== Livestock Trait Statistics (%s) ===\n", x$distribution))
  cat(sprintf("n     : %d\n", x$n))
  if (!is.null(x$prob)) {
    cat(sprintf("prob  : %.4f\n", x$prob))
  }
  cat(sprintf("mu    : %.4f\n", x$mu))
  cat(sprintf("sigma : %.4f\n", x$sigma))
  if (!is.null(x$cv_pct)) {
    cat(sprintf("CV(%%) : %.2f%%\n", x$cv_pct))
  }
  invisible(x)
}
