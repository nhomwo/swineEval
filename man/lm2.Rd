\encoding{UTF-8}
\name{lm2}
\alias{lm2}
\alias{lm2Est}
\alias{lm2.default}
\alias{summary.lm2}
\alias{print.summary_lm2}
\alias{predict.lm2}
\title{QR-Based Linear Regression Model for Swine Performance (S3)}
\usage{
lm2Est(x, y)

lm2(x, y, ...)

\method{lm2}{default}(x, y, ...)

\method{summary}{lm2}(object, ...)

\method{print}{summary_lm2}(x, ...)

\method{predict}{lm2}(object, newdata, ...)
}
\arguments{
\item{x}{Numeric design matrix (or a \code{summary_lm2} object for \code{print()}).}

\item{y}{Numeric response vector.}

\item{...}{Additional arguments passed to or from other methods.}

\item{object}{An object of class \code{"lm2"}.}

\item{newdata}{A numeric matrix of predictor values for prediction.}
}
\value{
\code{lm2Est()} returns a list with \code{coefficients}, \code{vcov},
\code{sigma}, and \code{df}. \code{lm2()} returns an S3 object of class
\code{"lm2"}. \code{summary.lm2()} returns an object of class
\code{"summary_lm2"}. \code{predict.lm2()} returns a numeric vector of
predicted values.
}
\description{
Fits an ordinary least squares linear model using QR decomposition and
provides standard S3 methods \code{summary()}, \code{print()}, and
\code{predict()}.
}
\examples{
set.seed(123)
n_pig <- 40
init_wt <- rnorm(n_pig, mean = 25, sd = 2.5)
adfi_kg <- rnorm(n_pig, mean = 2.25, sd = 0.20)
final_wt <- 15 + 1.15 * init_wt + 29.5 * adfi_kg + rnorm(n_pig, sd = 2.0)
X_mat <- cbind(Intercept = 1, InitialWt = init_wt, ADFI = adfi_kg)
fit <- lm2(X_mat, final_wt)
summary(fit)
predict(fit, newdata = cbind(Intercept = 1, InitialWt = 25, ADFI = 2.3))
}
