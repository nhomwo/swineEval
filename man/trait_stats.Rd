\encoding{UTF-8}
\name{trait_stats}
\alias{trait_stats}
\alias{as.binomial}
\alias{as.normal}
\alias{stats}
\alias{stats.binomial}
\alias{stats.normal}
\alias{stats.default}
\alias{print.trait_stats}
\title{Distribution-Aware Livestock Trait Constructors and Statistics (S3)}
\usage{
as.binomial(x)

as.normal(x)

stats(x, ...)

\method{stats}{binomial}(x, ...)

\method{stats}{normal}(x, ...)

\method{stats}{default}(x, ...)

\method{print}{trait_stats}(x, ...)
}
\arguments{
\item{x}{A numeric vector of observations (for \code{as.binomial()}, values
must be 0 or 1), or a \code{trait_stats} object for \code{print()}.}

\item{...}{Additional arguments passed to methods.}
}
\value{
\code{as.binomial()} and \code{as.normal()} return \code{x} with S3 class
\code{"binomial"} or \code{"normal"}. \code{stats()} returns an S3 object of
class \code{"trait_stats"}.
}
\description{
Tags numeric observations with explicit distribution classes
(\code{"binomial"} or \code{"normal"}) so that \code{stats()} dispatches the
appropriate statistical formulas and prevents statistical misuse.
}
\examples{
set.seed(2026)
surv <- as.binomial(rbinom(100, size = 1, prob = 0.96))
adg  <- as.normal(rnorm(100, mean = 0.87, sd = 0.08))
stats(surv)
stats(adg)
}
