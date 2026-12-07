\encoding{UTF-8}
\name{swine_performance_methods}
\alias{swine_performance_methods}
\alias{print.swine_performance_report}
\alias{summary.swine_performance_report}
\alias{as.data.frame.swine_performance_report}
\title{S3 Methods for Swine Performance Reports}
\usage{
\method{print}{swine_performance_report}(x, ...)

\method{summary}{swine_performance_report}(object, ...)

\method{as.data.frame}{swine_performance_report}(x, row.names = NULL, optional = FALSE, ...)
}
\arguments{
\item{x, object}{A \code{"swine_performance_report"} object.}

\item{row.names}{Optional row names for \code{as.data.frame()}.}

\item{optional}{Logical (unused).}

\item{...}{Additional arguments (unused).}
}
\value{
\code{print()} returns \code{x} invisibly. \code{summary()} returns the
farm-level summary \code{data.frame} containing Mean, SD, and \%CV.
\code{as.data.frame()} returns the evaluated performance \code{data.frame}.
}
\description{
Print, summarize, and coerce \code{"swine_performance_report"} objects
returned by \code{\link{swineEval}} and \code{\link{eval_performance}}.
}
