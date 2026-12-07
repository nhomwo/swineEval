\encoding{UTF-8}
\name{herd_audit_methods}
\alias{herd_audit_methods}
\alias{print.herd_audit_report}
\alias{as.data.frame.herd_audit_report}
\alias{print.herd_audit_batch_report}
\alias{summary.herd_audit_batch_report}
\alias{print.summary_herd_audit_batch_report}
\alias{as.data.frame.herd_audit_batch_report}
\title{S3 Methods for Herd Audit Reports}
\usage{
\method{print}{herd_audit_report}(x, ...)

\method{as.data.frame}{herd_audit_report}(x, row.names = NULL, optional = FALSE, ...)

\method{print}{herd_audit_batch_report}(x, ...)

\method{summary}{herd_audit_batch_report}(object, ...)

\method{print}{summary_herd_audit_batch_report}(x, ...)

\method{as.data.frame}{herd_audit_batch_report}(x, row.names = NULL, optional = FALSE, ...)
}
\arguments{
\item{x}{An audit report or summary object.}

\item{object}{A \code{"herd_audit_batch_report"} object.}

\item{row.names}{Optional row names for \code{as.data.frame()}.}

\item{optional}{Logical (unused).}

\item{...}{Additional arguments (unused).}
}
\value{
\code{print()} returns \code{x} invisibly. \code{summary()} returns a
\code{"summary_herd_audit_batch_report"} object. \code{as.data.frame()}
returns a \code{data.frame} of audited batch metrics and statuses.
}
\description{
Print, summarize, and coerce single-batch (\code{"herd_audit_report"}) and
multi-batch (\code{"herd_audit_batch_report"}) audit results.
}
