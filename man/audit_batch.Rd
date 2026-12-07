\encoding{UTF-8}
\name{audit_batch}
\alias{audit_batch}
\title{Audit Swine Production Batches Against Benchmark Standards}
\usage{
audit_batch(x, ...)
}
\arguments{
\item{x}{A \code{\link{SwineBatch}} S7 object, a \code{data.frame}/tibble,
a \code{list} of \code{SwineBatch} objects, or a file path to an Excel
(\code{.xlsx}/\code{.xls}) or CSV (\code{.csv}) file.}

\item{...}{Additional benchmark and options arguments: \code{min_adg}
(default \code{0.85}), \code{max_fcr} (default \code{2.55}),
\code{max_mort} (default \code{3.0}), \code{sheet} (default \code{1} for
Excel files), and \code{skip_invalid} (default \code{FALSE}).}
}
\value{
For a single \code{SwineBatch}, returns an S3 object of class
\code{"herd_audit_report"}. For a \code{data.frame}, \code{list}, or file
path, returns an S3 object of class \code{"herd_audit_batch_report"}.
}
\description{
Evaluates swine production batches against configurable KPI benchmarks
(minimum ADG, maximum FCR, and maximum mortality percentage) and classifies
each batch as \code{"PASS"}, \code{"WARNING"}, or \code{"CRITICAL"}.
}
\examples{
b1 <- SwineBatch("B2026-01", "KU-01", 200, 196, 100, 25.0, 113.0, 43100)
b2 <- SwineBatch("B2026-02", "KU-01", 200, 188, 105, 25.0, 105.0, 43100)
print(audit_batch(b1))

df <- as.data.frame(b1, b2)
rep_df <- audit_batch(df)
print(rep_df)
summary(rep_df)
}
