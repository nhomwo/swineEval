\encoding{UTF-8}
\name{HerdAuditLogger}
\alias{HerdAuditLogger}
\title{R6 Stateful Audit Logger Across Multiple Swine Batches}
\format{
An \code{\link[R6]{R6Class}} generator object.
}
\description{
Stores and audits multiple \code{\link{SwineBatch}} instances in place using
R6 reference semantics, supporting single batches, data frames, and Excel/CSV
imports.
}
\section{Public fields}{
\describe{
\item{\code{farm_name}}{Character name of the farm complex.}
}
}
\section{Methods}{
\describe{
\item{\code{new(farm_name)}}{Create a new \code{HerdAuditLogger} instance.}
\item{\code{log_batch(batch, min_adg = 0.85, max_fcr = 2.55, max_mort = 3.0)}}{Audit a \code{SwineBatch} object and store the report.}
\item{\code{log_data_frame(df, min_adg = 0.85, max_fcr = 2.55, max_mort = 3.0, skip_invalid = FALSE)}}{Audit and store all rows from a \code{data.frame}.}
\item{\code{log_from_excel(path, sheet = 1, min_adg = 0.85, max_fcr = 2.55, max_mort = 3.0, skip_invalid = FALSE)}}{Import an Excel or CSV file, audit all rows, and store results.}
\item{\code{to_data_frame()}}{Export all logged audit reports as a \code{data.frame}.}
\item{\code{get_alerts()}}{Return only batches with \code{"WARNING"} or \code{"CRITICAL"} status.}
}
}
\examples{
logger <- HerdAuditLogger$new("KU-KPS Swine Complex")
b1 <- SwineBatch("B2026-01", "KU-01", 200, 196, 100, 25.0, 112.5, 43500)
b2 <- SwineBatch("B2026-02", "KU-01", 200, 188, 105, 24.5, 101.0, 42800)
logger$log_batch(b1)
logger$log_batch(b2)
logger$to_data_frame()
logger$get_alerts()
}
