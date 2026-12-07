\encoding{UTF-8}
\name{swineEval}
\alias{swineEval}
\alias{eval_performance}
\title{Evaluate Swine Production Performance by Batch or Farm with SD and \%CV}
\usage{
eval_performance(
  x,
  by = c("batch_id", "farm_id"),
  level = NULL,
  sheet = 1,
  validate = TRUE,
  skip_invalid = FALSE,
  ...
)

swineEval(
  x,
  by = c("batch_id", "farm_id"),
  level = NULL,
  sheet = 1,
  validate = TRUE,
  skip_invalid = FALSE,
  ...
)
}
\arguments{
\item{x}{A \code{data.frame}/tibble, a file path to an Excel
(\code{.xlsx}/\code{.xls}) or CSV (\code{.csv}) file, a single
\code{\link{SwineBatch}} object, or a \code{list} of \code{SwineBatch}
objects.}

\item{by}{Character scalar specifying the grouping level: \code{"batch_id"}
(default) or \code{"farm_id"}.}

\item{level}{Optional alias for \code{by} (\code{"batch_id"} or \code{"farm_id"}).}

\item{sheet}{Sheet name or index when \code{x} is an Excel file path
(default \code{1}).}

\item{validate}{Logical. If \code{TRUE} (default), validates records via
\code{\link{SwineBatch}}.}

\item{skip_invalid}{Logical. If \code{TRUE}, skips rows failing S7 validation
instead of throwing an error (default \code{FALSE}).}

\item{...}{Additional \code{\link{SwineBatch}} objects (when \code{x} is a
\code{SwineBatch}) or arguments passed to the underlying file reader.}
}
\value{
An S3 object of class \code{"swine_performance_report"} containing
\code{performance}, \code{batch_performance}, and \code{farm_summary} (with
farm-level Mean, SD, and \%CV across batches).
}
\description{
Computes production performance metrics (\code{ADG}, \code{FCR}, \code{ADFI},
and \code{Mortality_Pct}) grouped by either \code{"batch_id"} or
\code{"farm_id"}, together with farm-level dispersion statistics
(\code{Mean}, \code{SD}, and \code{\%CV}) across batches within each farm.
}
\examples{
b1 <- SwineBatch("B2026-01", "KU-01", 200, 196, 100, 25.0, 113.0, 43100)
b2 <- SwineBatch("B2026-02", "KU-01", 200, 190, 105, 25.0, 108.0, 43100)
b3 <- SwineBatch("B2026-03", "KU-02", 200, 194, 102, 25.0, 111.0, 43500)
df <- as.data.frame(b1, b2, b3)

res_batch <- swineEval(df, by = "batch_id")
print(res_batch)
res_batch$farm_summary

res_farm <- swineEval(df, by = "farm_id")
print(res_farm)
as.data.frame(res_farm)
}
