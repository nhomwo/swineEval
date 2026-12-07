\encoding{UTF-8}
\name{read_swine_data}
\alias{read_swine_data}
\alias{read_swine_excel}
\alias{as_swine_batches}
\title{Read and Validate Swine Performance Data from Excel or CSV Files}
\usage{
read_swine_excel(
  path,
  sheet = 1,
  validate = TRUE,
  as_batches = FALSE,
  skip_invalid = FALSE,
  ...
)

read_swine_data(
  path,
  sheet = 1,
  validate = TRUE,
  as_batches = FALSE,
  skip_invalid = FALSE,
  ...
)

as_swine_batches(x, skip_invalid = FALSE)
}
\arguments{
\item{path}{Character scalar. Path to an Excel (\code{.xlsx}/\code{.xls}) or
CSV (\code{.csv}) file.}

\item{sheet}{Sheet name or index to read for Excel files (default \code{1}).}

\item{validate}{Logical. If \code{TRUE} (default), validates each row through
\code{\link{SwineBatch}}.}

\item{as_batches}{Logical. If \code{TRUE}, returns a list of
\code{\link{SwineBatch}} objects instead of a \code{data.frame}.}

\item{skip_invalid}{Logical. If \code{TRUE}, skips rows failing validation
instead of raising an error.}

\item{...}{Additional arguments passed to the underlying reader function.}

\item{x}{A \code{data.frame} or tibble containing swine batch records.}
}
\value{
A cleaned \code{data.frame} (default) or a list of \code{\link{SwineBatch}}
objects.
}
\description{
Imports swine batch production records from Excel or CSV files, trims whitespace
around column headers (such as \code{" initial_wt "} or \code{"total_feed "}),
coerces numeric fields, drops blank rows, and validates records with
\code{\link{SwineBatch}}.
}
\examples{
sample_xlsx <- system.file("extdata", "pig_performance.xlsx", package = "swineEval")
if (nzchar(sample_xlsx) && requireNamespace("readxl", quietly = TRUE)) {
  df <- read_swine_excel(sample_xlsx)
  head(df)
}
}
