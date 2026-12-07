\encoding{UTF-8}
\name{SwineBatch}
\alias{SwineBatch}
\title{S7 Class for Swine Production Batch Records}
\usage{
SwineBatch(
  batch_id = character(0),
  farm_id = character(0),
  n_start = numeric(0),
  n_end = numeric(0),
  days = numeric(0),
  initial_wt = numeric(0),
  final_wt = numeric(0),
  total_feed = numeric(0)
)
}
\arguments{
\item{batch_id}{Character scalar. Unique batch identifier.}

\item{farm_id}{Character scalar. Farm identifier.}

\item{n_start}{Numeric scalar. Number of pigs placed at start (> 0).}

\item{n_end}{Numeric scalar. Number of pigs remaining at end (0 <= n_end <= n_start).}

\item{days}{Numeric scalar. Rearing duration in days (> 0).}

\item{initial_wt}{Numeric scalar. Average initial body weight in kg (> 0).}

\item{final_wt}{Numeric scalar. Average final body weight in kg (> initial_wt).}

\item{total_feed}{Numeric scalar. Total feed consumed by the batch in kg (> 0).}
}
\value{
An S7 object of class \code{SwineBatch} with dynamic read-only properties
\code{adg}, \code{total_gain}, \code{fcr}, \code{adfi}, and
\code{mortality_pct}. Also supports \code{as.data.frame(b1, b2, ...)}.
}
\description{
Creates a validated S7 object representing a finishing swine production batch,
with automatic read-only dynamic properties for ADG, total gain, FCR, ADFI,
and mortality percentage.
}
\examples{
b1 <- SwineBatch(
  batch_id = "B2026-01", farm_id = "KU-KPS-01",
  n_start = 200, n_end = 196, days = 100,
  initial_wt = 25.0, final_wt = 112.5, total_feed = 43500
)
b2 <- SwineBatch(
  batch_id = "B2026-02", farm_id = "KU-KPS-01",
  n_start = 200, n_end = 192, days = 104,
  initial_wt = 25.0, final_wt = 110.0, total_feed = 43000
)
as.data.frame(b1, b2)
}
