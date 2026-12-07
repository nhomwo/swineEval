#' Read and Validate Swine Performance Data from Excel or CSV Files
#'
#' Imports swine batch production records from an Excel workbook
#' (\code{.xlsx}/\code{.xls}) or CSV file, automatically trims leading/trailing
#' whitespace from column headers (e.g. \code{" initial_wt "} or
#' \code{"total_feed "}), coerces numeric columns, removes empty rows, and
#' optionally validates each row through \code{\link{SwineBatch}}.
#'
#' @param path Character scalar. Path to an Excel (\code{.xlsx}/\code{.xls}) or
#'   CSV (\code{.csv}) file.
#' @param sheet Sheet name or index to read for Excel files (default \code{1}).
#' @param validate Logical. If \code{TRUE} (default), validates each row with
#'   \code{\link{SwineBatch}}.
#' @param as_batches Logical. If \code{TRUE}, returns a list of
#'   \code{\link{SwineBatch}} S7 objects instead of a \code{data.frame}.
#' @param skip_invalid Logical. If \code{TRUE}, skips rows failing S7
#'   validation instead of throwing an error (default \code{FALSE}).
#' @param ... Additional arguments passed to \code{readxl::read_excel()},
#'   \code{openxlsx::read.xlsx()}, or \code{utils::read.csv()}.
#'
#' @return A cleaned \code{data.frame} (default) or a list of
#'   \code{\link{SwineBatch}} objects when \code{as_batches = TRUE}.
#' @importFrom utils read.csv
#' @name read_swine_data
#' @examples
#' sample_xlsx <- system.file("extdata", "pig_performance.xlsx", package = "swineEval")
#' if (nzchar(sample_xlsx) && requireNamespace("readxl", quietly = TRUE)) {
#'   df <- read_swine_excel(sample_xlsx)
#'   head(df)
#' }
NULL

.required_swine_cols <- function() {
  c("batch_id", "farm_id", "n_start", "n_end", "days",
    "initial_wt", "final_wt", "total_feed")
}

.clean_numeric_col <- function(v) {
  if (is.numeric(v)) return(as.numeric(v))
  v_chr <- gsub(",", "", trimws(as.character(v)))
  v_chr[v_chr == ""] <- NA_character_
  suppressWarnings(as.numeric(v_chr))
}

# Normalize column names and types of any swine performance data.frame / tibble
.normalize_swine_df <- function(x) {
  df <- as.data.frame(x, stringsAsFactors = FALSE)
  raw_names <- names(df)
  clean_names <- tolower(gsub("\\s+", "_", trimws(raw_names)))
  names(df) <- clean_names

  req_cols <- .required_swine_cols()
  missing_cols <- setdiff(req_cols, names(df))
  if (length(missing_cols) > 0L) {
    stop(sprintf(
      "ไม่พบคอลัมน์ที่จำเป็นในตารางข้อมูล: %s (คอลัมน์ที่มีอยู่: %s)",
      paste(missing_cols, collapse = ", "),
      paste(raw_names, collapse = ", ")
    ))
  }

  # Drop completely blank rows (common at bottom of Excel sheets)
  if (nrow(df) > 0L) {
    is_blank_row <- apply(df[, req_cols, drop = FALSE], 1L, function(r) {
      all(is.na(r) | trimws(as.character(r)) == "")
    })
    df <- df[!is_blank_row, , drop = FALSE]
  }

  if (nrow(df) == 0L) {
    rownames(df) <- NULL
    return(df)
  }

  df$batch_id   <- trimws(as.character(df$batch_id))
  df$farm_id    <- trimws(as.character(df$farm_id))
  df$n_start    <- .clean_numeric_col(df$n_start)
  df$n_end      <- .clean_numeric_col(df$n_end)
  df$days       <- .clean_numeric_col(df$days)
  df$initial_wt <- .clean_numeric_col(df$initial_wt)
  df$final_wt   <- .clean_numeric_col(df$final_wt)
  df$total_feed <- .clean_numeric_col(df$total_feed)
  rownames(df)  <- NULL
  df
}

#' Convert a Data Frame to a List of Validated SwineBatch Objects
#'
#' @param x A \code{data.frame} (or tibble) containing the required swine batch
#'   columns (\code{batch_id}, \code{farm_id}, \code{n_start}, \code{n_end},
#'   \code{days}, \code{initial_wt}, \code{final_wt}, \code{total_feed}).
#' @param skip_invalid Logical. If \code{TRUE}, invalid rows are omitted and
#'   attached as attribute \code{"invalid_rows"} instead of stopping with an
#'   error.
#'
#' @return A list of S7 \code{\link{SwineBatch}} objects.
#' @export
as_swine_batches <- function(x, skip_invalid = FALSE) {
  df <- .normalize_swine_df(x)
  n <- nrow(df)
  if (n == 0L) return(list())

  batches <- list()
  invalid_list <- list()

  for (i in seq_len(n)) {
    res <- tryCatch(
      SwineBatch(
        batch_id   = df$batch_id[i],
        farm_id    = df$farm_id[i],
        n_start    = df$n_start[i],
        n_end      = df$n_end[i],
        days       = df$days[i],
        initial_wt = df$initial_wt[i],
        final_wt   = df$final_wt[i],
        total_feed = df$total_feed[i]
      ),
      error = function(e) e
    )

    if (inherits(res, "error")) {
      if (!isTRUE(skip_invalid)) {
        stop(sprintf(
          "ข้อมูลแถวที่ %d (batch_id = '%s') ไม่ผ่านการตรวจสอบ: %s",
          i, df$batch_id[i], conditionMessage(res)
        ), call. = FALSE)
      }
      invalid_list[[length(invalid_list) + 1L]] <- data.frame(
        Row = i,
        BatchID = df$batch_id[i],
        Reason = conditionMessage(res),
        stringsAsFactors = FALSE
      )
    } else {
      batches[[length(batches) + 1L]] <- res
    }
  }

  if (length(invalid_list) > 0L) {
    attr(batches, "invalid_rows") <- do.call(rbind, invalid_list)
  }
  batches
}

#' @rdname read_swine_data
#' @export
read_swine_excel <- function(path, sheet = 1, validate = TRUE,
                             as_batches = FALSE, skip_invalid = FALSE, ...) {
  if (!is.character(path) || length(path) != 1L || is.na(path) || !file.exists(path)) {
    stop(sprintf("ไม่พบไฟล์ Excel ที่ระบุ: %s", paste(path, collapse = ", ")))
  }

  raw_df <- if (requireNamespace("readxl", quietly = TRUE)) {
    readxl::read_excel(path = path, sheet = sheet, ...)
  } else if (requireNamespace("openxlsx", quietly = TRUE)) {
    openxlsx::read.xlsx(xlsxFile = path, sheet = sheet, ...)
  } else {
    stop("กรุณาติดตั้งแพ็กเกจ 'readxl' หรือ 'openxlsx' เพื่ออ่านไฟล์ Excel เช่น install.packages('readxl')")
  }

  df <- .normalize_swine_df(raw_df)

  if (isTRUE(as_batches)) {
    return(as_swine_batches(df, skip_invalid = skip_invalid))
  }

  if (isTRUE(validate) && nrow(df) > 0L) {
    batches <- as_swine_batches(df, skip_invalid = skip_invalid)
    if (length(batches) == 0L) {
      out <- df[0, , drop = FALSE]
    } else {
      out <- do.call(rbind, lapply(batches, .swine_batch_to_row))
      rownames(out) <- NULL
    }
    if (!is.null(attr(batches, "invalid_rows"))) {
      attr(out, "invalid_rows") <- attr(batches, "invalid_rows")
    }
    return(out)
  }

  df
}

#' @rdname read_swine_data
#' @export
read_swine_data <- function(path, sheet = 1, validate = TRUE,
                            as_batches = FALSE, skip_invalid = FALSE, ...) {
  if (!is.character(path) || length(path) != 1L || is.na(path) || !file.exists(path)) {
    stop(sprintf("ไม่พบไฟล์ข้อมูลที่ระบุ: %s", paste(path, collapse = ", ")))
  }

  if (grepl("\\.xlsx?$", path, ignore.case = TRUE)) {
    return(read_swine_excel(
      path = path, sheet = sheet, validate = validate,
      as_batches = as_batches, skip_invalid = skip_invalid, ...
    ))
  }

  if (grepl("\\.csv$", path, ignore.case = TRUE)) {
    raw_df <- utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE, ...)
    df <- .normalize_swine_df(raw_df)
    if (isTRUE(as_batches)) {
      return(as_swine_batches(df, skip_invalid = skip_invalid))
    }
    if (isTRUE(validate) && nrow(df) > 0L) {
      batches <- as_swine_batches(df, skip_invalid = skip_invalid)
      out <- if (length(batches) == 0L) df[0, , drop = FALSE] else do.call(rbind, lapply(batches, .swine_batch_to_row))
      rownames(out) <- NULL
      if (!is.null(attr(batches, "invalid_rows"))) {
        attr(out, "invalid_rows") <- attr(batches, "invalid_rows")
      }
      return(out)
    }
    return(df)
  }

  stop("รองรับเฉพาะไฟล์นามสกุล .xlsx, .xls หรือ .csv เท่านั้น")
}
