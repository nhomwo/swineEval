#' Evaluate Swine Production Performance by Batch or Farm with SD and %CV
#'
#' Computes production performance metrics (\code{ADG}, \code{FCR}, \code{ADFI},
#' and \code{Mortality_Pct}) grouped by either \code{"batch_id"} or
#' \code{"farm_id"}, together with farm-level dispersion statistics
#' (\code{Mean}, \code{SD}, and \code{\%CV}) across batches within each farm.
#' Both \code{swineEval()} and \code{eval_performance()} are exported as
#' equivalent entry points.
#'
#' @param x A \code{data.frame}/tibble, a file path to an Excel
#'   (\code{.xlsx}/\code{.xls}) or CSV (\code{.csv}) file, a single
#'   \code{\link{SwineBatch}} object, or a \code{list} of \code{SwineBatch}
#'   objects.
#' @param by Character scalar specifying the grouping level:
#'   \code{"batch_id"} (default) or \code{"farm_id"}.
#' @param level Optional alias for \code{by} (\code{"batch_id"} or
#'   \code{"farm_id"}).
#' @param sheet Sheet name or index when \code{x} is an Excel file path
#'   (default \code{1}).
#' @param validate Logical. If \code{TRUE} (default), validates records via
#'   \code{\link{SwineBatch}}.
#' @param skip_invalid Logical. If \code{TRUE}, skips rows failing S7
#'   validation instead of throwing an error (default \code{FALSE}).
#' @param ... Additional \code{\link{SwineBatch}} objects (when \code{x} is a
#'   \code{SwineBatch}) or arguments passed to the underlying file reader.
#'
#' @return An S3 object of class \code{"swine_performance_report"} containing:
#'   \describe{
#'     \item{\code{source}}{Input source identifier.}
#'     \item{\code{by}}{Grouping level (\code{"batch_id"} or \code{"farm_id"}).}
#'     \item{\code{performance}}{A \code{data.frame} of performance metrics at
#'       the requested level (\code{batch_id} or \code{farm_id}).}
#'     \item{\code{batch_performance}}{A \code{data.frame} of batch-level
#'       performance metrics.}
#'     \item{\code{farm_summary}}{A \code{data.frame} of farm-level pooled KPIs
#'       together with \code{Mean}, \code{SD}, and \code{\%CV} across batches.}
#'     \item{\code{invalid_rows}}{A \code{data.frame} of skipped invalid rows
#'       (empty if none).}
#'   }
#' @importFrom stats sd
#' @importFrom S7 S7_inherits
#' @name swineEval
#' @examples
#' b1 <- SwineBatch("B2026-01", "KU-01", 200, 196, 100, 25.0, 113.0, 43100)
#' b2 <- SwineBatch("B2026-02", "KU-01", 200, 190, 105, 25.0, 108.0, 43100)
#' b3 <- SwineBatch("B2026-03", "KU-02", 200, 194, 102, 25.0, 111.0, 43500)
#' df <- as.data.frame(b1, b2, b3)
#'
#' # 1. Evaluate by batch_id (includes farm_summary with SD and %CV)
#' res_batch <- swineEval(df, by = "batch_id")
#' print(res_batch)
#' res_batch$farm_summary
#'
#' # 2. Evaluate by farm_id (pooled performance + Mean, SD, and %CV)
#' res_farm <- swineEval(df, by = "farm_id")
#' print(res_farm)
#' as.data.frame(res_farm)
NULL

.calc_sd <- function(v) {
  v <- v[!is.na(v)]
  if (length(v) < 2L) return(NA_real_)
  stats::sd(v)
}

.calc_cv_pct <- function(v) {
  v <- v[!is.na(v)]
  if (length(v) < 2L) return(NA_real_)
  m <- mean(v)
  s <- stats::sd(v)
  if (is.na(m) || m == 0 || is.na(s)) return(NA_real_)
  (s / m) * 100
}

# Compute farm-level pooled performance + batch-to-batch Mean, SD, and %CV
.compute_farm_stats <- function(batch_df) {
  if (nrow(batch_df) == 0L) {
    return(data.frame(
      FarmID = character(),
      Batches = integer(),
      Total_Start = numeric(),
      Total_End = numeric(),
      Total_Gain = numeric(),
      Total_Feed = numeric(),
      Pooled_ADG = numeric(),
      Mean_ADG = numeric(),
      SD_ADG = numeric(),
      CV_ADG_Pct = numeric(),
      Pooled_FCR = numeric(),
      Mean_FCR = numeric(),
      SD_FCR = numeric(),
      CV_FCR_Pct = numeric(),
      Pooled_ADFI = numeric(),
      Mean_ADFI = numeric(),
      SD_ADFI = numeric(),
      CV_ADFI_Pct = numeric(),
      Pooled_Mort_Pct = numeric(),
      Mean_Mort_Pct = numeric(),
      SD_Mort_Pct = numeric(),
      CV_Mort_Pct = numeric(),
      stringsAsFactors = FALSE
    ))
  }

  farm_groups <- split(batch_df, batch_df$FarmID)
  out <- do.call(rbind, lapply(names(farm_groups), function(fid) {
    g <- farm_groups[[fid]]
    tot_start <- sum(g$StartHead)
    tot_end   <- sum(g$EndHead)
    pig_days  <- sum(g$EndHead * g$Days)
    tot_gain  <- sum(g$Total_Gain)
    tot_feed  <- sum(g$Total_Feed)

    pooled_adg  <- if (pig_days > 0) tot_gain / pig_days else NA_real_
    pooled_fcr  <- if (tot_gain > 0) tot_feed / tot_gain else NA_real_
    pooled_adfi <- if (pig_days > 0) tot_feed / pig_days else NA_real_
    pooled_mort <- if (tot_start > 0) ((tot_start - tot_end) / tot_start) * 100 else NA_real_

    data.frame(
      FarmID          = fid,
      Batches         = nrow(g),
      Total_Start     = tot_start,
      Total_End       = tot_end,
      Total_Gain      = round(tot_gain, 2),
      Total_Feed      = round(tot_feed, 2),
      Pooled_ADG      = round(pooled_adg, 3),
      Mean_ADG        = round(mean(g$ADG, na.rm = TRUE), 3),
      SD_ADG          = round(.calc_sd(g$ADG), 4),
      CV_ADG_Pct      = round(.calc_cv_pct(g$ADG), 2),
      Pooled_FCR      = round(pooled_fcr, 2),
      Mean_FCR        = round(mean(g$FCR, na.rm = TRUE), 2),
      SD_FCR          = round(.calc_sd(g$FCR), 4),
      CV_FCR_Pct      = round(.calc_cv_pct(g$FCR), 2),
      Pooled_ADFI     = round(pooled_adfi, 2),
      Mean_ADFI       = round(mean(g$ADFI, na.rm = TRUE), 2),
      SD_ADFI         = round(.calc_sd(g$ADFI), 4),
      CV_ADFI_Pct     = round(.calc_cv_pct(g$ADFI), 2),
      Pooled_Mort_Pct = round(pooled_mort, 2),
      Mean_Mort_Pct   = round(mean(g$Mortality_Pct, na.rm = TRUE), 2),
      SD_Mort_Pct     = round(.calc_sd(g$Mortality_Pct), 4),
      CV_Mort_Pct     = round(.calc_cv_pct(g$Mortality_Pct), 2),
      stringsAsFactors = FALSE
    )
  }))
  rownames(out) <- NULL
  out
}

# Aggregate rows to unique (FarmID, BatchID) level
.aggregate_by_batch <- function(raw_batch_df) {
  if (nrow(raw_batch_df) == 0L) return(raw_batch_df)

  keys <- paste(raw_batch_df$FarmID, raw_batch_df$BatchID, sep = "\r")
  # Preserve first-appearance order of batches
  uniq_keys <- unique(keys)
  groups <- split(raw_batch_df, factor(keys, levels = uniq_keys))

  out <- do.call(rbind, lapply(groups, function(g) {
    if (nrow(g) == 1L) {
      return(data.frame(
        BatchID       = g$BatchID,
        FarmID        = g$FarmID,
        StartHead     = g$StartHead,
        EndHead       = g$EndHead,
        Days          = g$Days,
        Initial_Wt    = round(g$Initial_Wt, 2),
        Final_Wt      = round(g$Final_Wt, 2),
        Total_Gain    = round(g$Total_Gain, 2),
        Total_Feed    = round(g$Total_Feed, 2),
        ADG           = round(g$ADG, 3),
        FCR           = round(g$FCR, 2),
        ADFI          = round(g$ADFI, 2),
        Mortality_Pct = round(g$Mortality_Pct, 2),
        stringsAsFactors = FALSE
      ))
    }
    tot_start <- sum(g$StartHead)
    tot_end   <- sum(g$EndHead)
    pig_days  <- sum(g$EndHead * g$Days)
    tot_gain  <- sum(g$Total_Gain)
    tot_feed  <- sum(g$Total_Feed)
    init_wt   <- if (tot_start > 0) sum(g$Initial_Wt * g$StartHead) / tot_start else mean(g$Initial_Wt)
    fin_wt    <- if (tot_end > 0) sum(g$Final_Wt * g$EndHead) / tot_end else mean(g$Final_Wt)
    days_w    <- if (tot_end > 0) pig_days / tot_end else mean(g$Days)

    data.frame(
      BatchID       = g$BatchID[1L],
      FarmID        = g$FarmID[1L],
      StartHead     = tot_start,
      EndHead       = tot_end,
      Days          = round(days_w, 1),
      Initial_Wt    = round(init_wt, 2),
      Final_Wt      = round(fin_wt, 2),
      Total_Gain    = round(tot_gain, 2),
      Total_Feed    = round(tot_feed, 2),
      ADG           = round(if (pig_days > 0) tot_gain / pig_days else NA_real_, 3),
      FCR           = round(if (tot_gain > 0) tot_feed / tot_gain else NA_real_, 2),
      ADFI          = round(if (pig_days > 0) tot_feed / pig_days else NA_real_, 2),
      Mortality_Pct = round(if (tot_start > 0) ((tot_start - tot_end) / tot_start) * 100 else NA_real_, 2),
      stringsAsFactors = FALSE
    )
  }))
  rownames(out) <- NULL
  out
}

#' @rdname swineEval
#' @export
eval_performance <- function(x,
                             by = c("batch_id", "farm_id"),
                             level = NULL,
                             sheet = 1,
                             validate = TRUE,
                             skip_invalid = FALSE,
                             ...) {
  if (!is.null(level)) {
    by <- level
  }
  by <- match.arg(by, choices = c("batch_id", "farm_id"))

  invalid_rows <- data.frame()
  src <- "data.frame"

  if (S7::S7_inherits(x, SwineBatch)) {
    src <- "SwineBatch"
    dots <- list(...)
    batches <- list(x)
    if (length(dots) > 0L) {
      for (item in dots) {
        if (S7::S7_inherits(item, SwineBatch)) {
          batches <- c(batches, list(item))
        }
      }
    }
    raw_df <- do.call(rbind, lapply(batches, .swine_batch_to_row))
  } else if (is.list(x) && !is.data.frame(x)) {
    if (length(x) > 0L && !all(vapply(x, S7::S7_inherits, logical(1), SwineBatch))) {
      stop("สมาชิกทุกตัวใน list ต้องเป็นวัตถุคลาส SwineBatch")
    }
    src <- "list(SwineBatch)"
    raw_df <- if (length(x) == 0L) {
      data.frame(
        batch_id = character(), farm_id = character(),
        n_start = numeric(), n_end = numeric(), days = numeric(),
        initial_wt = numeric(), final_wt = numeric(), total_feed = numeric(),
        stringsAsFactors = FALSE
      )
    } else {
      do.call(rbind, lapply(x, .swine_batch_to_row))
    }
  } else if (is.character(x) && length(x) == 1L) {
    src <- basename(x)
    raw_df <- read_swine_data(
      path = x, sheet = sheet, validate = validate,
      skip_invalid = skip_invalid, ...
    )
    if (!is.null(attr(raw_df, "invalid_rows"))) {
      invalid_rows <- attr(raw_df, "invalid_rows")
    }
  } else if (is.data.frame(x)) {
    src <- "data.frame"
    norm_df <- .normalize_swine_df(x)
    if (isTRUE(validate) && nrow(norm_df) > 0L) {
      batches <- as_swine_batches(norm_df, skip_invalid = skip_invalid)
      if (!is.null(attr(batches, "invalid_rows"))) {
        invalid_rows <- attr(batches, "invalid_rows")
      }
      raw_df <- if (length(batches) == 0L) {
        norm_df[0, , drop = FALSE]
      } else {
        do.call(rbind, lapply(batches, .swine_batch_to_row))
      }
    } else {
      raw_df <- norm_df
    }
  } else {
    stop("รองรับข้อมูลประเภท data.frame, tibble, SwineBatch, list(SwineBatch) หรือชื่อไฟล์ .xlsx/.xls/.csv เท่านั้น")
  }

  # Build unrounded batch metrics table for accurate farm SD / %CV calculations
  if (nrow(raw_df) == 0L) {
    batch_exact <- data.frame(
      BatchID = character(), FarmID = character(),
      StartHead = numeric(), EndHead = numeric(), Days = numeric(),
      Initial_Wt = numeric(), Final_Wt = numeric(),
      Total_Gain = numeric(), Total_Feed = numeric(),
      ADG = numeric(), FCR = numeric(), ADFI = numeric(),
      Mortality_Pct = numeric(),
      stringsAsFactors = FALSE
    )
  } else {
    total_gain_v <- (raw_df$final_wt - raw_df$initial_wt) * raw_df$n_end
    adg_v        <- (raw_df$final_wt - raw_df$initial_wt) / raw_df$days
    fcr_v        <- raw_df$total_feed / total_gain_v
    adfi_v       <- raw_df$total_feed / (raw_df$n_end * raw_df$days)
    mort_v       <- ((raw_df$n_start - raw_df$n_end) / raw_df$n_start) * 100

    batch_exact <- data.frame(
      BatchID       = raw_df$batch_id,
      FarmID        = raw_df$farm_id,
      StartHead     = raw_df$n_start,
      EndHead       = raw_df$n_end,
      Days          = raw_df$days,
      Initial_Wt    = raw_df$initial_wt,
      Final_Wt      = raw_df$final_wt,
      Total_Gain    = total_gain_v,
      Total_Feed    = raw_df$total_feed,
      ADG           = adg_v,
      FCR           = fcr_v,
      ADFI          = adfi_v,
      Mortality_Pct = mort_v,
      stringsAsFactors = FALSE
    )
  }

  batch_perf   <- .aggregate_by_batch(batch_exact)
  farm_summary <- .compute_farm_stats(batch_exact)

  perf_table <- if (by == "batch_id") batch_perf else farm_summary

  out <- list(
    source            = src,
    by                = by,
    performance       = perf_table,
    batch_performance = batch_perf,
    farm_summary      = farm_summary,
    invalid_rows      = invalid_rows,
    evaluated_at      = Sys.time()
  )
  class(out) <- "swine_performance_report"
  out
}

#' @rdname swineEval
#' @export
swineEval <- function(x,
                      by = c("batch_id", "farm_id"),
                      level = NULL,
                      sheet = 1,
                      validate = TRUE,
                      skip_invalid = FALSE,
                      ...) {
  eval_performance(
    x = x,
    by = by,
    level = level,
    sheet = sheet,
    validate = validate,
    skip_invalid = skip_invalid,
    ...
  )
}

#' S3 Methods for Swine Performance Reports
#'
#' Print, summarize, and coerce \code{"swine_performance_report"} objects
#' returned by \code{\link{swineEval}} and \code{\link{eval_performance}}.
#'
#' @param x,object A \code{"swine_performance_report"} object.
#' @param row.names Optional row names for \code{as.data.frame()}.
#' @param optional Logical (unused).
#' @param ... Additional arguments (unused).
#'
#' @return \code{print()} returns \code{x} invisibly. \code{summary()} returns
#'   the farm-level summary \code{data.frame} containing Mean, SD, and \%CV.
#'   \code{as.data.frame()} returns the evaluated performance \code{data.frame}.
#' @name swine_performance_methods
NULL

#' @rdname swine_performance_methods
#' @export
print.swine_performance_report <- function(x, ...) {
  cat("========================================================================\n")
  cat(sprintf(
    " รายงานประเมินสมรรถภาพการผลิตสุกร (แหล่งข้อมูล: %s | ระดับ: %s)\n",
    x$source, x$by
  ))
  cat("========================================================================\n")

  if (nrow(x$performance) == 0L) {
    cat(" ไม่มีข้อมูลที่ผ่านการตรวจสอบ\n")
    cat("========================================================================\n")
    return(invisible(x))
  }

  if (x$by == "batch_id") {
    cols_b <- c("BatchID", "FarmID", "StartHead", "EndHead", "Days",
                "ADG", "FCR", "ADFI", "Mortality_Pct")
    print(x$performance[, cols_b, drop = FALSE], row.names = FALSE)

    cat("\n--- ค่าเฉลี่ย SD และ %CV แยกตามฟาร์ม (Farm Mean, SD & %CV) ---\n")
    cols_f <- c("FarmID", "Batches",
                "Mean_ADG", "SD_ADG", "CV_ADG_Pct",
                "Mean_FCR", "SD_FCR", "CV_FCR_Pct",
                "Mean_ADFI", "SD_ADFI", "CV_ADFI_Pct",
                "Mean_Mort_Pct", "SD_Mort_Pct", "CV_Mort_Pct")
    print(x$farm_summary[, cols_f, drop = FALSE], row.names = FALSE)
  } else {
    cols_pool <- c("FarmID", "Batches", "Total_Start", "Total_End",
                   "Pooled_ADG", "Pooled_FCR", "Pooled_ADFI", "Pooled_Mort_Pct")
    cat("[1] สมรรถภาพรวมระดับฟาร์ม (Pooled Farm Performance):\n")
    print(x$performance[, cols_pool, drop = FALSE], row.names = FALSE)

    cat("\n[2] ความผันแปรระหว่างรุ่นภายในฟาร์ม (Farm Mean, SD & %CV):\n")
    cols_var <- c("FarmID", "Batches",
                  "Mean_ADG", "SD_ADG", "CV_ADG_Pct",
                  "Mean_FCR", "SD_FCR", "CV_FCR_Pct",
                  "Mean_ADFI", "SD_ADFI", "CV_ADFI_Pct",
                  "Mean_Mort_Pct", "SD_Mort_Pct", "CV_Mort_Pct")
    print(x$performance[, cols_var, drop = FALSE], row.names = FALSE)
  }

  if (nrow(x$invalid_rows) > 0L) {
    cat(sprintf("\n* หมายเหตุ: ข้ามข้อมูลที่ไม่ผ่านการตรวจสอบจำนวน %d แถว\n", nrow(x$invalid_rows)))
    print(x$invalid_rows, row.names = FALSE)
  }
  cat("========================================================================\n")
  invisible(x)
}

#' @rdname swine_performance_methods
#' @export
summary.swine_performance_report <- function(object, ...) {
  object$farm_summary
}

#' @rdname swine_performance_methods
#' @export
as.data.frame.swine_performance_report <- function(x, row.names = NULL, optional = FALSE, ...) {
  df <- x$performance
  rownames(df) <- row.names
  df
}
