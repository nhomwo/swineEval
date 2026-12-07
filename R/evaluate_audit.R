#' Audit Swine Production Batches Against Benchmark Standards
#'
#' Evaluates a single \code{\link{SwineBatch}} object, a \code{data.frame} (or
#' tibble from \code{readxl::read_excel()} or \code{as.data.frame(b1, b2)}), a
#' \code{list} of \code{SwineBatch} objects, or an Excel/CSV file path directly
#' against configurable KPI benchmarks (minimum ADG, maximum FCR, and maximum
#' mortality percentage).
#'
#' @param x A \code{\link{SwineBatch}} S7 object, a \code{data.frame}/tibble, a
#'   \code{list} of \code{SwineBatch} objects, or a file path to an Excel
#'   (\code{.xlsx}/\code{.xls}) or CSV (\code{.csv}) file.
#' @param min_adg Numeric. Minimum acceptable ADG in kg/day (default \code{0.85}).
#' @param max_fcr Numeric. Maximum acceptable FCR (default \code{2.55}).
#' @param max_mort Numeric. Maximum acceptable mortality percentage (default \code{3.0}).
#' @param sheet Sheet name or index when \code{x} is an Excel file path (default \code{1}).
#' @param skip_invalid Logical. When auditing a \code{data.frame} or file, if
#'   \code{TRUE} skips rows that fail S7 validation instead of raising an error.
#' @param ... Additional arguments passed to methods.
#'
#' @return For a single \code{SwineBatch}, returns an S3 object of class
#'   \code{"herd_audit_report"}. For a \code{data.frame}, \code{list}, or file
#'   path, returns an S3 object of class \code{"herd_audit_batch_report"} with
#'   \code{print()}, \code{summary()}, and \code{as.data.frame()} methods.
#' @importFrom S7 new_generic method method<- S7_inherits class_data.frame class_character class_list
#' @export
#' @examples
#' b1 <- SwineBatch("B2026-01", "KU-01", 200, 196, 100, 25.0, 113.0, 43100)
#' b2 <- SwineBatch("B2026-02", "KU-01", 200, 188, 105, 25.0, 105.0, 43100)
#' rep_single <- audit_batch(b1)
#' print(rep_single)
#'
#' df <- as.data.frame(b1, b2)
#' rep_multi <- audit_batch(df)
#' print(rep_multi)
#' summary(rep_multi)
audit_batch <- S7::new_generic("audit_batch", "x")

S7::method(audit_batch, SwineBatch) <- function(x,
                                                min_adg = 0.85,
                                                max_fcr = 2.55,
                                                max_mort = 3.0,
                                                ...) {
  adg_status <- if (x@adg >= min_adg) {
    "PASS"
  } else if (x@adg >= min_adg - 0.10) {
    "WARNING"
  } else {
    "CRITICAL"
  }

  fcr_status <- if (x@fcr <= max_fcr) {
    "PASS"
  } else if (x@fcr <= max_fcr + 0.25) {
    "WARNING"
  } else {
    "CRITICAL"
  }

  mort_status <- if (x@mortality_pct <= max_mort) {
    "PASS"
  } else if (x@mortality_pct <= max_mort + 2.0) {
    "WARNING"
  } else {
    "CRITICAL"
  }

  statuses <- c(ADG = adg_status, FCR = fcr_status, Mortality = mort_status)
  overall <- if ("CRITICAL" %in% statuses) {
    "CRITICAL"
  } else if ("WARNING" %in% statuses) {
    "WARNING"
  } else {
    "PASS"
  }

  report <- list(
    batch_id      = x@batch_id,
    farm_id       = x@farm_id,
    n_start       = x@n_start,
    n_end         = x@n_end,
    days          = x@days,
    adg           = round(x@adg, 3),
    fcr           = round(x@fcr, 2),
    adfi          = round(x@adfi, 2),
    mortality_pct = round(x@mortality_pct, 2),
    kpi_status    = statuses,
    overall       = overall,
    audited_at    = Sys.time()
  )
  class(report) <- "herd_audit_report"
  report
}

# Internal helper to build multi-batch audit report from a list of SwineBatch objects
.build_batch_audit_report <- function(batches,
                                      min_adg = 0.85,
                                      max_fcr = 2.55,
                                      max_mort = 3.0,
                                      source = "data.frame",
                                      invalid_rows = NULL) {
  benchmarks <- list(min_adg = min_adg, max_fcr = max_fcr, max_mort = max_mort)

  if (length(batches) == 0L) {
    empty_df <- data.frame(
      BatchID = character(),
      FarmID = character(),
      StartHead = numeric(),
      EndHead = numeric(),
      Days = numeric(),
      ADG = numeric(),
      FCR = numeric(),
      ADFI = numeric(),
      Mortality_Pct = numeric(),
      ADG_Status = character(),
      FCR_Status = character(),
      Mortality_Status = character(),
      Overall = character(),
      stringsAsFactors = FALSE
    )
    out <- list(
      source       = source,
      benchmarks   = benchmarks,
      results      = empty_df,
      reports      = list(),
      summary      = list(
        n_batches = 0L, pass_count = 0L, warning_count = 0L, critical_count = 0L,
        mean_adg = NA_real_, mean_fcr = NA_real_, mean_adfi = NA_real_,
        mean_mort_pct = NA_real_
      ),
      farm_summary = data.frame(),
      invalid_rows = if (is.null(invalid_rows)) data.frame() else invalid_rows,
      audited_at   = Sys.time()
    )
    class(out) <- "herd_audit_batch_report"
    return(out)
  }

  reports <- lapply(batches, function(b) {
    audit_batch(b, min_adg = min_adg, max_fcr = max_fcr, max_mort = max_mort)
  })

  res_df <- do.call(rbind, lapply(reports, function(r) {
    data.frame(
      BatchID          = r$batch_id,
      FarmID           = r$farm_id,
      StartHead        = r$n_start,
      EndHead          = r$n_end,
      Days             = r$days,
      ADG              = r$adg,
      FCR              = r$fcr,
      ADFI             = r$adfi,
      Mortality_Pct    = r$mortality_pct,
      ADG_Status       = unname(r$kpi_status["ADG"]),
      FCR_Status       = unname(r$kpi_status["FCR"]),
      Mortality_Status = unname(r$kpi_status["Mortality"]),
      Overall          = r$overall,
      stringsAsFactors = FALSE
    )
  }))
  rownames(res_df) <- NULL

  # Exact unrounded values per batch for accurate farm SD and %CV
  exact_df <- do.call(rbind, lapply(batches, .swine_batch_to_row))
  farm_groups <- split(seq_len(nrow(res_df)), res_df$FarmID)

  farm_summary <- do.call(rbind, lapply(names(farm_groups), function(fid) {
    idx <- farm_groups[[fid]]
    g   <- res_df[idx, , drop = FALSE]
    ex  <- exact_df[idx, , drop = FALSE]
    data.frame(
      FarmID        = fid,
      Batches       = nrow(g),
      Total_Start   = sum(g$StartHead),
      Total_End     = sum(g$EndHead),
      Mean_ADG      = round(mean(ex$adg), 3),
      SD_ADG        = round(.calc_sd(ex$adg), 4),
      CV_ADG_Pct    = round(.calc_cv_pct(ex$adg), 2),
      Mean_FCR      = round(mean(ex$fcr), 2),
      SD_FCR        = round(.calc_sd(ex$fcr), 4),
      CV_FCR_Pct    = round(.calc_cv_pct(ex$fcr), 2),
      Mean_ADFI     = round(mean(ex$adfi), 2),
      SD_ADFI       = round(.calc_sd(ex$adfi), 4),
      CV_ADFI_Pct   = round(.calc_cv_pct(ex$adfi), 2),
      Mean_Mort_Pct = round(mean(ex$mortality_pct), 2),
      SD_Mort_Pct   = round(.calc_sd(ex$mortality_pct), 4),
      CV_Mort_Pct   = round(.calc_cv_pct(ex$mortality_pct), 2),
      Pass          = sum(g$Overall == "PASS"),
      Warning       = sum(g$Overall == "WARNING"),
      Critical      = sum(g$Overall == "CRITICAL"),
      stringsAsFactors = FALSE
    )
  }))
  rownames(farm_summary) <- NULL

  overall_summary <- list(
    n_batches      = nrow(res_df),
    pass_count     = sum(res_df$Overall == "PASS"),
    warning_count  = sum(res_df$Overall == "WARNING"),
    critical_count = sum(res_df$Overall == "CRITICAL"),
    mean_adg       = round(mean(exact_df$adg), 3),
    mean_fcr       = round(mean(exact_df$fcr), 2),
    mean_adfi      = round(mean(exact_df$adfi), 2),
    mean_mort_pct  = round(mean(exact_df$mortality_pct), 2)
  )

  out <- list(
    source       = source,
    benchmarks   = benchmarks,
    results      = res_df,
    reports      = reports,
    summary      = overall_summary,
    farm_summary = farm_summary,
    invalid_rows = if (is.null(invalid_rows)) data.frame() else invalid_rows,
    audited_at   = Sys.time()
  )
  class(out) <- "herd_audit_batch_report"
  out
}

# Method for data.frame / tibble (e.g. as.data.frame(b1, b2) or readxl::read_excel())
S7::method(audit_batch, S7::class_data.frame) <- function(x,
                                                          min_adg = 0.85,
                                                          max_fcr = 2.55,
                                                          max_mort = 3.0,
                                                          skip_invalid = FALSE,
                                                          ...) {
  dots <- list(...)
  src <- if (!is.null(dots$source)) dots$source else "data.frame"
  batches <- as_swine_batches(x, skip_invalid = skip_invalid)
  inv <- attr(batches, "invalid_rows")
  .build_batch_audit_report(
    batches      = batches,
    min_adg      = min_adg,
    max_fcr      = max_fcr,
    max_mort     = max_mort,
    source       = src,
    invalid_rows = inv
  )
}

# Method for list of SwineBatch objects
S7::method(audit_batch, S7::class_list) <- function(x,
                                                    min_adg = 0.85,
                                                    max_fcr = 2.55,
                                                    max_mort = 3.0,
                                                    ...) {
  if (length(x) > 0L && !all(vapply(x, S7::S7_inherits, logical(1), SwineBatch))) {
    stop("สมาชิกทุกตัวใน list ต้องเป็นวัตถุคลาส SwineBatch")
  }
  .build_batch_audit_report(
    batches  = x,
    min_adg  = min_adg,
    max_fcr  = max_fcr,
    max_mort = max_mort,
    source   = "list(SwineBatch)"
  )
}

# Method for file path (Excel .xlsx/.xls or CSV .csv)
S7::method(audit_batch, S7::class_character) <- function(x,
                                                         min_adg = 0.85,
                                                         max_fcr = 2.55,
                                                         max_mort = 3.0,
                                                         sheet = 1,
                                                         skip_invalid = FALSE,
                                                         ...) {
  df <- read_swine_data(path = x, sheet = sheet, validate = FALSE)
  audit_batch(
    df,
    min_adg      = min_adg,
    max_fcr      = max_fcr,
    max_mort     = max_mort,
    skip_invalid = skip_invalid,
    source       = basename(x)
  )
}

#' S3 Methods for Herd Audit Reports
#'
#' Print, summarize, and coerce \code{"herd_audit_report"} (single batch) and
#' \code{"herd_audit_batch_report"} (multi-batch / data frame / Excel) objects.
#'
#' @param x,object An audit report object.
#' @param row.names Optional row names for \code{as.data.frame()}.
#' @param optional Logical (unused).
#' @param ... Additional arguments (unused).
#'
#' @return \code{print()} returns \code{x} invisibly. \code{summary()} returns
#'   a \code{"summary_herd_audit_batch_report"} object. \code{as.data.frame()}
#'   returns a tabular \code{data.frame} of audited batches.
#' @name herd_audit_methods
NULL

#' @rdname herd_audit_methods
#' @export
print.herd_audit_report <- function(x, ...) {
  cat("==================================================\n")
  cat(sprintf(" รายงานตรวจสอบประสิทธิภาพรุ่นสุกร: %s (%s)\n", x$batch_id, x$farm_id))
  cat("==================================================\n")
  cat(sprintf(" ADG           : %.3f กก./วัน  [%s]\n", x$adg, x$kpi_status["ADG"]))
  cat(sprintf(" FCR           : %.2f          [%s]\n", x$fcr, x$kpi_status["FCR"]))
  cat(sprintf(" ADFI          : %.2f กก./วัน\n", x$adfi))
  cat(sprintf(" Mortality     : %.2f%%         [%s]\n", x$mortality_pct, x$kpi_status["Mortality"]))
  cat("--------------------------------------------------\n")
  cat(sprintf(" สถานะรวมรุ่นการผลิต: %s\n", x$overall))
  cat("==================================================\n")
  invisible(x)
}

#' @rdname herd_audit_methods
#' @export
as.data.frame.herd_audit_report <- function(x, row.names = NULL, optional = FALSE, ...) {
  df <- data.frame(
    BatchID          = x$batch_id,
    FarmID           = x$farm_id,
    StartHead        = if (!is.null(x$n_start)) x$n_start else NA_real_,
    EndHead          = if (!is.null(x$n_end)) x$n_end else NA_real_,
    Days             = if (!is.null(x$days)) x$days else NA_real_,
    ADG              = x$adg,
    FCR              = x$fcr,
    ADFI             = x$adfi,
    Mortality_Pct    = x$mortality_pct,
    ADG_Status       = unname(x$kpi_status["ADG"]),
    FCR_Status       = unname(x$kpi_status["FCR"]),
    Mortality_Status = unname(x$kpi_status["Mortality"]),
    Overall          = x$overall,
    stringsAsFactors = FALSE
  )
  rownames(df) <- row.names
  df
}

#' @rdname herd_audit_methods
#' @export
print.herd_audit_batch_report <- function(x, ...) {
  s <- x$summary
  bm <- x$benchmarks
  cat("========================================================================\n")
  cat(sprintf(" รายงานตรวจสอบประสิทธิภาพฝูงสุกรหลายรุ่น (แหล่งข้อมูล: %s)\n", x$source))
  cat(sprintf(
    " เกณฑ์มาตรฐาน: ADG >= %.2f กก./วัน | FCR <= %.2f | อัตราการตาย <= %.1f%%\n",
    bm$min_adg, bm$max_fcr, bm$max_mort
  ))
  cat("========================================================================\n")

  if (s$n_batches == 0L) {
    cat(" ไม่มีข้อมูลรุ่นสุกรที่ผ่านการตรวจสอบ\n")
    cat("========================================================================\n")
    return(invisible(x))
  }

  cat(sprintf(
    " จำนวนรุ่นทั้งหมด: %d รุ่น  [PASS: %d | WARNING: %d | CRITICAL: %d]\n",
    s$n_batches, s$pass_count, s$warning_count, s$critical_count
  ))
  cat(sprintf(
    " ค่าเฉลี่ยรวมฝูง : ADG = %.3f กก./วัน | FCR = %.2f | ADFI = %.2f กก./วัน | ตาย = %.2f%%\n",
    s$mean_adg, s$mean_fcr, s$mean_adfi, s$mean_mort_pct
  ))
  cat("------------------------------------------------------------------------\n")

  display_cols <- c("BatchID", "FarmID", "ADG", "FCR", "ADFI", "Mortality_Pct", "Overall")
  print(x$results[, display_cols, drop = FALSE], row.names = FALSE)

  if (nrow(x$farm_summary) >= 1L) {
    cat("\n--- สรุปสมรรถภาพแยกตามฟาร์ม พร้อมค่า SD และ %CV (Farm Summary) ---\n")
    print(x$farm_summary, row.names = FALSE)
  }

  if (nrow(x$invalid_rows) > 0L) {
    cat(sprintf("\n* หมายเหตุ: ข้ามข้อมูลที่ไม่ผ่านการตรวจสอบจำนวน %d แถว\n", nrow(x$invalid_rows)))
    print(x$invalid_rows, row.names = FALSE)
  }
  cat("========================================================================\n")
  invisible(x)
}

#' @rdname herd_audit_methods
#' @export
summary.herd_audit_batch_report <- function(object, ...) {
  res <- list(
    source       = object$source,
    benchmarks   = object$benchmarks,
    summary      = object$summary,
    farm_summary = object$farm_summary,
    alerts       = object$results[object$results$Overall != "PASS", , drop = FALSE],
    audited_at   = object$audited_at
  )
  rownames(res$alerts) <- NULL
  class(res) <- "summary_herd_audit_batch_report"
  res
}

#' @rdname herd_audit_methods
#' @export
print.summary_herd_audit_batch_report <- function(x, ...) {
  s <- x$summary
  cat("=== สรุปผลการตรวจสอบประสิทธิภาพฝูงสุกร (Executive Summary) ===\n")
  cat(sprintf("แหล่งข้อมูล      : %s\n", x$source))
  cat(sprintf("จำนวนรุ่นประเมิน : %d รุ่น (PASS = %d, WARNING = %d, CRITICAL = %d)\n",
              s$n_batches, s$pass_count, s$warning_count, s$critical_count))
  if (s$n_batches > 0L) {
    cat(sprintf("ค่าเฉลี่ย ADG    : %.3f กก./วัน\n", s$mean_adg))
    cat(sprintf("ค่าเฉลี่ย FCR    : %.2f\n", s$mean_fcr))
    cat(sprintf("ค่าเฉลี่ย ADFI   : %.2f กก./วัน\n", s$mean_adfi))
    cat(sprintf("อัตราการตายเฉลี่ย : %.2f%%\n", s$mean_mort_pct))
    cat("\nสรุปรายฟาร์ม (รวมค่า SD และ %CV):\n")
    print(x$farm_summary, row.names = FALSE)
    if (nrow(x$alerts) > 0L) {
      cat(sprintf("\nรุ่นที่ต้องเฝ้าระวัง/วิกฤต (%d รุ่น):\n", nrow(x$alerts)))
      print(x$alerts[, c("BatchID", "FarmID", "ADG_Status", "FCR_Status", "Mortality_Status", "Overall"), drop = FALSE],
            row.names = FALSE)
    }
  }
  invisible(x)
}

#' @rdname herd_audit_methods
#' @export
as.data.frame.herd_audit_batch_report <- function(x, row.names = NULL, optional = FALSE, ...) {
  df <- x$results
  rownames(df) <- row.names
  df
}

#' R6 Stateful Audit Logger Across Multiple Swine Batches
#'
#' Stores and audits multiple \code{\link{SwineBatch}} instances in place using
#' R6 reference semantics, supporting single batches, data frames, and direct
#' import from Excel/CSV files.
#'
#' @importFrom R6 R6Class
#' @export
#' @examples
#' logger <- HerdAuditLogger$new("KU-KPS Swine Complex")
#' b1 <- SwineBatch("B2026-01", "KU-01", 200, 196, 100, 25.0, 112.5, 43500)
#' b2 <- SwineBatch("B2026-02", "KU-01", 200, 188, 105, 24.5, 101.0, 42800)
#' logger$log_batch(b1)
#' logger$log_batch(b2)
#' logger$to_data_frame()
#' logger$get_alerts()
HerdAuditLogger <- R6::R6Class(
  "HerdAuditLogger",
  private = list(
    records = list()
  ),
  public = list(
    #' @field farm_name Character name of the farm complex.
    farm_name = NULL,

    #' @description Create a new \code{HerdAuditLogger} instance.
    #' @param farm_name Character name of the farm or research complex.
    initialize = function(farm_name) {
      self$farm_name <- as.character(farm_name)
    },

    #' @description Audit a \code{SwineBatch} object and store the report.
    #' @param batch An S7 \code{\link{SwineBatch}} object.
    #' @param min_adg Minimum acceptable ADG (kg/day).
    #' @param max_fcr Maximum acceptable FCR.
    #' @param max_mort Maximum acceptable mortality percentage.
    #' @return Invisibly returns the \code{herd_audit_report} object.
    log_batch = function(batch, min_adg = 0.85, max_fcr = 2.55, max_mort = 3.0) {
      if (!S7::S7_inherits(batch, SwineBatch)) {
        stop("กรุณาส่งวัตถุคลาส SwineBatch เท่านั้น")
      }
      res <- audit_batch(
        batch,
        min_adg = min_adg,
        max_fcr = max_fcr,
        max_mort = max_mort
      )
      private$records[[batch@batch_id]] <- res
      invisible(res)
    },

    #' @description Audit and store all rows from a \code{data.frame}.
    #' @param df A \code{data.frame} containing swine batch records.
    #' @param min_adg Minimum acceptable ADG (kg/day).
    #' @param max_fcr Maximum acceptable FCR.
    #' @param max_mort Maximum acceptable mortality percentage.
    #' @param skip_invalid Logical. Whether to skip invalid rows.
    #' @return Invisibly returns \code{self}.
    log_data_frame = function(df, min_adg = 0.85, max_fcr = 2.55,
                              max_mort = 3.0, skip_invalid = FALSE) {
      batches <- as_swine_batches(df, skip_invalid = skip_invalid)
      for (b in batches) {
        self$log_batch(b, min_adg = min_adg, max_fcr = max_fcr, max_mort = max_mort)
      }
      invisible(self)
    },

    #' @description Read an Excel or CSV file, audit all batches, and store results.
    #' @param path Path to an \code{.xlsx}, \code{.xls}, or \code{.csv} file.
    #' @param sheet Sheet name or index for Excel files.
    #' @param min_adg Minimum acceptable ADG (kg/day).
    #' @param max_fcr Maximum acceptable FCR.
    #' @param max_mort Maximum acceptable mortality percentage.
    #' @param skip_invalid Logical. Whether to skip invalid rows.
    #' @return Invisibly returns \code{self}.
    log_from_excel = function(path, sheet = 1, min_adg = 0.85, max_fcr = 2.55,
                              max_mort = 3.0, skip_invalid = FALSE) {
      df <- read_swine_data(path = path, sheet = sheet, validate = FALSE)
      self$log_data_frame(
        df,
        min_adg = min_adg, max_fcr = max_fcr,
        max_mort = max_mort, skip_invalid = skip_invalid
      )
    },

    #' @description Export all logged audit reports as a \code{data.frame}.
    #' @return A \code{data.frame} with one row per audited batch.
    to_data_frame = function() {
      if (length(private$records) == 0L) {
        return(data.frame(
          BatchID = character(),
          FarmID = character(),
          ADG = numeric(),
          FCR = numeric(),
          ADFI = numeric(),
          Mortality_Pct = numeric(),
          Status = character(),
          stringsAsFactors = FALSE
        ))
      }
      df <- do.call(rbind, lapply(private$records, function(r) {
        data.frame(
          BatchID       = r$batch_id,
          FarmID        = r$farm_id,
          ADG           = r$adg,
          FCR           = r$fcr,
          ADFI          = r$adfi,
          Mortality_Pct = r$mortality_pct,
          Status        = r$overall,
          stringsAsFactors = FALSE
        )
      }))
      rownames(df) <- NULL
      df
    },

    #' @description Return only batches with \code{"WARNING"} or \code{"CRITICAL"} status.
    #' @return A filtered \code{data.frame} of non-passing batches.
    get_alerts = function() {
      df <- self$to_data_frame()
      if (nrow(df) == 0L) return(df)
      out <- df[df$Status != "PASS", , drop = FALSE]
      rownames(out) <- NULL
      out
    }
  )
)
