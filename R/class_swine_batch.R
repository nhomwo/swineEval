#' S7 Class for Swine Production Batch Records
#'
#' Creates a validated S7 object representing a finishing swine production batch,
#' with automatic read-only dynamic properties for ADG, total gain, FCR, ADFI,
#' and mortality percentage. Also provides an \code{as.data.frame()} method
#' supporting one or multiple \code{SwineBatch} objects.
#'
#' @param batch_id Character scalar. Unique batch identifier.
#' @param farm_id Character scalar. Farm identifier.
#' @param n_start Numeric scalar. Number of pigs placed at start (> 0).
#' @param n_end Numeric scalar. Number of pigs remaining at end (0 <= n_end <= n_start).
#' @param days Numeric scalar. Rearing duration in days (> 0).
#' @param initial_wt Numeric scalar. Average initial body weight in kg (> 0).
#' @param final_wt Numeric scalar. Average final body weight in kg (> initial_wt).
#' @param total_feed Numeric scalar. Total feed consumed by the batch in kg (> 0).
#'
#' @return An S7 object of class \code{SwineBatch}.
#' @importFrom S7 new_class new_property class_character class_numeric method method<- S7_inherits
#' @rawNamespace if (getRversion() < "4.3.0") importFrom("S7", "@")
#' @export
#' @examples
#' b1 <- SwineBatch(
#'   batch_id = "B2026-01", farm_id = "KU-KPS-01",
#'   n_start = 200, n_end = 196, days = 100,
#'   initial_wt = 25.0, final_wt = 112.5, total_feed = 43500
#' )
#' b2 <- SwineBatch(
#'   batch_id = "B2026-02", farm_id = "KU-KPS-01",
#'   n_start = 200, n_end = 192, days = 104,
#'   initial_wt = 25.0, final_wt = 110.0, total_feed = 43000
#' )
#' df <- as.data.frame(b1, b2)
#' df
SwineBatch <- S7::new_class(
  "SwineBatch",
  properties = list(
    batch_id   = S7::class_character,
    farm_id    = S7::class_character,
    n_start    = S7::class_numeric,
    n_end      = S7::class_numeric,
    days       = S7::class_numeric,
    initial_wt = S7::class_numeric,
    final_wt   = S7::class_numeric,
    total_feed = S7::class_numeric,

    adg = S7::new_property(
      getter = function(self) (self@final_wt - self@initial_wt) / self@days
    ),
    total_gain = S7::new_property(
      getter = function(self) (self@final_wt - self@initial_wt) * self@n_end
    ),
    fcr = S7::new_property(
      getter = function(self) self@total_feed / self@total_gain
    ),
    adfi = S7::new_property(
      getter = function(self) self@total_feed / (self@n_end * self@days)
    ),
    mortality_pct = S7::new_property(
      getter = function(self) ((self@n_start - self@n_end) / self@n_start) * 100
    )
  ),
  validator = function(self) {
    errors <- character()

    if (length(self@batch_id) != 1L || is.na(self@batch_id) ||
        nchar(trimws(self@batch_id)) == 0L) {
      errors <- c(errors, "batch_id ต้องเป็นข้อความ 1 ค่าและไม่เป็นค่าว่าง")
    }
    if (length(self@farm_id) != 1L || is.na(self@farm_id) ||
        nchar(trimws(self@farm_id)) == 0L) {
      errors <- c(errors, "farm_id ต้องเป็นข้อความ 1 ค่าและไม่เป็นค่าว่าง")
    }
    if (length(self@n_start) != 1L || is.na(self@n_start) || self@n_start <= 0) {
      errors <- c(errors, "จำนวนสุกรเข้าเลี้ยง (n_start) ต้องมากกว่า 0")
    }
    if (length(self@n_end) != 1L || is.na(self@n_end) ||
        self@n_end < 0 ||
        (length(self@n_start) == 1L && !is.na(self@n_start) && self@n_end > self@n_start)) {
      errors <- c(errors, "จำนวนสุกรคงเหลือ (n_end) ต้องอยู่ระหว่าง 0 ถึง n_start")
    }
    if (length(self@days) != 1L || is.na(self@days) || self@days <= 0) {
      errors <- c(errors, "จำนวนวันเลี้ยง (days) ต้องมากกว่า 0")
    }
    if (length(self@initial_wt) != 1L || is.na(self@initial_wt) ||
        length(self@final_wt) != 1L || is.na(self@final_wt) ||
        self@initial_wt <= 0 || self@final_wt <= self@initial_wt) {
      errors <- c(errors, "น้ำหนักสิ้นสุดต้องมากกว่าน้ำหนักเริ่มต้นและมากกว่า 0")
    }
    if (length(self@total_feed) != 1L || is.na(self@total_feed) || self@total_feed <= 0) {
      errors <- c(errors, "ปริมาณอาหารรวม (total_feed) ต้องมากกว่า 0")
    }

    if (length(errors) == 0L) NULL else errors
  }
)

# Helper to convert a single SwineBatch into a 1-row data.frame
.swine_batch_to_row <- function(b) {
  data.frame(
    batch_id      = b@batch_id,
    farm_id       = b@farm_id,
    n_start       = b@n_start,
    n_end         = b@n_end,
    days          = b@days,
    initial_wt    = b@initial_wt,
    final_wt      = b@final_wt,
    total_feed    = b@total_feed,
    adg           = b@adg,
    total_gain    = b@total_gain,
    fcr           = b@fcr,
    adfi          = b@adfi,
    mortality_pct = b@mortality_pct,
    stringsAsFactors = FALSE
  )
}

# Register as.data.frame method for S7 SwineBatch (supports as.data.frame(b1) and as.data.frame(b1, b2, ...))
S7::method(as.data.frame, SwineBatch) <- function(x, row.names = NULL, optional = FALSE, ...) {
  batches <- list(x)
  custom_row_names <- NULL

  if (!is.null(row.names)) {
    if (S7::S7_inherits(row.names, SwineBatch)) {
      batches <- c(batches, list(row.names))
    } else {
      custom_row_names <- row.names
    }
  }

  if (!isFALSE(optional) && S7::S7_inherits(optional, SwineBatch)) {
    batches <- c(batches, list(optional))
  }

  dots <- list(...)
  if (length(dots) > 0L) {
    for (item in dots) {
      if (S7::S7_inherits(item, SwineBatch)) {
        batches <- c(batches, list(item))
      } else if (is.list(item)) {
        for (sub in item) {
          if (S7::S7_inherits(sub, SwineBatch)) {
            batches <- c(batches, list(sub))
          }
        }
      }
    }
  }

  df <- do.call(rbind, lapply(batches, .swine_batch_to_row))
  rownames(df) <- if (!is.null(custom_row_names)) custom_row_names else NULL
  df
}
