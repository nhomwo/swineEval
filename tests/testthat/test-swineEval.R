test_that("SwineBatch computes ADG, FCR, ADFI, and mortality_pct accurately", {
  b <- SwineBatch("T01", "KU-01", 100, 98, 100, 25, 115, 22050)
  expect_equal(b@adg, 0.90)
  expect_equal(b@mortality_pct, 2.0)
  expect_equal(round(b@fcr, 2), 2.50)
  expect_equal(round(b@adfi, 4), round(22050 / (98 * 100), 4))
})

test_that("as.data.frame works on single and multiple SwineBatch objects", {
  b1 <- SwineBatch("B2026-01", "KU-01", 200, 196, 100, 25.0, 113.0, 43100)
  b2 <- SwineBatch("B2026-02", "KU-01", 200, 190, 105, 25.0, 108.0, 43100)
  df1 <- as.data.frame(b1)
  expect_s3_class(df1, "data.frame")
  expect_equal(nrow(df1), 1L)

  df2 <- as.data.frame(b1, b2)
  expect_s3_class(df2, "data.frame")
  expect_equal(nrow(df2), 2L)

  rep <- audit_batch(df2)
  expect_s3_class(rep, "herd_audit_batch_report")
  expect_equal(rep$summary$n_batches, 2L)
})

test_that("swineEval and eval_performance support batch_id and farm_id with SD and %CV", {
  b1 <- SwineBatch("B2026-01", "KU-01", 200, 196, 100, 25.0, 113.0, 43100)
  b2 <- SwineBatch("B2026-02", "KU-01", 200, 190, 105, 25.0, 108.0, 43100)
  b3 <- SwineBatch("B2026-03", "KU-02", 200, 194, 102, 25.0, 111.0, 43500)
  df <- as.data.frame(b1, b2, b3)

  res_b <- swineEval(df, by = "batch_id")
  expect_s3_class(res_b, "swine_performance_report")
  expect_equal(nrow(as.data.frame(res_b)), 3L)
  expect_equal(nrow(res_b$farm_summary), 2L)
  expect_true(all(c("SD_ADG", "CV_ADG_Pct", "SD_FCR", "CV_FCR_Pct") %in% names(res_b$farm_summary)))

  # KU-02 has 1 batch, so SD and %CV should safely be NA
  ku02 <- res_b$farm_summary[res_b$farm_summary$FarmID == "KU-02", ]
  expect_true(is.na(ku02$SD_ADG))
  expect_true(is.na(ku02$CV_ADG_Pct))

  # Evaluate by farm_id (and alias level = "farm_id")
  res_f <- eval_performance(df, level = "farm_id")
  expect_s3_class(res_f, "swine_performance_report")
  expect_equal(nrow(as.data.frame(res_f)), 2L)
  expect_true(all(c("Pooled_ADG", "Mean_ADG", "SD_ADG", "CV_ADG_Pct") %in% names(as.data.frame(res_f))))
})

test_that("Excel workbook pig_performance.xlsx can be read, evaluated, and audited", {
  skip_if_not_installed("readxl")
  xlsx <- system.file("extdata", "pig_performance.xlsx", package = "swineEval")
  skip_if_not(nzchar(xlsx) && file.exists(xlsx))

  df <- read_swine_excel(xlsx)
  expect_equal(nrow(df), 13L)

  perf_farm <- swineEval(xlsx, by = "farm_id")
  expect_equal(nrow(as.data.frame(perf_farm)), 2L)
  ku01 <- as.data.frame(perf_farm)[as.data.frame(perf_farm)$FarmID == "KU-01", ]
  expect_equal(ku01$Batches, 5L)
  expect_equal(ku01$SD_ADG, 0.0501, tolerance = 1e-3)
  expect_equal(ku01$CV_ADG_Pct, 7.04, tolerance = 1e-1)

  rep <- audit_batch(xlsx)
  expect_s3_class(rep, "herd_audit_batch_report")
  expect_equal(rep$summary$n_batches, 13L)
  expect_equal(nrow(rep$farm_summary), 2L)
  expect_true("CV_ADG_Pct" %in% names(rep$farm_summary))
})

test_that("SwineBatch validator rejects biologically invalid inputs", {
  expect_error(
    SwineBatch("T02", "KU-01", 100, 105, 100, 25, 110, 20000),
    "จำนวนสุกรคงเหลือ"
  )
  expect_error(
    SwineBatch("T03", "KU-01", 100, 95, 100, 30, 25, 20000),
    "น้ำหนักสิ้นสุดต้องมากกว่าน้ำหนักเริ่มต้น"
  )
})

test_that("HerdAuditLogger logs batches and data frames", {
  logger <- HerdAuditLogger$new("KU Test Farm")
  b1 <- SwineBatch("B01", "KU-01", 200, 196, 100, 25, 113, 43100)
  b2 <- SwineBatch("B02", "KU-01", 100, 90, 110, 25, 95, 21000)
  logger$log_data_frame(as.data.frame(b1, b2))

  df <- logger$to_data_frame()
  expect_equal(nrow(df), 2L)
  alerts <- logger$get_alerts()
  expect_equal(nrow(alerts), 1L)
  expect_equal(alerts$BatchID, "B02")
})

test_that("Distribution-aware S3 stats and lm2 work properly", {
  s_bin <- stats(as.binomial(c(1, 1, 0, 1, 1)))
  expect_equal(s_bin$prob, 0.8)

  x <- cbind(Intercept = 1, X1 = c(1, 2, 3, 4, 5))
  y <- 3 + 2 * x[, "X1"]
  fit <- lm2(x, y)
  expect_equal(as.numeric(fit$coefficients), c(3, 2), tolerance = 1e-8)
  expect_equal(predict(fit, newdata = cbind(Intercept = 1, X1 = c(6, 10))), c(15, 23), tolerance = 1e-8)
})
