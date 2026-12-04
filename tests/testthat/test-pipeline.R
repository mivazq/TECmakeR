test_that("datasets are written as SDMX-CSV: semicolons, CRLF, no quotes, no scientific notation", {
  df <- data.frame(A = c("x", "y", "w"), OBS_VALUE = c(1e6, NA, 2.5), NOTE = c(NA, "z", NA), stringsAsFactors = FALSE)
  f <- tempfile(fileext = ".csv")
  .write_sdmx_csv(df, f)
  raw <- readBin(f, "raw", file.size(f))
  expect_equal(rawToChar(raw), "A;OBS_VALUE;NOTE\r\nx;1000000;\r\ny;;z\r\nw;2.5;")
  expect_false(any(raw == as.raw(0x22)))                       # no quotes
  expect_equal(sum(raw == as.raw(0x0a)), sum(raw == as.raw(0x0d)))   # every LF is part of a CRLF
  expect_error(.write_sdmx_csv(data.frame(A = "a;b"), f), "not valid in SDMX-CSV")
})

test_that("a warning says that no secondary confidentiality is applied when no cell is primary confidential", {
  expect_warning(.warn_no_primary(list(B1 = data.frame(CONF_STATUS = c("F", "F")))), "No confidential flag")
  expect_silent(.warn_no_primary(list(B1 = data.frame(CONF_STATUS = c("F", "F")), B2 = data.frame(CONF_STATUS = "C"))))
})

test_that("save_datasets writes Rdata and/or csv per dataset; the log has its own writer", {
  ds <- list(B1 = data.frame(A = c("x", "y"), OBS_VALUE = c(1e6, NA)), B2 = data.frame(A = "z", OBS_VALUE = 2))
  d1 <- tempfile(); save_datasets(ds, d1)
  expect_setequal(list.files(d1), c("B1.Rdata", "B2.Rdata"))
  e <- new.env(); load(file.path(d1, "B1.Rdata"), envir = e)
  expect_equal(e$B1, ds$B1)
  d2 <- tempfile(); save_datasets(ds, d2, format = "csv")
  expect_setequal(list.files(d2), c("B1.csv", "B2.csv"))
  d3 <- tempfile(); save_datasets(ds, d3, format = c("Rdata", "csv"))
  expect_length(list.files(d3), 4)
  expect_error(save_datasets(ds, tempfile(), format = "xlsx"))
  f <- file.path(tempfile(), "log.csv")
  write_confidentiality_log(data.frame(dataset = "B1", n = 1L), f)
  expect_equal(readLines(f), c('"dataset";"n"', '"B1";1'))
})
