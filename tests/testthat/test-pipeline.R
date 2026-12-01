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
