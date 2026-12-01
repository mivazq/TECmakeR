test_that("reporter info", {
  expect_equal(reporter_info("CH", 2025), list(group = "EFTA&CC", currency = "CHF"))
  expect_equal(reporter_info("AT", 2025), list(group = "MS", currency = "EUR"))
  expect_equal(reporter_info("BG", 2025)$currency, "BGN")
  expect_equal(reporter_info("BG", 2026)$currency, "EUR")
  expect_equal(reporter_info("HR", 2022)$currency, "HRK")
  expect_equal(reporter_info("HR", 2023)$currency, "EUR")
  expect_equal(reporter_info("XS", 2025)$group, "EFTA&CC")
  expect_error(reporter_info("XX", 2025), "not in the table")
  expect_false(anyDuplicated(reporting_countries_table()$code) > 0)
})

test_that("print of the setup shows the fixed concepts", {
  s <- structure(list(year = 2025L, sending_country = "CH", group = "EFTA&CC", currency = "CHF",
                      embargo_time = NA,
                      fixed = c(FREQ = "A", TIME_PERIOD = "2025", REF_AREA = "CH", DECIMALS = "0",
                                UNIT_MULT = "0")), class = "tec_setup")
  out <- paste(capture.output(print(s)), collapse = "\n")
  expect_match(out, "UNIT_MEASURE = CHF if INDICATOR = STAT_VAL, else PN")
  expect_match(out, "TEC 2025 setup for Switzerland \\(Reporting as EFTA Member or EU Candidate Country\\)")
  expect_no_match(out, "OBS_STATUS")
  expect_match(out, "REF_AREA     = CH")
  expect_match(out, "EMBARGO_TIME = NA")
  expect_no_match(out, "NACE|CPA|GEONOM")
})
