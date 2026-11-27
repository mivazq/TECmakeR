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
                      nace_revision = "2.1", embargo_time = NA,
                      classifications = c(ACTIVITY = "CL_NACE21+1.2.0", PRODUCT = "CL_CPA22_PRODUCT+1.1", COUNTERPART_AREA = "CL_GEONOM+1.0"),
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

test_that("mismatch of year and Matrix nomenclatures warns in plain words", {
  cl <- c(ACTIVITY = "CL_NACE21+1.2.0", PRODUCT = "CL_CPA22_PRODUCT+1.1")
  expect_no_warning(TECmakeR:::check_classification_versions(cl, 2025, "2.1", "2.2"))
  expect_warning(TECmakeR:::check_classification_versions(cl, 2024, "2", "2.1"),
                 "Year 2024 requires NACE Rev. 2 and CPA 2.1, but the Matrix lists NACE Rev. 2.1 and CPA 2.2")
})
