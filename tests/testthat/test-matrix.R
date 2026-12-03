test_that("lists of the Matrix are compared with the internal ones: one warning, execution continues", {
  skip_if_not_installed("writexl")
  sheet <- function(codes) data.frame(c("CL", codes), NA_character_, c("B1", rep("x", length(codes))))
  f <- tempfile(fileext = ".xlsx")
  mx <- function(fmt) data.frame(c("DSD", "ITGS_TEC", "Source"), c("TABLE_IDENTIFIER", "B1", NA), c("EMBARGO_TIME", fmt, NA))
  writexl::write_xlsx(list(UNIT_MEASURE = sheet(c("PN", "EUR", "AAA", "BBB")), REF_AREA = sheet(c("AA", "BB")),
                           Matrix = mx("YYYY-MM-DDTHH:MM:SS")), f, col_names = FALSE)
  expect_equal(.read_embargo_format(f), "YYYY-MM-DDTHH:MM:SS")
  expect_silent(.check_currencies(f, c("EUR", "AAA", "BBB")))           # PN is ignored
  expect_silent(.check_countries(f, c("AA", "BB")))
  expect_warning(res <- .check_currencies(f, c("EUR", "AAA", "CCC")), "discrepancy.*currencies.*inform the maintainer")
  expect_equal(res$missing_in_table, "BBB"); expect_equal(res$missing_in_matrix, "CCC")
  expect_warning(res <- .check_countries(f, c("AA", "CC")), "discrepancy.*countries.*inform the maintainer")
  expect_equal(res$missing_in_table, "BB"); expect_equal(res$missing_in_matrix, "CC")
})

test_that("the indicators of a breakdown come from the INDICATOR sheet of the Matrix", {
  setup <- list(
    codes = list(INDICATOR = data.frame(code = c("ENT", "STAT_VAL"), Bx = c(FALSE, TRUE), By = TRUE),
                 FLOW = data.frame(code = c("M", "X"), Bx = TRUE, By = TRUE)),
    layout = data.frame(breakdown = c("Bx", "By"), concept = "COUNTERPART_AREA", fixed = "W1"),
    fixed = c(FREQ = "A"), currency = "CCY",
    rules = list(conf_status = function(cells) "F", obs_status = function(cells) "A", embargo_time = function(cells) NA_character_),
    column_order = c("TABLE_IDENTIFIER", "FREQ", "COUNTERPART_AREA", "FLOW", "INDICATOR", "OBS_VALUE", "UNIT_MEASURE",
                     "OBS_STATUS", "CONF_STATUS", "EMBARGO_TIME"))
  tbl <- data.frame(FLOW = c("M", "X"), enterprise_id = 1:2, STAT_VAL = c(10, 20))
  expect_equal(unique(TECmakeR:::.finish(tbl, setup, "Bx", "FLOW")$INDICATOR), "STAT_VAL")
  expect_equal(sort(unique(TECmakeR:::.finish(tbl, setup, "By", "FLOW")$INDICATOR)), c("ENT", "STAT_VAL"))
})

test_that("column order comes from the Matrix sheet; a Matrix of another DSD is rejected", {
  skip_if_not_installed("writexl")
  mk <- function(dsd) {
    m <- data.frame(c("DSD", dsd, dsd, "Source: Eurostat"), c("TABLE_IDENTIFIER", "B1", "B2", NA), c("FREQ", "A", "A", NA), c("TABLE DESCRIPTION", "x", "y", NA))
    f <- tempfile(fileext = ".xlsx"); writexl::write_xlsx(list(Matrix = m), f, col_names = FALSE); f
  }
  expect_equal(.read_matrix_columns(mk("ITGS_TEC")), c("DATAFLOW", "TABLE_IDENTIFIER", "FREQ"))
  expect_error(.read_matrix_columns(mk("OTHER")), "does not look like")
})

test_that("the Matrix must use the NACE revision and CPA version of the year", {
  skip_if_not_installed("writexl")
  ov <- function(nace, cpa) {
    f <- tempfile(fileext = ".xlsx")
    writexl::write_xlsx(list(Overview = data.frame(
      a = c("Position key", NA, NA, "5", "9"), b = NA, c = NA, d = c("Concept", "ID", NA, "ACTIVITY", "PRODUCT"),
      e = NA, f = c("Representation", "Code list or format", "ID", nace, cpa))), f, col_names = FALSE)
    f
  }
  expect_silent(.check_matrix_year(ov("CL_NACE21", "CL_CPA22_PRODUCT"), 2025))
  expect_silent(.check_matrix_year(ov("CL_NACE2", "CL_CPA21_PRODUCT"), 2024))
  expect_error(.check_matrix_year(ov("CL_NACE21", "CL_CPA22_PRODUCT"), 2024), "does not fit the year 2024.*NACE 2\\.1.*needs NACE 2 and CPA 2\\.1")
  expect_error(.check_matrix_year(ov("CL_NACE2", "CL_CPA21_PRODUCT"), 2025), "does not fit the year 2025")
  expect_warning(.check_matrix_year(ov("CL_OTHER", "CL_CPA22_PRODUCT"), 2025), "Could not read the NACE version")
})
