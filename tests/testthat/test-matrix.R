test_that("currencies of the Matrix are compared with a list of currencies, PN ignored", {
  skip_if_not_installed("writexl")
  sheet <- data.frame(c("CL_UNIT", "PN", "EUR", "AAA", "BBB"), NA_character_, c("B1", "x", "x", "x", "x"))
  f <- tempfile(fileext = ".xlsx")
  writexl::write_xlsx(list(UNIT_MEASURE = sheet), f, col_names = FALSE)
  expect_silent(res <- check_currencies(f, c("EUR", "AAA", "BBB")))
  expect_length(res$missing_in_table, 0); expect_length(res$missing_in_matrix, 0)
  expect_warning(expect_warning(res <- check_currencies(f, c("EUR", "AAA", "CCC")), "not in the table"), "not in the Matrix")
  expect_equal(res$missing_in_table, "BBB")
  expect_equal(res$missing_in_matrix, "CCC")
})

test_that("the indicators of a breakdown come from the INDICATOR sheet of the Matrix", {
  setup <- list(
    codes = list(INDICATOR = data.frame(code = c("ENT", "STAT_VAL"), Bx = c(FALSE, TRUE), By = TRUE),
                 FLOW = data.frame(code = c("M", "X"), Bx = TRUE, By = TRUE)),
    layout = data.frame(breakdown = c("Bx", "By"), concept = "COUNTERPART_AREA", fixed = "W1"),
    fixed = c(FREQ = "A"), embargo_time = NA, currency = "CCY", obs_status = function(cells) "A",
    column_order = c("TABLE_IDENTIFIER", "FREQ", "COUNTERPART_AREA", "FLOW", "INDICATOR", "OBS_VALUE", "UNIT_MEASURE",
                     "OBS_STATUS", "CONF_STATUS", "EMBARGO_TIME"))
  tbl <- data.frame(FLOW = c("M", "X"), entid = 1:2, CHF_VALUE = c(10, 20))
  expect_equal(unique(TECmakeR:::.finish(tbl, setup, "Bx", "FLOW")$INDICATOR), "STAT_VAL")
  expect_equal(sort(unique(TECmakeR:::.finish(tbl, setup, "By", "FLOW")$INDICATOR)), c("ENT", "STAT_VAL"))
})
