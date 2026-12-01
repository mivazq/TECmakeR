codes <- list(
  ACTIVITY = data.frame(code = c("C101", "G461", "_U", "_T"), B1 = TRUE),
  NUMBER_EMPL = data.frame(code = c("ELT10", "E10T49", "_U", "_T"), B1 = TRUE),
  TYPE_CONTROL = data.frame(code = c("D", "F", "_U", "_T"), B1 = TRUE),
  EXPORTS_INTENSITY = data.frame(code = c("PC0", "_U", "_T"), B1 = TRUE),
  TYPE_TRADER = data.frame(code = c("TWT", "OWT", "_U", "_T"), B1 = TRUE),
  NUMBER_PARTNERS = data.frame(code = c("P1", "_U", "_T"), B1 = TRUE),
  TRADE_POPULATION = data.frame(code = c("BR", "PI", "_T"), B1 = TRUE),
  FLOW = data.frame(code = c("M", "X", "_T"), B1 = TRUE),
  PRODUCT = data.frame(code = c("P", "_U", "_T"), B1 = TRUE))
mk <- function() data.frame(entid = "1", ACTIVITY_3D = "C101", NUMBER_EMPL = "ELT10", TYPE_CONTROL = "D",
  EXPORTS_INTENSITY = "PC0", TYPE_TRADER = "TWT", NUMBER_PARTNERS = "P1", TRADE_POPULATION = "BR",
  is_BRM = FALSE, FLOW = "X", country_isoalpha2 = "DE", geo_area = "A", eco_area = "B",
  PRODUCT = "P", CHF_VALUE = 5, stringsAsFactors = FALSE)
test_that("valid table passes", { expect_no_error(check_base_table(mk(), codes, 2025)) })
test_that("NA -> _U warns with count", {
  b <- mk(); b$NUMBER_EMPL <- NA_character_
  expect_warning(r <- check_base_table(b, codes, 2025), "1 of 1 observations")
  expect_equal(r$NUMBER_EMPL, "_U")
})
test_that("NA in TYPE_TRADER is an error", {
  b <- mk(); b$TYPE_TRADER <- NA_character_
  expect_error(check_base_table(b, codes, 2025), "Missing values")
})
test_that("NACE validity by year", {
  b <- mk(); b$ACTIVITY_3D <- "G451"
  expect_error(check_base_table(b, codes, 2025), "not valid in NACE Rev. 2.1")
  b$ACTIVITY_3D <- "G461"; expect_no_error(check_base_table(b, codes, 2025))
})
test_that("strict names / types / codes", {
  b <- mk(); names(b)[2] <- "ACTIVITY"; expect_error(check_base_table(b, codes, 2025), "lacks column")
  b <- mk(); b$NUMBER_EMPL <- "ZZ"; expect_error(check_base_table(b, codes, 2025), "not in the Matrix")
  b <- mk(); b$PRODUCT <- "ZZ"; expect_error(check_base_table(b, codes, 2025), "PRODUCT: code\\(s\\) not in the Matrix")
  b <- mk(); b$CHF_VALUE <- "5"; expect_error(check_base_table(b, codes, 2025), "numeric")
})

test_that("no breakdown is built from a base table that fails the check", {
  b <- mk(); b$PRODUCT <- "ZZ"
  setup <- list(codes = codes, year = 2025)
  expect_error(build_breakdowns(b, setup), "not in the Matrix")
  expect_error(build_breakdowns(mk()[, -1], setup), "lacks column")
})
