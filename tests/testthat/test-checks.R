codes <- list(
  ACTIVITY = data.frame(code = c("C101", "G461", "_U", "_T"), B1 = TRUE),
  NUMBER_EMPL = data.frame(code = c("ELT10", "E10T49", "_U", "_T"), B1 = TRUE),
  TYPE_CONTROL = data.frame(code = c("D", "F", "_U", "_T"), B1 = TRUE),
  EXPORTS_INTENSITY = data.frame(code = c("PC0", "_U", "_T"), B1 = TRUE),
  TYPE_TRADER = data.frame(code = c("TWT", "OWT", "_U", "_T"), B1 = TRUE),
  TRADE_POPULATION = data.frame(code = c("BR", "PI", "_T"), B1 = TRUE),
  FLOW = data.frame(code = c("M", "X", "_T"), B1 = TRUE),
  PRODUCT = data.frame(code = c("P", "_U", "_T"), B1 = TRUE))
setup <- list(codes = codes, year = 2025)
mk <- function() data.frame(entid = "1", ACTIVITY_3D = "C101", NUMBER_EMPL = "ELT10", TYPE_CONTROL = "D",
  EXPORTS_INTENSITY = "PC0", TYPE_TRADER = "TWT", TRADE_POPULATION = "BR",
  is_BRM = FALSE, FLOW = "X", country_isoalpha2 = "DE",
  PRODUCT = "P", STAT_VAL = 5, stringsAsFactors = FALSE)
test_that("missing values are an error, nothing is modified", {
  b <- mk(); b$NUMBER_EMPL <- NA_character_
  expect_error(check_base_table(b, setup), "Missing values are not allowed.*NUMBER_EMPL \\(1\\)")
  b <- mk(); b$STAT_VAL <- NA_real_
  expect_error(check_base_table(b, setup), "Missing values are not allowed.*STAT_VAL")
})
test_that("NACE validity by year", {
  b <- mk(); b$ACTIVITY_3D <- "G451"
  expect_error(check_base_table(b, setup), "not valid in NACE Rev. 2.1")
  b$ACTIVITY_3D <- "G461"; expect_no_error(check_base_table(b, setup))
})
test_that("strict names / types / codes", {
  b <- mk(); names(b)[2] <- "ACTIVITY"; expect_error(check_base_table(b, setup), "lacks column")
  b <- mk(); b$NUMBER_EMPL <- "ZZ"; expect_error(check_base_table(b, setup), "not in the Matrix")
  b <- mk(); b$ACTIVITY_3D <- "A011"; expect_error(check_base_table(b, setup), "ACTIVITY_3D: 1 code\\(s\\) not valid in NACE Rev. 2.1")
  b <- mk(); b$PRODUCT <- "ZZ"; expect_error(check_base_table(b, setup), "PRODUCT: 1 code\\(s\\) not valid in the CPA version of the year 2025")
  b <- mk(); b$STAT_VAL <- "5"; expect_error(check_base_table(b, setup), "numeric")
  for (v in c(5.5, 0, -3)) { b <- mk(); b$STAT_VAL <- v; expect_error(check_base_table(b, setup), "positive integers.*base units") }
})

test_that("no breakdown is built from a base table that fails the check", {
  b <- mk(); b$PRODUCT <- "ZZ"
  expect_error(build_breakdowns(b, setup), "not valid in the CPA version")
  expect_error(build_breakdowns(mk()[, -1], setup), "lacks column")
})

test_that("partner codes must be in the table and assigned", {
  b <- mk(); b$country_isoalpha2 <- "ZZ"
  expect_error(check_base_table(b, setup), "not in the table of partner countries.*maintainer")
  b$country_isoalpha2 <- "QQ"
  expect_error(check_base_table(b, setup), "QQ to QR or QS")
  b$country_isoalpha2 <- "QR"; expect_no_error(check_base_table(b, setup))
})
