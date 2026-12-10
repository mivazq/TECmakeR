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
mk <- function() data.frame(legalunit_id = "1", enterprise_id = "1", activity_3d = "C101", NUMBER_EMPL = "ELT10", TYPE_CONTROL = "D",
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
  b <- mk(); b$activity_3d <- "G451"
  expect_error(check_base_table(b, setup), "not valid in NACE Rev. 2.1")
  b$activity_3d <- "G461"; expect_no_error(check_base_table(b, setup))
})
test_that("strict names / types / codes", {
  b <- mk(); names(b)[2] <- "ACTIVITY"; expect_error(check_base_table(b, setup), "lacks column")
  b <- mk(); b$NUMBER_EMPL <- "ZZ"; expect_error(check_base_table(b, setup), "not in the Matrix")
  b <- mk(); b$activity_3d <- "A011"; expect_error(check_base_table(b, setup), "activity_3d: 1 code\\(s\\) not valid in NACE Rev. 2.1")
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
  local_fake_partners()
  b <- mk(); b$country_isoalpha2 <- "ZZ"
  expect_error(check_base_table(b, setup), "not in the table of partner countries.*maintainer")
  b$country_isoalpha2 <- "XQ"
  expect_error(check_base_table(b, setup), "XQ to QA or QB")
  b$country_isoalpha2 <- "QA"; expect_no_error(check_base_table(b, setup))
})
test_that("a legal unit belongs to exactly one enterprise; the two ids may be identical", {
  b <- rbind(mk(), transform(mk(), enterprise_id = "2"))
  expect_error(check_base_table(b, setup), "legalunit_id: 1 legal unit\\(s\\) belong to more than one enterprise_id")
  b <- rbind(mk(), transform(mk(), legalunit_id = "2"))                        # two legal units, one enterprise
  expect_no_error(check_base_table(b, setup))
})
test_that("ids may be missing only where B11 does not count them", {
  pi <- transform(mk(), TRADE_POPULATION = "PI", enterprise_id = NA_character_)
  expect_no_error(check_base_table(pi, setup))                                  # PI/NRT: no enterprise
  expect_error(check_base_table(transform(pi, legalunit_id = NA_character_), setup),
               "legalunit_id \\(1\\).*only where it is _U")                   # but a legal unit
  u <- transform(mk(), TRADE_POPULATION = "_U", enterprise_id = NA_character_, legalunit_id = NA_character_)
  expect_no_error(check_base_table(u, setup))                                   # _U: no ids at all
  expect_error(check_base_table(transform(mk(), enterprise_id = NA_character_), setup),
               "enterprise_id \\(1\\).*PI, NRT or _U")                         # BR needs both
})

test_that("firm variables must have one value per enterprise", {
  b <- rbind(mk(), transform(mk(), legalunit_id = "2", NUMBER_EMPL = "_U"))
  expect_error(check_base_table(b, setup), "NUMBER_EMPL differs within 1 enterprise")
  b <- rbind(mk(), transform(mk(), legalunit_id = "2"))                        # same values: fine
  expect_no_error(check_base_table(b, setup))
})
