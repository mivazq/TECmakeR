test_that("class helpers", {
  expect_equal(number_empl_from_employees(c(-1, 0, 1, 9, 10, 49, 50, 249, 250, 1e5)),
               c("_U", "_U", "ELT10", "ELT10", "E10T49", "E10T49", "E50T249", "E50T249", "EGE250", "EGE250"))
  expect_equal(number_partners_from_count(c(1, 2, 3, 5, 6, 9, 10, 14, 15, 19, 20, 100)),
               c("P1", "P2", "P3T5", "P3T5", "P6T9", "P6T9", "P10T14", "P10T14", "P15T19", "P15T19", "PGE20", "PGE20"))
  expect_error(number_empl_from_employees("a"), "numeric")
  expect_warning(number_empl_from_employees(c(NA, 5, NA)), "NUMBER_EMPL: 2 missing value\\(s\\) set to '_U'")
  expect_no_warning(number_empl_from_employees(c(0, 5)))
  expect_warning(r <- exports_intensity_from_values(c(0, 10, 30, 60, 90, 500, 10), c(100, 100, 100, 100, 100, 100, NA)),
                 "EXPORTS_INTENSITY: 1 missing value")
  expect_equal(r, c("PC0", "PC0T24", "PC25T49", "PC50T74", "PC_GE75", "PC_GE75", "_U"))
  expect_equal(exports_intensity_from_values(c(0, 5), c(NA, 0)), c("PC0", "PC_GE75"))
})
test_that("type trader and trade population", {
  expect_equal(type_trader_from_flows(c(1, 1, 2), c("X", "M", "X")), c("TWT", "TWT", "OWT"))
  tp <- trade_population(c("D", "_U", "_U", "D"), c("1", "_U", "_U", "1"), c("E", "_U", "E", "E"),
                         c("C101", "_U", "_U", "C101"), c(FALSE, FALSE, FALSE, TRUE), c(FALSE, FALSE, FALSE, FALSE))
  expect_equal(tp$TRADE_POPULATION, c("BR", "NCL", "BR", "PI"))
  expect_equal(tp$is_BRM, c(FALSE, TRUE, TRUE, FALSE))
})

test_that("trade without trader id is unknown trade (_U)", {
  tp <- trade_population(c("_U", "D"), c("_U", "1"), c("_U", "E"), c("_U", "A011"),
                         is_pi = c(FALSE, FALSE), is_nrt = c(FALSE, FALSE),
                         is_unknown = c(TRUE, FALSE))
  expect_equal(tp$TRADE_POPULATION, c("_U", "BR"))
  expect_equal(tp$is_BRM, c(FALSE, FALSE))
})
