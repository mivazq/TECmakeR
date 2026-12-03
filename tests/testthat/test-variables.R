test_that("class helpers", {
  expect_equal(number_empl_from_employees(c(-1, 0, 1, 9, 10, 49, 50, 249, 250, 1e5)),
               c("_U", "_U", "ELT10", "ELT10", "E10T49", "E10T49", "E50T249", "E50T249", "EGE250", "EGE250"))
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
test_that("ENT counts enterprise_id, TRDR counts legalunit_id (only where requested)", {
  rules <- list(conf_status = function(cells) "F", obs_status = function(cells) "A", embargo_time = function(cells) NA)
  tbl <- data.frame(FLOW = "X", legalunit_id = c("l1", "l2", "l3"), enterprise_id = c("e1", "e1", "e2"), STAT_VAL = 1)
  cells <- .summarise_values(tbl, "FLOW", list(rules = rules, embargo_format = NA), trdr = TRUE)
  expect_equal(c(cells$ENT, cells$TRDR), c(2, 3))
  expect_false("TRDR" %in% names(.summarise_values(tbl, "FLOW", list(rules = rules, embargo_format = NA))))
})
test_that("TRDR below ENT is only a warning; missing ids are filled for B11", {
  rules <- list(conf_status = function(cells) "F", obs_status = function(cells) "A", embargo_time = function(cells) NA)
  tbl <- data.frame(FLOW = "X", legalunit_id = "l1", enterprise_id = c("e1", "e2"), STAT_VAL = 1)
  expect_warning(.summarise_values(tbl, "FLOW", list(rules = rules, embargo_format = NA), trdr = TRUE), "fewer traders")
  b <- data.frame(TRADE_POPULATION = c("BR", "PI", "NRT", "_U"), legalunit_id = c("l1", "l2", "l3", NA),
                  enterprise_id = c("e1", NA, "x", NA))
  f <- .fill_ids(b)
  expect_equal(f$enterprise_id, c("e1", "l2", "l3", "UNKNOWN"))                 # PI/NRT: the legal unit
  expect_equal(f$legalunit_id, c("l1", "l2", "l3", "UNKNOWN"))
})
test_that("type_trader_from_flows: missing ids give _U with a warning", {
  expect_warning(r <- type_trader_from_flows(c("a", "a", "b", NA), c("X", "M", "X", "X")), "TYPE_TRADER: 1 missing")
  expect_equal(r, c("TWT", "TWT", "OWT", "_U"))
})
