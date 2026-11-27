test_that("generic priority rule and overrides", {
  expect_equal(priority_table("NUMBER_EMPL", c("_T", "0T9", "10T19")),
               list(`1` = c("0T9", "10T19"), `2` = "_T"))
  p <- priority_table("TYPE_CONTROL", c("D", "DI", "DM", "F", "_U", "_T"))
  expect_equal(names(p), c("1", "2", "3"))
  expect_error(priority_table("FLOW", c("X", "M", "_T", "Z")), "without priority")
})
test_that("activity priority tiers", {
  p <- activity_priority(finest = c("A", "B", "C10", "C101", "C102", "G", "_T"),
                         middle = c("A", "C", "G", "_U", "_T"),
                         coarsest = c("_T"))
  expect_equal(p[["6"]], "_T")
  expect_true("101" %in% p[["1"]])
})

test_that("observation attributes have no priority table, INDICATOR has", {
  codes <- list(INDICATOR = data.frame(code = c("ENT", "STAT_VAL"), B1 = TRUE),
                OBS_STATUS = data.frame(code = "A", B1 = TRUE),
                CONF_STATUS = data.frame(code = "F", B1 = TRUE))
  p <- build_priority(codes)
  expect_named(p, "INDICATOR")
})
