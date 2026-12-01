# Minimal setup: dimensions in DSD order, code sheets whose order is not alphabetical
.fake_setup <- function(id = "B1", year = 2025) {
  cs <- function(code) data.frame(code = code, setNames(list(TRUE), id))
  list(year = year, sending_country = "CH", currency = "CHF", embargo_format = "YYYY-MM-DDTHH:MM:SS",
       dimensions = c("TABLE_IDENTIFIER", "REF_AREA", "FLOW", "INDICATOR", "TIME_PERIOD"),
       fixed = c(REF_AREA = "CH", TIME_PERIOD = as.character(year), DECIMALS = "0", UNIT_MULT = "0"),
       column_order = c("DATAFLOW", "TABLE_IDENTIFIER", "REF_AREA", "FLOW", "INDICATOR", "TIME_PERIOD",
                        "OBS_VALUE", "OBS_STATUS", "CONF_STATUS", "DECIMALS", "UNIT_MULT", "UNIT_MEASURE", "EMBARGO_TIME"),
       codes = list(FLOW = cs(c("_T", "X", "M")), INDICATOR = cs(c("STAT_VAL", "ENT", "TRDR")),
                    TRADE_POPULATION = cs(c("BR", "PI")),
                    OBS_STATUS = cs(c("A", "E")), CONF_STATUS = cs(c("F", "C"))),
       layout = data.frame(breakdown = id, concept = c("FLOW", "TRADE_POPULATION"), fixed = NA_character_))
}
.fake_cells <- function(id, ...) data.frame(TABLE_IDENTIFIER = id, REF_AREA = "CH", TIME_PERIOD = "2025",
                                            OBS_VALUE = 1, OBS_STATUS = "A", CONF_STATUS = "F", ..., stringsAsFactors = FALSE)

test_that("rows come from the Matrix in DSD dimension order; missing ones are added with zeros", {
  s <- .fake_setup()
  b <- .fake_cells("B1", FLOW = c("M", "X"), INDICATOR = "STAT_VAL")
  r <- fill_combinations(list(B1 = b), s)
  f <- r$filled$B1
  expect_equal(colnames(f), s$column_order)
  # FLOW in the order of its code sheet, INDICATOR last within FLOW
  expect_equal(paste(f$FLOW, f$INDICATOR), c("_T STAT_VAL", "_T ENT", "_T TRDR", "X STAT_VAL", "X ENT", "X TRDR", "M STAT_VAL", "M ENT", "M TRDR"))
  expect_equal(unique(f$DATAFLOW), "ESTAT:COMEXT_TEC2B1_A(1.0)")
  expect_equal(f$OBS_VALUE[f$FLOW == "_T"], c(0, 0, 0))
  expect_equal(f$UNIT_MEASURE[f$INDICATOR == "STAT_VAL"], rep("CHF", 3)); expect_equal(unique(f$UNIT_MEASURE[f$INDICATOR == "ENT"]), "PN")
  expect_equal(nrow(r$added$B1), 7)
  expect_equal(names(r$added$B1), c("FLOW", "INDICATOR", "OBS_VALUE", "OBS_STATUS", "CONF_STATUS"))
  expect_equal(fill_combinations(list(B1 = transform(b, TIME_PERIOD = "2024")), .fake_setup(year = 2024))$filled$B1$DATAFLOW[1],
               "ESTAT:COMEXT_TECB1_A(3.0)")
  expect_error(fill_combinations(list(B1 = rbind(b, transform(b[1, ], FLOW = "Z"))), s), "not in the Matrix")
})

test_that("added combinations: OBS_VALUE 0, CONF_STATUS F, OBS_STATUS and EMBARGO_TIME from rules (one per cell); invalid rules are errors", {
  s <- .fake_setup(); b <- .fake_cells("B1", FLOW = "X", INDICATOR = "STAT_VAL")
  f <- fill_combinations(list(B1 = b), s, obs_status = function(cells) ifelse(cells$FLOW == "M", "E", "A"),
                         embargo_time = function(cells) ifelse(cells$FLOW == "M", "2027-01-31", NA))$filled$B1
  added <- f[f$FLOW != "X" | f$INDICATOR != "STAT_VAL", ]
  expect_equal(unique(added$OBS_VALUE), 0); expect_equal(unique(added$CONF_STATUS), "F")
  expect_equal(paste(added$FLOW, added$OBS_STATUS)[added$FLOW %in% c("M", "X")] |> unique(), c("X A", "M E"))
  expect_equal(unique(added$EMBARGO_TIME[added$FLOW == "M"]), "2027-01-31T00:00:00")   # same for all indicators of the cell
  expect_true(all(is.na(f$EMBARGO_TIME[f$FLOW != "M"])))
  expect_error(fill_combinations(list(B1 = b), s, obs_status = "A"), "must be a function")
  expect_error(fill_combinations(list(B1 = b), s, obs_status = function(cells) "Z"), "not allowed in the Matrix")
  expect_error(fill_combinations(list(B1 = b), s, embargo_time = function(cells) "31.01.2027"), "time stamp")
})

test_that("B11: TRDR for PI is optional: rows present are kept, none is added or removed", {
  s <- .fake_setup("B11"); s$dimensions <- c("TABLE_IDENTIFIER", "REF_AREA", "FLOW", "TRADE_POPULATION", "INDICATOR", "TIME_PERIOD")
  s$column_order <- append(s$column_order, "TRADE_POPULATION", 3)
  s$layout <- data.frame(breakdown = "B11", concept = c("FLOW", "TRADE_POPULATION"), fixed = NA_character_)
  n_opt <- function(r) sum(r$filled$B11$TRADE_POPULATION == "PI" & r$filled$B11$INDICATOR == "TRDR")
  b <- .fake_cells("B11", FLOW = "X", TRADE_POPULATION = "BR", INDICATOR = "ENT")
  expect_equal(n_opt(fill_combinations(list(B11 = b), s)), 0)
  one <- rbind(b, transform(b, TRADE_POPULATION = "PI", INDICATOR = "TRDR"))     # only for FLOW X
  r <- fill_combinations(list(B11 = one), s)
  expect_equal(n_opt(r), 1)
  expect_equal(r$filled$B11$FLOW[r$filled$B11$TRADE_POPULATION == "PI" & r$filled$B11$INDICATOR == "TRDR"], "X")
})

test_that("conf_status, obs_status and embargo_time are rules on the cells; their values are checked", {
  rules <- list(conf_status = function(cells) ifelse(cells$ENT_VALUE < 3, "C", "F"),
                obs_status = function(cells) ifelse(cells$ENT_VALUE < 3, "E", "A"),
                embargo_time = function(cells) ifelse(cells$ENT_VALUE < 3, as.character(as.Date("2027-01-31")), NA))
  tbl <- data.frame(entid = c(1, 2, 3:12), FLOW = c("X", "X", rep("M", 10)), CHF_VALUE = 1)
  out <- .summarise_values(tbl, "FLOW", list(rules = rules, embargo_format = "YYYY-MM-DDTHH:MM:SS"))
  expect_equal(out$CONF_STATUS[out$FLOW == "X"], "C"); expect_equal(out$OBS_STATUS[out$FLOW == "X"], "E")
  expect_equal(out$EMBARGO_TIME[out$FLOW == "X"], "2027-01-31T00:00:00")
  expect_equal(out$CONF_STATUS[out$FLOW == "M"], "F"); expect_true(is.na(out$EMBARGO_TIME[out$FLOW == "M"]))
  bad <- function(name, f) .summarise_values(tbl, "FLOW", list(rules = replace(rules, name, list(f))))
  expect_error(bad("conf_status", function(cells) NA_character_), "conf_status")
  expect_error(bad("obs_status", function(cells) 1), "obs_status")
  expect_error(bad("embargo_time", function(cells) "31.01.2027"), "time stamp")
  # a time stamp in another format than the Matrix's is an error when the datasets are checked
  expect_error(.check_embargo(data.frame(EMBARGO_TIME = "2027-01-31"), list(embargo_format = "YYYY-MM-DDTHH:MM:SS"), "B1"),
               "format of the Matrix")
  expect_error(build_breakdowns(data.frame(), list(codes = NULL, year = 2025), conf_status = "F"), "must be a function")
})
