test_that("fill adds missing combinations with zeros and checks template superset", {
  d <- tempfile(); dir.create(d)
  b <- data.frame(TABLE_IDENTIFIER = "B1", REF_AREA = "CH", FLOW = c("X", "M"), INDICATOR = "STAT_VAL",
                  TIME_PERIOD = "2025", OBS_VALUE = c(10, 20), OBS_STATUS = "A", CONF_STATUS = "F",
                  UNIT_MEASURE = "CHF", EMBARGO_TIME = NA, stringsAsFactors = FALSE)
  tmpl <- data.frame(DATAFLOW = "X", TABLE_IDENTIFIER = "B1", REF_AREA = "AT", FLOW = c("X", "M", "_T"),
                     INDICATOR = "STAT_VAL", TIME_PERIOD = "2025", OBS_VALUE = "", OBS_STATUS = "",
                     CONF_STATUS = "", UNIT_MEASURE = "EUR", EMBARGO_TIME = "")
  utils::write.table(tmpl, file.path(d, "List_of_records_TEC2B1_EFTA&CC_2025.csv"), sep = ";", row.names = FALSE)
  tf <- file.path(d, "List_of_records_TEC2B1_EFTA&CC_2025.csv")   # any file name works
  setup <- list(sending_country = "CH", currency = "CHF", embargo_time = NA, column_order = colnames(tmpl),
                codes = list(OBS_STATUS = data.frame(code = c("A", "E"), B1 = TRUE), CONF_STATUS = data.frame(code = c("F", "C"), B1 = TRUE)),
                
                layout = data.frame(breakdown = "B1", concept = "FLOW", fixed = NA_character_))
  r <- fill_combinations(list(B1 = b), tf, setup)
  f <- r$filled$B1
  expect_equal(nrow(f), 3)
  expect_equal(f$OBS_VALUE[f$FLOW == "_T"], 0)
  expect_equal(f$CONF_STATUS[f$FLOW == "_T"], "F")
  expect_equal(unique(f$REF_AREA), "CH"); expect_equal(unique(f$UNIT_MEASURE), "CHF")
  expect_equal(nrow(r$added$B1), 1)
  expect_equal(names(r$added$B1), c("FLOW", "INDICATOR", "OBS_VALUE", "OBS_STATUS", "CONF_STATUS"))
  b2 <- rbind(b, transform(b[1, ], FLOW = "Z"))
  expect_error(fill_combinations(list(B1 = b2), tf, setup), "do not exist in the template")
})

test_that("obs_status rule is applied per cell like CONF_STATUS", {
  cells <- data.frame(ENT_VALUE = c(2, 10), CHF_VALUE = c(5, 6), CONF_STATUS = c("C", "F"))
  setup <- list(obs_status = function(cells) ifelse(cells$ENT_VALUE < 4, "E", "A"))
  tbl <- data.frame(entid = c(1, 2, rep(3:12, 1)), FLOW = c("X", "X", rep("M", 10)), CHF_VALUE = 1)
  out <- TECmakeR:::.summarise_values(tbl, "FLOW", setup)
  expect_equal(out$OBS_STATUS[out$FLOW == "X"], "E")
  expect_equal(out$OBS_STATUS[out$FLOW == "M"], "A")
  bad <- list(obs_status = function(cells) NA_character_)
  expect_error(TECmakeR:::.summarise_values(tbl, "FLOW", bad), "obs_status")
})

test_that("filled table follows the template's column and row order", {
  d <- tempfile(); dir.create(d); tf <- file.path(d, "t.csv")
  tmpl <- data.frame(DATAFLOW = "X", TABLE_IDENTIFIER = "B1", REF_AREA = "AT", INDICATOR = "STAT_VAL",
                     FLOW = c("_T", "X", "M"), TIME_PERIOD = "2025", UNIT_MEASURE = "EUR",
                     EMBARGO_TIME = "", OBS_VALUE = "", OBS_STATUS = "", CONF_STATUS = "")
  utils::write.table(tmpl, tf, sep = ";", row.names = FALSE)
  b <- data.frame(TABLE_IDENTIFIER = "B1", REF_AREA = "CH", FLOW = c("M", "X"), INDICATOR = "STAT_VAL",
                  TIME_PERIOD = "2025", OBS_VALUE = c(1, 2), OBS_STATUS = "A", CONF_STATUS = "F",
                  UNIT_MEASURE = "CHF", EMBARGO_TIME = NA, stringsAsFactors = FALSE)
  f <- fill_combinations(list(B1 = b), tf, list(sending_country = "CH", currency = "CHF", embargo_time = NA, column_order = colnames(tmpl),
                codes = list(OBS_STATUS = data.frame(code = c("A", "E"), B1 = TRUE), CONF_STATUS = data.frame(code = c("F", "C"), B1 = TRUE)),
                
                                                layout = data.frame(breakdown = "B1", concept = "FLOW", fixed = NA_character_)))$filled$B1
  expect_equal(colnames(f), colnames(tmpl))
  expect_equal(f$FLOW, c("_T", "X", "M"))
})

test_that("a template with other columns than the reference template is an error", {
  d <- tempfile(); dir.create(d); tf <- file.path(d, "t.csv")
  tmpl <- data.frame(DATAFLOW = "X", TABLE_IDENTIFIER = "B1", REF_AREA = "AT", FLOW = "X",
                     INDICATOR = "STAT_VAL", TIME_PERIOD = "2025", OBS_VALUE = "", UNIT_MEASURE = "EUR")
  utils::write.table(tmpl, tf, sep = ";", row.names = FALSE)
  b <- data.frame(TABLE_IDENTIFIER = "B1", REF_AREA = "CH", FLOW = "X", INDICATOR = "STAT_VAL",
                  TIME_PERIOD = "2025", OBS_VALUE = 1, UNIT_MEASURE = "CHF")
  setup <- list(sending_country = "CH", currency = "CHF", embargo_time = NA,
                column_order = c(colnames(tmpl), "EMBARGO_TIME"),
                codes = list(OBS_STATUS = data.frame(code = "A", B1 = TRUE), CONF_STATUS = data.frame(code = "F", B1 = TRUE)))
  expect_error(fill_combinations(list(B1 = b), tf, setup), "other columns")
})

test_that("status of added combinations can be set; OBS_VALUE is always 0", {
  d <- tempfile(); dir.create(d); tf <- file.path(d, "t.csv")
  tmpl <- data.frame(DATAFLOW = "X", TABLE_IDENTIFIER = "B1", REF_AREA = "AT", FLOW = c("X", "M"),
                     INDICATOR = "STAT_VAL", TIME_PERIOD = "2025", OBS_VALUE = "", OBS_STATUS = "",
                     CONF_STATUS = "", UNIT_MEASURE = "EUR", EMBARGO_TIME = "")
  utils::write.table(tmpl, tf, sep = ";", row.names = FALSE)
  b <- data.frame(TABLE_IDENTIFIER = "B1", REF_AREA = "CH", FLOW = "X", INDICATOR = "STAT_VAL",
                  TIME_PERIOD = "2025", OBS_VALUE = 5, OBS_STATUS = "A", CONF_STATUS = "F",
                  UNIT_MEASURE = "CHF", EMBARGO_TIME = NA)
  setup <- list(sending_country = "CH", currency = "CHF", embargo_time = NA, column_order = colnames(tmpl),
                codes = list(OBS_STATUS = data.frame(code = c("A", "E"), B1 = TRUE), CONF_STATUS = data.frame(code = c("F", "C"), B1 = TRUE)),
                
                layout = data.frame(breakdown = "B1", concept = "FLOW", fixed = NA_character_))
  r <- fill_combinations(list(B1 = b), tf, setup, obs_status = "E", conf_status = "C")
  f <- r$filled$B1
  expect_equal(f$OBS_VALUE[f$FLOW == "M"], 0)
  expect_equal(f$OBS_STATUS, c("A", "E")); expect_equal(f$CONF_STATUS, c("F", "C"))
  expect_equal(r$added$B1$OBS_STATUS, "E")
  expect_error(fill_combinations(list(B1 = b), tf, setup, obs_status = NA), "obs_status")
})

test_that("status codes of added combinations must be allowed in the Matrix", {
  d <- tempfile(); dir.create(d); tf <- file.path(d, "t.csv")
  tmpl <- data.frame(DATAFLOW = "X", TABLE_IDENTIFIER = "B1", REF_AREA = "AT", FLOW = "X", INDICATOR = "STAT_VAL",
                     TIME_PERIOD = "2025", OBS_VALUE = "", OBS_STATUS = "", CONF_STATUS = "", UNIT_MEASURE = "EUR", EMBARGO_TIME = "")
  utils::write.table(tmpl, tf, sep = ";", row.names = FALSE)
  setup <- list(sending_country = "CH", currency = "CHF", embargo_time = NA, column_order = colnames(tmpl),
                codes = list(OBS_STATUS = data.frame(code = c("A", "E"), B1 = TRUE),
                             CONF_STATUS = data.frame(code = c("F", "C"), B1 = TRUE)))
  expect_error(fill_combinations(list(B1 = data.frame()), tf, setup, obs_status = "Z"), "not allowed in the Matrix")
  expect_error(fill_combinations(list(B1 = data.frame()), tf, setup, conf_status = "Q"), "not allowed in the Matrix")
})
