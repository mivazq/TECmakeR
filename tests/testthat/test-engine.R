test_that("the updated rulebook layout is read: footnote above the header, *** rules, VALIDITY END", {
  skip_if_not_installed("writexl")
  header <- c("CONCEPT ID /               DATASET", "RULE_ID", "RULE", "VALIDITY START", "VALIDITY END",
              paste0("B", 1:11), "ERROR SEVERITY", "ERROR TYPE")
  row <- function(id, b) c("FLOW", id, "_T=M+X", "2010", NA, ifelse(paste0("B", 1:11) %in% b, "X", NA), "E", "EQ")
  m <- rbind(c("* = Rule not applicable for EFTA and CC countries", rep(NA, length(header) - 1)),
             header,
             row("R_01_EQ", "B1"), row("R_02_EQ*", "B1"), row("R_03_EQ**", "B1"),
             row("R_04_EQ***", c("B1", "B3", "B4", "B7")))
  f <- tempfile(fileext = ".xlsx")
  writexl::write_xlsx(list(Sheet1 = as.data.frame(m, stringsAsFactors = FALSE)), f, col_names = FALSE)

  ms <- .read_validation_rules(f, 2025, "MS")
  expect_equal(ms$rule_id, c("R_01_EQ", "R_02_EQ*", "R_04_EQ***"))
  expect_equal(ms$applicable[[3]], c("B1", "B3", "B4", "B7"))
  expect_equal(ms$year_end, rep(NA_real_, 3))

  ef <- .read_validation_rules(f, 2025, "EFTA&CC")
  expect_equal(ef$rule_id, c("R_01_EQ", "R_03_EQ**", "R_04_EQ***"))
  expect_equal(ef$applicable[[1]], "B1")
  expect_equal(ef$applicable[[3]], c("B3", "B4"))      # *** : EFTA&CC only in B3 and B4
})

test_that("load-time record checks with WHERE conditions", {
  df <- data.frame(
    INDICATOR = c("ENT", "STAT_VAL", "STAT_VAL", "TRDR"), UNIT_MEASURE = c("PN", "CHF", "CHF", "PN"),
    REF_AREA = "CH", CONF_STATUS = c("F", "C", "F", "F"),
    TRADE_POPULATION = c("BR", "BR", "_T", "NCL"), stringsAsFactors = FALSE)
  chk <- function(expr) .check_ct(expr, df, list(B11 = df), list())$STATUS

  expect_equal(chk("UNIT_MEASURE=PN WHERE (INDICATOR IN (ENT,TRDR))"), "PASS")
  expect_equal(chk("UNIT_MEASURE=PN WHERE INDICATOR=STAT_VAL"), "FAIL")
  expect_equal(chk("LEFT(UNIT_MEASURE,2)=REF_AREA WHERE (INDICATOR=STAT_VAL AND REF_AREA IN (CH,NO))"), "PASS")
  expect_equal(chk("LEFT(UNIT_MEASURE,2)=REF_AREA WHERE (INDICATOR=STAT_VAL AND REF_AREA IN (AT,DE))"), "PASS")  # no record selected
  expect_equal(chk("UNIT_MEASURE=EUR WHERE (INDICATOR=STAT_VAL AND REF_AREA IN (AT,DE))"), "PASS")              # no record selected
  expect_equal(chk("UNIT_MEASURE=EUR WHERE (INDICATOR=STAT_VAL AND REF_AREA IN (CH,DE))"), "FAIL")
  expect_equal(chk("CONF_STATUS <> C WHERE (TRADE_POPULATION IN (_T,BR))"), "FAIL")                             # STAT_VAL, BR is C
  expect_equal(chk("CONF_STATUS <> C WHERE (TRADE_POPULATION IN (_T,NCL))"), "PASS")
  expect_match(.check_ct("UNIT_MEASURE=PN WHERE (INDICATOR=STAT_VAL)", df, list(), list())$ACTUAL, "CHF")

  # a column that does not exist is reported, not silently treated as "no records"
  rule <- data.frame(rule_id = "CHECK_X", concept_id = "UNIT_MEASURE", error_type = "CT", severity = "E",
                     expression = "UNIT_MEASURE=EUR WHERE (INDICATOR=STAT_VAL AND COUNTRY IN (AT,DE))",
                     stringsAsFactors = FALSE)
  r <- .run_rule(rule, "B11", list(B11 = df), NULL, list())
  expect_equal(r$STATUS, "UNSUPPORTED")
  expect_match(r$MESSAGE, "COUNTRY")
})

test_that("a column filtered on several values is a grouping dimension (INDICATOR IN (ENT,TRDR))", {
  mask <- matrix(TRUE, 1, 2, dimnames = list("B11", c("COUNTERPART_AREA", "FLOW")))
  rule <- data.frame(rule_id = "FLOW_E_03_LEQ", concept_id = "FLOW", error_type = "LEQ", severity = "E",
                     expression = "_T<=M+X WHERE (INDICATOR IN (ENT,TRDR))", stringsAsFactors = FALSE)
  d <- function(ind, total) data.frame(INDICATOR = ind, COUNTERPART_AREA = "W1",
                                       FLOW = c("_T", "M", "X"), OBS_VALUE = c(total, 6, 5))
  run <- function(x) .run_rule(rule, "B11", list(B11 = x), mask, list())

  r <- run(rbind(d("ENT", 10), d("TRDR", 10)))
  expect_equal(r$STATUS, c("PASS", "PASS"))                          # no DUPLICATE_OBSERVATION
  expect_equal(unname(r$GROUP), c("COUNTERPART_AREA=W1; INDICATOR=ENT", "COUNTERPART_AREA=W1; INDICATOR=TRDR"))

  r <- run(rbind(d("ENT", 10), d("TRDR", 20)))                       # only TRDR breaks the rule
  expect_equal(r$STATUS, c("PASS", "FAIL"))

  expect_equal(run(d("ENT", 10))$STATUS, "PASS")                     # TRDR not delivered: no group, no failure

  # a single-value filter is the same column, constant after filtering: same result
  single <- rule; single$expression <- "_T<=M+X WHERE (INDICATOR=ENT)"
  r <- .run_rule(single, "B11", list(B11 = rbind(d("ENT", 10), d("TRDR", 20))), mask, list())
  expect_equal(r$STATUS, "PASS")
  expect_equal(unname(r$GROUP), "COUNTERPART_AREA=W1; INDICATOR=ENT")
  expect_equal(run(rbind(d("ENT", 10), d("STAT_VAL", 99)))$STATUS, "PASS")   # other indicators are filtered out
})

test_that("CONF rule with a value-equality WHERE condition is evaluated per indicator, also for the secondary confidentiality step", {
  mask <- matrix(TRUE, 1, 3, dimnames = list("B11", c("COUNTERPART_AREA", "TRADE_POPULATION", "FLOW")))
  rule <- data.frame(
    rule_id = "TEST_E_02_CONF", concept_id = "TRADE_POPULATION", error_type = "CONF", severity = "E",
    expression = "COUNT FLAG=(C OR D) IN  (K1,K2) <>1 WHERE (INDICATOR IN (ENT,STAT_VAL) AND K1=K2) ",
    stringsAsFactors = FALSE)
  d <- function(ind, pop, value, flag) data.frame(INDICATOR = ind, COUNTERPART_AREA = "W1", FLOW = "_T",
                                                   TRADE_POPULATION = pop, OBS_VALUE = value, CONF_STATUS = flag,
                                                   stringsAsFactors = FALSE)
  x <- rbind(d("ENT", c("K1", "K2"), 5, "F"),
             d("STAT_VAL", c("K1", "K2"), 100, c("C", "F")),      # equal values, one C -> broken
             d("TRDR", "K2", 5, "F"))
  r <- .run_rule(rule, "B11", list(B11 = x), mask, list())
  expect_equal(r$STATUS, c("PASS", "FAIL"))
  expect_match(r$GROUP[2], "INDICATOR=STAT_VAL")

  cc <- .conf_constraints(rule, "B11", x, mask, list(TRADE_POPULATION = list(`1` = c("K1", "K2"))))
  expect_length(cc, 2)
  expect_match(vapply(cc, `[[`, "", "group"), "INDICATOR=", all = TRUE)
})

test_that("a CONF rule with value conditions in WHERE: parent = MAX(children) = sum of children", {
  # generic rule on invented categories (P = parent, K1..K3 = children), not a rule of the rulebook
  mask <- matrix(TRUE, 1, 2, dimnames = list("B3", c("COUNTERPART_AREA", "FLOW")))
  rule <- data.frame(
    rule_id = "TEST_E_01_CONF", concept_id = "COUNTERPART_AREA", error_type = "CONF", severity = "E",
    expression = paste("COUNT FLAG=(C OR D) IN (P,K1,K2,K3) <>1 WHERE (P=MAX(K1,K2,K3)",
                       "AND P=K1+K2+K3 AND INDICATOR=ENT)"),
    stringsAsFactors = FALSE)
  d <- function(ind, flow, values, flags) data.frame(
    INDICATOR = ind, FLOW = flow, COUNTERPART_AREA = c("P", "K1", "K2", "K3"),
    OBS_VALUE = values, CONF_STATUS = flags, stringsAsFactors = FALSE)
  x <- rbind(d("ENT", "M", c(10, 10, 0, 0), c("F", "C", "F", "F")),         # one child holds all: C alone reveals P
             d("ENT", "X", c(10, 6, 4, 0),  c("F", "C", "F", "F")),         # two children: condition not met
             d("STAT_VAL", "M", c(10, 10, 0, 0), c("F", "C", "F", "F")))    # other indicator: not covered
  r <- .run_rule(rule, "B3", list(B3 = x), mask, list())
  expect_equal(r$STATUS[grepl("FLOW=M", r$GROUP)], "FAIL")
  expect_equal(r$STATUS[grepl("FLOW=X", r$GROUP)], "PASS")
  expect_false(any(grepl("STAT_VAL", r$GROUP)))

  cc <- .conf_constraints(rule, "B3", x, mask, list(COUNTERPART_AREA = list(`1` = c("K1", "K2", "K3"), `2` = "P")))
  expect_length(cc, 1)                                       # only the group where the condition holds
  expect_match(cc[[1]]$group, "FLOW=M")
})

test_that("cleanup removes a secondary flag that a later flag made unnecessary", {
  # Rule A counts the flags in (P, A1, A2, A3), rule B in (P, Q1, Q2). Q2 is zero, so only
  # P can fix B. A is looked at first and flags A2; then P fixes B and also satisfies A, so
  # A2 is no longer needed.
  mask <- matrix(TRUE, 1, 2, dimnames = list("B3", c("COUNTERPART_AREA", "FLOW")))
  mk <- function(id, cells) data.frame(
    rule_id = id, concept_id = "COUNTERPART_AREA", error_type = "CONF", severity = "E",
    expression = paste0("COUNT FLAG=(C OR D) IN (", cells, ") <>1"), stringsAsFactors = FALSE)
  rules <- rbind(mk("TEST_A_CONF", "P,A1,A2,A3"), mk("TEST_B_CONF", "P,Q1,Q2"))
  rules$applicable <- I(list("B3", "B3"))
  x <- data.frame(COUNTERPART_AREA = c("P", "A1", "A2", "A3", "Q1", "Q2"), FLOW = "_T",
                  OBS_VALUE = c(100, 10, 20, 30, 5, 0),
                  CONF_STATUS = c("F", "C", "F", "F", "C", "F"), stringsAsFactors = FALSE)
  priority <- list(COUNTERPART_AREA = list(`1` = c("A1", "A2", "A3", "Q1", "Q2"), `2` = "P"))

  without <- .fix_secondary_confidentiality(list(B3 = x), rules, mask, priority, order = "B3", cleanup = FALSE)
  expect_equal(without$datasets$B3$CONF_STATUS, c("D", "C", "D", "F", "C", "F"))

  with <- .fix_secondary_confidentiality(list(B3 = x), rules, mask, priority, order = "B3")
  expect_equal(with$datasets$B3$CONF_STATUS, c("D", "C", "F", "F", "C", "F"))   # A2 given back
  expect_equal(with$log$ACTION[with$log$ACTION == "removed"], "removed")
  expect_null(with$unfixable)

  # a flag that was in the input is never removed
  x$CONF_STATUS[3] <- "D"
  kept <- .fix_secondary_confidentiality(list(B3 = x), rules, mask, priority, order = "B3")
  expect_equal(kept$datasets$B3$CONF_STATUS[3], "D")
})

test_that("cleanup looks at every dataset that holds the cell", {
  # P is needed by rule B in B4 (propagated to B3), so it stays; A2 of B3 becomes redundant.
  mask <- matrix(TRUE, 2, 2, dimnames = list(c("B3", "B4"), c("COUNTERPART_AREA", "FLOW")))
  mk <- function(id, cells, b) {
    r <- data.frame(rule_id = id, concept_id = "COUNTERPART_AREA", error_type = "CONF", severity = "E",
                    expression = paste0("COUNT FLAG=(C OR D) IN (", cells, ") <>1"), stringsAsFactors = FALSE)
    r$applicable <- I(list(b)); r
  }
  rules <- rbind(mk("TEST_A_CONF", "P,A1,A2,A3", "B3"), mk("TEST_B_CONF", "P,Q1,Q2", "B4"))
  b3 <- data.frame(COUNTERPART_AREA = c("P", "A1", "A2", "A3"), FLOW = "_T",
                   OBS_VALUE = c(100, 10, 20, 30), CONF_STATUS = c("F", "C", "F", "F"), stringsAsFactors = FALSE)
  b4 <- data.frame(COUNTERPART_AREA = c("P", "Q1", "Q2"), FLOW = "_T",
                   OBS_VALUE = c(100, 5, 0), CONF_STATUS = c("F", "C", "F"), stringsAsFactors = FALSE)
  priority <- list(COUNTERPART_AREA = list(`1` = c("A1", "A2", "A3", "Q1", "Q2"), `2` = "P"))
  d <- list(B3 = b3, B4 = b4)

  without <- .fix_secondary_confidentiality(d, rules, mask, priority, order = c("B3", "B4"), cleanup = FALSE)
  expect_equal(without$datasets$B3$CONF_STATUS, c("D", "C", "D", "F"))
  expect_equal(without$datasets$B4$CONF_STATUS, c("D", "C", "F"))

  with <- .fix_secondary_confidentiality(d, rules, mask, priority, order = c("B3", "B4"))
  expect_equal(with$datasets$B3$CONF_STATUS, c("D", "C", "F", "F"))
  expect_equal(with$datasets$B4$CONF_STATUS, c("D", "C", "F"))
  expect_null(with$unfixable)
})
