test_that("rules with one asterisk are for Member States, two asterisks for EFTA&CC", {
  skip_if_not_installed("writexl")
  rules <- data.frame(
    `CONCEPT ID / DATASET` = "FLOW", RULE_ID = c("R_01_EQ", "R_02_EQ*", "R_03_EQ**", "R_04_EQ"),
    RULE = "_T=M+X", `VALIDITY START` = c(2010, 2010, 2010, 2025), VALIDITYEND = NA_real_,
    B1 = "X", `ERROR SEVERITY` = "E", `ERROR TYPE` = "EQ", check.names = FALSE, stringsAsFactors = FALSE)
  for (b in paste0("B", 2:11)) rules[[b]] <- NA_character_
  f <- tempfile(fileext = ".xlsx")
  writexl::write_xlsx(list(Sheet1 = rules), f)

  expect_equal(.read_validation_rules(f, 2024, "EFTA&CC")$rule_id, c("R_01_EQ", "R_03_EQ**"))
  expect_equal(.read_validation_rules(f, 2024, "MS")$rule_id, c("R_01_EQ", "R_02_EQ*"))
  expect_equal(.read_validation_rules(f, 2025, "MS")$rule_id, c("R_01_EQ", "R_02_EQ*", "R_04_EQ"))
  expect_error(.read_validation_rules(f, 2024, "XX"), "group")
})
