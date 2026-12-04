# Setup with a few PRODUCT codes: own codes, a section code and an aggregate that names a division and sections
setup <- function(year) list(year = year, codes = list(PRODUCT = data.frame(
  code = c("CPA_A", "CPA_C10", "CPA_C33_FTV", "_U", "_T"),
  label = c("Agriculture", "Food products", "Other CPA products (C33+F+G+H)", "Unspecified", "Total"), B10 = TRUE)))

test_that("CPA divisions are mapped to the PRODUCT codes of the Matrix", {
  # own code, section code, aggregate named by division, aggregate named by section; with or without section letter
  expect_equal(product_from_cpa(c("01", "A02", "10", "C10", "33", "46", "G46"), setup(2025)),
               c("CPA_A", "CPA_A", "CPA_C10", "CPA_C10", "CPA_C33_FTV", "CPA_C33_FTV", "CPA_C33_FTV"))
})

test_that("invalid divisions are errors; the CPA version follows the year", {
  s <- setup(2025)
  expect_error(product_from_cpa("04", s), "not existing in CPA 2.2")
  expect_error(product_from_cpa("B01", s), "Section letter does not match")
  expect_error(product_from_cpa(c("1", NA), s), "two digits")
  expect_error(product_from_cpa("62", s), "No PRODUCT code in the Matrix")
  expect_error(product_from_cpa("45", s), "not existing in CPA 2.2")      # division 45 only exists up to CPA 2.1
  expect_equal(product_from_cpa("45", setup(2024)), "CPA_C33_FTV")
})

test_that("_U is kept and NA becomes _U with a warning naming the variable (PRODUCT, activity_3d)", {
  expect_warning(r <- product_from_cpa(c("10", "_U", NA), setup(2025)), "PRODUCT: 1 missing value\\(s\\) set to '_U'")
  expect_equal(r, c("CPA_C10", "_U", "_U"))
  expect_warning(r <- add_section_letter(c("46", "_U", NA, NA), "nace", setup(2025)),
                 "activity_3d: 2 missing value\\(s\\) set to '_U'")
  expect_equal(r, c("G46", "_U", "_U", "_U"))
})
