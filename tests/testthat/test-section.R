setup <- function(year) list(year = year)

test_that("section letters follow the version of the year; codes with a letter are checked", {
  expect_equal(add_section_letter(c("46", "461", "46.1", "G461"), "nace", setup(2025)), rep(c("G46", "G461"), c(1, 3)))
  expect_equal(add_section_letter("62", "nace", setup(2025)), "K62")     # NACE 2.1: J ends at 60
  expect_equal(add_section_letter("62", "nace", setup(2024)), "J62")     # NACE 2: J = 58-63
  expect_equal(add_section_letter(c("10", "C10"), "cpa", setup(2025)), c("C10", "C10"))
  expect_error(add_section_letter("45", "nace", setup(2025)), "not existing in NACE Rev. 2.1")
  expect_error(add_section_letter("04", "cpa", setup(2025)), "not existing in CPA 2.2")
  expect_error(add_section_letter("461", "cpa", setup(2025)), "two digits")
  expect_error(add_section_letter("999", "nace", setup(2025)), "Please make sure")
  expect_error(add_section_letter("H461", "nace", setup(2025)), "Section letter does not match")
})

test_that("_U is kept and NA becomes _U with a warning", {
  expect_warning(r <- add_section_letter(c("46", "_U", NA, NA), "nace", setup(2025)),
                 "ACTIVITY_3D: 2 missing value\\(s\\) set to '_U'")
  expect_equal(r, c("G46", "_U", "_U", "_U"))
})
