test_that("NACE sections follow the revision, and invalid codes are rejected", {
  expect_equal(add_nace_section(c("46", "461")), c("G46", "G461"))
  expect_equal(add_nace_section("62"), "K62")            # 2.1: J ends at 60
  expect_equal(add_nace_section("62", "2"), "J62")       # Rev 2: J = 58-63
  expect_error(add_nace_section("45"), "not existing in NACE Rev. 2.1")
  expect_error(add_nace_section("999"), "Please make sure")
})
