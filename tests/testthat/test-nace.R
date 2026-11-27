test_that("add_nace_section works for both revisions", {
  expect_equal(add_nace_section(c("46", "461")), c("G46", "G461"))
  expect_equal(add_nace_section("62"), "K62")            # 2.1: J ends at 60
  expect_equal(add_nace_section("62", "2"), "J62")       # Rev 2: J = 58-63
  expect_equal(add_nace_section("64"), "L64")
  expect_equal(add_nace_section("64", "2"), "K64")
  expect_equal(add_nace_section("85"), "Q85")
  expect_equal(add_nace_section("85", "2"), "P85")
})
test_that("revision differences are detected", {
  expect_error(add_nace_section("45"), "not existing in NACE Rev. 2.1")
  expect_equal(add_nace_section("45", "2"), "G45")
  expect_error(add_nace_section("999"), "Please make sure")
})
