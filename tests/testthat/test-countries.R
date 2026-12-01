test_that("reporter info: group, currency, euro adoption year, unknown country", {
  expect_equal(.reporter_info("CH", 2025), list(group = "EFTA&CC", currency = "CHF"))
  expect_equal(.reporter_info("BG", 2025)$currency, "BGN")
  expect_equal(.reporter_info("BG", 2026)$currency, "EUR")
  expect_error(.reporter_info("XX", 2025), "not in the table")
})
