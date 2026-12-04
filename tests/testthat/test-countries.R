test_that("reporter info: reporting group, currency, euro adoption year, unknown country", {
  local_fake_reporters()
  expect_equal(.reporter_info("BB", 2025), list(reporting_group = "EFTA&CC", currency = "XXX"))
  expect_equal(.reporter_info("CC", 2025)$currency, "YYY")   # before the euro
  expect_equal(.reporter_info("CC", 2026)$currency, "EUR")   # from the year of the euro
  expect_error(.reporter_info("ZZ", 2025), "not in the table")
})
