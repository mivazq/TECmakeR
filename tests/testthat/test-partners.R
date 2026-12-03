test_that("EU membership follows the year", {
  eco <- function(year, code) .partner_table(year)$eco[.partner_table(year)$iso_alpha2 == code]
  expect_equal(c(eco(2019, "GB"), eco(2020, "GB")), c("B00", "D0"))
  expect_equal(c(eco(2012, "HR"), eco(2013, "HR")), c("D0", "B00"))
  expect_equal(eco(2025, "QV"), "B00")
  expect_true(is.na(.partner_table(2025)$area[.partner_table(2025)$iso_alpha2 == "DE"]))
  area <- function(year, code) .partner_table(year)$area[.partner_table(year)$iso_alpha2 == code]
  expect_equal(c(area(2025, "CH"), area(2020, "GB")), c("G4", "G4"))   # Europe outside the EU
  expect_true(is.na(area(2019, "GB")))                                  # member: no regional area
})

test_that("a trade counts for the partner, its area, B00 / D0 and W1, without duplicates", {
  m <- .partner_codes(2025)
  codes <- function(x) sort(m$COUNTERPART_AREA[m$country_isoalpha2 == x])
  expect_equal(codes("GP"), sort(c("FR", "B00", "W1")))     # territory merged into its country
  expect_equal(codes("CH"), sort(c("CH", "G4", "D0", "W1")))
  expect_equal(codes("QV"), sort(c("B09", "B00", "W1")))
})

test_that("number of partners by enterprise, flow and counterpart", {
  b <- data.frame(enterprise_id = "1", FLOW = "X",
                  country_isoalpha2 = c("DE", "GP", "FR", "QR", "QV", "US", "QW", "QS"), stringsAsFactors = FALSE)
  n <- .partner_counts(b, list(year = 2025))
  cls <- function(cp) n$NUMBER_PARTNERS[n$COUNTERPART_AREA == cp]
  # intra-EU: DE, FR (with GP) and all unknown intra-EU = 3; extra-EU: US and all unknown extra-EU = 2; W1 = 5
  expect_equal(c(cls("B00"), cls("D0"), cls("W1")), c("P3T5", "P2", "P3T5"))
})

test_that("the partner codes of the table are unique", {
  expect_false(anyNA(counterpart_areas$iso_alpha2))
  expect_false(anyDuplicated(counterpart_areas$iso_alpha2) > 0)
})
