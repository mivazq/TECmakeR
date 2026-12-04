test_that("EU membership follows the year", {
  local_fake_partners()
  eco  <- function(year, code) .partner_table(year)$eco[.partner_table(year)$iso_alpha2 == code]
  area <- function(year, code) .partner_table(year)$area[.partner_table(year)$iso_alpha2 == code]
  expect_equal(c(eco(2019, "BB"), eco(2020, "BB")), c("B00", "D0"))   # member until January 2020
  expect_equal(c(eco(2012, "CC"), eco(2013, "CC")), c("D0", "B00"))   # joined in 2013
  expect_equal(eco(2025, "QA"), "B00")                                # unknown intra-EU partner
  expect_equal(eco(2025, "QB"), "D0")
  expect_true(is.na(area(2025, "AA")))                                # member: no regional area
  expect_true(is.na(area(2019, "BB")))
  expect_equal(c(area(2025, "DD"), area(2020, "BB")), c("G4", "G4"))  # Europe outside the EU
  expect_equal(area(2025, "EE"), "S3")                                # other areas as listed
})

test_that("a trade counts for the partner, its area, B00 / D0 and W1, without duplicates", {
  local_fake_partners()
  m <- .partner_codes(2025)
  codes <- function(x) sort(m$COUNTERPART_AREA[m$country_isoalpha2 == x])
  expect_equal(codes("FF"), sort(c("AA", "B00", "W1")))     # territory merged into its country
  expect_equal(codes("DD"), sort(c("DD", "G4", "D0", "W1")))
  expect_equal(codes("QA"), sort(c("B09", "B00", "W1")))
  expect_false(anyDuplicated(m) > 0)
})

test_that("number of partners by enterprise, flow and counterpart", {
  local_fake_partners()
  b <- data.frame(enterprise_id = "1", FLOW = "X",
                  country_isoalpha2 = c("AA", "FF", "CC", "QA", "QC", "DD", "QB", "QD"), stringsAsFactors = FALSE)
  n <- .partner_counts(b, list(year = 2025))
  cls <- function(cp) n$NUMBER_PARTNERS[n$COUNTERPART_AREA == cp]
  # intra-EU: AA (with FF), CC and all unknown intra-EU = 3; extra-EU: DD and all unknown extra-EU = 2; W1 = 5
  expect_equal(c(cls("B00"), cls("D0"), cls("W1")), c("P3T5", "P2", "P3T5"))
})

test_that("the partner codes of the table are unique", {
  expect_false(anyNA(counterpart_areas$iso_alpha2))
  expect_false(anyDuplicated(counterpart_areas$iso_alpha2) > 0)
})
