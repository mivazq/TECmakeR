# Small tables that stand in for the package's tables (partner countries, reporting countries),
# so that the tests check the logic and do not break when a table is properly updated.

fake_partners <- data.frame(
  iso_alpha2  = c("AA", "BB", "CC", "DD", "EE", "FF", "QA", "QB", "QC", "QD", "XQ"),
  geonom_code = c("AA", "BB", "CC", "DD", "EE", "AA", "B09", "D09", "B09", "D09", NA),
  name        = c("A", "B", "C", "D", "E", "F", "Unknown intra", "Unknown extra", "Unknown intra 2", "Unknown extra 2", "Open"),
  area        = c("E0", "E0", "E0", "E0", "S3", "E0", "B09", "D09", "B09", "D09", NA),
  eu_from     = c("2004-05-01", "1973-01-01", "2013-07-01", NA, NA, "2004-05-01", NA, NA, NA, NA, NA),
  eu_to       = c(NA, "2020-01-31", rep(NA, 9)),
  recode_to   = c(rep(NA, 10), "QA or QB"),
  source      = "fixture",
  stringsAsFactors = FALSE)
# AA: member since 2004; BB: member until 2020; CC: member since 2013; DD: Europe, never a member;
# EE: outside Europe; FF: territory counted with AA; QA/QC, QB/QD: unknown intra-/extra-EU partners;
# XQ: cannot be assigned, has to be recoded

fake_reporters <- data.frame(
  code = c("AA", "BB", "CC"), name = c("A", "B", "C"),
  reporting_group = c("MS", "EFTA&CC", "MS"), currency = c("EUR", "XXX", "YYY"),
  euro_from = c(NA, NA, 2026L), stringsAsFactors = FALSE)
# CC changes to the euro in 2026

local_fake_partners <- function(env = parent.frame())
  testthat::local_mocked_bindings(counterpart_areas = fake_partners, .package = "TECmakeR", .env = env)
local_fake_reporters <- function(env = parent.frame())
  testthat::local_mocked_bindings(reporting_countries = fake_reporters, .package = "TECmakeR", .env = env)
