# Partner countries ------------------------------------------------------------
# Table of partner countries: data-raw/counterpart_areas.csv (rebuild sysdata.rda with
# data-raw/build_sysdata.R). Source: European business statistics geonomenclature (Eurostat).
#   iso_alpha2   code of the partner in the base table (unique), in this order: the 249 officially
#                assigned ISO 3166-1 alpha-2 codes, the exceptionally reserved ISO codes EA, IC and UK
#                (https://en.wikipedia.org/wiki/ISO_3166-1_alpha-2), EL (the code of the EU institutions
#                for Greece, not an ISO code) and the user-assigned codes of the Eurostat Geonomenclature
#                (X* and Q*); the column `source` says which
#   geonom_code  the partner as it counts in the statistics: territories that have no code of their
#                own are merged into their country (GP -> FR); unknown partners are B09 / D09;
#                empty if the code cannot be assigned to one partner (see recode_to)
#   recode_to    what the institute has to use instead of such a code
#   area         regional area of the Matrix; E0 (Europe as a whole) is not a Matrix code: it becomes
#                G4 (European countries outside the EU) or no area (EU member states) by year
#   eu_from, eu_to  EU membership

# Table for a reference year: regional area and economic class (B00 intra-EU, D0 extra-EU).
# A country is a member for the whole year if it joined up to that year and did not leave in
# it. European countries (E0) have no regional area while they are members and G4 otherwise.
# Unknown intra-EU partners (B09) count in B00.
.partner_table <- function(year) {
  tab <- counterpart_areas
  member <- !is.na(tab$eu_from) & as.integer(substr(tab$eu_from, 1, 4)) <= year &
    (is.na(tab$eu_to) | as.integer(substr(tab$eu_to, 1, 4)) > year)
  tab$eco <- ifelse(member | tab$area %in% "B09", "B00", "D0")
  europe <- tab$area %in% "E0"
  tab$area[europe] <- ifelse(member[europe], NA_character_, "G4")
  tab$area[member] <- NA_character_
  tab
}

# Stops if a partner code of the base table cannot be assigned to a recognised partner
.check_partners <- function(iso) {
  codes <- unique(iso)
  unknown <- setdiff(codes, counterpart_areas$iso_alpha2)
  if (length(unknown)) stop(sprintf(paste0(
    "country_isoalpha2: %d code(s) not in the table of partner countries of the package, e.g. %s. ",
    "Every trade must be assigned to a recognised country (COUNTERPART_AREA has no '_U'). Please ",
    "double-check the country codes of your data. If you suspect a mistake in the package's table, ",
    "contact the package maintainer."), length(unknown), toString(utils::head(unknown, 10))), call. = FALSE)
  open <- counterpart_areas[is.na(counterpart_areas$geonom_code) & counterpart_areas$iso_alpha2 %in% codes, ]
  if (nrow(open)) stop(sprintf(paste0(
    "country_isoalpha2: %s cannot be assigned to one partner. Recode them in your data: %s. Non-specified ",
    "partners are allocated to the most relevant partner area, intra-EU (QR, QV, QY) or extra-EU (QS, QW, QZ)."),
    toString(open$iso_alpha2), toString(paste(open$iso_alpha2, "to", open$recode_to))), call. = FALSE)
  invisible(TRUE)
}

# The Matrix must only list COUNTERPART_AREA codes known to the table of the package
.check_counterpart_codes <- function(codes) {
  known <- c(counterpart_areas$geonom_code, setdiff(counterpart_areas$area, "E0"), "G4", "W1", "B00", "D0")
  unknown <- setdiff(codes$COUNTERPART_AREA$code, known)
  if (length(unknown)) stop("The Matrix lists COUNTERPART_AREA code(s) that are not in the table of ",
                            "partner countries of the package: ", toString(unknown),
                            ". Please contact the package maintainer.", call. = FALSE)
  invisible(TRUE)
}

# Codes of COUNTERPART_AREA to which the trade with each partner code counts: the partner itself,
# its regional area, B00 or D0, and W1 (one row per partner code and counterpart code)
.partner_codes <- function(year) {
  tab <- .partner_table(year)
  long <- rbind(data.frame(country_isoalpha2 = tab$iso_alpha2, COUNTERPART_AREA = tab$geonom_code),
                data.frame(country_isoalpha2 = tab$iso_alpha2, COUNTERPART_AREA = tab$area),
                data.frame(country_isoalpha2 = tab$iso_alpha2, COUNTERPART_AREA = tab$eco),
                data.frame(country_isoalpha2 = tab$iso_alpha2, COUNTERPART_AREA = "W1"))
  unique(long[!is.na(long$COUNTERPART_AREA), ])
}

# NUMBER_PARTNERS class of every enterprise, flow and counterpart (W1, B00, D0): the number of
# distinct partners (geonom_code, so a territory counts with its country and all unknown partners
# of intra-EU trade count as one, as do those of extra-EU trade), by manual 2025 (concept NUMBER_PARTNERS)
.partner_counts <- function(tbl, setup) {
  tab <- .partner_table(setup$year)
  i <- match(as.character(tbl$country_isoalpha2), tab$iso_alpha2)
  p <- unique(data.frame(enterprise_id = tbl$enterprise_id, FLOW = tbl$FLOW, geonom = tab$geonom_code[i],
                         COUNTERPART_AREA = tab$eco[i]))
  n <- dplyr::bind_rows(
    p |> dplyr::summarise(n = dplyr::n_distinct(.data$geonom), .by = c("enterprise_id", "FLOW")) |>
      dplyr::mutate(COUNTERPART_AREA = "W1"),
    p |> dplyr::summarise(n = dplyr::n_distinct(.data$geonom), .by = c("enterprise_id", "FLOW", "COUNTERPART_AREA")))
  n$NUMBER_PARTNERS <- .classify(n$n, c(1, 2, 3, 6, 10, 15, 20, Inf),
                                 c("P1", "P2", "P3T5", "P6T9", "P10T14", "P15T19", "PGE20"), "NUMBER_PARTNERS")
  n[c("enterprise_id", "FLOW", "COUNTERPART_AREA", "NUMBER_PARTNERS")]
}
