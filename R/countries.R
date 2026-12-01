# Reporting countries: group (MS / EFTA&CC) and currency ------------------------
# Source table: data-raw/reporting_countries.csv (rebuild with data-raw/build_sysdata.R).
# Codes are the Eurostat REF_AREA codes (e.g. GR for Greece). The currency is the
# national currency of the reference year (euro_from: first year in the euro).
# Please check/adapt the table (candidate countries, currencies) for your use.

#' Table of reporting countries
#' @return data frame with `code`, `name`, `group` ("MS" or "EFTA&CC"), `currency`
#'   (currency before the euro), `euro_from` (year the euro was adopted, if later).
#' @export
reporting_countries_table <- function() reporting_countries

#' Group and currency of a reporting country
#' @param country Eurostat REF_AREA code.
#' @param year reference year (for countries that changed to the euro).
#' @return list with `group` ("MS" or "EFTA&CC") and `currency`.
#' @export
reporter_info <- function(country, year) {
  r <- reporting_countries[reporting_countries$code == country, ]
  if (nrow(r) != 1)
    stop("Country '", country, "' is not in the table of reporting countries (see ",
         "reporting_countries_table()).", call. = FALSE)
  cur <- if (!is.na(r$euro_from) && year >= r$euro_from) "EUR" else r$currency
  list(group = r$group, currency = cur)
}
