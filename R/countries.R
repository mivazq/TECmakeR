# Reporting countries: reporting group (MS / EFTA&CC) and currency ------------------------
# Source table: data-raw/reporting_countries.csv (rebuild with data-raw/build_sysdata.R).
# Codes are the Eurostat REF_AREA codes (e.g. GR for Greece). The currency is the
# national currency of the reference year (euro_from: first year in the euro).
# Columns: code, name, reporting_group ("MS" or "EFTA&CC"), currency (before the euro),
# euro_from (year the euro was adopted, if later).

# Reporting group and currency of a reporting country
.reporter_info <- function(country, year) {
  r <- reporting_countries[reporting_countries$code == country, ]
  if (nrow(r) != 1)
    stop("Country '", country, "' is not in the table of reporting countries (see ",
         "data-raw/reporting_countries.csv).", call. = FALSE)
  cur <- if (!is.na(r$euro_from) && year >= r$euro_from) "EUR" else r$currency
  list(reporting_group = r$reporting_group, currency = cur)
}
