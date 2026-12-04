#' Set up a TEC production run
#'
#' Reads everything that depends on the year from the Matrix delivered by
#' Eurostat: column order of the datasets, code lists, fixed variables per breakdown, activity aggregates,
#' priorities. Group (member state or EFTA&CC) and currency of the reporting
#' country come from the table of reporting countries of the package. Stops if the Matrix does not use the NACE
#' revision and CPA version of the year (NACE Rev. 2 and CPA 2.1 up to 2024, Rev. 2.1 and CPA 2.2
#' from 2025).
#' @param matrix_path path to the DSD Matrix workbook.
#' @param year reference year.
#' @param sending_country Eurostat code of the reporting country (REF_AREA).
#' @return object of class `tec_setup` (a list).
#' @export
tec_setup <- function(matrix_path, year, sending_country) {
  info <- .reporter_info(sending_country, year)
  column_order <- .read_matrix_columns(matrix_path)
  dimensions <- .read_matrix_dimensions(matrix_path)
  if (!all(dimensions %in% column_order))
    stop("The Overview sheet of the Matrix lists dimensions that are not columns of the Matrix sheet.", call. = FALSE)
  codes <- .read_matrix_codes(matrix_path)
  .check_currencies(matrix_path)
  .check_countries(matrix_path)
  .check_counterpart_codes(codes)
  .check_matrix_year(matrix_path, year)
  structure(list(
    year = as.integer(year), sending_country = sending_country,
    reporting_group = info$reporting_group, currency = info$currency, embargo_format = .read_embargo_format(matrix_path),
    # values identical in every row of every dataset
    fixed = c(FREQ = "A", TIME_PERIOD = as.character(year), REF_AREA = sending_country,
              DECIMALS = "0", UNIT_MULT = "0"),
    matrix_path = matrix_path, column_order = column_order, dimensions = dimensions, codes = codes,
    layout = .read_matrix_layout(matrix_path, codes, info$reporting_group),
    aggregates = .activity_aggregates(codes),
    priority = .build_priority(codes)),
    class = "tec_setup")
}

#' @export
print.tec_setup <- function(x, ...) {
  name <- reporting_countries$name[reporting_countries$code == x$sending_country]
  role <- c(MS = "EU Member State", `EFTA&CC` = "EFTA Member or EU Candidate Country")[[x$reporting_group]]
  cat("TEC ", x$year, " setup for ", name, " (Reporting as ", role, ")\n", sep = "")
  cat("Fixed concepts:\n")
  fx <- c(x$fixed[c("FREQ", "TIME_PERIOD", "REF_AREA", "DECIMALS", "UNIT_MULT")],
          UNIT_MEASURE = paste0(x$currency, " if INDICATOR = STAT_VAL, else PN"))
  cat(sprintf("   %-13s= %s\n", names(fx), fx), sep = "")
  invisible(x)
}
