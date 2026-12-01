#' Set up a TEC production run
#'
#' Reads everything that depends on the year from the Matrix delivered by
#' Eurostat: code lists, fixed variables per breakdown, activity aggregates,
#' priorities. Group (member state or EFTA&CC) and currency of the reporting
#' country come from [reporting_countries_table()].
#' @param matrix_path path to the DSD Matrix workbook.
#' @param year reference year.
#' @param sending_country Eurostat code of the reporting country (REF_AREA).
#' @param template_file path to one of the Eurostat templates (list of records csv). Only its
#'   header is read: it defines the order of the columns of all datasets (all templates have
#'   the same columns in the same order).
#' @param obs_status rule for OBS_STATUS, set the same way as CONF_STATUS: a function that
#'   receives the table of cells (all dimensions of the breakdown plus `ENT_VALUE`,
#'   `CHF_VALUE` and `CONF_STATUS`, before the two indicators are put in long format) and
#'   returns one status per row (or a single value). Default: `"A"` (normal value) for all
#'   cells. Combinations added by [fill_combinations()] always get `"A"`.
#' @param embargo_time value written to EMBARGO_TIME of every row (default `NA` = no
#'   embargo). A `Date` or a string; it is written as given (dates as ISO `YYYY-MM-DD`).
#'   Different embargo dates per observation are not supported: overwrite the column of
#'   the finished datasets if you need that.
#' @return object of class `tec_setup` (a list).
#' @export
tec_setup <- function(matrix_path, year, sending_country, template_file, obs_status = function(cells) "A", embargo_time = NA) {
  info <- reporter_info(sending_country, year)
  if (inherits(embargo_time, "Date")) embargo_time <- format(embargo_time, "%Y-%m-%d")
  stopifnot("`obs_status` must be a function" = is.function(obs_status))
  if (length(embargo_time) != 1) stop("`embargo_time` must be a single value.", call. = FALSE)
  column_order <- names(data.table::fread(file = template_file, nrows = 0, colClasses = "character"))
  if (anyDuplicated(column_order) || !"TABLE_IDENTIFIER" %in% column_order)
    stop("Template ", template_file, " does not look like a list of records (check its header).", call. = FALSE)
  codes <- read_matrix_codes(matrix_path)
  check_currencies(matrix_path)
  classifications <- read_matrix_classifications(matrix_path)
  nace_revision <- nace_revision_for_year(year)
  cpa_version <- if (year >= 2025) "2.2" else "2.1"
  check_classification_versions(classifications, year, nace_revision, cpa_version)
  structure(list(
    year = as.integer(year), sending_country = sending_country,
    group = info$group, currency = info$currency, embargo_time = embargo_time, obs_status = obs_status,
    # values identical in every row of every dataset
    fixed = c(FREQ = "A", TIME_PERIOD = as.character(year), REF_AREA = sending_country,
              DECIMALS = "0", UNIT_MULT = "0"),
    nace_revision = nace_revision, cpa_version = cpa_version,
    matrix_path = matrix_path, column_order = column_order, codes = codes,
    layout = read_matrix_layout(matrix_path, codes, info$group),
    aggregates = activity_aggregates(codes),
    priority = build_priority(codes)),
    class = "tec_setup")
}

#' @export
print.tec_setup <- function(x, ...) {
  name <- reporting_countries$name[reporting_countries$code == x$sending_country]
  role <- c(MS = "EU Member State", `EFTA&CC` = "EFTA Member or EU Candidate Country")[[x$group]]
  cat("TEC ", x$year, " setup for ", name, " (Reporting as ", role, ")\n", sep = "")
  cat("Fixed concepts:\n")
  fx <- c(x$fixed[c("FREQ", "TIME_PERIOD", "REF_AREA", "DECIMALS", "UNIT_MULT")],
          UNIT_MEASURE = paste0(x$currency, " if INDICATOR = STAT_VAL, else PN"),
          EMBARGO_TIME = as.character(x$embargo_time))
  cat(sprintf("   %-13s= %s\n", names(fx), fx), sep = "")
  invisible(x)
}

# Warn if the Matrix does not list the nomenclatures required for the year
# (NACE Rev. 2.1 and CPA 2.2 from 2025, NACE Rev. 2 and CPA 2.1 before)
check_classification_versions <- function(classifications, year, nace_required, cpa_required) {
  nace_matrix <- if (grepl("NACE21", classifications[["ACTIVITY"]])) "2.1" else "2"
  cpa_matrix  <- if (grepl("CPA22",  classifications[["PRODUCT"]]))  "2.2" else "2.1"
  if (nace_matrix != nace_required || cpa_matrix != cpa_required)
    warning("Year ", year, " requires NACE Rev. ", nace_required, " and CPA ", cpa_required,
            ", but the Matrix lists NACE Rev. ", nace_matrix, " and CPA ", cpa_matrix,
            ". Check that the year and the Matrix belong together.", call. = FALSE)
  invisible(TRUE)
}
