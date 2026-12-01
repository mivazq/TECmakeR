# Strict check of the base table ----------------------------------------------

.base_cols <- c("entid", "ACTIVITY_3D", "NUMBER_EMPL", "TYPE_CONTROL", "EXPORTS_INTENSITY",
                "TYPE_TRADER", "NUMBER_PARTNERS", "TRADE_POPULATION", "is_BRM", "FLOW",
                "country_isoalpha2", "geo_area", "eco_area", "PRODUCT", "STAT_VAL")
# concepts that may be filled with "_U" when missing (only if "_U" is in the Matrix)
.fill_u_cols <- c("ACTIVITY_3D", "NUMBER_EMPL", "TYPE_CONTROL", "EXPORTS_INTENSITY",
                  "NUMBER_PARTNERS")
.concept_of <- c(NUMBER_EMPL = "NUMBER_EMPL", TYPE_CONTROL = "TYPE_CONTROL",
                 EXPORTS_INTENSITY = "EXPORTS_INTENSITY", TYPE_TRADER = "TYPE_TRADER",
                 NUMBER_PARTNERS = "NUMBER_PARTNERS", TRADE_POPULATION = "TRADE_POPULATION",
                 FLOW = "FLOW", PRODUCT = "PRODUCT")

# NACE revision valid for a reference year (2.1 from 2025, otherwise 2)
.nace_revision_for_year <- function(year) if (year >= 2025) "2.1" else "2"
# CPA version valid for a reference year (2.2 from 2025, otherwise 2.1)
.cpa_version_for_year <- function(year) if (year >= 2025) "2.2" else "2.1"

#' Check (and minimally clean) the base table
#'
#' Strict contract: all columns present with exactly the Eurostat names, final
#' Eurostat codes only (every coded column is checked against the Matrix), `ACTIVITY_3D` = section letter + 3 digits (or `_U`) valid
#' for the NACE revision of `year`. Missing values in ACTIVITY_3D, NUMBER_EMPL,
#' TYPE_CONTROL, EXPORTS_INTENSITY and NUMBER_PARTNERS become `_U` **with a
#' warning stating how many observations were changed**; missing values anywhere
#' else are an error. `STAT_VAL` must be positive integers (no decimals, negatives or zeros)
#' in base units (e.g. USD, not millions of USD): the datasets are reported without decimals.
#' @param base base table (data frame).
#' @param setup a [tec_setup()] object (its code lists and reference year are used).
#' @return the (possibly cleaned) base table.
#' @export
check_base_table <- function(base, setup) {
  codes <- setup$codes; year <- setup$year
  miss <- setdiff(.base_cols, names(base))
  if (length(miss)) stop("Base table lacks column(s): ", toString(miss), call. = FALSE)
  base <- as.data.frame(base)

  if (!is.numeric(base$STAT_VAL)) stop("STAT_VAL must be numeric.", call. = FALSE)
  if (anyNA(base$STAT_VAL)) stop("STAT_VAL has ", sum(is.na(base$STAT_VAL)), " NA.", call. = FALSE)
  bad <- base$STAT_VAL <= 0 | base$STAT_VAL != round(base$STAT_VAL)
  if (any(bad)) stop("STAT_VAL: ", sum(bad), " value(s) are not positive integers. Only positive integers (no ",
                     "decimals, no negatives, no zeros) are allowed in the breakdowns, expressed in base units ",
                     "(e.g. USD, not millions of USD).", call. = FALSE)
  if (!is.logical(base$is_BRM) || anyNA(base$is_BRM)) stop("is_BRM must be logical without NA.", call. = FALSE)

  for (v in setdiff(.base_cols, c("STAT_VAL", "is_BRM"))) {
    if (is.factor(base[[v]])) base[[v]] <- as.character(base[[v]])
    if (!is.character(base[[v]])) stop(v, " must be character, got ", class(base[[v]])[1], call. = FALSE)
  }

  # NA -> "_U" with mandatory warning
  for (v in .fill_u_cols) {
    concept <- if (v == "ACTIVITY_3D") "ACTIVITY" else v
    has_u <- "_U" %in% codes[[concept]]$code
    n <- sum(is.na(base[[v]]))
    if (n > 0) {
      if (!has_u) stop(v, ": ", n, " missing values and `_U` is not a code in the Matrix.", call. = FALSE)
      warning(sprintf("%s: %d of %d observations (%.2f%%) were missing and set to '_U'.",
                      v, n, nrow(base), 100 * n / nrow(base)), call. = FALSE)
      base[[v]][is.na(base[[v]])] <- "_U"
    }
  }
  na_cols <- names(which(vapply(base[.base_cols], anyNA, logical(1))))
  if (length(na_cols)) stop("Missing values not allowed in: ", toString(na_cols), call. = FALSE)

  # code validity against the Matrix
  # (rows outside the BR population only feed B11, where `_U` is a possible value)
  br <- base$TRADE_POPULATION == "BR"
  for (v in names(.concept_of)) {
    used <- codes[[.concept_of[[v]]]]$code
    bad <- c(setdiff(unique(base[[v]][br]), used),
             setdiff(unique(base[[v]][!br]), c(used, "_U")))
    bad <- unique(bad)
    if (length(bad) && v == "PRODUCT") stop(sprintf(
      "PRODUCT: %d code(s) not valid in the CPA version of the year %s (codes of the Matrix), e.g. %s. Check the CPA version of your data.",
      length(bad), year, toString(utils::head(bad, 10))), call. = FALSE)
    if (length(bad)) stop(v, ": code(s) not in the Matrix: ", toString(bad), call. = FALSE)
  }

  # ACTIVITY_3D format and NACE validity
  rev <- .nace_revision_for_year(year)
  act <- unique(base$ACTIVITY_3D)
  fmt_bad <- act[act != "_U" & !grepl("^[A-Z][0-9]{3}$", act)]
  if (length(fmt_bad)) stop("ACTIVITY_3D must be section letter + 3 digits or '_U'; offending: ",
                            toString(utils::head(fmt_bad, 10)), call. = FALSE)
  act_codes <- unique(codes$ACTIVITY$code)
  uncovered <- act[act != "_U" & !(act %in% act_codes | substr(act, 1, 3) %in% act_codes)]
  if (length(uncovered)) stop(sprintf(
    "ACTIVITY_3D: %d code(s) not valid in NACE Rev. %s of the year %s (codes of the Matrix), e.g. %s. Check the NACE revision of your data.",
    length(uncovered), rev, year, toString(utils::head(uncovered, 10))), call. = FALSE)
  bad <- setdiff(act[act != "_U"], .nace_groups(rev))
  if (length(bad)) stop(sprintf(
    "ACTIVITY_3D: %d code(s) not valid in NACE Rev. %s (year %s), e.g. %s. Check the NACE revision of your register data.",
    length(bad), rev, year, toString(utils::head(bad, 10))), call. = FALSE)

  invisible(base)
}
