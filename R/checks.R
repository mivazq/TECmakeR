# Strict check of the base table ----------------------------------------------

.base_cols <- c("legalunit_id", "enterprise_id", "activity_3d", "NUMBER_EMPL", "TYPE_CONTROL", "EXPORTS_INTENSITY",
                "TYPE_TRADER", "TRADE_POPULATION", "is_BRM", "FLOW",
                "country_isoalpha2", "PRODUCT", "STAT_VAL")
.concept_of <- c(NUMBER_EMPL = "NUMBER_EMPL", TYPE_CONTROL = "TYPE_CONTROL",
                 EXPORTS_INTENSITY = "EXPORTS_INTENSITY", TYPE_TRADER = "TYPE_TRADER",
                 TRADE_POPULATION = "TRADE_POPULATION",
                 FLOW = "FLOW", PRODUCT = "PRODUCT")

# NACE revision valid for a reference year (2.1 from 2025, otherwise 2)
.nace_revision_for_year <- function(year) if (year >= 2025) "2.1" else "2"
# CPA version valid for a reference year (2.2 from 2025, otherwise 2.1)
.cpa_version_for_year <- function(year) if (year >= 2025) "2.2" else "2.1"

#' Check the base table
#'
#' Strict contract: all columns present with exactly the names of the package, final
#' Eurostat codes only (every coded column is checked against the Matrix), `activity_3d` = section letter + 3 digits (or `_U`) valid
#' for the NACE revision of `year`. Nothing is modified: missing values are an error
#' (the helpers that build the variables, e.g. [number_empl_from_employees()], set them to `_U`),
#' except `enterprise_id` for the trade populations `PI`, `NRT` and `_U`, and `legalunit_id` for `_U`.
#' `legalunit_id` (the traders, counted as `TRDR`) and `enterprise_id` (counted as `ENT`) may be identical,
#' but a legal unit must belong to exactly one enterprise. The firm variables (`activity_3d`, `NUMBER_EMPL`,
#' `TYPE_CONTROL`, `EXPORTS_INTENSITY`, `TYPE_TRADER`, `TRADE_POPULATION`, `is_BRM`) must have one value per `enterprise_id`.
#' The partner (`country_isoalpha2`) must be a code of the table of partner countries of the package,
#' otherwise the package stops (see `data-raw/counterpart_areas.csv`).
#' `STAT_VAL` must be positive integers (no decimals, negatives or zeros)
#' in base units (e.g. USD, not millions of USD): the datasets are reported without decimals.
#' @param base base table (data frame).
#' @param setup a [tec_setup()] object (its code lists and reference year are used).
#' @return the base table (factors converted to character), invisibly.
#' @export
check_base_table <- function(base, setup) {
  codes <- setup$codes; year <- setup$year
  miss <- setdiff(.base_cols, names(base))
  if (length(miss)) stop("Base table lacks column(s): ", toString(miss), call. = FALSE)
  base <- as.data.frame(base)

  # the ids are not needed where B11 does not count them: no enterprise for private individuals (PI)
  # and non-resident traders (NRT), neither enterprise nor legal unit for unknown traders (_U)
  for (v in c("legalunit_id", "enterprise_id"))
    if (is.logical(base[[v]]) && all(is.na(base[[v]]))) base[[v]] <- NA_character_
  no_ent <- base$TRADE_POPULATION %in% c("PI", "NRT", "_U")
  no_lu <- base$TRADE_POPULATION %in% "_U"
  n_na <- vapply(base[.base_cols], function(x) sum(is.na(x)), integer(1))
  n_na[["enterprise_id"]] <- sum(is.na(base$enterprise_id) & !no_ent)
  n_na[["legalunit_id"]] <- sum(is.na(base$legalunit_id) & !no_lu)
  if (any(n_na > 0)) stop("Missing values are not allowed (use '_U' where a code is unknown): ",
                          toString(sprintf("%s (%d)", names(n_na)[n_na > 0], n_na[n_na > 0])),
                          if (any(n_na[c("legalunit_id", "enterprise_id")] > 0))
                            ". enterprise_id may only be missing where TRADE_POPULATION is PI, NRT or _U, legalunit_id only where it is _U",
                          call. = FALSE)
  if (!is.numeric(base$STAT_VAL)) stop("STAT_VAL must be numeric.", call. = FALSE)
  bad <- base$STAT_VAL <= 0 | base$STAT_VAL != round(base$STAT_VAL)
  if (any(bad)) stop("STAT_VAL: ", sum(bad), " value(s) are not positive integers. Only positive integers (no ",
                     "decimals, no negatives, no zeros) are allowed in the breakdowns, expressed in base units ",
                     "(e.g. USD, not millions of USD).", call. = FALSE)
  if (!is.logical(base$is_BRM)) stop("is_BRM must be logical.", call. = FALSE)

  for (v in setdiff(.base_cols, c("STAT_VAL", "is_BRM"))) {
    if (is.factor(base[[v]])) base[[v]] <- as.character(base[[v]])
    if (!is.character(base[[v]])) stop(v, " must be character, got ", class(base[[v]])[1], call. = FALSE)
  }

  # a legal unit (trader) belongs to one enterprise
  lu <- unique(base[!is.na(base$legalunit_id) & !is.na(base$enterprise_id), c("legalunit_id", "enterprise_id")])
  multi <- unique(lu$legalunit_id[duplicated(lu$legalunit_id)])
  if (length(multi)) stop(sprintf(
    "legalunit_id: %d legal unit(s) belong to more than one enterprise_id, e.g. %s. A legal unit belongs to exactly one enterprise.",
    length(multi), toString(utils::head(multi, 5))), call. = FALSE)

  # the firm variables are those of the enterprise: one value per enterprise_id
  firm_vars <- c("activity_3d", "NUMBER_EMPL", "TYPE_CONTROL", "EXPORTS_INTENSITY", "TYPE_TRADER",
                 "TRADE_POPULATION", "is_BRM")
  ent <- unique(base[!is.na(base$enterprise_id), c("enterprise_id", firm_vars)])
  n_multi <- vapply(firm_vars, function(v) sum(duplicated(unique(ent[c("enterprise_id", v)])$enterprise_id)),
                    integer(1))
  if (any(n_multi > 0)) {
    v <- names(n_multi)[n_multi > 0][1]
    e <- unique(ent[c("enterprise_id", v)])$enterprise_id
    stop(sprintf(
      "Firm variables must have one value per enterprise_id, but %s. For example enterprise_id %s has several values of %s. Otherwise the enterprise is counted in several cells.",
      toString(sprintf("%s differs within %d enterprise(s)", names(n_multi)[n_multi > 0], n_multi[n_multi > 0])),
      e[duplicated(e)][1], v), call. = FALSE)
  }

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

  .check_partners(base$country_isoalpha2)

  # activity_3d format and NACE validity
  rev <- .nace_revision_for_year(year)
  act <- unique(base$activity_3d)
  fmt_bad <- act[act != "_U" & !grepl("^[A-Z][0-9]{3}$", act)]
  if (length(fmt_bad)) stop("activity_3d must be section letter + 3 digits or '_U'; offending: ",
                            toString(utils::head(fmt_bad, 10)), call. = FALSE)
  act_codes <- unique(codes$ACTIVITY$code)
  uncovered <- act[act != "_U" & !(act %in% act_codes | substr(act, 1, 3) %in% act_codes)]
  if (length(uncovered)) stop(sprintf(
    "activity_3d: %d code(s) not valid in NACE Rev. %s of the year %s (codes of the Matrix), e.g. %s. Check the NACE revision of your data.",
    length(uncovered), rev, year, toString(utils::head(uncovered, 10))), call. = FALSE)
  bad <- setdiff(act[act != "_U"], .nace_groups(rev))
  if (length(bad)) stop(sprintf(
    "activity_3d: %d code(s) not valid in NACE Rev. %s (year %s), e.g. %s. Check the NACE revision of your register data.",
    length(bad), rev, year, toString(utils::head(bad, 10))), call. = FALSE)

  invisible(base)
}
