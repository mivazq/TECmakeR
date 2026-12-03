# Breakdowns B1 - B11 -----------------------------------------------------------
# Every breakdown is a small function: pick the needed columns, expand the
# varying concepts to the codes of the Matrix, add totals, call .finish().
# Shared helpers first.

# ENT = distinct enterprises (enterprise_id), TRDR = distinct traders, i.e. legal units (legalunit_id),
# only where the Matrix lists the indicator TRDR (B11)
.summarise_values <- function(tbl, vars, setup, trdr = FALSE) {
  cells <- tbl |>
    dplyr::group_by(dplyr::across(dplyr::all_of(vars))) |>
    dplyr::summarise(ENT = dplyr::n_distinct(.data$enterprise_id),
                     TRDR = if (trdr) dplyr::n_distinct(.data$legalunit_id) else NA_integer_,
                     STAT_VAL = sum(.data$STAT_VAL), .groups = "drop") |> .chr_codes()
  if (!trdr) cells$TRDR <- NULL
  else if (any(cells$TRDR < cells$ENT))
    warning(sum(cells$TRDR < cells$ENT), " cell(s) have fewer traders (TRDR) than enterprises (ENT), which is suspicious: ",
            "please check legalunit_id and enterprise_id.", call. = FALSE)
  # CONF_STATUS, OBS_STATUS and EMBARGO_TIME: independent rules given to build_breakdowns()
  r <- setup$rules
  conf <- .rule_values(r$conf_status, cells, "conf_status")
  obs <- .rule_values(r$obs_status, cells, "obs_status")
  embargo <- .embargo_values(r$embargo_time, cells)
  cells$CONF_STATUS <- conf; cells$OBS_STATUS <- obs; cells$EMBARGO_TIME <- embargo
  cells
}

# Apply a status rule: one non-missing text value per row
.rule_values <- function(rule, cells, name) {
  v <- rule(cells)
  if (!is.character(v) || anyNA(v) || !(length(v) %in% c(1, nrow(cells))))
    stop("`", name, "` must return one non-missing character value per cell (or a single value).", call. = FALSE)
  rep_len(v, nrow(cells))
}

# EMBARGO_TIME must follow the format given by the Matrix (e.g. YYYY-MM-DDTHH:MM:SS)
.check_embargo <- function(tbl, setup, id) {
  fmt <- setup$embargo_format
  if (is.null(fmt) || !"EMBARGO_TIME" %in% names(tbl)) return(invisible(TRUE))
  pat <- gsub("YYYY", "[0-9]{4}", fmt, fixed = TRUE)
  for (t in c("MM", "DD", "HH", "SS")) pat <- gsub(t, "[0-9]{2}", pat, fixed = TRUE)
  x <- tbl$EMBARGO_TIME
  bad <- !is.na(x) & !grepl(paste0("^", pat, "$"), x)
  if (any(bad)) stop(id, ": EMBARGO_TIME does not follow the format of the Matrix (", fmt, "): ",
                     toString(utils::head(unique(x[bad]), 3)), call. = FALSE)
  invisible(TRUE)
}

# Apply the embargo rule: one time stamp "YYYY-MM-DDTHH:MM:SS" (the format of the Matrix) or NA per
# row. A Date becomes midnight of that day, a POSIXct is formatted, a text must be a valid time
# stamp or a date "YYYY-MM-DD" (midnight); anything else is an error.
.embargo_values <- function(rule, cells) {
  v <- rule(cells)
  if (inherits(v, "Date")) v <- format(v, "%Y-%m-%dT00:00:00")
  else if (inherits(v, "POSIXct")) v <- format(v, "%Y-%m-%dT%H:%M:%S")
  else if (is.logical(v) && all(is.na(v))) v <- as.character(v)
  if (!is.character(v) || !(length(v) %in% c(1, nrow(cells))))
    stop("`embargo_time` must return one date, time stamp or NA per cell, or a single value.", call. = FALSE)
  shown <- v
  date_only <- !is.na(v) & grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", v)
  v[date_only] <- paste0(v[date_only], "T00:00:00")
  bad <- !is.na(v) & is.na(as.POSIXct(v, format = "%Y-%m-%dT%H:%M:%S", tz = "UTC"))
  if (any(bad)) stop("`embargo_time` must be a time stamp YYYY-MM-DDTHH:MM:SS, a date or NA; invalid: ",
                     toString(utils::head(unique(shown[bad]), 3)), call. = FALSE)
  rep_len(v, nrow(cells))
}

.reshape_values <- function(tbl, setup) {
  tbl |>
    tidyr::pivot_longer(dplyr::any_of(c("ENT", "TRDR", "STAT_VAL")), names_to = "INDICATOR", values_to = "OBS_VALUE") |>
    dplyr::mutate(UNIT_MEASURE = dplyr::if_else(.data$INDICATOR %in% c("ENT", "TRDR"), "PN", setup$currency))
}

.add_fixed <- function(tbl, setup, id) {
  lay <- setup$layout[setup$layout$breakdown == id & !is.na(setup$layout$fixed), ]
  for (i in seq_len(nrow(lay))) tbl[[lay$concept[i]]] <- lay$fixed[i]
  tbl$TABLE_IDENTIFIER <- id
  for (v in names(setup$fixed)) tbl[[v]] <- setup$fixed[[v]]
  tbl
}

# Columns of a dataset in the order of the Matrix sheet (DATAFLOW is added when
# combinations are filled)
.order_columns <- function(tbl, setup) {
  want <- setdiff(setup$column_order, "DATAFLOW")
  missing <- setdiff(want, names(tbl)); extra <- setdiff(names(tbl), want)
  if (length(missing) || length(extra))
    stop("Columns of the dataset do not match the Matrix.",
         if (length(missing)) paste0(" Missing: ", toString(missing), "."),
         if (length(extra)) paste0(" Not in the Matrix: ", toString(extra), "."), call. = FALSE)
  tbl[, want]
}

# Set a code column to one value, keeping it a factor if it is one
.set_code <- function(tbl, var, value) {
  lev <- levels(tbl[[var]])
  tbl[[var]] <- if (is.null(lev)) value else factor(rep(value, nrow(tbl)), levels = union(lev, value))
  tbl
}

# Code columns back to character (the datasets leave the package as text)
.chr_codes <- function(tbl) {
  tbl[] <- lapply(tbl, function(x) if (is.factor(x)) as.character(x) else x)
  tbl
}

# Add a total (`_T`) copy of `tbl` for variable `var`
.with_total <- function(tbl, var) dplyr::bind_rows(tbl, .set_code(tbl, var, "_T"))

# Finish a breakdown: summarise by `vars`, long format, fixed variables, order,
# and check that all codes produced exist in the Matrix for this breakdown.
.finish <- function(tbl, setup, id, vars) {
  if (.cp_varies(setup, id)) vars <- union(vars, "COUNTERPART_AREA")
  out <- tbl |> .summarise_values(vars, setup, trdr = "TRDR" %in% .indicators(setup, id)) |>
    .reshape_values(setup)
  out <- out[out$INDICATOR %in% .indicators(setup, id), ]
  out <- .add_fixed(out, setup, id)
  out <- .order_columns(out, setup)
  .check_codes(out, setup, id)
  out
}

# Indicators of breakdown `id`: as listed in the INDICATOR sheet of the Matrix (no defaults)
.indicators <- function(setup, id) .matrix_codes(setup$codes, "INDICATOR", id)

.check_codes <- function(tbl, setup, id) {
  for (cn in intersect(names(setup$codes), names(tbl))) {
    ok <- .matrix_codes(setup$codes, cn, id)
    bad <- setdiff(unique(as.character(tbl[[cn]])), ok)
    if (length(bad)) stop(id, ": ", cn, " code(s) not allowed in the Matrix: ", toString(bad), call. = FALSE)
  }
  .check_embargo(tbl, setup, id)
  invisible(TRUE)
}

# Activity expansion for breakdown `id`
.activity <- function(tbl, setup, id) {
  x <- .expand_activity(tbl, .matrix_codes(setup$codes, "ACTIVITY", id), setup$aggregates)
  x$ACTIVITY <- .code_factor(x$ACTIVITY, "ACTIVITY", setup)
  x
}

# Does COUNTERPART_AREA vary in this breakdown? (always in B3/B4; elsewhere only for
# member states, who report W1, B00 and D0; EFTA&CC countries report W1 only)
.cp_varies <- function(setup, id)
  is.na(setup$layout$fixed[setup$layout$breakdown == id & setup$layout$concept == "COUNTERPART_AREA"])

.cp <- function(tbl, setup, id) if (.cp_varies(setup, id)) .counterpart(tbl, setup, id) else tbl

# Counterpart expansion: every trade counts for its partner, the regional area of the partner
# (B3, B4), intra-EU (B00) or extra-EU (D0) and W1, as far as the code is in the Matrix
.counterpart <- function(tbl, setup, id) {
  map <- .partner_codes(setup$year)
  map <- map[map$COUNTERPART_AREA %in% .matrix_codes(setup$codes, "COUNTERPART_AREA", id), ]
  map$COUNTERPART_AREA <- .code_factor(map$COUNTERPART_AREA, "COUNTERPART_AREA", setup)
  dplyr::inner_join(tbl, map, by = "country_isoalpha2", relationship = "many-to-many")
}

# B1: ACTIVITY -------------------------------------------------------------------
.tec_B1 <- function(b, setup) {
  b |> .activity(setup, "B1") |> .cp(setup, "B1") |> .finish(setup, "B1", c("FLOW", "ACTIVITY"))
}

# B2: ACTIVITY x NUMBER_EMPL -----------------------------------------------------
.tec_B2 <- function(b, setup) {
  b |> .activity(setup, "B2") |> .cp(setup, "B2") |> .with_total("NUMBER_EMPL") |>
    .finish(setup, "B2", c("FLOW", "ACTIVITY", "NUMBER_EMPL"))
}

# B3: ACTIVITY x COUNTERPART_AREA ------------------------------------------------
.tec_B3 <- function(b, setup) {
  b |> .activity(setup, "B3") |> .cp(setup, "B3") |>
    .finish(setup, "B3", c("FLOW", "COUNTERPART_AREA", "ACTIVITY"))
}

# B4: NUMBER_EMPL x COUNTERPART_AREA ---------------------------------------------
.tec_B4 <- function(b, setup) {
  b |> .cp(setup, "B4") |> .with_total("NUMBER_EMPL") |>
    .finish(setup, "B4", c("FLOW", "COUNTERPART_AREA", "NUMBER_EMPL"))
}

# B5: ACTIVITY x NUMBER_PARTNERS -------------------------------------------------
# NUMBER_PARTNERS is created here: by enterprise, flow and counterpart (EFTA&CC countries: W1 only)
.tec_B5 <- function(b, setup) {
  n <- .partner_counts(b, setup)
  x <- b |> .activity(setup, "B5") |> .cp(setup, "B5")
  by <- c("enterprise_id", "FLOW")
  if ("COUNTERPART_AREA" %in% names(x)) by <- c(by, "COUNTERPART_AREA") else n <- n[n$COUNTERPART_AREA == "W1", ]
  n$NUMBER_PARTNERS <- .code_factor(n$NUMBER_PARTNERS, "NUMBER_PARTNERS", setup)
  n$COUNTERPART_AREA <- .code_factor(n$COUNTERPART_AREA, "COUNTERPART_AREA", setup)
  x |> dplyr::left_join(n[c(by, "NUMBER_PARTNERS")], by = by, relationship = "many-to-one") |>
    .with_total("NUMBER_PARTNERS") |>
    .finish(setup, "B5", c("FLOW", "ACTIVITY", "NUMBER_PARTNERS"))
}

# B6: ACTIVITY x TOP_ENTERPRISES -------------------------------------------------
.tec_B6 <- function(b, setup) {
  tops <- .matrix_codes(setup$codes, "TOP_ENTERPRISES", "B6")
  n_top <- c(as.numeric(sub("^T", "", tops[tops != "_T"])), Inf)
  names(n_top) <- c(tops[tops != "_T"], "_T")
  x <- .activity(b, setup, "B6") |> .cp(setup, "B6")
  ranked <- x |>
    dplyr::group_by(dplyr::across(dplyr::any_of("COUNTERPART_AREA")), .data$ACTIVITY, .data$FLOW, .data$enterprise_id) |>
    dplyr::summarise(STAT_VAL = sum(.data$STAT_VAL), .groups = "drop") |>
    dplyr::group_by(dplyr::across(dplyr::any_of("COUNTERPART_AREA")), .data$ACTIVITY, .data$FLOW) |>
    dplyr::arrange(dplyr::desc(.data$STAT_VAL), .by_group = TRUE) |>
    dplyr::mutate(RANK = dplyr::row_number()) |>
    dplyr::ungroup()
  out <- lapply(names(n_top), function(tp)
    ranked[ranked$RANK <= n_top[[tp]], ] |> dplyr::mutate(TOP_ENTERPRISES = tp))
  dplyr::bind_rows(out) |> dplyr::select(-"RANK") |>
    .finish(setup, "B6", c("FLOW", "ACTIVITY", "TOP_ENTERPRISES"))
}

# B7: ACTIVITY x TYPE_TRADER -----------------------------------------------------
.tec_B7 <- function(b, setup) {
  # also totals across FLOW
  x <- b |> .activity(setup, "B7") |> .cp(setup, "B7") |> .with_total("TYPE_TRADER")
  x |> dplyr::bind_rows(.set_code(x, "FLOW", "_T")) |>
    .finish(setup, "B7", c("FLOW", "ACTIVITY", "TYPE_TRADER"))
}

# B8: ACTIVITY x EXPORTS_INTENSITY -----------------------------------------------
.tec_B8 <- function(b, setup) {
  b |> .activity(setup, "B8") |> .cp(setup, "B8") |> .with_total("EXPORTS_INTENSITY") |>
    .finish(setup, "B8", c("FLOW", "ACTIVITY", "EXPORTS_INTENSITY"))
}

# B9: ACTIVITY x TYPE_CONTROL ----------------------------------------------------
.tec_B9 <- function(b, setup) {
  # D = DI + DM
  x <- b |> .activity(setup, "B9") |> .cp(setup, "B9") |> .with_total("TYPE_CONTROL")
  x |> dplyr::bind_rows(x |> dplyr::filter(.data$TYPE_CONTROL %in% c("DI", "DM")) |>
                          .set_code("TYPE_CONTROL", "D")) |>
    .finish(setup, "B9", c("FLOW", "ACTIVITY", "TYPE_CONTROL"))
}

# B10: ACTIVITY x PRODUCT --------------------------------------------------------
.tec_B10 <- function(b, setup) {
  b |> .activity(setup, "B10") |> .cp(setup, "B10") |> .with_total("PRODUCT") |>
    .finish(setup, "B10", c("FLOW", "ACTIVITY", "PRODUCT"))
}

# Missing ids allowed by check_base_table() are filled so that nothing downstream sees an NA:
# PI and NRT are counted as traders only, so their enterprise is set to their legal unit; unknown traders
# (_U) are only summed in B11, so they all get one placeholder.
.fill_ids <- function(base) {
  tp <- base$TRADE_POPULATION
  i <- tp %in% c("PI", "NRT")
  base$enterprise_id[i] <- base$legalunit_id[i]
  u <- tp %in% "_U"
  base$legalunit_id[u] <- "UNKNOWN"; base$enterprise_id[u] <- "UNKNOWN"
  base
}

# B11: TRADE_POPULATION ----------------------------------------------------------
# ENT counts the distinct `enterprise_id` and TRDR the distinct `legalunit_id` (traders are legal units).
# Private individuals, non-resident traders and unknown traders must carry pseudo ids with a
# suffix specific to each individual trader in both columns.
.tec_B11 <- function(base_all, setup) {
  base_all <- .cp(base_all, setup, "B11")
  keep_cols <- c("FLOW", "TRADE_POPULATION", "legalunit_id", "enterprise_id", "STAT_VAL", "COUNTERPART_AREA")
  x <- base_all |> dplyr::select(dplyr::any_of(keep_cols))
  brm <- base_all |> dplyr::filter(.data$is_BRM) |>
    dplyr::select(dplyr::any_of(keep_cols)) |> .set_code("TRADE_POPULATION", "BRM")
  x <- dplyr::bind_rows(x, .set_code(x, "TRADE_POPULATION", "_T"), brm)
  x <- dplyr::bind_rows(x, .set_code(x, "FLOW", "_T"))
  out <- .finish(x, setup, "B11", c("FLOW", "TRADE_POPULATION"))
  # only the populations to be provided for each indicator (manual)
  ok <- mapply(function(tp, ind) is.null(.b11_populations[[ind]]) || tp %in% .b11_populations[[ind]],
               out$TRADE_POPULATION, out$INDICATOR)
  out[ok, ]
}

#' Build breakdowns B1 - B11
#'
#' The attributes of the observations are set per cell by three rules, which are national
#' choices and independent of each other: `conf_status`, `obs_status` and `embargo_time`. Each is
#' a function that receives the table of cells (all dimensions of the breakdown plus `ENT`
#' and `STAT_VAL`, and `TRDR` in B11, before the indicators are put in long format) and returns one value per row
#' (or a single value). The indicators of a cell with identical
#' dimensions (ENT, STAT_VAL, TRDR) are a pair: they always get the same attributes. Different
#' attributes for the indicators of one cell are not possible.
#' @param base base table. It is checked first with [check_base_table()]: if it has a problem,
#'   an error is raised and no breakdown is built.
#' @param setup a [tec_setup()] object.
#' @param ids breakdowns to build (default all).
#' @param conf_status rule for CONF_STATUS (`"C"` primary confidential, `"F"` free). Default:
#'   `"F"` for all cells, i.e. no primary confidentiality.
#' @param obs_status rule for OBS_STATUS. Default: `"A"` (normal value) for all cells.
#' @param embargo_time rule for EMBARGO_TIME: a time stamp as text `"YYYY-MM-DDTHH:MM:SS"` (the
#'   format of the Matrix), a `POSIXct`, a `Date` or a date as text `"YYYY-MM-DD"` (both become
#'   midnight of that day), or `NA` for no embargo. Anything else is an error. Default: `NA`.
#'   Values that are not allowed in the Matrix (status codes, time stamp format) are an error.
#' @return named list of data frames `B1` ... `B11`.
#' @export
build_breakdowns <- function(base, setup, ids = 1:11, conf_status = function(cells) "F",
                             obs_status = function(cells) "A", embargo_time = function(cells) NA_character_) {
  rules <- list(conf_status = conf_status, obs_status = obs_status, embargo_time = embargo_time)
  for (r in names(rules)) if (!is.function(rules[[r]])) stop("`", r, "` must be a function.", call. = FALSE)
  base <- .fill_ids(check_base_table(base, setup))
  setup$rules <- rules
  # inside the package the coded columns are factors with the order of the Matrix
  for (cn in intersect(names(.concept_of), names(base)))
    base[[cn]] <- .code_factor(base[[cn]], .concept_of[[cn]], setup)
  base_BR <- base[base$TRADE_POPULATION == "BR", ]
  fns <- list(B1 = .tec_B1, B2 = .tec_B2, B3 = .tec_B3, B4 = .tec_B4, B5 = .tec_B5, B6 = .tec_B6,
              B7 = .tec_B7, B8 = .tec_B8, B9 = .tec_B9, B10 = .tec_B10, B11 = .tec_B11)
  res <- lapply(fns[paste0("B", ids)], function(f)
    if (identical(f, .tec_B11)) f(base, setup) else f(base_BR, setup))
  res
}
