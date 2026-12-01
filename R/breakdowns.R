# Breakdowns B1 - B11 -----------------------------------------------------------
# Every breakdown is a small function: pick the needed columns, expand the
# varying concepts to the codes of the Matrix, add totals, call .finish().
# Shared helpers first.

.summarise_values <- function(tbl, vars, setup) {
  cells <- tbl |>
    dplyr::group_by(dplyr::across(dplyr::all_of(vars))) |>
    dplyr::summarise(ENT_VALUE = dplyr::n_distinct(.data$entid),
                     CHF_VALUE = sum(.data$CHF_VALUE), .groups = "drop") |>
    dplyr::mutate(CONF_STATUS = dplyr::if_else(.data$ENT_VALUE < 4, "C", "F")) |> .chr_codes()
  # OBS_STATUS: set by the rule given to tec_setup(), like CONF_STATUS
  st <- setup$obs_status(cells)
  if (!is.character(st) || anyNA(st) || !(length(st) %in% c(1, nrow(cells))))
    stop("`obs_status` must return one non-missing character value per cell (or a single value).", call. = FALSE)
  cells$OBS_STATUS <- st
  # EMBARGO_TIME: set by the rule given to tec_setup(), like OBS_STATUS
  cells$EMBARGO_TIME <- .embargo_values(if (is.function(setup$embargo_time)) setup$embargo_time else function(cells) NA_character_, cells)
  cells
}

# Apply the embargo rule: one text value (or NA) per row
.embargo_values <- function(rule, cells) {
  v <- rule(cells)
  if (inherits(v, "Date")) v <- format(v, "%Y-%m-%d")
  if (is.logical(v) && all(is.na(v))) v <- as.character(v)
  if (!is.character(v) || !(length(v) %in% c(1, nrow(cells))))
    stop("`embargo_time` must return one text value (or NA) per cell, or a single value.", call. = FALSE)
  rep_len(v, nrow(cells))
}

.reshape_values <- function(tbl, setup) {
  tbl |>
    tidyr::pivot_longer(c("ENT_VALUE", "CHF_VALUE"), names_to = "INDICATOR", values_to = "OBS_VALUE") |>
    dplyr::mutate(INDICATOR = dplyr::if_else(.data$INDICATOR == "ENT_VALUE", "ENT", "STAT_VAL"),
                  UNIT_MEASURE = dplyr::if_else(.data$INDICATOR == "ENT", "PN", setup$currency))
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
  out <- tbl |> .summarise_values(vars, setup) |> .reshape_values(setup)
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

# Counterpart expansion: single countries, geographic and economic areas are
# taken from the three columns of the base table wherever the code occurs, plus W1
.counterpart <- function(tbl, setup, id) {
  stopifnot("Counterpart columns missing" = all(c("country_isoalpha2", "geo_area", "eco_area") %in% names(tbl)))
  cp <- .matrix_codes(setup$codes, "COUNTERPART_AREA", id)
  parts <- lapply(c("country_isoalpha2", "geo_area", "eco_area"), function(col)
    tbl[tbl[[col]] %in% cp, , drop = FALSE] |> dplyr::mutate(COUNTERPART_AREA = .data[[col]]))
  out <- dplyr::bind_rows(c(parts, list(dplyr::mutate(tbl, COUNTERPART_AREA = "W1"))))
  out$COUNTERPART_AREA <- .code_factor(out$COUNTERPART_AREA, "COUNTERPART_AREA", setup)
  out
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
.tec_B5 <- function(b, setup) {
  b |> .activity(setup, "B5") |> .cp(setup, "B5") |> .with_total("NUMBER_PARTNERS") |>
    .finish(setup, "B5", c("FLOW", "ACTIVITY", "NUMBER_PARTNERS"))
}

# B6: ACTIVITY x TOP_ENTERPRISES -------------------------------------------------
.tec_B6 <- function(b, setup) {
  tops <- .matrix_codes(setup$codes, "TOP_ENTERPRISES", "B6")
  n_top <- c(as.numeric(sub("^T", "", tops[tops != "_T"])), Inf)
  names(n_top) <- c(tops[tops != "_T"], "_T")
  x <- .activity(b, setup, "B6") |> .cp(setup, "B6")
  ranked <- x |>
    dplyr::group_by(dplyr::across(dplyr::any_of("COUNTERPART_AREA")), .data$ACTIVITY, .data$FLOW, .data$entid) |>
    dplyr::summarise(CHF_VALUE = sum(.data$CHF_VALUE), .groups = "drop") |>
    dplyr::group_by(dplyr::across(dplyr::any_of("COUNTERPART_AREA")), .data$ACTIVITY, .data$FLOW) |>
    dplyr::arrange(dplyr::desc(.data$CHF_VALUE), .by_group = TRUE) |>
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

# B11: TRADE_POPULATION ----------------------------------------------------------
# Private individuals and non-resident traders must carry pseudo ids that
# include a postcode suffix, so the number of distinct `entid` is their number
# of traders (see the BAZG `prepare_base`).
.tec_B11 <- function(base_all, setup) {
  base_all <- .cp(base_all, setup, "B11")
  keep_cols <- c("FLOW", "TRADE_POPULATION", "entid", "CHF_VALUE", "COUNTERPART_AREA")
  x <- base_all |> dplyr::select(dplyr::any_of(keep_cols))
  brm <- base_all |> dplyr::filter(.data$is_BRM) |>
    dplyr::select(dplyr::any_of(keep_cols)) |> .set_code("TRADE_POPULATION", "BRM")
  x <- dplyr::bind_rows(x, .set_code(x, "TRADE_POPULATION", "_T"), brm)
  x <- dplyr::bind_rows(x, .set_code(x, "FLOW", "_T"))
  out <- .finish(x, setup, "B11", c("FLOW", "TRADE_POPULATION"))
  # number of traders (TRDR) = number of entities in CH data, if the Matrix lists TRDR for B11
  if ("TRDR" %in% .indicators(setup, "B11"))
    out <- dplyr::bind_rows(out, out |> dplyr::filter(.data$INDICATOR == "ENT") |>
                              dplyr::mutate(INDICATOR = "TRDR"))
  # only the populations to be provided for each indicator (manual)
  ok <- mapply(function(tp, ind) is.null(.b11_populations[[ind]]) || tp %in% .b11_populations[[ind]],
               out$TRADE_POPULATION, out$INDICATOR)
  out[ok, ]
}

#' Build breakdowns B1 - B11
#'
#' @param base base table. It is checked first with [check_base_table()]: if it has a problem,
#'   an error is raised and no breakdown is built.
#' @param setup a [tec_setup()] object.
#' @param ids breakdowns to build (default all).
#' @return named list of data frames `B1` ... `B11`.
#' @export
build_breakdowns <- function(base, setup, ids = 1:11) {
  base <- check_base_table(base, setup$codes, setup$year)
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
