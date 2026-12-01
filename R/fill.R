# Fill all combinations required by the Matrix ---------------------------------

#' Fill the combinations required by the Matrix
#'
#' The rows of every dataset are generated from the Matrix: all combinations of the codes it
#' lists for the breakdown (with the fixed concepts of the reporting country), sorted by the
#' dimensions of the DSD in DSD order, each dimension in the order of its code sheet. A row of a
#' breakdown that is not among them is an error. Combinations missing in the breakdown are
#' added with `OBS_VALUE = 0` (always) and the given `obs_status` and `conf_status`. The one
#' exception is `TRDR` for trade population `PI` in B11, which is optional: rows the breakdown
#' has are kept, none is added (a country may report it for some flows or counterparts only).
#' The columns are in the order of the Matrix sheet, starting with `DATAFLOW`.
#' @param breakdowns named list `B1`... as returned by [build_breakdowns()].
#' @param setup a [tec_setup()] object: its sending country is written to REF_AREA
#'   and its currency to UNIT_MEASURE of `STAT_VAL` rows; its `embargo_time` rule gives the
#'   EMBARGO_TIME of the added combinations.
#' @param obs_status OBS_STATUS of the added combinations (default `"A"`, normal value).
#' @param conf_status CONF_STATUS of the added combinations (default `"F"`, free).
#' @return list with `filled` (named list of completed tables) and `added`
#'   (named list: the new combinations per breakdown: the columns that vary in that
#'   breakdown according to the Matrix, INDICATOR, OBS_VALUE, OBS_STATUS and CONF_STATUS).
#' @export
fill_combinations <- function(breakdowns, setup, obs_status = "A", conf_status = "F") {
  for (a in c("obs_status", "conf_status")) {
    v <- get(a)
    if (!is.character(v) || length(v) != 1 || is.na(v) || !nzchar(v))
      stop("`", a, "` must be a single non-empty string.", call. = FALSE)
  }
  key <- setup$dimensions
  filled <- list(); added <- list()
  ids <- names(breakdowns)[order(as.integer(sub("^B", "", names(breakdowns))))]
  for (id in ids) {
    for (a in c("OBS_STATUS", "CONF_STATUS")) {
      v <- if (a == "OBS_STATUS") obs_status else conf_status
      ok <- .matrix_codes(setup$codes, a, id)
      if (!v %in% ok) stop(tolower(a), " '", v, "' is not allowed in the Matrix for ", id,
                           " (allowed: ", toString(ok), ").", call. = FALSE)
    }
    grid <- .row_grid(setup, id)
    d <- breakdowns[[id]]
    for (k in key) {
      bad <- setdiff(unique(as.character(d[[k]])), levels(grid[[k]]))
      if (length(bad)) stop(id, ": ", k, " code(s) not in the Matrix: ", toString(bad), call. = FALSE)
      d[[k]] <- factor(as.character(d[[k]]), levels = levels(grid[[k]]))
    }
    # TRDR for PI in B11 is optional: only the rows the breakdown has are kept, none is added
    if (id == "B11") {
      opt <- grid$INDICATOR == "TRDR" & grid$TRADE_POPULATION == "PI"
      have <- do.call(paste, c(lapply(d[key], as.character), sep = "|"))
      grid <- grid[!opt | do.call(paste, c(lapply(grid[key], as.character), sep = "|")) %in% have, ]
    }
    if (!"EMBARGO_TIME" %in% names(d)) d$EMBARGO_TIME <- NA_character_
    d <- d[c(key, "OBS_VALUE", "OBS_STATUS", "CONF_STATUS", "EMBARGO_TIME")]
    extra <- dplyr::anti_join(d, grid, by = key)
    if (nrow(extra) > 0) stop(id, ": ", nrow(extra), " row(s) of our table are not among the rows required by the Matrix.", call. = FALSE)

    out <- dplyr::left_join(grid, d, by = key, relationship = "one-to-one")
    new <- is.na(out$OBS_VALUE)
    out$OBS_VALUE[new] <- 0; out$OBS_STATUS[new] <- obs_status; out$CONF_STATUS[new] <- conf_status
    if (any(new)) {
      # the embargo rule sees the added rows as cells without trade
      cells <- out[new, key]
      cells[] <- lapply(cells, as.character)
      cells$ENT_VALUE <- 0; cells$CHF_VALUE <- 0; cells$CONF_STATUS <- conf_status; cells$OBS_STATUS <- obs_status
      out$EMBARGO_TIME[new] <- .embargo_values(setup$embargo_time, cells)
      # report only the columns that vary in this breakdown (Matrix: `#` / `%`) and INDICATOR
      lay <- setup$layout[setup$layout$breakdown == id, ]
      varying <- c(lay$concept[is.na(lay$fixed)], "INDICATOR")
      rep <- out[new, intersect(setup$column_order, c(varying, "OBS_VALUE", "OBS_STATUS", "CONF_STATUS"))]
      rep[] <- lapply(rep, function(x) if (is.factor(x)) as.character(x) else x)
      added[[id]] <- tibble::as_tibble(rep)
    }
    out[] <- lapply(out, function(x) if (is.factor(x)) as.character(x) else x)
    out$DATAFLOW <- .dataflow(id, setup$year)
    out$UNIT_MEASURE <- ifelse(out$INDICATOR == "STAT_VAL", setup$currency, "PN")
    out$DECIMALS <- setup$fixed[["DECIMALS"]]; out$UNIT_MULT <- setup$fixed[["UNIT_MULT"]]
    filled[[id]] <- tibble::as_tibble(out[setup$column_order])
  }
  list(filled = filled, added = added)
}

#' Write the "added combinations" report
#' @param added element `added` of [fill_combinations()].
#' @param file log file path (NULL = print to console).
#' @export
write_fill_report <- function(added, file = NULL) {
  out <- function() for (id in names(added)) {
    cat("====================================\n", id, ": ", nrow(added[[id]]),
        " new combinations added:\n====================================\n", sep = "")
    print(added[[id]], n = Inf); cat("\n\n")
  }
  if (is.null(file)) out() else { utils::capture.output(out(), file = file); invisible(file) }
}
