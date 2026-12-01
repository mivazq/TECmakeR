# Fill all combinations required by the Matrix ---------------------------------

#' Fill the combinations required by the Matrix
#'
#' The rows of every dataset are generated from the Matrix: all combinations of the codes it
#' lists for the breakdown (with the fixed concepts of the reporting country), sorted by the
#' dimensions of the DSD in DSD order, each dimension in the order of its code sheet. A row of a
#' breakdown that is not among them is an error. Combinations missing in the breakdown are
#' added with `OBS_VALUE = 0`, `CONF_STATUS = "F"` (always) and the given `obs_status` and
#' `embargo_time`. The one exception is `TRDR` for trade population `PI` in B11, which is
#' optional: rows the breakdown has are kept, none is added (a country may report it for some
#' flows or counterparts only). The columns are in the order of the Matrix sheet, starting with
#' `DATAFLOW`.
#' @param breakdowns named list `B1`... as returned by [build_breakdowns()].
#' @param setup a [tec_setup()] object: its sending country is written to REF_AREA
#'   and its currency to UNIT_MEASURE of `STAT_VAL` rows.
#' @param obs_status OBS_STATUS of the added combinations (default `"A"`, normal value).
#' @param embargo_time EMBARGO_TIME of the added combinations: a single time stamp
#'   `"YYYY-MM-DDTHH:MM:SS"`, `POSIXct`, `Date` or date as text (default `NA`, no embargo).
#' @return list with `filled` (named list of completed tables) and `added`
#'   (named list: the new combinations per breakdown: the columns that vary in that
#'   breakdown according to the Matrix, INDICATOR, OBS_VALUE, OBS_STATUS and CONF_STATUS).
#' @export
fill_combinations <- function(breakdowns, setup, obs_status = "A", embargo_time = NA) {
  if (!is.character(obs_status) || length(obs_status) != 1 || is.na(obs_status) || !nzchar(obs_status))
    stop("`obs_status` must be a single non-empty string.", call. = FALSE)
  if (length(embargo_time) != 1) stop("`embargo_time` must be a single value.", call. = FALSE)
  embargo_time <- .embargo_values(function(cells) embargo_time, data.frame(a = 1))
  key <- setup$dimensions
  filled <- list(); added <- list()
  ids <- names(breakdowns)[order(as.integer(sub("^B", "", names(breakdowns))))]
  for (id in ids) {
    for (a in c("OBS_STATUS", "CONF_STATUS")) {
      v <- if (a == "OBS_STATUS") obs_status else "F"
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
    out$OBS_VALUE[new] <- 0; out$OBS_STATUS[new] <- obs_status; out$CONF_STATUS[new] <- "F"; out$EMBARGO_TIME[new] <- embargo_time
    if (any(new)) {
      # report only the columns that vary in this breakdown (Matrix: `#` / `%`) and INDICATOR
      lay <- setup$layout[setup$layout$breakdown == id, ]
      varying <- c(lay$concept[is.na(lay$fixed)], "INDICATOR")
      rep <- out[new, intersect(setup$column_order, c(varying, "OBS_VALUE", "OBS_STATUS", "CONF_STATUS"))]
      rep[] <- lapply(rep, function(x) if (is.factor(x)) as.character(x) else x)
      added[[id]] <- tibble::as_tibble(rep)
    }
    out[] <- lapply(out, function(x) if (is.factor(x)) as.character(x) else x)
    .check_embargo(out, setup, id)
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
