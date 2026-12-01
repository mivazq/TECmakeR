# Fill all combinations required by the Matrix ---------------------------------

#' Fill the combinations required by the Matrix
#'
#' The rows of every dataset are generated from the Matrix: all combinations of the codes it
#' lists for the breakdown (with the fixed concepts of the reporting country), sorted by the
#' dimensions of the DSD in DSD order, each dimension in the order of its code sheet. A row of a
#' breakdown that is not among them is an error. Combinations missing in the breakdown are
#' added with `OBS_VALUE = 0`, `CONF_STATUS = "F"` (always) and the OBS_STATUS and EMBARGO_TIME
#' given by the rules `obs_status` and `embargo_time`. The one exception is `TRDR` for trade population `PI` in B11, which is
#' optional: rows the breakdown has are kept, none is added (a country may report it for some
#' flows or counterparts only). The columns are in the order of the Matrix sheet, starting with
#' `DATAFLOW`.
#' @param breakdowns named list `B1`... as returned by [build_breakdowns()].
#' @param setup a [tec_setup()] object: its sending country is written to REF_AREA
#'   and its currency to UNIT_MEASURE of `STAT_VAL` rows.
#' @param obs_status,embargo_time rules for OBS_STATUS and EMBARGO_TIME of the added
#'   combinations, as in [build_breakdowns()]: functions that receive the table of the added
#'   cells (the dimensions that vary in the breakdown, `ENT_VALUE = 0` and `CHF_VALUE = 0`) and
#'   return one value per row (or a single value). The indicators of a cell get the same values.
#'   Defaults: `"A"` (normal value) and `NA` (no embargo).
#' @return list with `filled` (named list of completed tables) and `added`
#'   (named list: the new combinations per breakdown: the columns that vary in that
#'   breakdown according to the Matrix, INDICATOR, OBS_VALUE, OBS_STATUS and CONF_STATUS).
#' @export
fill_combinations <- function(breakdowns, setup, obs_status = function(cells) "A",
                              embargo_time = function(cells) NA_character_) {
  for (r in c("obs_status", "embargo_time"))
    if (!is.function(get(r))) stop("`", r, "` must be a function.", call. = FALSE)
  key <- setup$dimensions
  filled <- list(); added <- list()
  ids <- names(breakdowns)[order(as.integer(sub("^B", "", names(breakdowns))))]
  for (id in ids) {
    if (!"F" %in% .matrix_codes(setup$codes, "CONF_STATUS", id))
      stop("conf_status 'F' is not allowed in the Matrix for ", id, ".", call. = FALSE)
    grid <- .row_grid(setup, id)
    lay <- setup$layout[setup$layout$breakdown == id, ]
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
    if (!"EMBARGO_TIME" %in% names(d)) d$EMBARGO_TIME <- rep(NA_character_, nrow(d))
    d <- d[c(key, "OBS_VALUE", "OBS_STATUS", "CONF_STATUS", "EMBARGO_TIME")]
    extra <- dplyr::anti_join(d, grid, by = key)
    if (nrow(extra) > 0) stop(id, ": ", nrow(extra), " row(s) of our table are not among the rows required by the Matrix.", call. = FALSE)

    out <- dplyr::left_join(grid, d, by = key, relationship = "one-to-one")
    new <- is.na(out$OBS_VALUE)
    out$OBS_VALUE[new] <- 0; out$CONF_STATUS[new] <- "F"
    if (any(new)) {
      # the rules see the added cells (without the indicator, so that the indicators of a cell are a pair)
      varying <- intersect(lay$concept[is.na(lay$fixed)], names(out))
      at <- .chr_codes(out[new, varying, drop = FALSE])
      key_of <- function(x) if (length(varying)) do.call(paste, c(unname(as.list(x[varying])), sep = "|")) else rep("", nrow(x))
      cells <- at[!duplicated(key_of(at)), , drop = FALSE]
      cells$ENT_VALUE <- 0; cells$CHF_VALUE <- 0
      obs <- .rule_values(obs_status, cells, "obs_status")
      emb <- .embargo_values(embargo_time, cells)
      ok <- .matrix_codes(setup$codes, "OBS_STATUS", id)
      if (!all(obs %in% ok)) stop("obs_status '", toString(setdiff(obs, ok)), "' is not allowed in the Matrix for ", id,
                                  " (allowed: ", toString(ok), ").", call. = FALSE)
      idx <- match(key_of(at), key_of(cells))
      out$OBS_STATUS[new] <- obs[idx]; out$EMBARGO_TIME[new] <- emb[idx]
      # report only the columns that vary in this breakdown (Matrix: `#` / `%`) and INDICATOR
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
