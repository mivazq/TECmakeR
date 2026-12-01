# Fill all combinations required by the Eurostat templates ----------------------

#' Fill the combinations required by the templates
#'
#' Every row of a breakdown must exist in its template (error otherwise).
#' The result has the template's rows and columns in exactly the template's order
#' (column order: see `template_file` of [tec_setup()]; a template with other columns is an error).
#' Combinations that are in the template but not in the breakdown are added with
#' `OBS_VALUE = 0` (always) and the given `obs_status` and `conf_status`.
#' @param breakdowns named list `B1`... as returned by [build_breakdowns()].
#' @param template_files character vector with the exact paths of the template
#'   csv files (one per breakdown). The breakdown of each file is read from its
#'   `TABLE_IDENTIFIER` column, not from the file name.
#' @param obs_status OBS_STATUS of the added combinations (default `"A"`, normal value).
#' @param conf_status CONF_STATUS of the added combinations (default `"F"`, free).
#' @param setup a [tec_setup()] object: its sending country is written to REF_AREA
#'   (templates may carry another country) and its currency to UNIT_MEASURE of
#'   `STAT_VAL` rows, its embargo time to EMBARGO_TIME.
#' @return list with `filled` (named list of completed tables) and `added`
#'   (named list: the new combinations per breakdown: the columns that vary in that
#'   breakdown according to the Matrix, INDICATOR, OBS_VALUE, OBS_STATUS and CONF_STATUS).
#' @export
fill_combinations <- function(breakdowns, template_files, setup, obs_status = "A", conf_status = "F") {
  for (a in c("obs_status", "conf_status")) {
    v <- get(a)
    if (!is.character(v) || length(v) != 1 || is.na(v) || !nzchar(v))
      stop("`", a, "` must be a single non-empty string.", call. = FALSE)
  }
  sending_country <- setup$sending_country; currency <- setup$currency
  templates <- lapply(template_files, function(f)
    tibble::as_tibble(data.table::fread(file = f, colClasses = "character")))
  ids <- vapply(seq_along(templates), function(i) {
    id <- unique(templates[[i]]$TABLE_IDENTIFIER)
    if (length(id) != 1) stop("Template ", template_files[i], " must contain exactly one TABLE_IDENTIFIER.", call. = FALSE)
    id
  }, character(1))
  if (anyDuplicated(ids)) stop("Several template files for the same breakdown: ",
                               toString(unique(ids[duplicated(ids)])), call. = FALSE)
  names(templates) <- ids
  templates <- templates[order(as.integer(sub("^B", "", ids)))]
  filled <- list(); added <- list()
  for (id in names(templates)) {
    if (is.null(breakdowns[[id]])) stop("Breakdown ", id, " has a template but was not built.", call. = FALSE)
    for (a in c("OBS_STATUS", "CONF_STATUS")) {
      v <- if (a == "OBS_STATUS") obs_status else conf_status
      ok <- .matrix_codes(setup$codes, a, id)
      if (!v %in% ok) stop(tolower(a), " '", v, "' is not allowed in the Matrix for ", id,
                           " (allowed: ", toString(ok), ").", call. = FALSE)
    }
    rdata <- breakdowns[[id]]
    if (!setequal(names(templates[[id]]), setup$column_order))
      stop("Template of ", id, " has other columns than the template given to tec_setup().", call. = FALSE)
    csv <- templates[[id]] |>
      dplyr::select(-dplyr::any_of(c("OBS_VALUE", "OBS_STATUS", "CONF_STATUS", "EMBARGO_TIME")))
    csv <- csv |> dplyr::mutate(
      REF_AREA = sending_country,
      UNIT_MEASURE = dplyr::if_else(.data$INDICATOR == "STAT_VAL", currency, .data$UNIT_MEASURE))
    key <- setdiff(colnames(csv), "DATAFLOW")
    rdata_k <- rdata |> dplyr::mutate(dplyr::across(dplyr::all_of(key), as.character))

    extra <- dplyr::anti_join(rdata_k, csv, by = key)
    if (nrow(extra) > 0) stop(id, ": ", nrow(extra), " row(s) of our table do not exist in the template.", call. = FALSE)

    new <- dplyr::anti_join(csv, rdata_k, by = key)
    if (nrow(new) > 0) {
      new <- dplyr::mutate(new, OBS_VALUE = 0, OBS_STATUS = obs_status, CONF_STATUS = conf_status)
      # report only the columns that vary in this breakdown (Matrix: `#` / `%`) and INDICATOR
      lay <- setup$layout[setup$layout$breakdown == id, ]
      varying <- c(lay$concept[is.na(lay$fixed)], "INDICATOR")
      added[[id]] <- dplyr::select(new, dplyr::all_of(intersect(setup$column_order,
                                                     c(varying, "OBS_VALUE", "OBS_STATUS", "CONF_STATUS"))))
    }

    filled[[id]] <- dplyr::left_join(csv, rdata_k, by = key, relationship = "many-to-one") |>
      dplyr::relocate("OBS_VALUE", "OBS_STATUS", "CONF_STATUS", .after = "TIME_PERIOD") |>
      dplyr::mutate(OBS_VALUE = dplyr::coalesce(.data$OBS_VALUE, 0),
                    OBS_STATUS = dplyr::coalesce(.data$OBS_STATUS, obs_status),
                    CONF_STATUS = dplyr::coalesce(.data$CONF_STATUS, conf_status),
                    EMBARGO_TIME = setup$embargo_time) |>
      # columns exactly as in the template (rows are already in template order)
      dplyr::select(dplyr::all_of(setup$column_order))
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
