# Generic ACTIVITY mapping driven by the Matrix code set of a breakdown --------

#' Composition of the activity aggregates in the Matrix
#'
#' Parses the description of aggregate codes, e.g. "(B+C+D+E)" for `BTE`.
#' @param codes output of [read_matrix_codes()].
#' @return named list: aggregate code -> section letters.
#' @export
activity_aggregates <- function(codes) {
  a <- codes$ACTIVITY
  is_agg <- grepl("^[A-Z_]{2,}$", a$code) & !a$code %in% c("_T", "_U")
  a <- a[is_agg, , drop = FALSE]
  a <- a[!duplicated(a$code), , drop = FALSE]
  comp <- lapply(a$label, function(l) {
    m <- regmatches(l, regexpr("\\(([A-Z]\\+)+[A-Z]\\)\\s*$", l))
    if (!length(m)) return(NA_character_)
    strsplit(gsub("[() ]", "", m), "+", fixed = TRUE)[[1]]
  })
  names(comp) <- a$code
  if (anyNA(lapply(comp, function(x) x[1])) )
    stop("Cannot parse composition of activity aggregate(s): ",
         toString(names(comp)[vapply(comp, anyNA, logical(1))]), call. = FALSE)
  comp
}

#' Map ACTIVITY_3D values to the ACTIVITY codes of a breakdown
#'
#' Every `ACTIVITY_3D` value is mapped to every code of `codes_used` that
#' contains it: the group itself, its division, its section, the aggregates
#' containing its section, `_U` (only for `_U`) and `_T`. Codes are matched
#' exactly; each code appears once per `ACTIVITY_3D` (so e.g. the section `G`
#' is never counted twice although it is both section and trade aggregate).
#' @param activity_3d character vector of ACTIVITY_3D values.
#' @param codes_used ACTIVITY codes of the breakdown (see [matrix_codes()]).
#' @param aggregates output of [activity_aggregates()].
#' @return data frame with `ACTIVITY_3D` and `ACTIVITY`.
#' @export
activity_map <- function(activity_3d, codes_used, aggregates) {
  u <- unique(activity_3d)
  res <- lapply(u, function(x) {
    sec <- substr(x, 1, 1)
    agg <- names(aggregates)[vapply(aggregates, function(s) sec %in% s, logical(1))]
    cand <- if (x == "_U") c("_U", "_T") else c(x, substr(x, 1, 3), sec, agg, "_T")
    data.frame(ACTIVITY_3D = x, ACTIVITY = unique(intersect(cand, codes_used)),
               stringsAsFactors = FALSE)
  })
  do.call(rbind, res)
}

#' Expand a trade table to the ACTIVITY codes of a breakdown
#' @param tbl table with column `ACTIVITY_3D`.
#' @inheritParams activity_map
#' @export
expand_activity <- function(tbl, codes_used, aggregates) {
  map <- activity_map(tbl$ACTIVITY_3D, codes_used, aggregates)
  dplyr::inner_join(tbl, map, by = "ACTIVITY_3D", relationship = "many-to-many")
}
