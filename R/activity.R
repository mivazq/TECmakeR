# Generic ACTIVITY mapping driven by the Matrix code set of a breakdown --------

# Composition of the activity aggregates in the Matrix
.activity_aggregates <- function(codes) {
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

# Map ACTIVITY_3D values to the ACTIVITY codes of a breakdown
.activity_map <- function(activity_3d, codes_used, aggregates) {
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

# Expand a trade table to the ACTIVITY codes of a breakdown
.expand_activity <- function(tbl, codes_used, aggregates) {
  map <- .activity_map(tbl$ACTIVITY_3D, codes_used, aggregates)
  dplyr::inner_join(tbl, map, by = "ACTIVITY_3D", relationship = "many-to-many")
}
