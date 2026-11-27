# Priority tables for secondary confidentiality (EBS manual 7.3.3) ------------
# Tier 1 = flagged first (least impact), higher tiers later.

# Exceptions to the generic rule (specific codes tier 1, "_T" tier 2)
.priority_overrides <- list(
  FLOW = list(`1` = "_T", `2` = c("M", "X")),
  TYPE_CONTROL = list(`1` = c("DI", "DM"), `2` = c("D", "F", "_U"), `3` = "_T"),
  COUNTERPART_AREA = list(
    `2` = c("G4", "A2", "A7", "A5", "F4", "F1XF4", "O2", "S3", "S6", "D09", "B09"),
    `3` = c("D0", "B00"),
    `4` = "W1")  # all other countries = 1
)

#' Priority tiers of the codes of one (non-ACTIVITY) concept
#'
#' Generic rule: specific codes tier 1, `_T` tier 2; exceptions for FLOW,
#' TYPE_CONTROL and COUNTERPART_AREA.
#' @param concept concept name.
#' @param codes character vector of codes used.
#' @return named list: tier -> codes.
#' @export
priority_table <- function(concept, codes) {
  codes <- unique(codes)
  ov <- .priority_overrides[[concept]]
  tier <- rep(1L, length(codes))
  if (is.null(ov) || concept == "COUNTERPART_AREA") tier[codes == "_T"] <- 2L
  if (!is.null(ov)) {
    if (concept != "COUNTERPART_AREA") tier[] <- NA_integer_
    for (k in names(ov)) tier[codes %in% ov[[k]]] <- as.integer(k)
    if (anyNA(tier)) stop("Codes without priority for ", concept, ": ",
                          toString(codes[is.na(tier)]), call. = FALSE)
  }
  split(codes, factor(tier, levels = sort(unique(tier))))
}

#' Priority tiers of the ACTIVITY codes
#'
#' Built from the code sets of the finest (B1), middle (B2) and coarsest (B3)
#' ACTIVITY breakdown. Codes are matched exactly, never by prefix.
#' @param finest,middle,coarsest character vectors of ACTIVITY codes.
#' @return named list tier "1".."6" -> codes (division/group codes without
#'   the section letter, as in the Eurostat tables).
#' @export
activity_priority <- function(finest, middle, coarsest) {
  special <- c("_T", "_U")
  is_section  <- function(x) grepl("^[A-Z]$", x)
  is_division <- function(x) grepl("^[A-Z][0-9]{2}$", x)
  is_group    <- function(x) grepl("^[A-Z][0-9]{3}$", x)
  digits <- function(x) sub("^[A-Z]", "", x)
  sector_aggs <- setdiff(coarsest, special)
  remaining   <- setdiff(middle[grepl("_", middle)], c(sector_aggs, special))
  individual  <- setdiff(middle[is_section(middle)], sector_aggs)
  sections  <- finest[is_section(finest)]
  divisions <- finest[is_division(finest)]
  groups    <- finest[is_group(finest)]
  mid_div   <- middle[is_division(middle)]
  n_groups  <- table(substr(digits(groups), 1, 2))
  several   <- names(n_groups)[n_groups > 1]
  sec_t2    <- setdiff(sections, c(individual, sector_aggs))
  div_t2a   <- setdiff(divisions[digits(divisions) %in% several], mid_div)
  n_div     <- table(substr(divisions, 1, 1))
  single    <- names(n_div)[n_div == 1]
  div_t2b   <- divisions[substr(divisions, 1, 1) %in% intersect(single, sec_t2)]
  t2_div    <- unique(c(div_t2a, div_t2b))
  tier1 <- c(digits(groups[substr(digits(groups), 1, 2) %in% several]),
             digits(setdiff(divisions, c(t2_div, mid_div))))
  list(`1` = tier1, `2` = c(sec_t2, digits(t2_div)), `3` = digits(mid_div),
       `4` = c(individual, remaining), `5` = c(sector_aggs, "_U"), `6` = "_T")
}

#' Complete priority list for a Matrix
#'
#' @param codes output of [read_matrix_codes()].
#' @param concepts concepts to include (default: all dimensions in the Matrix; the
#'   observation attributes OBS_STATUS and CONF_STATUS have no priority).
#' @return named list concept -> tier list.
#' @export
build_priority <- function(codes, concepts = setdiff(names(codes), c("ACTIVITY", "OBS_STATUS", "CONF_STATUS"))) {
  out <- lapply(stats::setNames(concepts, concepts), function(cn) {
    d <- codes[[cn]]
    bcols <- grep("^B[0-9]+$", names(d), value = TRUE)
    priority_table(cn, d$code[rowSums(d[bcols]) > 0])
  })
  if ("ACTIVITY" %in% names(codes))
    out$ACTIVITY <- activity_priority(matrix_codes(codes, "ACTIVITY", "B1"),
                                      matrix_codes(codes, "ACTIVITY", "B2"),
                                      matrix_codes(codes, "ACTIVITY", "B3"))
  out
}
