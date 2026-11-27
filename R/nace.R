# NACE structure (official lists, Eurostat RAMON / EU Vocabularies) ----------
# Built by data-raw/build_sysdata.R; stored in R/sysdata.rda as `nace_structure`
# (columns: revision, section, division, group).

#' Add the NACE section letter to a 2- or 3-digit NACE code
#'
#' @param code character vector of divisions ("46") or groups ("461" or "46.1").
#' @param revision "2.1" (default, latest) or "2".
#' @return character vector: section letter + digits (e.g. "G461").
#' @export
add_nace_section <- function(code, revision = "2.1") {
  revision <- as.character(revision)
  if (!revision %in% c("2", "2.1"))
    stop("`revision` must be \"2\" or \"2.1\".", call. = FALSE)
  ref <- nace_structure[nace_structure$revision == revision, ]
  digits <- gsub("\\.", "", as.character(code))
  is_div <- grepl("^[0-9]{2}$", digits)
  is_grp <- grepl("^[0-9]{3}$", digits)
  if (any(!(is_div | is_grp)))
    stop("Codes must have 2 (division) or 3 (group) digits: ",
         paste(unique(code[!(is_div | is_grp)]), collapse = ", "), call. = FALSE)
  key <- ifelse(is_grp, ref$group[match(digits, ref$group)],
                        ref$division[match(digits, ref$division)])
  bad <- is.na(key)
  if (any(bad))
    stop("Code(s) not existing in NACE Rev. ", revision, ": ",
         paste(unique(code[bad]), collapse = ", "),
         ". Please make sure the passed `revision` is correct.", call. = FALSE)
  # lookup separately for divisions and groups (vectors may be mixed)
  sec <- vapply(seq_along(digits), function(i) {
    col <- if (is_grp[i]) ref$group else ref$division
    ref$section[match(digits[i], col)]
  }, character(1))
  paste0(sec, digits)
}

#' All group codes (section letter + 3 digits) of a NACE revision
#' @param revision "2.1" (default) or "2".
#' @export
nace_groups <- function(revision = "2.1") {
  ref <- nace_structure[nace_structure$revision == as.character(revision) &
                        nace_structure$group != "", ]
  paste0(ref$section, ref$group)
}
