# CPA structure: sections and divisions of CPA 2.1 and 2.2 ---------------------
# CPA is parallel to NACE down to division level (Eurostat): CPA 2.1 has the sections and divisions of
# NACE Rev. 2, CPA 2.2 those of NACE Rev. 2.1. Built by data-raw/build_sysdata.R from
# data-raw/cpa_structure.csv; stored in R/sysdata.rda as `cpa_structure` (columns: version, section, division).

#' Map CPA divisions to the PRODUCT codes of the Matrix
#'
#' For the data of each CPA division, gives the code that Eurostat expects in PRODUCT. A division
#' with its own code in the Matrix (e.g. `CPA_C10`) keeps it; the others take the code of their
#' section (e.g. `CPA_A`) or of the aggregate that contains them (e.g. `CPA_C33_FTV`, whose
#' composition is read from the label in the Matrix).
#' @param division character vector of CPA divisions: two digits (`"10"`) or section letter and
#'   two digits (`"C10"`). Divisions that do not exist in the CPA version of the year, a section
#'   letter that does not belong to the division, and divisions without a PRODUCT code in the Matrix
#'   are an error.
#' @param setup a [tec_setup()] object: its year gives the CPA version (2.1 up to 2024, 2.2 from
#'   2025) and its Matrix the PRODUCT codes.
#' @return character vector of PRODUCT codes, one per element of `division`.
#' @export
product_from_cpa <- function(division, setup) {
  version <- .cpa_version_for_year(setup$year)
  ref <- cpa_structure[cpa_structure$version == version, ]
  d <- toupper(trimws(as.character(division)))
  bad_format <- is.na(d) | !grepl("^[A-Z]?[0-9]{2}$", d)
  if (any(bad_format)) stop("Divisions must have two digits, optionally preceded by the section letter: ",
                            toString(unique(division[bad_format])), call. = FALSE)
  num <- sub("^[A-Z]", "", d)
  given <- ifelse(grepl("^[A-Z]", d), substr(d, 1, 1), NA_character_)
  sec <- ref$section[match(num, ref$division)]
  if (anyNA(sec)) stop("Division(s) not existing in CPA ", version, ": ", toString(unique(division[is.na(sec)])),
                       ". Please make sure the year of the setup is correct.", call. = FALSE)
  wrong <- !is.na(given) & given != sec
  if (any(wrong)) stop("Section letter does not match the division in CPA ", version, ": ",
                       toString(unique(division[wrong])), call. = FALSE)
  map <- .product_map(setup$codes$PRODUCT, ref)
  out <- unname(map[paste0(sec, num)])
  if (anyNA(out)) stop("No PRODUCT code in the Matrix for division(s): ",
                       toString(unique(division[is.na(out)])), call. = FALSE)
  out
}

# PRODUCT code of every division (section letter + two digits) of a CPA version: own code of the division,
# else the aggregate that names the division, else the code of the section, else the aggregate that names it
.product_map <- function(product, ref) {
  p <- product[!duplicated(product$code), , drop = FALSE]
  comp <- lapply(p$label, function(l) {
    m <- regmatches(l, regexpr("\\(([A-Z0-9]+\\+)+[A-Z0-9]+\\)\\s*$", l))
    if (length(m)) strsplit(gsub("[() ]", "", m), "+", fixed = TRUE)[[1]] else character(0)
  })
  names(comp) <- p$code
  named_in <- function(token) utils::head(names(comp)[vapply(comp, function(s) token %in% s, logical(1))], 1)
  key <- paste0(ref$section, ref$division)
  out <- vapply(seq_along(key), function(i) {
    cand <- c(if (paste0("CPA_", key[i]) %in% p$code) paste0("CPA_", key[i]), named_in(key[i]),
              if (paste0("CPA_", ref$section[i]) %in% p$code) paste0("CPA_", ref$section[i]), named_in(ref$section[i]))
    if (length(cand)) cand[1] else NA_character_
  }, character(1))
  stats::setNames(out, key)
}
