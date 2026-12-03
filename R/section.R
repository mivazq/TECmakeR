# Section letter of NACE and CPA codes -----------------------------------------

#' Add the section letter to a NACE or CPA code
#'
#' Gives the code with its section letter, e.g. `"461"` becomes `"G461"` (NACE group) and
#' `"10"` becomes `"C10"` (division). The section of a division depends on the classification
#' version, which comes from the year of the setup (NACE Rev. 2 and CPA 2.1 up to 2024,
#' NACE Rev. 2.1 and CPA 2.2 from 2025). Codes that already have the letter are checked against it.
#' @param code character vector. NACE: divisions (`"46"`) or groups (`"461"` or `"46.1"`); CPA:
#'   divisions (`"46"`). With or without the section letter. Codes that do not exist in the version
#'   of the year, or a letter that does not belong to the code, are an error.
#' @param classification `"nace"` or `"cpa"`.
#' @param setup a [tec_setup()] object (its year gives the version).
#' @return character vector: section letter + digits. `_U` stays `_U`; `NA` becomes `_U` with a
#'   warning stating how many were set (`activity_3d` for NACE, `PRODUCT` for CPA).
#' @export
add_section_letter <- function(code, classification = c("nace", "cpa"), setup) {
  classification <- match.arg(classification)
  code <- as.character(code)
  out <- rep(NA_character_, length(code))
  keep_u <- !is.na(code) & code == "_U"
  out[keep_u] <- "_U"
  todo <- !is.na(code) & !keep_u
  out[todo] <- .section_letter(code[todo], classification, setup)
  .na_to_u(out, if (classification == "nace") "activity_3d" else "PRODUCT")
}

# Section letter + digits of valid (non-missing, not "_U") codes
.section_letter <- function(code, classification, setup) {
  if (classification == "nace") {
    version <- .nace_revision_for_year(setup$year)
    ref <- nace_structure[nace_structure$revision == version, ]
    label <- paste("NACE Rev.", version)
    ndigits <- 2:3
    digits_msg <- "2 (division) or 3 (group) digits"
  } else {
    version <- .cpa_version_for_year(setup$year)
    ref <- cpa_structure[cpa_structure$version == version, ]
    label <- paste("CPA", version)
    ndigits <- 2L
    digits_msg <- "two digits"
  }
  x <- gsub("\\.", "", toupper(trimws(code)))
  ok <- grepl(sprintf("^[A-Z]?[0-9]{%d,%d}$", min(ndigits), max(ndigits)), x)
  if (any(!ok)) stop("Codes must have ", digits_msg, " (optionally preceded by the section letter): ",
                     toString(unique(code[!ok])), call. = FALSE)
  given <- ifelse(grepl("^[A-Z]", x), substr(x, 1, 1), NA_character_)
  digits <- sub("^[A-Z]", "", x)
  sec <- ifelse(nchar(digits) == 3, ref$section[match(digits, ref$group)],
                                    ref$section[match(digits, ref$division)])
  if (anyNA(sec)) stop("Code(s) not existing in ", label, ": ", toString(unique(code[is.na(sec)])),
                       ". Please make sure the year of the setup is correct.", call. = FALSE)
  wrong <- !is.na(given) & given != sec
  if (any(wrong)) stop("Section letter does not match the code in ", label, ": ",
                       toString(unique(code[wrong])), call. = FALSE)
  paste0(sec, digits)
}
