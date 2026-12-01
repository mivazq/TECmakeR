# Reader for the DSD Matrix workbook delivered by Eurostat every year ---------

# Sheets that are not code lists of a concept with breakdown columns
.matrix_skip <- c("Overview", "Matrix", "TABLE_IDENTIFIER", "FREQ", "REF_AREA",
                  "DECIMALS", "UNIT_MULT", "UNIT_MEASURE")

#' Read the code lists of a DSD Matrix workbook
#'
#' @param path path to the Matrix .xlsx delivered by Eurostat.
#' @return named list (one element per concept) of data frames with column
#'   `code`, `label` and one logical column per breakdown (`B1` ... `B11`) that is TRUE
#'   where the code is used in that breakdown.
#' @export
read_matrix_codes <- function(path) {
  sheets <- setdiff(readxl::excel_sheets(path), .matrix_skip)
  stats::setNames(lapply(sheets, function(sheet) .read_code_sheet(path, sheet)), sheets)
}

# One code-list sheet: `code`, `label` and a logical column per breakdown
.read_code_sheet <- function(path, sheet) {
  m <- as.data.frame(readxl::read_excel(path, sheet = sheet, col_names = FALSE,
                                        col_types = "text", .name_repair = "minimal"))
  hdr <- trimws(as.character(unlist(m[1, ])))
  bcols <- which(grepl("^B[0-9]+$", hdr))
  body <- m[-1, , drop = FALSE]
  out <- data.frame(code = trimws(gsub("\u00a0", " ", body[[1]])),
                    label = if (ncol(body) >= 2) as.character(body[[2]]) else NA_character_,
                    stringsAsFactors = FALSE)
  for (i in bcols) out[[hdr[i]]] <- !is.na(body[[i]]) & trimws(body[[i]]) != ""
  out[!is.na(out$code) & out$code != "", , drop = FALSE]
}

#' Check the currencies of the Matrix against the table of reporting countries
#'
#' The UNIT_MEASURE sheet of the Matrix lists the currencies that may be reported (and `PN`,
#' pure number, which is ignored here). They should be exactly the currencies of the table of
#' reporting countries ([reporting_countries_table()]); otherwise a warning says which are
#' missing on either side.
#' @param path path to the Matrix .xlsx.
#' @param currencies currencies to compare with (default: those of the table of reporting
#'   countries).
#' @return invisibly, a list with `missing_in_table` and `missing_in_matrix`.
#' @export
check_currencies <- function(path, currencies = unique(reporting_countries$currency)) {
  in_matrix <- setdiff(.read_code_sheet(path, "UNIT_MEASURE")$code, "PN")
  out <- list(missing_in_table = setdiff(in_matrix, currencies),
              missing_in_matrix = setdiff(currencies, in_matrix))
  if (length(out$missing_in_table))
    warning("Currencies in the Matrix (UNIT_MEASURE) but not in the table of reporting countries: ",
            toString(out$missing_in_table), ".", call. = FALSE)
  if (length(out$missing_in_matrix))
    warning("Currencies in the table of reporting countries but not in the Matrix (UNIT_MEASURE): ",
            toString(out$missing_in_matrix), ".", call. = FALSE)
  invisible(out)
}

#' Codes of one concept used in one breakdown
#' @param codes output of [read_matrix_codes()].
#' @param concept e.g. "ACTIVITY".
#' @param breakdown e.g. "B1".
#' @export
matrix_codes <- function(codes, concept, breakdown) {
  d <- codes[[concept]]
  if (is.null(d)) stop("Concept not in Matrix: ", concept, call. = FALSE)
  if (!breakdown %in% names(d)) stop("Breakdown not in Matrix: ", breakdown, call. = FALSE)
  d$code[d[[breakdown]]]
}

#' Which concepts vary in which breakdown, and fixed values of the others
#'
#' Reads the `Matrix` sheet: `#`/`%` = concept varies (or partly varies), any
#' other entry = fixed single code. 
#' @param path Matrix workbook.
#' @param codes output of [read_matrix_codes()] for the same workbook.
#' @param reporter_group "MS" or "EFTA&CC" (see [reporter_info()]): decides how
#'   COUNTERPART_AREA is handled where the Matrix marks it as partly used (`%`).
#' @return data frame with columns `breakdown`, `concept`, `fixed` (NA = varies).
#' @export
read_matrix_layout <- function(path, codes = read_matrix_codes(path), reporter_group) {
  stopifnot("`reporter_group` must be 'MS' or 'EFTA&CC'" = reporter_group %in% c("MS", "EFTA&CC"))
  m <- as.data.frame(readxl::read_excel(path, sheet = "Matrix", col_names = FALSE,
                                        col_types = "text", .name_repair = "minimal"))
  hr <- which(trimws(m[[2]]) == "TABLE_IDENTIFIER")[1]
  hdr <- trimws(as.character(unlist(m[hr, ])))
  rows <- which(grepl("^B[0-9]+$", trimws(m[[2]])) & seq_len(nrow(m)) > hr)
  skip <- c("DSD", "TABLE_IDENTIFIER", "FREQ", "REF_AREA", "INDICATOR", "OBS_STATUS", "CONF_STATUS")
  out <- do.call(rbind, lapply(rows, function(r) {
    b <- trimws(m[r, 2])
    do.call(rbind, lapply(intersect(setdiff(hdr, skip), names(codes)), function(cn) {
      cell <- trimws(m[r, which(hdr == cn)[1]])
      fixed <- if (cell %in% c("#", "%")) NA_character_ else cell
      # COUNTERPART_AREA is marked `%` in the breakdowns without country detail: member
      # states report W1, B00 and D0, EFTA&CC countries only W1 (= fixed)
      if (cell == "%" && cn == "COUNTERPART_AREA" && reporter_group == "EFTA&CC") fixed <- "W1"
      data.frame(breakdown = b, concept = cn, fixed = fixed, stringsAsFactors = FALSE)
    }))
  }))
  out
}

#' Classification (code list name and version) of every concept sheet
#'
#' Cell A1 of each concept sheet of the Matrix, e.g. `CL_NACE21+1.2.0` for ACTIVITY.
#' @param path Matrix workbook.
#' @return named character vector (names = concepts).
#' @export
read_matrix_classifications <- function(path) {
  sheets <- setdiff(readxl::excel_sheets(path), .matrix_skip)
  sheets <- c(sheets, "REF_AREA")
  out <- vapply(sheets, function(sh) {
    x <- readxl::read_excel(path, sheet = sh, range = "A1", col_names = FALSE,
                            col_types = "text", .name_repair = "minimal")
    v <- as.character(x[[1]][1])
    v <- gsub(intToUtf8(160), "", v, fixed = TRUE)   # non-breaking spaces
    gsub(" ", "", v, fixed = TRUE)
  }, character(1))
  out
}
