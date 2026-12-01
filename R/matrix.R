# Reader for the DSD Matrix workbook delivered by Eurostat every year ---------

# Sheets that are not code lists of a concept with breakdown columns
.matrix_skip <- c("Overview", "Matrix", "TABLE_IDENTIFIER", "FREQ", "REF_AREA",
                  "DECIMALS", "UNIT_MULT", "UNIT_MEASURE")

# Read the code lists of a DSD Matrix workbook
.read_matrix_codes <- function(path) {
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

# One warning for a discrepancy between an internal list and the one of the Matrix
.warn_discrepancy <- function(what, only_matrix, only_package) {
  details <- c(if (length(only_matrix)) paste0("only in the Matrix: ", toString(only_matrix)),
               if (length(only_package)) paste0("only in the package: ", toString(only_package)))
  if (length(details))
    warning("There is a discrepancy between the internal list of ", what, " and the one included in ",
            "the DSD Matrix file (", paste(details, collapse = "; "), "). ",
            "Please inform the maintainer of the package.", call. = FALSE)
}

# Check the currencies of the Matrix against the table of reporting countries
.check_currencies <- function(path, currencies = unique(reporting_countries$currency)) {
  in_matrix <- setdiff(.read_code_sheet(path, "UNIT_MEASURE")$code, "PN")
  out <- list(missing_in_table = setdiff(in_matrix, currencies),
              missing_in_matrix = setdiff(currencies, in_matrix))
  .warn_discrepancy("currencies", out$missing_in_table, out$missing_in_matrix)
  invisible(out)
}

# Check the countries of the Matrix against the table of reporting countries
.check_countries <- function(path, countries = reporting_countries$code) {
  in_matrix <- .read_code_sheet(path, "REF_AREA")$code
  out <- list(missing_in_table = setdiff(in_matrix, countries),
              missing_in_matrix = setdiff(countries, in_matrix))
  .warn_discrepancy("countries", out$missing_in_table, out$missing_in_matrix)
  invisible(out)
}

# Check that the code lists of ACTIVITY and PRODUCT in the Overview sheet are the NACE revision and
# CPA version of the year (NACE Rev. 2 / CPA 2.1 up to 2024, NACE Rev. 2.1 / CPA 2.2 from 2025).
# The version is read from the code list ID (CL_NACE2, CL_NACE21, CL_CPA21_PRODUCT, CL_CPA22_PRODUCT).
# A Matrix of another year is an error; an ID that cannot be read is a warning.
.check_matrix_year <- function(path, year) {
  m <- as.data.frame(readxl::read_excel(path, sheet = "Overview", col_names = FALSE,
                                        col_types = "text", .name_repair = "minimal"))
  col <- which(vapply(m[1:3, ], function(x) any(trimws(x) == "Code list or format", na.rm = TRUE), logical(1)))[1]
  id_of <- function(concept) trimws(m[[col]][which(trimws(m[[4]]) == concept)])[1]
  version <- function(id, pattern) {
    d <- sub(pattern, "\\1", id)
    if (is.na(id) || identical(d, id)) return(NA_character_)
    paste0(substr(d, 1, 1), if (nchar(d) > 1) paste0(".", substring(d, 2)) else "")
  }
  found <- c(NACE = version(id_of("ACTIVITY"), "^CL_NACE([0-9]+)$"),
             CPA = version(id_of("PRODUCT"), "^CL_CPA([0-9]+)_PRODUCT$"))
  expected <- c(NACE = .nace_revision_for_year(year), CPA = .cpa_version_for_year(year))
  if (anyNA(found)) {
    warning("Could not read the ", toString(names(found)[is.na(found)]), " version from the Overview sheet of the ",
            "DSD Matrix file, the check of the Matrix against the year was skipped. ",
            "Please inform the maintainer of the package.", call. = FALSE)
    found <- found[!is.na(found)]; expected <- expected[names(found)]
  }
  if (!identical(unname(found), unname(expected)))
    stop("The Matrix does not fit the year ", year, ": it uses ", paste(names(found), found, collapse = " and "),
         " but the year needs ", paste(names(expected), expected, collapse = " and "), ".", call. = FALSE)
  invisible(found)
}

# Format of EMBARGO_TIME given by the Matrix (one value for all breakdowns)
.read_embargo_format <- function(path) {
  m <- as.data.frame(readxl::read_excel(path, sheet = "Matrix", col_names = FALSE,
                                        col_types = "text", .name_repair = "minimal"))
  col <- which(trimws(as.character(unlist(m[1, ]))) == "EMBARGO_TIME")
  fmt <- unique(trimws(m[[col]][grepl("^B[0-9]+$", trimws(m[[2]]))]))
  if (length(fmt) != 1 || is.na(fmt))
    stop("The Matrix must give one format for EMBARGO_TIME in the rows of the breakdowns.", call. = FALSE)
  fmt
}

# Codes of one concept used in one breakdown
.matrix_codes <- function(codes, concept, breakdown) {
  d <- codes[[concept]]
  if (is.null(d)) stop("Concept not in Matrix: ", concept, call. = FALSE)
  if (!breakdown %in% names(d)) stop("Breakdown not in Matrix: ", breakdown, call. = FALSE)
  d$code[d[[breakdown]]]
}

# Which concepts vary in which breakdown, and fixed values of the others
.read_matrix_layout <- function(path, codes = .read_matrix_codes(path), reporting_group) {
  stopifnot("`reporting_group` must be 'MS' or 'EFTA&CC'" = reporting_group %in% c("MS", "EFTA&CC"))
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
      if (cell == "%" && cn == "COUNTERPART_AREA" && reporting_group == "EFTA&CC") fixed <- "W1"
      data.frame(breakdown = b, concept = cn, fixed = fixed, stringsAsFactors = FALSE)
    }))
  }))
  out
}

# Column order of the datasets: header of the Matrix sheet without the DSD column (it names
# the structure, it is not a data column) and without the table description. The files start
# with DATAFLOW, which the Matrix does not list, so it is put in front. Stops if the first
# column does not identify the ITGS_TEC DSD.
.read_matrix_columns <- function(path) {
  m <- as.data.frame(readxl::read_excel(path, sheet = "Matrix", col_names = FALSE,
                                        col_types = "text", .name_repair = "minimal"))
  hdr <- trimws(as.character(unlist(m[1, ])))
  dsd <- unique(trimws(m[[1]][grepl("^B[0-9]+$", trimws(m[[2]]))]))   # rows of the breakdowns
  if (!identical(hdr[1], "DSD") || !identical(dsd, "ITGS_TEC"))
    stop("The Matrix does not look like the ITGS_TEC DSD Matrix: the first column of the sheet ",
         "'Matrix' must be 'DSD' with the value 'ITGS_TEC'.", call. = FALSE)
  cols <- c("DATAFLOW", hdr[-1])
  cols[!is.na(cols) & cols != "" & cols != "TABLE DESCRIPTION"]
}
