# High-level validation pipeline and file helpers -------------------------------

#' Run the Eurostat validation and secondary confidentiality
#'
#' Steps: (1) first validation, which must only show CONF failures; (2)
#' inter-dataset consistency of the input (identical records must have identical
#' values); (3) secondary confidentiality (flags added, propagated along the
#' overlap table); (4) check that flags are identical across linked records and
#' not set outside the table; (5) final validation: everything must PASS.
#' Nothing is saved here; see [save_datasets()] and [write_confidentiality_log()].
#' @param datasets named list `B1`..`B11` (filled, see [fill_combinations()]).
#' @param setup [tec_setup()] object (priority, year, sending country, Matrix path).
#' @param rules_file exact path of the Eurostat validation rules workbook.
#' @param overlap_file exact path of the Eurostat inter-dataset consistency workbook (Annex 5).
#' @param flag secondary confidentiality flag ("D"; "C" accepted up to 2021).
#' @param order order in which the datasets are processed (default: the standard order of the package).
#' @param cleanup remove, at the end, the flags that the process set and that no rule needs any
#'   more (see [.fix_secondary_confidentiality()]).
#' @return list with `datasets` (final), `log`, `unfixable`, `validation_initial`,
#'   `overlap_input`, `propagation`, `validation_final`.
#' @export
run_validation_pipeline <- function(datasets, setup, rules_file, overlap_file, flag = "D", order = .dataset_order(),
                                    cleanup = TRUE) {
  .warn_no_primary(datasets)
  mask <- .read_dimension_mask(setup$matrix_path)
  rules <- .read_validation_rules(rules_file, setup$year, setup$reporting_group)
  metadata <- list(reference_year = setup$year, sending_country = setup$sending_country)

  validation0 <- .run_validation(datasets, rules, mask, metadata)
  .check_only_conf_failures(validation0$results)

  overlap <- .read_overlap_table(overlap_file)
  overlap_input <- .check_overlaps(datasets, overlap)
  if (overlap_input$summary[["value_differences"]] > 0) {
    print(overlap_input$value_differences)
    stop("Identical records have different OBS_VALUE in different datasets (see above): ",
         "solve them before the secondary confidentiality step.", call. = FALSE)
  }

  fixed <- .fix_secondary_confidentiality(datasets, rules, mask, priority = setup$priority,
                                          flag = flag, order = order, overlap = overlap,
                                          cleanup = cleanup)
  propagation <- .check_propagation(fixed, overlap)
  if (propagation$summary[["records_with_different_flags"]] > 0 || propagation$summary[["not_in_table"]] > 0) {
    print(propagation$summary)
    stop("Flags are not identical across the datasets of the overlap table, or were set ",
         "outside it (see propagation$less / propagation$more): nothing was saved.", call. = FALSE)
  }

  validation1 <- .run_validation(fixed$datasets, rules, mask, metadata)
  if (any(validation1$results$STATUS != "PASS")) {
    problems <- validation1$results[validation1$results$STATUS != "PASS", ]
    print(stats::aggregate(n ~ STATUS + RULE_ID + BREAKDOWN, cbind(problems, n = 1), sum), row.names = FALSE)
    stop(nrow(problems), " results are not PASS (see above): nothing was saved.", call. = FALSE)
  }
  list(datasets = fixed$datasets, log = fixed$log, unfixable = fixed$unfixable,
       validation_initial = validation0, overlap_input = overlap_input,
       propagation = propagation, validation_final = validation1)
}

# Without any primary confidential cell ("C") the secondary step has nothing to protect
.warn_no_primary <- function(datasets) {
  if (!any(vapply(datasets, function(d) any(d$CONF_STATUS == "C", na.rm = TRUE), logical(1))))
    warning("No confidential flag ('C') was found in any breakdown, thus no secondary confidentiality was applied.",
            call. = FALSE)
}

# Numbers as text, each on its own (no common number of decimals), never in scientific notation
.num_text <- function(x) {
  out <- sprintf("%.15g", x)
  sci <- grepl("e", out, fixed = TRUE)
  out[sci] <- vapply(x[sci], format, "", scientific = FALSE, trim = TRUE, digits = 15)
  out
}

# Write a dataset as SDMX-CSV like the Eurostat templates: header row, semicolon as field
# separator, CRLF as record separator (none after the last record), UTF-8 without BOM, no
# quotes, missing values empty, numbers never in scientific notation. Stops if a field would
# break this format (it contains a semicolon, a quote or a line break).
.write_sdmx_csv <- function(df, file) {
  df[] <- lapply(df, function(x) {
    miss <- is.na(x)
    x <- if (is.numeric(x)) .num_text(x) else as.character(x)
    x[miss] <- ""
    x
  })
  bad <- vapply(df, function(x) any(grepl("[;\"\r\n]", x)), logical(1))
  if (any(bad)) stop("Column(s) ", toString(names(df)[bad]),
                     " contain(s) a semicolon, a quote or a line break; not valid in SDMX-CSV.", call. = FALSE)
  lines <- c(paste(names(df), collapse = ";"), if (nrow(df)) do.call(paste, c(unname(df), sep = ";")))
  con <- file(file, "wb"); on.exit(close(con))
  writeBin(charToRaw(enc2utf8(paste(lines, collapse = "\r\n"))), con)
  invisible(file)
}

#' Save a list of datasets as .rds and/or csv
#'
#' Works for any step (breakdowns, filled combinations, final datasets). With `format = "csv"`
#' each dataset follows the Eurostat format: semicolon-separated, CRLF between records, UTF-8,
#' no quotes, empty missing values. With `format = "rds"` each dataset is saved with
#' [saveRDS()] (read it back with [readRDS()]).
#'
#' The file name is the dataflow of the dataset without the agency and the version, as in the
#' Eurostat transmissions: `COMEXT_TEC2B7_A` for `ESTAT:COMEXT_TEC2B7_A(1.0)` (from 2025) or
#' `COMEXT_TECB7_A` for `ESTAT:COMEXT_TECB7_A(3.0)` (up to 2024). The dataflow is read from the
#' `DATAFLOW` column, which is added by [fill_combinations()]; datasets that do not have it yet
#' (the output of [build_breakdowns()]) are saved under the name of the list element (`B7`).
#' @param datasets named list (`B1`...), e.g. `breakdowns`, `filled$filled` or `result$datasets`.
#' @param dir output directory (created if needed).
#' @param format `"rds"` (default), `"csv"` or both (`c("rds", "csv")`).
#' @export
save_datasets <- function(datasets, dir, format = "rds") {
  format <- match.arg(format, c("rds", "csv"), several.ok = TRUE)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  for (b in names(datasets)) {
    file <- file.path(dir, .dataset_file_name(datasets[[b]], b))
    if ("rds" %in% format) saveRDS(datasets[[b]], paste0(file, ".rds"))
    if ("csv" %in% format) .write_sdmx_csv(datasets[[b]], paste0(file, ".csv"))
  }
  invisible(dir)
}

# File name (without extension) of a dataset: its DATAFLOW without agency and version
# ("ESTAT:COMEXT_TEC2B7_A(1.0)" -> "COMEXT_TEC2B7_A"); the name `b` of the dataset if it has none yet.
.dataset_file_name <- function(df, b) {
  if (!"DATAFLOW" %in% names(df)) return(b)
  flow <- unique(as.character(df$DATAFLOW))
  if (length(flow) != 1L || is.na(flow))
    stop("Dataset ", b, " must have exactly one DATAFLOW to name its file.", call. = FALSE)
  sub("\\(.*$", "", sub("^[^:]*:", "", flow))
}

#' Write the secondary confidentiality log
#' @param log element `log` of [run_validation_pipeline()].
#' @param file path of the csv file (semicolon-separated, UTF-8); its folder is created if needed.
#' @export
write_confidentiality_log <- function(log, file) {
  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
  utils::write.table(log, file, sep = ";", dec = ".", row.names = FALSE, na = "", fileEncoding = "UTF-8")
  invisible(file)
}
