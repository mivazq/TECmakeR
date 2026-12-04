# 8b. INTER-DATASET CONSISTENCY -------------------------------------------------

# Eurostat's list of records that appear in several datasets (Annex 5 of the
# manual; "Validation Level 2"): one row per record, the 12 dimensions plus
# B1..B11 with an X where the record is part of that dataset.
.read_overlap_table <- function(file) {
  tab <- as.data.frame(readxl::read_excel(file, sheet = 1, col_types = "text"),
                       stringsAsFactors = FALSE)
  tab <- tab[rowSums(!is.na(tab)) > 0, ]
  tab[] <- lapply(tab, function(x) trimws(ifelse(is.na(x), "", x)))
  datasets <- paste0("B", 1:11)
  if (!all(datasets %in% names(tab))) stop("Overlap table: columns B1..B11 not found", call. = FALSE)
  dims <- setdiff(names(tab), datasets)
  if (anyDuplicated(tab[dims])) stop("Overlap table: a record is listed twice", call. = FALSE)
  tab
}

.cell_key <- function(d, dims) do.call(paste, c(lapply(d[dims], as.character), sep = "\r"))

# Compare the datasets with the overlap table. For every record of the table:
#   missing   : the record is in the table for dataset B, but B has no such row
#   different : the same record has another OBS_VALUE or CONF_STATUS in another dataset
# And the other way round:
#   extra     : a row of dataset B is in the table, but not for B (table says it is not in B)
#   unlisted  : the same cell is in two or more datasets, but not in the table at all
.check_overlaps <- function(datasets, overlap, dims = setdiff(names(overlap), paste0("B", 1:11))) {
  names_b <- paste0("B", 1:11)
  overlap$key <- .cell_key(overlap, dims)
  cells <- do.call(rbind, lapply(names(datasets), function(b) {
    d <- datasets[[b]]
    data.frame(dataset = b, key = .cell_key(d, dims), row = seq_len(nrow(d)),
               OBS_VALUE = as.character(d$OBS_VALUE),
               CONF_STATUS = toupper(trimws(as.character(d$CONF_STATUS))),
               stringsAsFactors = FALSE)
  }))
  listed <- do.call(rbind, lapply(names_b, function(b) {
    i <- overlap[[b]] == "X"
    data.frame(dataset = rep(b, sum(i)), key = overlap$key[i], stringsAsFactors = FALSE)
  }))
  id <- function(x) paste(x$dataset, x$key, sep = "\t")

  missing <- listed[!id(listed) %in% id(cells), ]
  in_table <- cells[cells$key %in% overlap$key, ]
  extra <- in_table[!id(in_table) %in% id(listed), ]
  shared <- tapply(cells$dataset, cells$key, function(x) length(unique(x)))
  unlisted <- cells[cells$key %in% names(shared)[shared > 1] & !cells$key %in% overlap$key, ]

  both <- cells[id(cells) %in% id(listed), ]                  # the rows that are compared
  n_datasets <- tapply(both$dataset, both$key, function(x) length(unique(x)))
  both <- both[both$key %in% names(n_datasets)[n_datasets > 1], ]
  differs <- function(column) {
    bad <- names(which(tapply(both[[column]], both$key, function(x) length(unique(x))) > 1))
    both[both$key %in% bad, c("dataset", "row", "key", column)]
  }
  pretty <- function(x) { x$key <- gsub("\r", "; ", x$key); x[order(x$key, x$dataset), ] }
  out <- list(missing = pretty(missing), extra = pretty(extra), unlisted = pretty(unlisted),
              value_differences = pretty(differs("OBS_VALUE")),
              flag_differences = pretty(differs("CONF_STATUS")),
              records_compared = length(n_datasets[n_datasets > 1]))
  out$summary <- c(records_compared = out$records_compared, missing = nrow(out$missing),
                   extra = nrow(out$extra), unlisted = nrow(out$unlisted),
                   value_differences = length(unique(out$value_differences$key)),
                   flag_differences = length(unique(out$flag_differences$key)))
  out
}

# After the secondary confidentiality step: were the flags propagated to all cells and
# only to those? "Less": a record of the table has different flags in its datasets.
# "More": a flag was propagated to a cell that the table does not link to the flagged one.
.check_propagation <- function(fixed, overlap, dims = setdiff(names(overlap), paste0("B", 1:11))) {
  ov <- .check_overlaps(fixed$datasets, overlap, dims)
  overlap_key <- .cell_key(overlap, dims)
  prop <- fixed$log[fixed$log$ACTION == "propagated", ]
  keys <- mapply(function(b, r) .cell_key(fixed$datasets[[b]][r, , drop = FALSE], dims),
                 prop$BREAKDOWN, prop$ROW)
  listed <- vapply(seq_along(keys), function(i) {
    j <- match(keys[i], overlap_key)
    !is.na(j) && overlap[[prop$BREAKDOWN[i]]][j] == "X"
  }, logical(1))
  list(less = ov$flag_differences, more = prop[!listed, ],
       summary = c(propagated = nrow(prop), not_in_table = sum(!listed),
                   records_with_different_flags = length(unique(ov$flag_differences$key))))
}


# Order in which datasets are processed in secondary confidentiality
.dataset_order <- function() c("B7", "B2", "B8", "B9", "B3", "B4", "B10", "B1", "B5", "B6", "B11")
