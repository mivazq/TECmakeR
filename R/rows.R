# Row generator: the rows of every dataset come from the Matrix -----------------

# Dimensions of the DSD in DSD order: Overview sheet, concept type D, by position key
.read_matrix_dimensions <- function(path) {
  m <- as.data.frame(readxl::read_excel(path, sheet = "Overview", col_names = FALSE,
                                        col_types = "text", .name_repair = "minimal"))
  pos <- suppressWarnings(as.integer(trimws(m[[1]])))
  ok <- !is.na(pos) & trimws(m[[2]]) == "D"
  trimws(m[[4]])[ok][order(pos[ok])]
}

# Trade populations per indicator in B11 (manual): indicators not listed take all populations
.b11_populations <- list(ENT = c("BR", "NCL", "BRM"), TRDR = c("BR", "NRT", "PI", "NCL"))

# A code column as a factor whose levels follow the order of the Matrix code sheet
.code_factor <- function(x, concept, setup) {
  lev <- setup$codes[[concept]]$code
  factor(x, levels = if (is.null(lev)) unique(x) else union(lev, unique(x)))
}

# DATAFLOW of a breakdown (new structure from 2025)
.dataflow <- function(id, year) {
  n <- sub("^B", "", id)
  if (year >= 2025) paste0("ESTAT:COMEXT_TEC2B", n, "_A(1.0)") else paste0("ESTAT:COMEXT_TECB", n, "_A(3.0)")
}

# All rows of breakdown `id`: cross product of the Matrix codes of every dimension (fixed
# concepts take their single value), indicator-dependent populations of B11 applied.
# Factor columns, sorted by the DSD dimensions, each in the order of its code sheet.
.row_grid <- function(setup, id) {
  lay <- setup$layout[setup$layout$breakdown == id, ]
  vals <- lapply(stats::setNames(setup$dimensions, setup$dimensions), function(d) {
    fx <- lay$fixed[lay$concept == d]
    if (d == "TABLE_IDENTIFIER") id
    else if (d %in% names(setup$fixed)) setup$fixed[[d]]
    else if (length(fx) == 1 && !is.na(fx)) fx
    else .matrix_codes(setup$codes, d, id)
  })
  vals <- Map(function(v, d) .code_factor(v, d, setup), vals, names(vals))
  grid <- do.call(tidyr::expand_grid, vals)
  if (id == "B11") {
    tp <- as.character(grid$TRADE_POPULATION); ind <- as.character(grid$INDICATOR)
    grid <- grid[!(ind %in% names(.b11_populations) & !mapply(function(t, i) t %in% .b11_populations[[i]], tp, ind)), ]
  }
  grid[do.call(order, unname(as.list(grid[setup$dimensions]))), ]
}
