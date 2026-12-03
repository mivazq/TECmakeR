# Run from the package root: Rscript data-raw/build_sysdata.R
# The csv files are UTF-8 (counterpart_areas.csv with a BOM so that Excel shows it correctly).
# They are read as UTF-8 whatever the encoding of the R session (on Windows it is not UTF-8).
read_csv_utf8 <- function(file, ...) {
  lines <- readLines(file, encoding = "UTF-8", warn = FALSE)
  lines[1] <- sub("^\xef\xbb\xbf", "", lines[1], useBytes = TRUE)
  utils::read.csv2(text = lines, colClasses = "character", encoding = "UTF-8", ...)
}
nace_structure <- read_csv_utf8("data-raw/nace_structure.csv")
nace_structure$group[is.na(nace_structure$group)] <- ""
cpa_structure <- read_csv_utf8("data-raw/cpa_structure.csv")
counterpart_areas <- read_csv_utf8("data-raw/counterpart_areas.csv", na.strings = "")
reporting_countries <- read_csv_utf8("data-raw/reporting_countries.csv")
reporting_countries$euro_from <- as.integer(reporting_countries$euro_from)
save(nace_structure, cpa_structure, counterpart_areas, reporting_countries, file = "R/sysdata.rda", compress = "xz")
