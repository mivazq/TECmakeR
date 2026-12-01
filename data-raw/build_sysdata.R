# Run from the package root: Rscript data-raw/build_sysdata.R
nace_structure <- read.csv2("data-raw/nace_structure.csv", colClasses = "character")
nace_structure$group[is.na(nace_structure$group)] <- ""
cpa_structure <- read.csv2("data-raw/cpa_structure.csv", colClasses = "character")
reporting_countries <- read.csv2("data-raw/reporting_countries.csv", colClasses = "character")
reporting_countries$euro_from <- as.integer(reporting_countries$euro_from)
save(nace_structure, cpa_structure, reporting_countries, file = "R/sysdata.rda", compress = "xz")
