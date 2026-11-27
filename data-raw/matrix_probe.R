f <- list.files("/mnt/user-data/uploads", pattern="Matrix.*xlsx$", full.names=TRUE)[1]
sheets <- setdiff(readxl::excel_sheets(f), c("Overview","Matrix","TABLE_IDENTIFIER","FREQ","REF_AREA","INDICATOR","OBS_STATUS","CONF_STATUS","DECIMALS","UNIT_MULT","UNIT_MEASURE"))
read_codes <- function(sheet) {
  m <- as.data.frame(readxl::read_excel(f, sheet = sheet, col_names = FALSE, col_types = "text", .name_repair = "minimal"))
  hdr <- as.character(unlist(m[1, ]))
  bcols <- which(grepl("^B[0-9]+$", trimws(hdr)))
  body <- m[-1, , drop = FALSE]
  out <- data.frame(code = trimws(gsub(" ", " ", body[[1]])), stringsAsFactors = FALSE)
  for (i in bcols) out[[trimws(hdr[i])]] <- !is.na(body[[i]]) & trimws(body[[i]]) != ""
  out[!is.na(out$code) & out$code != "", ]
}
codes <- setNames(lapply(sheets, read_codes), sheets)
str(lapply(codes, function(x) c(n = nrow(x), cols = ncol(x))))
a <- codes$ACTIVITY
cat("B1:", sum(a$B1), " B2:", sum(a$B2), " B3:", sum(a$B3), "\n")
print(a$code[a$B3]); print(a$code[a$B2 & !grepl("^[A-Z][0-9]", a$code)])
saveRDS(codes, "codes_2025.rds")
