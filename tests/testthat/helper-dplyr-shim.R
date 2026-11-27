# TEST-ONLY: the development sandbox had dplyr 1.1.4 (no CRAN access), which lacks
# replace_when(). This shim (never shipped in R/) lets tests run there; it is
# skipped automatically when dplyr >= 1.2.0 is installed.
if (!"replace_when" %in% getNamespaceExports("dplyr")) {
  assign("replace_when", function(.x, ...) dplyr::case_when(..., .default = .x),
         envir = asNamespace("dplyr"), inherits = FALSE)
  ns <- asNamespace("dplyr"); unlockBinding("replace_when", ns)
}
