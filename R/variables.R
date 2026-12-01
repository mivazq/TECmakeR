# Helpers that turn raw enterprise information into the Eurostat codes ---------
# All helpers take plain numeric input (never factors/strings) and return a
# character vector of final Eurostat codes. NA / unusable input -> "_U"; the
# missing values set to "_U" are reported with a warning stating their number.

# Set the NA of a character vector to "_U", warning with the count
.na_to_u <- function(x, what) {
  n <- sum(is.na(x))
  if (n > 0) {
    warning(sprintf("%s: %d missing value(s) set to '_U'.", what, n), call. = FALSE)
    x[is.na(x)] <- "_U"
  }
  x
}

.classify <- function(x, breaks, labels, what, closed_right = FALSE) {
  if (!is.numeric(x)) stop("Input must be numeric, got ", class(x)[1], call. = FALSE)
  out <- as.character(cut(x, breaks = breaks, labels = labels, right = closed_right))
  out[is.na(out) & !is.na(x)] <- "_U"                 # out of range: unknown
  .na_to_u(out, what)                                  # NA input: unknown, reported
}

#' NUMBER_EMPL class from the raw number of employees
#'
#' NA and 0 employees give `_U` (NA with a warning stating their number). Classes: ELT10 (<10), E10T49, E50T249, EGE250.
#' @param employees numeric vector.
#' @export
number_empl_from_employees <- function(employees) {
  .classify(employees, c(1, 10, 50, 250, Inf), c("ELT10", "E10T49", "E50T249", "EGE250"), "NUMBER_EMPL")
}

#' NUMBER_PARTNERS class from the number of distinct partner countries
#' @param n_partners numeric vector (distinct partner countries per enterprise and flow).
#' @export
number_partners_from_count <- function(n_partners) {
  .classify(n_partners, c(1, 2, 3, 6, 10, 15, 20, Inf),
            c("P1", "P2", "P3T5", "P6T9", "P10T14", "P15T19", "PGE20"), "NUMBER_PARTNERS")
}

#' EXPORTS_INTENSITY class from exports and turnover
#'
#' Share = exports / turnover * 100, capped at 100. Enterprises without exports
#' get PC0 (also when turnover is unknown is not the case: unknown turnover with
#' exports > 0 gives `_U`).
#' @param exports,turnover numeric vectors (same unit); `turnover` NA if unknown.
#' @export
exports_intensity_from_values <- function(exports, turnover) {
  if (!is.numeric(exports) || !is.numeric(turnover))
    stop("`exports` and `turnover` must be numeric.", call. = FALSE)
  share <- exports / turnover * 100
  share <- replace_when(share,
    exports == 0 ~ 0,
    exports > 0 & is.na(turnover) ~ NA_real_,
    exports > turnover ~ 100)
  out <- as.character(cut(share, c(-Inf, 0, 25, 50, 75, Inf),
                          labels = c("PC0", "PC0T24", "PC25T49", "PC50T74", "PC_GE75"),
                          right = FALSE))
  out[!is.na(share) & share == 0] <- "PC0"
  out[!is.na(share) & share > 0 & share < 25] <- "PC0T24"
  out[!is.na(share) & share >= 75] <- "PC_GE75"
  .na_to_u(out, "EXPORTS_INTENSITY")
}

#' TYPE_TRADER from the flows an enterprise has
#' @param entid enterprise id vector (one element per row of trade data).
#' @param flow "M"/"X" vector of the same length.
#' @return character vector: "TWT" if the enterprise both imports and exports,
#'   otherwise "OWT".
#' @export
type_trader_from_flows <- function(entid, flow) {
  both <- intersect(entid[flow == "X"], entid[flow == "M"])
  ifelse(entid %in% both, "TWT", "OWT")
}

#' TRADE_POPULATION and is_BRM
#'
#' @param type_control,turnover,number_empl,activity character vectors of final codes.
#' @param is_pi,is_nrt logical: private individual / non-resident trader.
#' @param is_unknown logical: trade without a trader id (cannot be matched to anyone);
#'   reported as `_U` (unknown trade). Takes priority over all other populations.
#' @return data frame with TRADE_POPULATION ("PI","NRT","NCL","BR","_U") and is_BRM
#'   (TRUE where at least one register variable is `_U` for a register-matched
#'   or unclassified trader). `NCL` is kept as such (no override to BR).
#' @export
trade_population <- function(type_control, turnover, number_empl, activity, is_pi, is_nrt,
                             is_unknown = rep(FALSE, length(activity))) {
  all_u <- type_control == "_U" & turnover == "_U" & number_empl == "_U" & activity == "_U"
  any_u <- type_control == "_U" | turnover == "_U" | number_empl == "_U" | activity == "_U"
  tp <- dplyr::case_when(is_unknown ~ "_U", is_pi ~ "PI", is_nrt ~ "NRT", all_u ~ "NCL", TRUE ~ "BR")
  data.frame(TRADE_POPULATION = tp, is_BRM = any_u & tp %in% c("NCL", "BR"),
             stringsAsFactors = FALSE)
}
