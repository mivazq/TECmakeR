# 2. HELPERS -------------------------------------------------------------------

OPS <- "<=|>=|<>|!=|=|<|>"

# One result row. Every check returns one of these.
.res <- function(status, message = "", group = NA, actual = NA, expected = NA) {
  data.frame(
    STATUS = status, GROUP = as.character(group), ACTUAL = as.character(actual),
    EXPECTED = as.character(expected), MESSAGE = message, stringsAsFactors = FALSE
  )
}

# PASS / FAIL row from a logical.
.verdict <- function(ok, actual, expected, ...) {
  ok <- isTRUE(ok)
  .res(if (ok) "PASS" else "FAIL", if (ok) "Rule satisfied" else "Rule failed",
      actual = actual, expected = expected, ...)
}

# Abort the current check with a status other than PASS / FAIL.
# Caught in .run_rule() and .by_group(), where it becomes a result row.
.fail <- function(status, ...) {
  stop(structure(
    class = c("rule_status", "error", "condition"),
    list(message = paste0(...), status = status, call = NULL)
  ))
}

.compare <- function(x, op, y, tol = 1e-8) {
  switch(op,
         "=" = abs(x - y) <= tol,
         "<>" = , "!=" = abs(x - y) > tol,
         "<" = x < y, "<=" = x <= y, ">" = x > y, ">=" = x >= y,
         stop("Unsupported comparison operator: ", op)
  )
}

# "A, B; 'C'" -> c("A", "B", "C"). Tuples such as "(M,OWT)" stay together.
.split_list <- function(x) {
  x <- strsplit(x, "[,;](?![^()]*\\))", perl = TRUE)[[1]]
  gsub("^['\"]|['\"]$", "", trimws(x))
}

.rx <- function(pattern, x) {
  regmatches(x, regexec(pattern, x, ignore.case = TRUE, perl = TRUE))[[1]]
}


# 3. READ THE DIMENSION MASK AND THE RULES -------------------------------------

# Logical matrix: breakdowns (B1..B11, column B) x variables (E:P, names in row 1).
# TRUE where the variable has several dimensions in the breakdown (# or %).
.read_dimension_mask <- function(file) {
  m <- as.matrix(readxl::read_excel(
    file, sheet = "Matrix", range = "A1:Y12",
    col_names = FALSE, .name_repair = "minimal"
  ))
  matrix(
    trimws(m[2:12, 5:16]) %in% c("#", "%"), nrow = 11,
    dimnames = list(trimws(m[2:12, 2]), trimws(m[1, 5:16]))
  )
}

# The header row is the row that holds "RULE_ID" (the updated file has a footnote line
# above it), and columns are found by their header names, so the layout of the sheet does
# not matter (the first version of Eurostat's file has blank columns in between, the
# updated one does not). Header names are compared without blanks ("VALIDITY END" or "VALIDITYEND").
#
# Asterisks at the end of the RULE_ID:
#   *   Member States only            **  EFTA&CC only
#   *** Member States everywhere, EFTA&CC only in B3 and B4
.read_validation_rules <- function(file, year, reporting_group) {
  if (!reporting_group %in% c("EFTA&CC", "MS"))
    stop("`reporting_group` must be 'EFTA&CC' or 'MS'.", call. = FALSE)
  raw <- readxl::read_excel(file, sheet = "Sheet1", col_names = FALSE,
                            col_types = "text", .name_repair = "minimal")
  header_row <- which(apply(raw, 1, function(r) any(trimws(r) %in% "RULE_ID")))[1]
  if (is.na(header_row)) stop("No header row (with RULE_ID) found in ", file, call. = FALSE)
  header <- toupper(gsub("\\s+", "", unlist(raw[header_row, ], use.names = FALSE)))
  keep <- !is.na(header) & header != ""
  raw <- raw[-seq_len(header_row), keep]
  names(raw) <- sub("^CONCEPT.*$", "CONCEPT", header[keep])
  chr <- function(name) trimws(as.character(raw[[name]]))
  num <- function(name) suppressWarnings(as.numeric(raw[[name]]))
  blank <- function(x) is.na(x) | x == ""
  for (needed in c("CONCEPT", "RULE_ID", "RULE", "VALIDITYSTART", "VALIDITYEND",
                   "ERRORSEVERITY", "ERRORTYPE", paste0("B", 1:11))) {
    if (!needed %in% names(raw)) stop("Column not found in the rules file: ", needed, call. = FALSE)
  }

  rules <- data.frame(
    concept_id = chr("CONCEPT"), rule_id = chr("RULE_ID"),
    expression = gsub("\\s+", " ", chr("RULE")),
    year_start = num("VALIDITYSTART"), year_end = num("VALIDITYEND"),
    severity = toupper(chr("ERRORSEVERITY")), error_type = toupper(chr("ERRORTYPE")),
    stringsAsFactors = FALSE
  )

  applicable <- as.matrix(raw[, paste0("B", 1:11)])
  rules$applicable <- lapply(seq_len(nrow(raw)), function(i) {
    paste0("B", 1:11)[!blank(trimws(applicable[i, ]))]
  })

  # Only rows whose validity period (inclusive, open-ended if missing) contains the year are kept.
  stars <- nchar(gsub("[^*]", "", rules$rule_id))
  rules <- rules[
    !blank(rules$rule_id) &
      !(reporting_group == "EFTA&CC" & stars == 1) & !(reporting_group == "MS" & stars == 2) &
      (is.na(rules$year_start) | rules$year_start <= year) &
      (is.na(rules$year_end) | rules$year_end >= year), ,
    drop = FALSE
  ]
  if (reporting_group == "EFTA&CC") {
    three <- nchar(gsub("[^*]", "", rules$rule_id)) == 3
    rules$applicable[three] <- lapply(rules$applicable[three], intersect, c("B3", "B4"))
  }
  rules
}


# 4. WHERE CONDITIONS ----------------------------------------------------------

.split_where <- function(expression) {
  # No word boundary required before WHERE: readxl drops the blank in "<>1 WHERE"
  # of one rich-text cell.
  pos <- regexpr("(?<![A-Z_])WHERE\\b", expression, ignore.case = TRUE, perl = TRUE)
  if (pos == -1) return(list(expr = trimws(expression), where = character()))

  where <- trimws(substring(expression, pos + attr(pos, "match.length")))
  # WHERE (A AND B): drop the parentheses that wrap the whole condition
  if (startsWith(where, "(")) {
    depth <- cumsum((strsplit(where, "")[[1]] == "(") - (strsplit(where, "")[[1]] == ")"))
    if (depth[nchar(where)] == 0 && all(depth[-nchar(where)] > 0)) {
      where <- trimws(substr(where, 2, nchar(where) - 1))
    }
  }
  # In this rule set, "NCL and BRM" is a list, not a logical AND.
  where <- gsub("NCL\\s+AND\\s+BRM", "NCL, BRM", where, ignore.case = TRUE)

  list(
    expr  = trimws(substr(expression, 1, pos - 1)),
    where = trimws(strsplit(where, "(?i)\\s+AND\\s+", perl = TRUE)[[1]])
  )
}

# Row filter such as INDICATOR=ENT, FLOW IN (M, X), OBS_VALUE=0 or
# REF_AREA=COUNTERPART_AREA. Parentheses carry no meaning here and are dropped.
.apply_condition <- function(df, condition) {
  m <- .rx(paste0("^(\\w+)\\s*(NOT IN|IN|", OPS, ")\\s*(.+)$"), gsub("[()]", "", condition))
  if (!length(m)) stop("Cannot parse WHERE condition: ", condition)

  x <- df[[m[2]]]
  op <- switch(toupper(m[3]), "IN" = "=", "NOT IN" = "<>", m[3])
  values <- .split_list(m[4])
  x_num <- suppressWarnings(as.numeric(as.character(x)))
  value_num <- suppressWarnings(as.numeric(values))

  keep <- if (length(values) == 1 && !is.na(value_num) && !all(is.na(x_num))) {
    .compare(x_num, op, value_num)
  } else {
    if (!op %in% c("=", "<>", "!=")) stop("Unsupported WHERE operator for text: ", op)
    hit <- if (length(values) == 1 && values %in% names(df)) {
      as.character(x) == as.character(df[[values]])          # column = column
    } else {
      as.character(x) %in% values
    }
    hit == (op == "=")
  }

  df[!is.na(keep) & keep, , drop = FALSE]
}


# 5. GROUPS AND OBSERVATION LOOKUP ---------------------------------------------

# The column(s) a rule is about. A concept such as FLOW_TYPE_TRADER refers to
# two columns (FLOW, TYPE_TRADER), addressed in rules by tuples like (M,OWT).
.concept_columns <- function(concept, columns) {
  if (concept %in% columns) return(concept)
  hit <- which(outer(columns, columns, paste, sep = "_") == concept, arr.ind = TRUE)
  if (!nrow(hit)) .fail("UNSUPPORTED", "Concept is not a column of the dataset: ", concept)
  columns[hit[1, ]]
}

# One data.frame per combination of the grouping dimensions.
.split_groups <- function(df, dims) {
  if (!length(dims)) return(list(df))
  key <- do.call(paste, c(lapply(df[dims], as.character), sep = "\r"))
  split(df, factor(key, levels = unique(key)))
}

# Run check(group) on every combination of the grouping dimensions.
.by_group <- function(df, dims, check) {
  if (!nrow(df)) {
    return(.res("MISSING_OBSERVATION", "No observations available after filtering"))
  }

  groups <- .split_groups(df, dims)

  do.call(rbind, lapply(groups, function(g) {
    out <- tryCatch(
      check(g),
      rule_status = function(e) .res(e$status, conditionMessage(e))
    )
    out$GROUP <- if (length(dims)) {
      paste0(dims, "=", vapply(g[dims], function(v) as.character(v[1]), ""),
             collapse = "; ")
    } else {
      "All observations"
    }
    out
  }))
}

# OBS_VALUE of one category (or tuple) within a group.
.lookup <- function(g, term) {
  if (is.null(g$OBS_VALUE)) .fail("UNSUPPORTED", "OBS_VALUE column not found")
  hit <- which(g$.concept == term)

  if (!length(hit)) .fail("MISSING_OBSERVATION", "Missing observation: ", term)
  if (length(hit) > 1) .fail("DUPLICATE_OBSERVATION", "More than one observation: ", term)

  value <- suppressWarnings(as.numeric(as.character(g$OBS_VALUE[hit])))
  if (is.na(value)) .fail("MISSING_VALUE", "OBS_VALUE is missing or non-numeric: ", term)
  value
}


