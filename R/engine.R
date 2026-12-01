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


# 6. RULE TYPES ----------------------------------------------------------------

# A = B + C, A >= MAX(B; C), A >= 0, M = X = _T, (M,OWT) + (X,OWT) = (_T,_T)
# Each side is a sum or a MAX of categories, tuples or numbers.
# Returns a function(group) giving list(ok, actual, expected).
.comparison <- function(expr) {
  expr <- gsub("=>", ">=", expr, fixed = TRUE)
  ops <- regmatches(expr, gregexpr(OPS, expr))[[1]]
  sides <- trimws(strsplit(expr, OPS)[[1]])
  if (!length(ops) || length(sides) != length(ops) + 1 || any(sides == "")) {
    .fail("UNSUPPORTED", "Cannot parse expression: ", expr)
  }

  sides <- lapply(sides, function(side) {
    mx <- .rx("^MAX\\s*\\((.*)\\)$", side)
    terms <- if (length(mx)) .split_list(mx[2]) else strsplit(side, "+", fixed = TRUE)[[1]]
    list(fun = if (length(mx)) max else sum, terms = gsub("\\s", "", terms))
  })

  function(g) {
    value <- vapply(sides, function(side) {
      side$fun(vapply(side$terms, function(term) {
        if (grepl("^-?[0-9.]+$", term)) as.numeric(term) else .lookup(g, term)
      }, numeric(1)))
    }, numeric(1))
    n <- length(value)
    list(
      ok = all(mapply(.compare, value[-n], ops, value[-1])),
      actual = value[1], expected = paste(ops, value[-1], collapse = " ")
    )
  }
}

# COUNT FLAG = C OR D (A, B, C) <> 1  ->  categories, operator, numbers
# (also the notation COUNT FLAG=(C OR D) IN (A, B, C) <> 1)
.parse_conf <- function(expr) {
  m <- .rx(paste0(
    "^COUNT\\s+FLAG\\s*=?\\s*(?:\\(\\s*C\\s+OR\\s+D\\s*\\)|C\\s+OR\\s+D)\\s*(?:IN\\s*)?\\((.*)\\)\\s*(", OPS,
    ")\\s*(?:OR\\s*\\()?([0-9, ]+)\\)?$"
  ), expr)
  if (!length(m)) .fail("UNSUPPORTED", "Cannot parse CONF expression: ", expr)
  list(categories = gsub("\\s", "", .split_list(m[2])), op = m[3],
       numbers = as.numeric(.split_list(m[4])))
}

# Parse a rule once and return a function(group) that checks one group.
.compile_rule <- function(expr, concept) {

  # COUNT FLAG = C OR D (A, B, C) <> 1      (also: <> OR(1,2))
  if (grepl("^COUNT\\s+FLAG", expr, ignore.case = TRUE)) {
    conf <- .parse_conf(expr)
    categories <- conf$categories; op <- conf$op; numbers <- conf$numbers
    all_or_any <- if (op %in% c("<>", "!=")) all else any

    return(function(g) {
      if (is.null(g$CONF_STATUS)) .fail("UNSUPPORTED", "CONF_STATUS column not found")
      if (length(missing <- setdiff(categories, g$.concept))) {
        .fail("MISSING_OBSERVATION", "Missing confidentiality categories: ", toString(missing))
      }
      flags <- toupper(as.character(g$CONF_STATUS[g$.concept %in% categories]))
      count <- sum(flags %in% c("C", "D"))
      .verdict(all_or_any(.compare(count, op, numbers)), count, paste(op, toString(numbers)))
    })
  }

  # NOT EXIST(category)
  if (length(m <- .rx("^NOT\\s+EXIST\\s*\\((.*)\\)$", expr))) {
    category <- gsub("\\s", "", m[2])
    return(function(g) {
      exists <- category %in% g$.concept
      .res(if (exists) "FAIL" else "PASS",
          if (exists) "Forbidden category exists" else "Category does not exist",
          actual = if (exists) "Exists" else "Does not exist",
          expected = paste("NOT EXIST", category))
    })
  }

  # IF A > 0 THEN B > 0
  if (length(m <- .rx("^IF\\s+(.+?)\\s+THEN\\s+(.+)$", expr))) {
    condition <- .comparison(m[2])
    consequence <- .comparison(m[3])
    return(function(g) {
      # A category that was not delivered (e.g. the voluntary TRDR for PI) cannot be > 0:
      # the IF part is then false. The THEN part still reports a missing category.
      applies <- tryCatch(isTRUE(condition(g)$ok), rule_status = function(e) {
        if (identical(e$status, "MISSING_OBSERVATION")) FALSE else stop(e)
      })
      if (!applies) return(.res("PASS", "IF condition is false or its category was not delivered"))
      r <- consequence(g)
      .verdict(r$ok, r$actual, r$expected)
    })
  }

  # CONF_STATUS <> C (checked on all filtered rows, not per group)
  if (concept == "CONF_STATUS" &&
      length(m <- .rx("^CONF_STATUS\\s*(<>|!=|=)\\s*(\\w+)$", expr))) {
    return(structure(ungrouped = TRUE, function(g) {
      ok <- (as.character(g$CONF_STATUS) == m[3]) == (m[2] == "=")
      .verdict(!any(!ok, na.rm = TRUE), toString(unique(g$CONF_STATUS)), paste(m[2], m[3]))
    }))
  }

  # Everything else is a comparison.
  check <- .comparison(expr)
  function(g) {
    r <- check(g)
    .verdict(r$ok, r$actual, r$expected)
  }
}

# CT: record counts and EDAMIS metadata, checked on the whole dataset.
.check_ct <- function(expr, df, datasets, metadata) {

  # COUNT(*) FROM B1 <= 2760      (also: = OR(39,42), <> OR(1,2))
  m <- .rx(paste0(
    "^COUNT\\s*\\(\\s*\\*\\s*\\)\\s*FROM\\s*(B\\d+)\\s*(", OPS, ")\\s*(?:OR\\s*\\()?([0-9, ]+)\\)?$"
  ), expr)
  if (length(m)) {
    source <- toupper(m[2])
    if (is.null(datasets[[source]])) .fail("MISSING_DATASET", "Dataset not supplied: ", source)
    n <- nrow(datasets[[source]])
    limits <- as.numeric(.split_list(m[4]))
    all_or_any <- if (m[3] %in% c("<>", "!=")) all else any
    return(.verdict(all_or_any(.compare(n, m[3], limits)), n, paste(m[3], toString(limits)), group = source))
  }

  # TIME_PERIOD = reference year, REF_AREA = sending country
  fields <- c(TIME_PERIOD = "reference_year", REF_AREA = "sending_country")
  field <- names(fields)[startsWith(toupper(expr), names(fields))]
  if (length(field)) {
    expected <- metadata[[fields[[field]]]]
    if (is.null(expected)) {
      .fail("MISSING_METADATA", "metadata$", fields[[field]], " was not supplied")
    }
    # REF_AREA ... WHERE (REF_AREA <> 'GR' AND REF_AREA <> 'XS'): the rule does not
    # apply to the countries listed
    where <- sub("^.*?\\bWHERE\\b", "", expr, perl = TRUE, ignore.case = TRUE)
    if (where != expr) {
      for (condition in strsplit(gsub("[()'\"]", "", where), "(?i)\\s+AND\\s+", perl = TRUE)[[1]]) {
        m <- .rx(paste0("^\\s*", field, "\\s*(<>|=)\\s*(\\w+)\\s*$"), condition)
        if (!length(m)) .fail("UNSUPPORTED", "Unsupported WHERE condition: ", trimws(condition))
        if (!.compare(as.numeric(as.character(expected) == m[3]), "=", as.numeric(m[2] == "="))) {
          return(.res("PASS", paste0("Rule does not apply to ", field, " ", expected),
                     group = field))
        }
      }
    }
    actual <- unique(as.character(df[[field]]))
    return(.verdict(all(actual == as.character(expected)), toString(actual), expected,
                   group = field))
  }

  # Checks on the records: UNIT_MEASURE=PN, LEFT(UNIT_MEASURE,2)=REF_AREA, CONF_STATUS <> C,
  # each with optional WHERE conditions on columns, e.g.
  #   UNIT_MEASURE=EUR WHERE (INDICATOR=STAT_VAL AND REF_AREA IN (AT, BE, DE))
  # Every record the WHERE conditions select must satisfy the comparison.
  parts <- .split_where(expr)
  m <- .rx(paste0("^(?:LEFT\\s*\\(\\s*(\\w+)\\s*,\\s*(\\d+)\\s*\\)|(\\w+))\\s*(=|<>|!=)\\s*(\\w+)$"),
          parts$expr)
  if (length(m)) {
    column <- if (nzchar(m[2])) m[2] else m[4]
    n_char <- if (nzchar(m[3])) as.integer(m[3]) else NA_integer_
    op <- m[5]; target <- m[6]
    where_columns <- sub("^\\W*(\\w+).*$", "\\1", parts$where)
    needed <- unique(c(column, where_columns, if (target %in% names(df)) target))
    if (length(absent <- setdiff(needed, names(df)))) {
      .fail("UNSUPPORTED", "Column not found in the dataset: ", toString(absent))
    }
    selected <- df
    for (condition in parts$where) selected <- .apply_condition(selected, condition)
    if (!nrow(selected)) return(.res("PASS", "No records match the WHERE condition"))

    actual <- as.character(selected[[column]])
    if (!is.na(n_char)) actual <- substr(actual, 1, n_char)
    wanted <- if (target %in% names(df)) as.character(selected[[target]]) else target
    equal <- !is.na(actual) & actual == wanted
    ok <- if (op == "=") equal else !equal & !is.na(actual)
    shown <- if (all(ok)) unique(actual) else unique(actual[!ok])
    return(.verdict(all(ok), toString(utils::head(shown, 10)),
                   paste0(op, " ", if (target %in% names(df)) paste0("[", target, "]") else target)))
  }

  .fail("UNSUPPORTED", "Unsupported CT expression: ", expr)
}


# 7. RULE VALIDATION -----------------------------------------------------------

# The rows a rule looks at: adds .row and .concept (the category the rule refers
# to: the concept column, or a tuple "(FLOW,TYPE_TRADER)" for two-column concepts)
# and applies the WHERE conditions that filter on a column. The other conditions
# compare observations (e.g. WHERE A5=MX) and decide per group whether the rule applies.
.prepare_rule <- function(rule, df, parts) {
  columns <- .concept_columns(rule$concept_id, names(df))
  df$.row <- seq_len(nrow(df))
  df$.concept <- if (length(columns) == 1) as.character(df[[columns]]) else {
    paste0("(", do.call(paste, c(df[columns], sep = ",")), ")")
  }

  where_column <- sub("^\\W*(\\w+).*$", "\\1", parts$where)
  on_column <- where_column %in% names(df)
  for (condition in parts$where[on_column]) df <- .apply_condition(df, condition)

  # Every column a WHERE condition filters on is a grouping dimension of its own (except the
  # rule's own concept column(s) and OBS_VALUE). Needed for INDICATOR IN (ENT,TRDR): otherwise
  # the rows of the different values land in the same group and their observations collide
  # (DUPLICATE_OBSERVATION). Rules are then checked once per value; a value that was not
  # delivered (TRDR in B7) has no group. With a single value (INDICATOR=ENT) the column is
  # constant after filtering, so the groups are the same.
  split_by <- setdiff(unique(where_column[on_column]), c(columns, "OBS_VALUE"))

  list(
    df = df, columns = columns, split_by = split_by,
    applies = lapply(parts$where[!on_column], .comparison),
    on_value = any(where_column[on_column] == "OBS_VALUE")
  )
}

# Group by every multi-dimensional variable of the breakdown
# except the one(s) the rule is about.
.rule_dims <- function(mask, breakdown, columns, df) {
  intersect(setdiff(colnames(mask)[mask[breakdown, ]], columns), names(df))
}

.run_rule <- function(rule, breakdown, datasets, mask, metadata) {
  tryCatch({
    df <- datasets[[breakdown]]
    if (is.null(df)) .fail("MISSING_DATASET", "Dataset not supplied: ", breakdown)
    if (identical(rule$error_type, "CT")) {
      return(.check_ct(rule$expression, df, datasets, metadata))
    }

    parts <- .split_where(rule$expression)
    check <- .compile_rule(parts$expr, rule$concept_id)
    p <- .prepare_rule(rule, df, parts)

    # A condition on the observation value (e.g. OBS_VALUE=0) may legitimately
    # select nothing: then there is nothing to check, which is not a missing observation.
    if (!nrow(p$df) && p$on_value) {
      return(.res("PASS", "No observations match the WHERE condition on OBS_VALUE"))
    }

    dims <- if (isTRUE(attr(check, "ungrouped"))) character() else {
      union(.rule_dims(mask, breakdown, p$columns, p$df), p$split_by)
    }

    .by_group(p$df, dims, function(g) {
      for (condition in p$applies) {
        if (!isTRUE(condition(g)$ok)) return(.res("PASS", "WHERE condition not met"))
      }
      check(g)
    })
  },
  rule_status = function(e) .res(e$status, conditionMessage(e)),
  error       = function(e) .res("ENGINE_ERROR", conditionMessage(e)))
}

.run_validation <- function(datasets, rules, mask, metadata = list()) {
  out <- list()

  for (i in seq_len(nrow(rules))) {
    rule <- rules[i, ]
    for (breakdown in intersect(rule$applicable[[1]], rownames(mask))) {
      out[[length(out) + 1]] <- data.frame(
        RULE_ID = rule$rule_id, CONCEPT_ID = rule$concept_id,
        BREAKDOWN = breakdown, ERROR_TYPE = rule$error_type,
        SEVERITY = rule$severity, RULE = rule$expression,
        .run_rule(rule, breakdown, datasets, mask, metadata),
        row.names = NULL, stringsAsFactors = FALSE
      )
    }
  }

  results <- if (length(out)) do.call(rbind, out) else data.frame()
  list(
    results = results,
    summary = as.data.frame(table(STATUS = results$STATUS), stringsAsFactors = FALSE)
  )
}

# 8. SECONDARY CONFIDENTIALITY (manual, section 7.3.3) --------------------------
#
# Input : the datasets with their primary confidentiality flags (C) in CONF_STATUS.
# Output: the same datasets with the secondary flags added, and a log of every flag.
#
# A CONF rule (COUNT FLAG = C OR D (...) <> 1) is broken when its cells hold exactly
# one confidential flag. Flags only ever change from "free" to SECONDARY_FLAG.
# Guideline 1: datasets are processed in `order`.
# Guideline 2: of the free cells of a broken rule, those that break no other rule come first.
# Guideline 3: then the cell with the lowest priority number (`priority`).
# Guideline 4: aggregates have the highest numbers, so they come last.
# Guideline 5: after every dataset, flags are copied to identical cells of the other datasets.
# Works like EASYVAL, one dataset at a time (Guideline 1): the dataset that comes first in
# `order` and still has a broken rule is corrected in rounds until all its
# rules are met, then its flags are copied to the other datasets (Guideline 5), and again
# the first dataset with a broken rule is taken. If a copied flag breaks a rule of a dataset
# that was already settled, that dataset is processed again before any later one.
# A round is one EASYVAL run (producing the next "_Ver"): it treats the rules that are
# broken at its start (EASYVAL's CONF_ISSUE list), one by one; counts are updated after
# every flag, so a rule already solved by an earlier flag of the same round is skipped.
# A flag can break another rule: that rule is only seen in the next round.
# Flags are only ever added, so this ends; max_runs is a safety limit.

# Only CONF failures may remain; anything else must be solved first.
.check_only_conf_failures <- function(results) {
  bad <- results[results$STATUS != "PASS" &
                   !(results$STATUS == "FAIL" & results$ERROR_TYPE %in% "CONF"), ]
  if (nrow(bad)) {
    bad$ERROR_TYPE[is.na(bad$ERROR_TYPE)] <- "(blank)"
    print(aggregate(n ~ STATUS + ERROR_TYPE + RULE_ID + BREAKDOWN, cbind(bad, n = 1), sum),
          row.names = FALSE)
    stop(nrow(bad), " results are not a CONF failure (see above): solve them before the ",
         "secondary confidentiality step.", call. = FALSE)
  }
  invisible(TRUE)
}


# Priority number of each code of one dimension, from `priority` (see .build_priority()).
# Stops if the dimension has no table or a code is missing from it.
.priority_of <- function(column, codes, priority) {
  codes <- as.character(codes)
  tab <- priority[[column]]
  if (is.null(tab)) stop("`priority` has no table for ", column, call. = FALSE)

  key <- if (column == "ACTIVITY") sub("^[A-Z]{1,2}([0-9]+)$", "\\1", codes) else codes
  lookup <- rep(as.integer(names(tab)), lengths(tab))
  names(lookup) <- unlist(tab)
  lookup <- tapply(lookup, names(lookup), max)             # a code listed twice: the later tier
  tier <- as.integer(lookup[key])
  if (anyNA(tier)) {
    stop("No priority in `priority$", column, "` for: ",
         toString(unique(codes[is.na(tier)])), call. = FALSE)
  }
  tier
}

# The CONF rules as constraints: for every group a rule applies to, the rows of the
# dataset whose flags are counted, their priority numbers, and the allowed counts.
.conf_constraints <- function(rule, breakdown, df, mask, priority) {
  parts <- .split_where(rule$expression)
  conf <- .parse_conf(parts$expr)
  p <- .prepare_rule(rule, df, parts)
  dims <- union(.rule_dims(mask, breakdown, p$columns, p$df), p$split_by)
  usable <- function(g) {
    all(conf$categories %in% g$.concept) &&
      all(vapply(p$applies, function(a) {
        isTRUE(tryCatch(a(g)$ok, rule_status = function(e) FALSE))
      }, logical(1)))
  }

  out <- list()
  for (g in .split_groups(p$df, dims)) {
    if (!usable(g)) next
    hit <- g$.concept %in% conf$categories
    out[[length(out) + 1]] <- list(
      rule = rule$rule_id,
      group = if (length(dims)) paste0(dims, "=", vapply(g[dims], function(v) as.character(v[1]), ""), collapse = "; ") else "All observations",
      rows = g$.row[hit],
      tier = Reduce(`+`, lapply(p$columns, function(cl) .priority_of(cl, g[[cl]][hit], priority))),
      op = conf$op, numbers = conf$numbers
    )
  }
  out
}

# Is a count of confidential flags allowed by the constraint?
.count_ok <- function(cn, n) {
  r <- .compare(n, cn$op, cn$numbers)
  if (cn$op %in% c("<>", "!=")) all(r) else any(r)
}

# overlap: table of records shared by datasets (read_overlap_table). With it, a flag is
# only propagated between the datasets that the table links; without it, between all
# cells with identical dimensions.
# cleanup: at the end remove the flags that the process added and that no rule needs any
# more (a flag set for one rule can make an earlier one of the same run unnecessary).
# Flags that were in the input are never removed, nor are "C" flags.
.fix_secondary_confidentiality <- function(datasets, rules, mask, priority, flag = "D",
                                          order = .dataset_order(), max_rounds = 20, max_runs = 500,
                                          overlap = NULL, cleanup = TRUE) {
  dims <- colnames(mask)
  order <- intersect(order, names(datasets))
  conf_rules <- rules[grepl("^COUNT\\s+FLAG", rules$expression, ignore.case = TRUE), ]

  # constraints and, per dataset, for every row the constraints it belongs to
  constraints <- lapply(stats::setNames(order, order), function(b) {
    cons <- list()
    for (i in seq_len(nrow(conf_rules))) {
      rule <- conf_rules[i, ]
      if (b %in% rule$applicable[[1]]) {
        cons <- c(cons, .conf_constraints(rule, b, datasets[[b]], mask, priority))
      }
    }
    cons
  })
  members <- lapply(constraints, function(cons) {
    if (!length(cons)) return(list())
    split(rep(seq_along(cons), lengths(lapply(cons, `[[`, "rows"))), unlist(lapply(cons, `[[`, "rows")))
  })

  keys  <- lapply(datasets, function(d) do.call(paste, c(d[dims], sep = "\r")))
  linked <- lapply(names(datasets), function(b) rep(TRUE, nrow(datasets[[b]])))
  names(linked) <- names(datasets)
  if (!is.null(overlap)) {
    table_key <- .cell_key(overlap, dims)
    linked <- lapply(stats::setNames(names(datasets), names(datasets)), function(b) {
      keys[[b]] %in% table_key[overlap[[b]] == "X"]
    })
  }
  flags <- lapply(datasets, function(d) toupper(trimws(as.character(d$CONF_STATUS))))
  flags_input <- flags
  is_conf <- function(f) f %in% c("C", "D")
  log <- list()
  # Where the process is: STEP counts every run of a dataset (1, 2, ...), PROCESSED is the
  # dataset being processed, ROUND is how often that dataset has been run.
  at <- list(STEP = 0L, PROCESSED = NA_character_, ROUND = NA_integer_)
  log_flag <- function(b, rows, action, rule = NA, group = NA, tier = NA, new_problem = NA) {
    log[[length(log) + 1]] <<- data.frame(
      STEP = at$STEP, PROCESSED = at$PROCESSED, ROUND = at$ROUND, BREAKDOWN = b, ROW = rows, ACTION = action, FLAG = flags[[b]][rows],
      RULE_ID = rule, GROUP = group, TIER = tier, CREATES_NEW_ERROR = new_problem,
      CELL = gsub("\r", "; ", keys[[b]][rows]), stringsAsFactors = FALSE
    )
  }

  # Guideline 5: a cell flagged in one dataset is flagged in every dataset that holds it.
  propagate <- function() {
    cells <- data.frame(b = rep(names(flags), lengths(flags)), row = unlist(lapply(flags, seq_along)),
                        key = unlist(keys), flag = unlist(flags), linked = unlist(linked),
                        stringsAsFactors = FALSE)
    cells <- cells[cells$linked, ]
    conf <- cells[is_conf(cells$flag), ]
    conf <- conf[order(conf$flag), ]                       # "C" before "D"
    strongest <- conf$flag[match(cells$key, conf$key)]
    todo <- which(!is_conf(cells$flag) & !is.na(strongest))
    n <- stats::setNames(integer(length(flags)), names(flags))     # flags added per dataset
    for (b in unique(cells$b[todo])) {
      i <- todo[cells$b[todo] == b]
      flags[[b]][cells$row[i]] <<- strongest[i]
      log_flag(b, cells$row[i], "propagated")
      n[[b]] <- length(i)
    }
    n
  }

  # The rules of dataset b that are broken with its current flags.
  broken_rules <- function(b) {
    cons <- constraints[[b]]
    if (!length(cons)) return(cons)
    conf <- is_conf(flags[[b]])
    count <- vapply(cons, function(cn) sum(conf[cn$rows]), numeric(1))
    cons[!mapply(.count_ok, cons, count)]
  }

  # Guidelines 2 to 4 for one dataset, one EASYVAL-like run: every rule that is broken at the
  # start is looked at once. Returns the number of flags added.
  fix_dataset <- function(b) {
    cons <- constraints[[b]]; member <- members[[b]]; fl <- flags[[b]]
    value <- suppressWarnings(as.numeric(datasets[[b]]$OBS_VALUE))
    conf <- is_conf(fl)
    count <- vapply(cons, function(cn) sum(conf[cn$rows]), numeric(1))
    ok <- mapply(.count_ok, cons, count)
    added <- 0

    for (i in which(!ok)) {                                 # broken at the start of the round
      if (ok[i]) next                                       # solved by a flag set in this round
      cn <- cons[[i]]
      # Only cells with a value above zero can be flagged: a zero cell does not exist
      # (missing combinations are filled with 0) and hides nothing.
      free <- cn$rows[!conf[cn$rows] & !is.na(value[cn$rows]) & value[cn$rows] > 0]
      if (!length(free)) next                                  # nothing left to flag

      # Among equal candidates (no new problem, same priority, same number of problems
      # fixed) take the smallest value, to lose as little information as possible
      # (manual 7.3.3).
      score <- t(vapply(free, function(r) {
        w <- member[[as.character(r)]]
        after <- mapply(.count_ok, cons[w], count[w] + 1)
        c(new_problem = any(ok[w] & !after), tier = cn$tier[match(r, cn$rows)],
          fixes = sum(!ok[w] & after), value = value[r])
      }, numeric(4)))
      best <- free[order(score[, "new_problem"], score[, "tier"], -score[, "fixes"],
                         score[, "value"])[1]]

      w <- member[[as.character(best)]]
      conf[best] <- TRUE; fl[best] <- flag
      count[w] <- count[w] + 1
      ok[w] <- mapply(.count_ok, cons[w], count[w])
      flags[[b]][best] <<- flag
      log_flag(b, best, "secondary", cn$rule, cn$group,
               unname(score[match(best, free), "tier"]),
               unname(score[match(best, free), "new_problem"]) == 1)
      added <- added + 1
    }
    added
  }

  # Cleanup: the flags are set one rule at a time, so a flag set for one rule can make an
  # earlier flag of the same run unnecessary. Remove every flag that the process added (never
  # a "C", never a flag that was in the input or comes from one) if all rules stay satisfied
  # in every dataset that holds the cell. The cell with the largest value is tried first, so
  # that the information given back is as large as possible.
  remove_redundant <- function() {
    cells <- data.frame(b = rep(names(flags), lengths(flags)), row = unlist(lapply(flags, seq_along)),
                        key = unlist(keys), linked = unlist(linked), start = unlist(flags_input),
                        flag = unlist(flags), stringsAsFactors = FALSE)
    cells$family <- ifelse(cells$linked, cells$key, paste(cells$b, cells$key, sep = "\n"))
    cells$value <- unlist(lapply(names(flags), function(b) {
      v <- suppressWarnings(as.numeric(datasets[[b]]$OBS_VALUE)); ifelse(is.na(v), 0, v)
    }))
    f <- factor(cells$family)
    ours <- tapply(cells$flag == flag, f, any) & !tapply(is_conf(cells$start), f, any) &
      !tapply(cells$flag == "C", f, any)
    cand <- cells[cells$family %in% levels(f)[ours] & cells$flag == flag, ]
    if (!nrow(cand)) return(0L)
    top <- tapply(cand$value, cand$family, max)
    fam <- names(top)[order(-top, names(top))]                        # largest value first; ties by key
    removed <- 0L
    # One pass is enough: a removal only lowers counts, so a removal that was not possible
    # stays impossible.
    for (fm in fam) {
      mem <- cand[cand$family == fm, ]
      can <- all(vapply(seq_len(nrow(mem)), function(m) {
        b <- mem$b[m]; w <- members[[b]][[as.character(mem$row[m])]]
        all(vapply(w, function(j) {
          cn <- constraints[[b]][[j]]
          .count_ok(cn, sum(is_conf(flags[[b]][cn$rows])) - 1)
        }, logical(1)))
      }, logical(1)))
      if (!can) next
      for (m in seq_len(nrow(mem))) {
        log_flag(mem$b[m], mem$row[m], "removed")                    # the log shows the flag that was removed
        flags[[mem$b[m]]][mem$row[m]] <<- flags_input[[mem$b[m]]][mem$row[m]]
      }
      removed <- removed + 1L
    }
    removed
  }

  ran <- stats::setNames(integer(length(order)), order)             # runs of each dataset so far
  stalled <- stats::setNames(rep(FALSE, length(order)), order)      # broken, but no free cell left
  propagate()                                               # flags that are already there
  repeat {
    # the first dataset (in priority order) that still has a broken rule
    b <- NULL
    for (cand in order[!stalled]) if (length(broken_rules(cand))) { b <- cand; break }
    if (is.null(b)) break
    if (at$STEP >= max_runs) { warning("Not settled after ", max_runs, " runs", call. = FALSE); break }

    for (i in seq_len(max_rounds)) {                        # rounds until nothing is left
      ran[[b]] <- ran[[b]] + 1L
      at <- list(STEP = at$STEP + 1L, PROCESSED = b, ROUND = ran[[b]])
      added <- fix_dataset(b)
      if (added == 0) break
    }
    if (added > 0) warning(b, " not settled after ", max_rounds, " rounds", call. = FALSE)
    stalled[[b]] <- length(broken_rules(b)) > 0             # what is left cannot be flagged
    new <- propagate()                                      # Guideline 5, once b is settled
    stalled[names(new)[new > 0]] <- FALSE                   # its flags changed: look again
  }
  if (cleanup) {
    at <- list(STEP = at$STEP + 1L, PROCESSED = "cleanup", ROUND = 1L)
    remove_redundant()
  }
  unfixable <- lapply(stats::setNames(order, order), broken_rules)

  for (b in names(datasets)) datasets[[b]]$CONF_STATUS <- flags[[b]]
  left <- do.call(rbind, lapply(names(unfixable), function(b) {
    if (!length(unfixable[[b]])) return(NULL)
    data.frame(BREAKDOWN = b, RULE_ID = vapply(unfixable[[b]], `[[`, "", "rule"),
               GROUP = vapply(unfixable[[b]], `[[`, "", "group"), stringsAsFactors = FALSE)
  }))
  list(datasets = datasets,
       log = if (length(log)) do.call(rbind, log) else data.frame(),
       unfixable = left)
}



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
