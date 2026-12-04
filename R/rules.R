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


