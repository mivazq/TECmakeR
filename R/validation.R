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

