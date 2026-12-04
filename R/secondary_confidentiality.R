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
    print(stats::aggregate(n ~ STATUS + ERROR_TYPE + RULE_ID + BREAKDOWN, cbind(bad, n = 1), sum),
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



