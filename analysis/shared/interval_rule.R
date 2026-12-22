# Interval rule of the article for comparisons of the importance (PFI or LOCO) of two predictors: the corrected
# resampled t interval (Nadeau & Bengio, 2003) with its standard error multiplied by a factor of 2, or of 3 when the two
# predictors predict each other with a pairwise R^2 of at least .16 (the graded factor, the default of
# mlr3autoiml). For a comparison that involves a group of predictors, the largest pairwise R^2 between a member
# of one side and a member of the other counts (1 if a predictor is on both sides). The pairwise R^2 is the estimate of the tie rule of mlr3autoiml: the
# larger R^2 of the two least-squares regressions of one predictor on the other, factors one-hot encoded (a categorical
# response is taken indicator by indicator and its largest R^2 is used), on the rows where both predictors are observed.
# The option --interval-factor=uniform gives every comparison the factor 2 (the rule before the graded factor).
# Properties of a single predictor, comparisons of learners or of losses keep the factor 2, and the Monte Carlo rule
# keeps its threshold of one tenth of the doubled standard error.
#
# Tie rule (main-text Step 4; .tie_rule() below): a comparison without a ratio margin (order; top-k, including top-1)
# between two single predictors with pairwise R^2 of at least .16 is decided by the corresponding ratio comparison
# with the tripled standard error. Exactly one direction must clear its margin, and the winning mean PFI must
# be positive and exceed the other mean. The option --tie-rule=open leaves every such comparison open
# whatever its interval shows; --tie-rule=none applies no tie rule (the comparison is judged by its own interval with
# the factor 3). The equivalence revision of such a comparison is open under the tie rule. Comparisons that involve a
# group and LOCO comparisons are outside the tie rule (factor 3), and cross-fitted intervals are outside both rules.
# For a sparse learner, every comparison of two predictors with R^2 >= .16 is open (unchanged).

# Settings of the interval rule from the command line (--interval-factor=graded, the default, or uniform).
.interval_rule = function(args = commandArgs(trailingOnly = TRUE)) {
  hit = grep("^--interval-factor=", args, value = TRUE)
  mode = if (length(hit)) sub("^--interval-factor=", "", hit[[1L]]) else "graded"
  if (!mode %in% c("graded", "uniform")) {
    stop("--interval-factor must be 'graded' or 'uniform', not '", mode, "'.", call. = FALSE)
  }
  list(mode = mode, factor = 2, factor_dependent = if (identical(mode, "graded")) 3 else 2, r2_threshold = 0.16)
}

# The factor of the standard error of a comparison whose two predictors have the pairwise R^2 `r2` (NA for a comparison
# outside the graded rule, which keeps the factor 2).
.interval_factor = function(r2, rule) {
  dependent = !is.na(r2) & r2 >= rule$r2_threshold - 1e-12
  ifelse(dependent, rule$factor_dependent, rule$factor)
}

# Settings of the tie rule from the command line: --tie-rule=ratio (the default: decided by the ratio comparisons with
# the factor `ratio` of "mainly", 2), open (every such comparison open), or none (no tie rule).
.tie_rule = function(args = commandArgs(trailingOnly = TRUE)) {
  hit = grep("^--tie-rule=", args, value = TRUE)
  mode = if (length(hit)) sub("^--tie-rule=", "", hit[[1L]]) else "ratio"
  if (!mode %in% c("ratio", "open", "none")) {
    stop("--tie-rule must be 'ratio', 'open', or 'none', not '", mode, "'.", call. = FALSE)
  }
  list(mode = mode, r2_threshold = 0.16, ratio = 2)
}

# Whether the tie rule covers a comparison: no ratio margin of at least `tie$ratio` (`margin_factor`, the factor that
# multiplies the second predictor's importance, below 2: an order or top-k comparison, factor 1, or a smaller stated
# ratio), two single predictors (`single`), and a pairwise R^2 `r2` of at least the cutoff. With the mode "none", no
# comparison is covered.
.tie_rule_applies = function(r2, margin_factor = 1, single = TRUE, tie) {
  covered = single & !is.na(margin_factor) & margin_factor < tie$ratio - 1e-12 & !is.na(r2) &
    r2 >= tie$r2_threshold - 1e-12
  if (identical(tie$mode, "none")) covered & FALSE else covered
}

# Both A - 2B and B - 2A can be positive for negative PFI. To infer an order from their two support
# flags, require a unique direction and check it against the original means. Directly stated contrasts
# of at least twofold importance are evaluated separately.
.mirrored_order = function(forward, reverse, first, second, open = "open") {
  decisive = is.finite(first) & is.finite(second) & !is.na(forward) & !is.na(reverse) & xor(forward, reverse)
  ifelse(decisive & forward & first > 0 & first > second, "supported",
    ifelse(decisive & reverse & second > 0 & second > first, "contradicted", open))
}

# Recover the means when only the two contrasts f = A - 2B and r = B - 2A were retained.
.order_from_contrasts = function(forward, reverse, f, r, open = "open") {
  .mirrored_order(forward, reverse, -(f + 2 * r) / 3, -(r + 2 * f) / 3, open)
}

# Status of a comparison covered by the tie rule. `forward`: status of the ratio comparison "the first predictor's
# importance exceeds `tie$ratio` times the second's" (its values a - 2 b, judged with the factor 3 and the smallest
# relevant difference as a relies-mainly comparison); `reverse`: the same with the predictors exchanged (b - 2 a);
# `own`: the status of the comparison judged by its own interval (used by the mode "none"). Statuses may carry a
# parenthetical note, such as "open (negligible difference)", which is ignored here.
.tie_rule_status = function(forward, reverse, own, tie, f, r) {
  base = function(s) sub(" \\(.*$", "", s)
  switch(tie$mode,
    ratio = .order_from_contrasts(base(forward) == "supported", base(reverse) == "supported",
      f, r, open = "open (tie rule)"),
    open = rep("open (tie rule)", length(own)),
    none = own)
}

# Rubin's rules for a quantity with K fold values in each of M imputations (plausible values): `table` has columns
# `outcome_id` (the imputation), `fold`, and `d`. Within-imputation variance W, the mean over imputations of the
# corrected resampled variance (1/K + 1/(K - 1)) s^2 of the K fold values; between-imputation variance B; total variance
# T = f^2 W + (1 + 1/M) B with the factor f of the interval rule on the within-imputation standard error. Degrees of
# freedom of Barnard and Rubin (1999) with complete-data degrees of freedom K - 1, from lambda = (1 + 1/M) B / T (with
# the widened within-imputation variance f^2 W); `df = "large_sample"` gives Rubin's (1987) large-sample degrees of
# freedom (M - 1) / lambda^2 instead. `lambda_undoubled` is (1 + 1/M) B / (W + (1 + 1/M) B).
.rubin_interval = function(table, f = 2, df = c("barnard_rubin", "large_sample"), level = 0.95) {
  df = match.arg(df)
  per_value = table[, list(q = mean(d), u = (1 / .N + 1 / (.N - 1)) * stats::var(d), k = .N), by = "outcome_id"]
  stopifnot(length(unique(per_value$k)) == 1L)
  K = per_value$k[[1L]]
  M = nrow(per_value)
  within = mean(per_value$u)
  between = stats::var(per_value$q)
  total = f^2 * within + (1 + 1 / M) * between
  lambda = (1 + 1 / M) * between / total
  df_m = if (lambda > 0) (M - 1) / lambda^2 else Inf
  df_value = if (identical(df, "large_sample")) df_m else {
    df_complete = K - 1
    df_observed = (df_complete + 1) / (df_complete + 3) * df_complete * (1 - lambda)
    1 / (1 / df_m + 1 / df_observed)
  }
  half = stats::qt(1 - (1 - level) / 2, df_value) * sqrt(total)
  estimate = mean(per_value$q)
  c(estimate = estimate, lower = estimate - half, upper = estimate + half, df = df_value, lambda = lambda,
    lambda_undoubled = (1 + 1 / M) * between / (within + (1 + 1 / M) * between), W = within, B = between, T = total)
}

# Numeric columns of one predictor: the value itself, or one indicator per level for factors, characters, and
# logicals; NULL for a constant predictor (as .csdg_indicator_columns() of mlr3autoiml).
.interval_indicator_columns = function(x) {
  if (is.logical(x) || is.character(x)) x = factor(x)
  if (is.factor(x)) {
    x = droplevels(x)
    if (nlevels(x) < 2L) return(NULL)
    out = vapply(levels(x), function(level) as.numeric(x == level), numeric(length(x)))
    return(matrix(out, nrow = length(x), dimnames = list(NULL, levels(x))))
  }
  matrix(as.numeric(x), ncol = 1L)
}

# R^2 of the least-squares regression of each column of `y` on `x` with an intercept, the largest over the columns of
# `y`, on the complete rows (as .csdg_r2() of mlr3autoiml).
.interval_r2 = function(y, x) {
  ok = stats::complete.cases(y, x)
  design = cbind(1, x[ok, , drop = FALSE])
  if (sum(ok) <= ncol(design) + 1L) return(NA_real_)
  r2 = apply(y[ok, , drop = FALSE], 2L, function(v) {
    total = sum((v - mean(v))^2)
    if (total <= 0) return(NA_real_)
    1 - sum(stats::lm.fit(design, v)$residuals^2) / total
  })
  r2 = r2[!is.na(r2)]
  if (length(r2)) min(1, max(0, max(r2))) else NA_real_
}

# A function (a, b) -> the pairwise R^2 that sets the factor of a comparison between `a` and `b`, computed from the
# predictors in `data` (cached). `groups` maps the name of a group to its members: for a comparison that involves a
# group (a predictor and a group, or two groups), the largest pairwise R^2 between a member of `a` and a member of `b`
# counts, and 1 if a predictor belongs to both.
.pair_r2_from_data = function(data, groups = list()) {
  columns = lapply(stats::setNames(names(data), names(data)), function(f) .interval_indicator_columns(data[[f]]))
  cache = new.env(parent = emptyenv())
  pair = function(j, l) {
    key = paste(sort(c(j, l)), collapse = "\r")
    if (is.null(cache[[key]])) {
      value = if (is.null(columns[[j]]) || is.null(columns[[l]])) NA_real_ else {
        both = c(.interval_r2(columns[[j]], columns[[l]]), .interval_r2(columns[[l]], columns[[j]]))
        if (all(is.na(both))) NA_real_ else max(both, na.rm = TRUE)
      }
      assign(key, value, envir = cache)
    }
    cache[[key]]
  }
  .pair_r2_of_sets(pair, groups)
}

# The same from a table of pairwise R^2 values with columns `a`, `b`, and `r2` (each unordered pair once or twice).
.pair_r2_from_table = function(table, groups = list()) {
  key = function(j, l) paste(pmin(j, l), pmax(j, l), sep = "\r")
  values = tapply(table$r2, key(table$a, table$b), max)
  pair = function(j, l) {
    value = values[key(j, l)]
    if (is.na(value)) NA_real_ else unname(value)
  }
  .pair_r2_of_sets(pair, groups)
}

.pair_r2_of_sets = function(pair, groups) {
  function(a, b) {
    vapply(seq_along(a), function(i) {
      members_a = if (a[[i]] %in% names(groups)) groups[[a[[i]]]] else a[[i]]
      members_b = if (b[[i]] %in% names(groups)) groups[[b[[i]]]] else b[[i]]
      if (length(intersect(members_a, members_b))) return(1)
      values = unlist(lapply(members_a, function(x) vapply(setdiff(members_b, x), function(y) pair(x, y), numeric(1L))))
      values = values[!is.na(values)]
      if (length(values)) max(values) else NA_real_
    }, numeric(1L))
  }
}
