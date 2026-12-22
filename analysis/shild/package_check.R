# SHILD Statements (a) and (b) with the analysis-first interface of mlr3autoiml.
# The primary comparison uses 20 permutations per item and fold. An imprecise comparison is repeated with
# 500 permutations for its two items. Additional runs examine how random permutations and the choice of
# criteria affect the order claim. These are exploratory sensitivity checks on the same fitted models.
#
# Run claim_extensions.R --part=importance first. Both scripts read the primary SHILD fold assignment, scores
# and permutation results from paper_artifacts/current/shild/private/tables/. All public outputs are aggregates.
# For a sensitivity analysis, --interval-factor=uniform uses a multiplier of 2 even for correlated items.
# Rscript analysis/shild/package_check.R --workers=3

suppressPackageStartupMessages({
  library(data.table)
  library(mlr3)
  library(mlr3learners)
  library(mlr3pipelines)
  library(mlr3autoiml)
})
lgr::get_logger("mlr3")$set_threshold("warn")
stopifnot(packageVersion("mlr3autoiml") == "0.4.1")

args = commandArgs(trailingOnly = TRUE)
arg_value = function(name, default = NULL) {
  hit = grep(paste0("^--", name, "="), args, value = TRUE)
  if (length(hit)) sub(paste0("^--", name, "="), "", hit[[1L]]) else default
}
root = normalizePath(arg_value("root", "."), mustWork = TRUE)
output_dir = arg_value("output-dir", file.path(root, "analysis/shild/results/package_check"))
workers = as.integer(arg_value("workers", "1"))
stopifnot(length(workers) == 1L, is.finite(workers), workers > 0L)
if (.Platform$OS.type == "windows") workers = 1L
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
frozen = file.path(root, "paper_artifacts/current/shild/private/tables")
started = Sys.time()

source(file.path(root, "analysis/shild/importance_design.R"), local = FALSE)
source(file.path(root, "analysis/shared/interval_rule.R"), local = FALSE)
interval_rule = .interval_rule(args)
# Factor of csdg_check() for two items with pairwise R^2 >= .16 (3, its default; 2 with --interval-factor=uniform).
se_dependent = interval_rule$factor_dependent

stored_folds = fread(file.path(frozen, "shild_fold_assignment.csv"))
stopifnot(identical(as.integer(stored_folds$row_id), as.integer(task$row_ids)),
  identical(as.integer(stored_folds$fold), as.integer(split$assignment$fold)),
  identical(stored_folds$stratum, as.character(dt$life_satisfaction)))

# ---- Analysis-first interface ----

csdg_claim_log_reset()
fits = csdg_fit(task, list(xgboost = xgboost_learner), resampling = resampling, labels = c(xgboost = "XGBoost"),
  seed = seed)
imp = csdg_importance(fits, repetitions = 20L, batch_size = 20L, seed = seed)

labels = c(A2 = "self-rated health (A2)", D2 = "depressiveness (D2)")
g0b = csdg_judge("G0b", supported(),
  note = "Single survey items coded as in the codebook; claims name items, not constructs.")
claim_a = claim_relies_mainly(imp, k = 2, learners = "xgboost", labels = labels)
stopifnot(setequal(claim_a$predictors, c("A2", "D2")))
check_a = csdg_check(claim_a, imp, judgments = g0b, se_factor_dependent = se_dependent)
assessment_a = csdg_assess(check_a)
claim_b = claim_order(imp, "A2", "D2", learners = "xgboost", labels = labels)
check_b = csdg_check(claim_b, imp, judgments = g0b, se_factor_dependent = se_dependent)
assessment_b = csdg_assess(check_b)

# The exports are written now, so that their claim logs hold the derivation, check, and assessment of the two claims
# with the default criteria (the checks of the rule below follow), and copied to the output directory at the end.
export_dir = file.path(tempdir(), "package_check_exports")
dir.create(export_dir, showWarnings = FALSE)
exports = c(csdg_export_assessment(assessment_a, export_dir, prefix = "statement_a"),
  csdg_export_assessment(assessment_b, export_dir, prefix = "stronger_claim"))

# The interval rule alone, without the Monte Carlo precision rule (mc_precision = NULL).
check_a_interval = csdg_check(claim_a, imp, judgments = g0b, mc_precision = NULL, se_factor_dependent = se_dependent)
check_b_interval = csdg_check(claim_b, imp, judgments = g0b, mc_precision = NULL, se_factor_dependent = se_dependent)
stopifnot(identical(check_a$criteria$mc_precision, 0.1), is.null(check_a_interval$criteria$mc_precision))

# ---- Numbers compared with the article ----

improvement = imp$improvement[learner == "xgboost"]
performance = imp$performance[learner == "xgboost", .(fold, n_test, loss, loss_baseline, improvement)]
primary_scores = merge(
  fread(file.path(frozen, "shild_gate_g6a__model_generalization__resamples__xgboost__fold_scores.csv"))[,
    .(fold, primary_loss = classif.logloss)],
  fread(file.path(frozen, "shild_gate_g6a__model_generalization__resamples__featureless__fold_scores.csv"))[,
    .(fold, primary_loss_baseline = classif.logloss)], by = "fold")
performance = merge(performance, primary_scores, by = "fold")

P = check_a$details$fold_pfi$xgboost
others = setdiff(colnames(P), c("A2", "D2"))
largest_per_fold = apply(P[, others, drop = FALSE], 1L, max)
fold_ratios = data.table(fold = as.integer(rownames(P)), ratio_A2 = P[, "A2"] / largest_per_fold,
  ratio_D2 = P[, "D2"] / largest_per_fold, difference_A2_minus_D2 = P[, "A2"] - P[, "D2"])
content_a = check_a$details$content$xgboost
stability_a = check_a$details$stability$xgboost
content_b = check_b$details$content$xgboost
stability_b = check_b$details$stability$xgboost
delta_default = check_b$criteria$min_difference[["xgboost"]]
need_default = check_b$criteria$need
tau = check_b$criteria$tau[["xgboost"]]
se_factor_default = check_b$criteria$se_factor
stopifnot(identical(se_factor_default, 2))
# Pairwise R^2 of A2 and D2 as csdg_check() computes it (tie rule), which sets the factor of their interval.
pair_r2_order = content_b$margins$pair_r2 %||% NA_real_

# Fold-level PFI of the primary run (two stored runs of 10 permutations, pooled to 20; public aggregate). Item-fold
# pairs without permutation variation in either run (PFI 0 in every permutation) have no z value.
primary_pfi = fread(file.path(root, "analysis/shild/results/claim_extensions/importance_fold_pfi.csv"))
package_pfi = imp$fold_pfi[learner == "xgboost" & type == "marginal", .(fold, item = feature_group, pfi = importance,
  mc_se = monte_carlo_se)]
pfi_both = merge(package_pfi, primary_pfi[, .(fold, item, primary_pfi = pfi, primary_mc_se = mc_se)],
  by = c("fold", "item"))
stopifnot(nrow(pfi_both) == 270L)
pfi_both[, z := fifelse(mc_se + primary_mc_se > 0, (pfi - primary_pfi) / sqrt(mc_se^2 + primary_mc_se^2), NA_real_)]
max_abs = function(x) if (all(is.na(x))) NA_real_ else max(abs(x), na.rm = TRUE)
pfi_items = pfi_both[, .(mean_pfi = mean(pfi), primary_mean_pfi = mean(primary_pfi),
  max_abs_fold_difference = max(abs(pfi - primary_pfi)), max_abs_z = max_abs(z)), by = item][order(-mean_pfi)]

# ---- The rule of csdg_check() for the stronger claim ----

# Content (G2), minimum importance (G2), and stability (G5) of the order claim as csdg_check() decides them, from the
# fold x permutation PFI values of A2 and D2 (exported helpers of mlr3autoiml), and the assessment; the other required
# properties (specification, judged measurement, procedure) do not depend on the permutations, and the dependence
# screen is context. `delta` is the smallest relevant difference, `need` the number of folds required, and
# `se_factor` the factor by which the corrected standard error of the interval is multiplied (2 by default; 1 gives
# the unscaled interval), or `se_factor_dependent` if A2 and D2 have a pairwise R^2 of at least .16 (as
# .csdg_comparison_se_factor() in mlr3autoiml; the Monte Carlo ratio keeps `se_factor`). A fold in which A2
# does not exceed D2 fails if its difference is beyond Monte Carlo
# error, t(.975, R - 1) x SE (with the Holm step-down of csdg_check() over these folds when every fold is required,
# two-sided as in Supplement D: t(1 - (1 - level) / (2 (K - i + 1)), R - 1) for the i-th largest reversal), and at
# least `delta`; otherwise it is undecided. The rule is checked against csdg_check() and csdg_assess() below.
raw_matrix = function(raw, group) {
  rows = raw[feature_group == group]
  setorderv(rows, intersect(c("fold", "run", "permutation_repetition"), names(rows)))
  stopifnot(nrow(rows) > 0L, nrow(rows) %% fits$K == 0L)
  matrix(rows$importance, nrow = fits$K, byrow = TRUE)
}
order_rule = function(raw_a, raw_b, delta = delta_default, need = need_default, level = 0.95,
                      se_factor = se_factor_default, se_factor_dependent = se_dependent) {
  K = nrow(raw_a)
  R = ncol(raw_a)
  stopifnot(identical(dim(raw_a), dim(raw_b)), K == fits$K, R >= 2L)
  q = stats::qt(1 - (1 - level) / 2, R - 1L)
  interval_of = function(values, factor = se_factor) {
    csdg_learner_pfi_interval(values, n_train = fits$n_train, n_test = fits$n_test, level = level,
      se_factor = factor)
  }
  dependent = !is.na(pair_r2_order) && se_factor_dependent > se_factor &&
    pair_r2_order >= interval_rule$r2_threshold - 1e-12
  comparison_factor = if (dependent) se_factor_dependent else se_factor
  d = rowMeans(raw_a) - rowMeans(raw_b)
  ci = interval_of(d, comparison_factor)
  mc = rbindlist(lapply(seq_len(K), function(k) csdg_pfi_mc_difference(raw_a[k, ], raw_b[k, ], level = level)))
  mc_threshold = q * sqrt(sum(mc$se^2)) / K
  estimate = mean(d)
  beyond = abs(estimate) > mc_threshold
  content = if (estimate > 0 && beyond && ci$lower >= delta) "supported" else
    if (estimate <= 0 && beyond && ci$upper <= -delta) "contradicted" else "open"
  mean_a = mean(raw_a)
  floor_threshold = q * sqrt(sum(apply(raw_a, 1L, stats::var) / R)) / K
  minimum = if (abs(mean_a - tau) <= floor_threshold) "open" else if (mean_a >= tau) "supported" else
    if (interval_of(rowMeans(raw_a))$upper < tau) "contradicted" else "open"
  failing = which(d <= 0)
  rule_threshold = rep(NA_real_, K)
  fold_beyond = rep(FALSE, K)
  if (need < K) {
    rule_threshold[failing] = mc$threshold[failing]
    fold_beyond[failing] = abs(d[failing]) > mc$threshold[failing]
  } else {
    ratio = ifelse(mc$se[failing] > 0, abs(d[failing]) / mc$se[failing], ifelse(abs(d[failing]) > 0, Inf, 0))
    still = TRUE
    for (i in seq_along(failing)) {
      k = failing[order(-ratio)][[i]]
      rule_threshold[k] = stats::qt(1 - (1 - level) / (2 * (K - i + 1L)), R - 1L) * mc$se[k]
      fold_beyond[k] = still && abs(d[k]) > rule_threshold[k]
      still = fold_beyond[k]
    }
  }
  fold_class = fifelse(d > 0, "holds", fifelse(fold_beyond & abs(d) >= delta, "fails", "undecided"))
  n_holds = sum(fold_class == "holds")
  n_undecided = sum(fold_class == "undecided")
  stability = if (n_holds >= need) "supported" else if (n_holds + n_undecided < need) "contradicted" else "open"
  statuses = c(content, minimum, stability)
  mc_se_mean = sqrt(sum(mc$se^2)) / K
  list(
    summary = data.table(n_permutations = R, mean_A2 = mean_a, mean_D2 = mean(raw_b), difference = estimate,
      lower = ci$lower, upper = ci$upper, se = ci$se, se_factor = se_factor, mc_se = mc_se_mean,
      mc_ratio = mc_se_mean / (se_factor * ci$se), mc_threshold = mc_threshold, sd_fold_differences = stats::sd(d),
      folds_A2_larger = n_holds, folds_failing = sum(fold_class == "fails"), folds_undecided = n_undecided,
      content = content, minimum_importance = minimum, stability = stability,
      assessment = if (any(statuses == "contradicted")) "not met" else if (any(statuses == "open")) "unresolved" else
        "met", pair_r2 = pair_r2_order, comparison_se_factor = comparison_factor),
    folds = data.table(fold = seq_len(K), pfi_A2 = rowMeans(raw_a), pfi_D2 = rowMeans(raw_b), difference = d,
      mc_se = mc$se, rule_threshold = rule_threshold, class = fold_class)
  )
}

# The default criteria and neighboring criteria, one varied at a time.
criteria_grid = data.table(
  criterion = c(paste("defaults (smallest relevant difference 1% of the improvement, 9 of 10 folds, standard error",
    "doubled)"), "smallest relevant difference 0", "smallest relevant difference 0.5% of the improvement",
    "smallest relevant difference 2% of the improvement", "8 of 10 folds", "10 of 10 folds",
    "standard error not doubled (se_factor 1)"),
  min_difference = c(NA, 0, 0.005, 0.02, NA, NA, NA) * improvement$improvement,
  stability = c(0.9, 0.9, 0.9, 0.9, 0.8, 1, 0.9),
  se_factor = c(2, 2, 2, 2, 2, 2, 1),
  se_factor_dependent = c(rep(se_dependent, 6L), 1)
)
criteria_grid[, `:=`(delta = fifelse(is.na(min_difference), delta_default, min_difference),
  need = as.integer(ceiling(stability * fits$K - 1e-8)))]

# Check of the rule on the permutations of csdg_importance(): each criterion against csdg_check() and csdg_assess(),
# with the interval rule as order_rule() implements it (mc_precision = NULL).
package_raw = as.data.table(imp$pfi$xgboost$raw)
main = list(A2 = raw_matrix(package_raw, "A2"), D2 = raw_matrix(package_raw, "D2"))
own = order_rule(main$A2, main$D2)$summary
stopifnot(isTRUE(all.equal(unlist(own[, .(difference, lower, upper, mc_threshold)], use.names = FALSE),
  unlist(content_b$margins[, .(estimate, lower, upper, mc_threshold)], use.names = FALSE), tolerance = 1e-12)))
for (i in seq_len(nrow(criteria_grid))) {
  criterion = criteria_grid[i]
  chk = csdg_check(claim_b, imp, judgments = g0b, stability = criterion$stability,
    min_difference = if (is.na(criterion$min_difference)) NULL else criterion$min_difference,
    se_factor = criterion$se_factor, se_factor_dependent = criterion$se_factor_dependent, mc_precision = NULL)
  rule = order_rule(main$A2, main$D2, delta = criterion$delta, need = criterion$need, se_factor = criterion$se_factor,
    se_factor_dependent = criterion$se_factor_dependent)
  stopifnot(isTRUE(all.equal(c(rule$summary$lower, rule$summary$upper),
    c(chk$details$content$xgboost$margins$lower, chk$details$content$xgboost$margins$upper), tolerance = 1e-12)))
  st = chk$details$stability$xgboost
  failing = which(st$folds$class != "holds")
  stopifnot(
    identical(rule$summary$content, chk$details$content$xgboost$status),
    identical(rule$summary$minimum_importance, chk$details$minimum_importance$xgboost$status),
    identical(rule$summary$stability, st$status), identical(rule$summary$folds_A2_larger, st$n_holds),
    identical(rule$summary$folds_failing, st$n_fails), identical(rule$folds$class, st$folds$class),
    isTRUE(all.equal(rule$folds$rule_threshold[failing], st$folds$threshold[failing], tolerance = 1e-12)),
    identical(rule$summary$assessment, gsub("_", " ", csdg_assess(chk)$assessment)))
}

# ---- The stronger claim on other permutations of the same fold models ----

# The permutations of the primary run behind the article (two stored runs of 10 per fold, pooled to 20), those of
# csdg_importance(), and 20 further sets of 20 permutations per fold of A2 and D2. The seeds of the further sets lie
# 1e7 apart, so that no permutation seed is shared between sets.
primary_sources = c("shild_gate_g5__pfi__raw.csv", "shild_gate_g6a__model_generalization__pfi__xgboost__raw.csv")
primary_raw = rbindlist(lapply(seq_along(primary_sources), function(run) {
  fread(file.path(frozen, primary_sources[[run]]))[feature_group %in% c("A2", "D2"),
    .(fold, run = run, feature_group, permutation_repetition, importance)]
}))
sets = list()
sets[["primary run (article), two stored runs of 10"]] = list(A2 = raw_matrix(primary_raw, "A2"),
  D2 = raw_matrix(primary_raw, "D2"))
sets[[sprintf("csdg_importance(), seed %d", seed)]] = main
rerun_seeds = seed + 1e7 * seq_len(20L)
extra_sets = parallel::mclapply(rerun_seeds, function(s) {
  raw = as.data.table(csdg_fold_pfi(fits$resamples$xgboost, feature_groups = list(A2 = "A2", D2 = "D2"),
    loss = fits$loss, repetitions = 20L, batch_size = 20L, seed = s)$raw)
  list(A2 = raw_matrix(raw, "A2"), D2 = raw_matrix(raw, "D2"))
}, mc.cores = workers, mc.set.seed = FALSE)
stopifnot(all(vapply(extra_sets, is.list, logical(1L))))
sets = c(sets, stats::setNames(extra_sets, sprintf("csdg_fold_pfi(), seed %d", rerun_seeds)))
permutation_sets = rbindlist(lapply(names(sets), function(name) {
  cbind(permutations = name, order_rule(sets[[name]]$A2, sets[[name]]$D2)$summary)
}))
primary = permutation_sets[1L]
reruns = permutation_sets[-(1:2)]
stored_difference = fread(file.path(root, "analysis/shild/results/claim_extensions/importance_learner_intervals.csv"))[
  comparison == "A2 - D2", estimate]
stopifnot(abs(primary$difference - stored_difference) < 1e-12)

# ---- The stronger claim with 500 permutations per item and fold ----

# A precise estimate on the same fold models (seed outside the seed ranges of all sets above), and, as a cross-check,
# the 22 sets of 20 pooled (440 per fold). holm_threshold is t(1 - .025/K, R - 1) x SE for the largest reversal, as in
# Supplement D of the article and in the rule of csdg_check() when every fold is required.
precise_seed = seed + 1e7 * (length(rerun_seeds) + 1L)
precise_raw = as.data.table(csdg_fold_pfi(fits$resamples$xgboost, feature_groups = list(A2 = "A2", D2 = "D2"),
  loss = fits$loss, repetitions = 500L, batch_size = 20L, seed = precise_seed)$raw)
estimates = list(
  list(label = sprintf("500 permutations per fold (csdg_fold_pfi(), seed %d)", precise_seed),
    A2 = raw_matrix(precise_raw, "A2"), D2 = raw_matrix(precise_raw, "D2")),
  list(label = "440 permutations per fold (the 22 sets of 20 pooled)",
    A2 = do.call(cbind, lapply(sets, `[[`, "A2")), D2 = do.call(cbind, lapply(sets, `[[`, "D2")))
)
stopifnot(ncol(estimates[[1L]]$A2) == 500L, ncol(estimates[[2L]]$A2) == 440L)
precise_folds = rbindlist(lapply(estimates, function(e) {
  R = ncol(e$A2)
  cbind(estimate = e$label, n_permutations = R, order_rule(e$A2, e$D2)$folds[, .(fold, pfi_A2, pfi_D2, difference,
    mc_se, threshold = stats::qt(0.975, R - 1L) * mc_se, holm_threshold = stats::qt(1 - 0.025 / fits$K, R - 1L) * mc_se,
    class)])
}))
precise_summary = rbindlist(lapply(estimates, function(e) {
  rbindlist(lapply(seq_len(nrow(criteria_grid)), function(i) {
    criterion = criteria_grid[i]
    cbind(estimate = e$label, criterion = criterion$criterion, smallest_relevant_difference = criterion$delta,
      folds_required = criterion$need, order_rule(e$A2, e$D2, delta = criterion$delta, need = criterion$need,
        se_factor = criterion$se_factor, se_factor_dependent = criterion$se_factor_dependent)$summary)
  }))
}))
precise = precise_summary[1L]
fold9 = precise_folds[n_permutations == 500L & fold == 9L]

# ---- Held-out sampling uncertainty of the fold differences (fold models held fixed) ----

# Permuting one item changes only its level, and the learner pipeline (training-fold imputation, encoding, XGBoost)
# predicts each row on its own. Each permuted prediction is therefore a lookup in a table of the predictions of every
# held-out row with the item set to each of its levels (missing values form a level of their own, which the pipeline
# imputes). The lookup is checked against permutation values of the 500-permutation run.
logloss = function(y, p) {
  p = pmin(pmax(p, 1e-15), 1 - 1e-15)
  -mean(y * log(p) + (1 - y) * log(1 - p))
}
fold_tables = lapply(seq_len(fits$K), function(k) {
  model = fits$resamples$xgboost$models[[k]]
  rows = fits$resamples$xgboost$test_sets[[k]]
  newdata = task$data(rows = rows, cols = task$feature_names)
  predict_positive = function(data) model$predict_newdata(data, task = task)$prob[, "discontent"]
  lookup = lapply(c(A2 = "A2", D2 = "D2"), function(item) {
    keys = levels(newdata[[item]])
    codes = as.integer(newdata[[item]])
    codes[is.na(codes)] = length(keys) + 1L
    pred = matrix(NA_real_, length(rows), length(keys) + 1L)
    for (code in sort(unique(codes))) {
      altered = copy(newdata)
      set(altered, j = item, value = factor(rep(c(keys, NA_character_)[[code]], length(rows)), levels = keys))
      pred[, code] = predict_positive(altered)
    }
    list(codes = codes, pred = pred)
  })
  list(y = as.integer(task$truth(rows) == "discontent"), base = predict_positive(newdata), lookup = lookup)
})
lookup_check = rbindlist(lapply(seq_len(fits$K), function(k) {
  ft = fold_tables[[k]]
  n = length(ft$y)
  rbindlist(lapply(1:2, function(g) {
    lk = ft$lookup[[g]]
    rbindlist(lapply(1:3, function(b) {
      set.seed(precise_seed + k * 100000L + g * 1000L + b)
      index = sample(seq_len(n))
      data.table(fold = k, feature_group = names(ft$lookup)[[g]], permutation_repetition = b,
        lookup = logloss(ft$y, lk$pred[cbind(seq_len(n), lk$codes[index])]) - logloss(ft$y, ft$base))
    }))
  }))
}))
lookup_check = merge(lookup_check, precise_raw[, .(fold, feature_group, permutation_repetition, importance)],
  by = c("fold", "feature_group", "permutation_repetition"))
stopifnot(nrow(lookup_check) == 60L, max(abs(lookup_check$lookup - lookup_check$importance)) < 1e-12)

# Stratified bootstrap of each fold's held-out respondents (by outcome), B = 200 resamples, PFI difference A2 - D2
# with 50 permutations per item on each resample; one seed per fold and resample, from which the resample and its
# permutations are drawn. The bootstrap SE includes the Monte Carlo error of 50 permutations; bootstrap_se_without_mc
# subtracts its mean variance. z divides the difference of the 500-permutation run by the bootstrap SE.
boot_seed = seed + 1e7 * (length(rerun_seeds) + 2L)
B = 200L
R_boot = 50L
d500 = precise_folds[n_permutations == 500L][order(fold), difference]
fold_bootstrap = rbindlist(parallel::mclapply(seq_len(fits$K), function(k) {
  ft = fold_tables[[k]]
  n = length(ft$y)
  strata = split(seq_len(n), ft$y)
  draws = rbindlist(lapply(seq_len(B), function(b) {
    set.seed(boot_seed + k * 1000L + b)
    index = unlist(lapply(strata, function(rows) rows[sample.int(length(rows), replace = TRUE)]), use.names = FALSE)
    y = ft$y[index]
    base_loss = logloss(y, ft$base[index])
    pfi = lapply(ft$lookup, function(lk) vapply(seq_len(R_boot), function(r) {
      logloss(y, lk$pred[cbind(index, lk$codes[index[sample.int(n)]])]) - base_loss
    }, numeric(1L)))
    data.table(difference = mean(pfi$A2) - mean(pfi$D2),
      mc_var = stats::var(pfi$A2) / R_boot + stats::var(pfi$D2) / R_boot)
  }))
  se = stats::sd(draws$difference)
  data.table(fold = k, n_assessment = n, n_discontent = sum(ft$y), difference_500 = d500[[k]],
    bootstrap_mean = mean(draws$difference), bootstrap_se = se,
    bootstrap_se_without_mc = sqrt(max(0, se^2 - mean(draws$mc_var))),
    lower = stats::quantile(draws$difference, 0.025, names = FALSE),
    upper = stats::quantile(draws$difference, 0.975, names = FALSE), z = d500[[k]] / se)
}, mc.cores = workers, mc.set.seed = FALSE))
stopifnot(nrow(fold_bootstrap) == fits$K)
fold_bootstrap[, `:=`(beyond_1_96 = abs(z) > stats::qnorm(0.975),
  beyond_holm_2_81 = abs(z) > stats::qnorm(1 - 0.025 / fits$K))]
boot9 = fold_bootstrap[fold == 9L]

# ---- Monte Carlo precision rule: 20 permutations per item and fold, then 500 for the imprecise comparisons ----

# The precision rule of the article: the Monte Carlo standard error of each decisive estimate may be at most one tenth
# of its doubled sampling standard error; otherwise the property is open until PFI with 500 permutations per fold has
# been computed. csdg_check() applies the rule by default to every comparison of the content; `mc_ratio` is the
# Monte Carlo standard error of a comparison divided by its doubled corrected standard error. The next step is
# computed for the comparisons of statement (a) that exceed the bound with 20 permutations: 500 permutations per fold
# of the items they compare (csdg_fold_pfi(), seed outside the ranges of all sets above), on which these comparisons
# are decided with the rule of csdg_check() (the margin, PFI of the named item minus twice that of the other item,
# holds beyond Monte Carlo error, and the lower bound of its corrected interval with doubled standard error reaches
# the smallest relevant difference); the other comparisons meet the bound with 20 permutations. For the stronger
# claim, the 500 permutations per fold of A2 and D2 above are the next step.
worst_status = function(statuses) {
  if (any(statuses == "contradicted")) "contradicted" else if (any(statuses == "open")) "open" else "supported"
}
assessment_of = function(statuses) {
  sprintf("%s (exploratory)", switch(worst_status(statuses), contradicted = "not met", open = "unresolved",
    supported = "met"))
}
precision_seed = seed + 1e7 * (length(rerun_seeds) + 3L)
precision_a_20 = check_a
precision_b_20 = check_b
comparisons_a_20 = precision_a_20$details$content$xgboost$comparisons
comparison_b_20 = precision_b_20$details$content$xgboost$comparisons
imprecise = comparisons_a_20[reason == "mc_precision"]
next_items = unique(c(imprecise$predictor, imprecise$versus))
started_500 = Sys.time()
next_step = if (length(next_items)) {
  next_raw = as.data.table(csdg_fold_pfi(fits$resamples$xgboost,
    feature_groups = stats::setNames(as.list(next_items), next_items), loss = fits$loss, repetitions = 500L,
    batch_size = 20L, seed = precision_seed)$raw)
  rbindlist(lapply(seq_len(nrow(imprecise)), function(i) {
    row = imprecise[i]
    a = raw_matrix(next_raw, row$predictor)
    b = raw_matrix(next_raw, row$versus)
    R = ncol(a)
    values = rowMeans(a) - row$factor * rowMeans(b)
    # The factor of the comparison's interval as csdg_check() chose it (3 for two items with pairwise R^2 >= .16).
    ci = csdg_learner_pfi_interval(values, n_train = fits$n_train, n_test = fits$n_test, se_factor = row$se_factor)
    mc = rbindlist(lapply(seq_len(fits$K), function(k) csdg_pfi_mc_difference(a[k, ], row$factor * b[k, ])))
    mc_se = sqrt(sum(mc$se^2)) / fits$K
    threshold = stats::qt(0.975, R - 1L) * mc_se
    estimate = mean(values)
    beyond = abs(estimate) > threshold
    status = if (estimate >= 0 && beyond && ci$lower >= delta_default) "supported" else
      if (estimate < 0 && beyond && ci$upper <= -delta_default) "contradicted" else "open"
    data.table(comparison = sprintf("%s - %s x %s", row$predictor, format(row$factor), row$versus),
      estimate_20 = row$estimate, lower_20 = row$lower, upper_20 = row$upper, mc_ratio_20 = row$mc_ratio,
      n_permutations = R, estimate = estimate, lower = ci$lower, upper = ci$upper, se = ci$se, mc_se = mc_se,
      mc_threshold = threshold, mc_ratio = mc_se / (se_factor_default * ci$se), status = status, pair_r2 = row$pair_r2,
      se_factor = row$se_factor)
  }))
} else {
  data.table()
}
minutes_500 = as.numeric(difftime(Sys.time(), started_500, units = "mins"))
# Statement (a) after the next step: the comparisons that meet the bound with 20 permutations keep their status, the
# others take the status computed with 500 permutations; the other required properties are those of check_a.
others_a = check_a$table[role %in% c("required_property", "unresolved_threat") & check != "content", status]
content_a_next = worst_status(c(comparisons_a_20[reason != "mc_precision", status], next_step$status))
others_b = check_b$table[role %in% c("required_property", "unresolved_threat") & check != "content", status]
precision_summary = data.table(
  claim = c("statement (a)", "statement (a)", "stronger claim", "stronger claim"),
  step = c("20 permutations per item and fold", sprintf("next step: 500 permutations per fold of %s",
    if (length(next_items)) paste(next_items, collapse = ", ") else "no item"), "20 permutations per item and fold",
    "next step: 500 permutations per fold of A2 and D2"),
  comparisons = c(nrow(comparisons_a_20), nrow(imprecise), 1L, 1L),
  comparisons_above_precision = c(nrow(imprecise), sum(next_step$mc_ratio > 0.1), sum(comparison_b_20$mc_ratio > 0.1),
    sum(precise$mc_ratio > 0.1)),
  largest_mc_ratio = c(max(comparisons_a_20$mc_ratio), if (nrow(next_step)) max(next_step$mc_ratio) else NA_real_,
    comparison_b_20$mc_ratio, precise$mc_ratio),
  content = c(precision_a_20$table[check == "content", status], content_a_next,
    precision_b_20$table[check == "content", status], precise$content),
  assessment = c(csdg_assess(precision_a_20)$label, assessment_of(c(content_a_next, others_a)),
    csdg_assess(precision_b_20)$label, sprintf("%s (exploratory)", precise$assessment))
)
stopifnot(length(others_b) > 0L)
stopifnot(identical(precision_a_20$criteria$mc_precision, 0.1))

num = function(x, digits = 4L) formatC(signif(x, digits), digits = digits, format = "fg", flag = "#")
interval = function(estimate, lower, upper) sprintf("%s [%s, %s]", num(estimate), num(lower), num(upper))
largest_other = content_a$largest_other
largest_ratio_a = comparisons_a_20[which.max(mc_ratio)]
# The weakest comparison of each named item by the interval rule (smallest lower bound).
margins_a_interval = check_a_interval$details$content$xgboost$margins
next_step_text = if (nrow(next_step)) {
  paste(sprintf("%s %s [%s, %s], ratio %s, %s", next_step$comparison, num(next_step$estimate), num(next_step$lower),
    num(next_step$upper), num(next_step$mc_ratio, 3L), next_step$status), collapse = "; ")
} else {
  "none needed"
}
precise_plain = precise_summary[n_permutations == 500L & startsWith(criterion, "standard error not doubled")]
stopifnot(nrow(precise_plain) == 1L, nrow(precision_summary) == 4L)
# Report the estimates from this run. No results from earlier releases are embedded here.
comparison = data.table(
  quantity = c(
    "respondents (rows of the task)", "items",
    "held-out log loss, XGBoost", "held-out log loss, model without predictors",
    "minimum importance and smallest relevant difference (1% of the improvement)",
    "statement (a): mean PFI of self-rated health (A2)", "statement (a): mean PFI of depressiveness (D2)",
    "statement (a): mean PFI of the largest other item",
    "statement (a): weakest comparison A2 - 2 x other item (of 25), corrected 95% interval (SE doubled)",
    "statement (a): weakest comparison D2 - 2 x other item (of 25), corrected 95% interval (SE doubled)",
    "statement (a): smallest ratio to the largest other item of the fold, A2",
    "statement (a): smallest ratio to the largest other item of the fold, D2",
    "statement (a): folds that reproduce the claim (stability, G5)",
    "statement (a), interval rule alone (mc_precision = NULL): assessment",
    "statement (a), precision rule, 20 permutations: comparisons with Monte Carlo SE above 0.1 x doubled SE",
    "statement (a), default criteria (interval and precision rule), 20 permutations: assessment",
    "statement (a), precision rule, next step (500 permutations per fold of their items): these comparisons",
    "statement (a), precision rule after the next step: assessment",
    "stronger claim: mean difference A2 - D2, corrected 95% interval (SE doubled)",
    "stronger claim: content (G2)",
    "stronger claim: folds with A2 > D2 (stability, G5)",
    "stronger claim: assessment",
    "stronger claim: assessment by the same rule from the stored permutations of the primary run",
    "stronger claim: further sets of 20 permutations per fold with the claim met",
    "stronger claim, 500 permutations per fold: mean difference A2 - D2, corrected 95% interval (SE doubled)",
    "stronger claim, 500 permutations per fold: folds with A2 > D2; failing folds",
    "stronger claim, 500 permutations per fold: assessment",
    "stronger claim, 500 permutations per fold, SE not doubled: assessment",
    "stronger claim, precision rule, 20 permutations: Monte Carlo SE over doubled SE; assessment",
    "stronger claim, precision rule, 500 permutations per fold of A2 and D2: Monte Carlo SE over doubled SE; assessment",
    "stronger claim, every fitted model: uncertainty of the reversal in fold 9"
  ),
  result = c(
    format(task$nrow, big.mark = ","), as.character(length(task$feature_names)), num(improvement$loss),
    num(improvement$loss_baseline), num(delta_default), num(content_a$averages[["A2"]]),
    num(content_a$averages[["D2"]]), sprintf("%s (%s)", num(content_a$averages[[largest_other]]), largest_other),
    with(margins_a_interval[predictor == "A2"], sprintf("[%s, %s] (%s)", num(lower), num(upper), versus)),
    with(margins_a_interval[predictor == "D2"], sprintf("[%s, %s] (%s)", num(lower), num(upper), versus)),
    num(min(fold_ratios$ratio_A2)), num(min(fold_ratios$ratio_D2)),
    sprintf("%d of %d (%s)", stability_a$n_holds, stability_a$K, stability_a$status),
    csdg_assess(check_a_interval)$label,
    sprintf("%d of %d (largest ratio %s, %s - %s x %s)", nrow(imprecise), nrow(comparisons_a_20),
      num(largest_ratio_a$mc_ratio, 3L), largest_ratio_a$predictor, format(largest_ratio_a$factor),
      largest_ratio_a$versus),
    sprintf("%s (content %s)", precision_summary$assessment[[1L]], precision_summary$content[[1L]]),
    next_step_text,
    sprintf("%s (content %s)", precision_summary$assessment[[2L]], precision_summary$content[[2L]]),
    with(content_b$margins, interval(estimate, lower, upper)),
    sprintf("%s (lower bound %s, %s %s)", content_b$status, num(content_b$margins$lower),
      if (content_b$margins$lower >= delta_default) "above" else "below", num(delta_default)),
    sprintf("%d of %d (%s)", stability_b$n_holds, stability_b$K, stability_b$status), assessment_b$label,
    sprintf("%s; difference %s; %d of %d folds", primary$assessment, interval(primary$difference, primary$lower,
      primary$upper), primary$folds_A2_larger, fits$K),
    sprintf("%d of %d (lower bound from %s to %s)", sum(reruns$assessment == "met"), nrow(reruns),
      num(min(reruns$lower)), num(max(reruns$lower))),
    interval(precise$difference, precise$lower, precise$upper),
    sprintf("%d of %d; %d failing", precise$folds_A2_larger, fits$K, precise$folds_failing),
    sprintf("%s (content %s, stability %s)", precise$assessment, precise$content, precise$stability),
    sprintf("%s (content %s, lower bound %s)", precise_plain$assessment, precise_plain$content,
      num(precise_plain$lower)),
    sprintf("%s; %s (content %s)", num(precision_summary$largest_mc_ratio[[3L]], 3L), precision_summary$assessment[[3L]],
      precision_summary$content[[3L]]),
    sprintf("%s; %s (content %s)", num(precision_summary$largest_mc_ratio[[4L]], 3L), precision_summary$assessment[[4L]],
      precision_summary$content[[4L]]),
    sprintf("%s (500 permutations) versus a held-out bootstrap SE of %s: %s SEs", num(-boot9$difference_500),
      num(boot9$bootstrap_se), num(abs(boot9$z), 3L))
  )
)

# ---- Aggregate outputs ----

options(width = 150L)
sink(file.path(output_dir, "package_check.txt"), split = TRUE)
cat(sprintf("SHILD claim assessments with mlr3autoiml %s (analysis/shild/package_check.R)\n\n",
  packageVersion("mlr3autoiml")))
cat("== Fits ==\n")
print(fits)
cat(sprintf("\nHeld-out log loss (mean over folds): XGBoost %s, model without predictors %s, improvement %s.\n",
  num(improvement$loss), num(improvement$loss_baseline), num(improvement$improvement)))
cat("Per fold, with the stored fold scores of the primary run:\n")
print(performance, digits = 6L)
cat(sprintf("Largest absolute difference from the primary run: XGBoost %.2g, model without predictors %.2g.\n\n",
  max(abs(performance$loss - performance$primary_loss)),
  max(abs(performance$loss_baseline - performance$primary_loss_baseline))))
cat("== Held-out PFI ==\n")
print(imp, n = 8L)
cat("\nMean PFI over folds compared with the primary run (20 permutations per item and fold in both; z: fold\n",
  "difference divided by its Monte Carlo standard error):\n", sep = "")
print(pfi_items[1:8], digits = 4L)
cat(sprintf(paste("Largest |z| over all 27 items and 10 folds: %.2f; %d item-fold pairs without permutation",
  "variation in either run (PFI 0 in every permutation) have no z.\n\n"), max_abs(pfi_both$z), sum(is.na(pfi_both$z))))
cat("== Statement (a) ==\n")
print(claim_a)
cat("\n")
print(check_a)
cat("\n")
print(assessment_a)
cat("\nContent (G2): the comparisons of A2 and D2 with each other item (PFI of the named item minus twice that of\n",
  "the other item), the five with the smallest lower limits of the corrected 95% interval with the standard error\n",
  "doubled (se: corrected standard error before doubling; mc_ratio: Monte Carlo SE over the doubled SE):\n", sep = "")
print(content_a$comparisons[order(lower)][1:5, .(predictor, versus, estimate, lower, upper, se, mc_se, mc_ratio,
  mc_threshold, status)], digits = 4L)
status_counts = function(statuses) paste(sprintf("%d %s", as.integer(table(statuses)), names(table(statuses))),
  collapse = ", ")
cat(sprintf("Status of the %d comparisons: %s with the default criteria; %s with the interval rule alone.\n",
  nrow(content_a$comparisons), status_counts(content_a$comparisons$status),
  status_counts(check_a_interval$details$content$xgboost$comparisons$status)))
cat("\nStatement (a) with the interval rule alone (mc_precision = NULL):\n")
print(csdg_assess(check_a_interval))
cat("\nPer fold: PFI of A2 and D2 divided by the largest other item of the fold, and A2 minus D2:\n")
print(fold_ratios, digits = 4L)
cat("\n== Stronger claim ==\n")
print(claim_b)
cat("\n")
print(check_b)
cat("\n")
print(assessment_b)
cat("\nPer fold: A2 minus D2, Monte Carlo threshold, and class of the fold (stability, G5):\n")
print(stability_b$folds[, .(fold = iteration, difference = d, mc_se = se, threshold, class)], digits = 4L)
cat("\n== Stronger claim on other permutations of the same fold models ==\n")
cat(sprintf(paste("Rule of csdg_check() (smallest relevant difference %s, minimum importance %s, at least %d of %d",
  "folds, standard error doubled) applied to\nthe primary run's stored permutations and to %d further sets of 20",
  "permutations per fold:\n"), num(delta_default), num(tau), need_default, fits$K, nrow(reruns)))
print(permutation_sets, digits = 4L, nrows = 100L)
cat(sprintf("Further sets: met in %d of %d, unresolved in %d.\n", sum(reruns$assessment == "met"), nrow(reruns),
  sum(reruns$assessment == "unresolved")))
cat("\n== Stronger claim with 500 permutations per item and fold ==\n")
cat(sprintf("%s; cross-check: %s.\n", estimates[[1L]]$label, estimates[[2L]]$label))
cat("Per fold (threshold: t(.975, R - 1) x SE; holm_threshold: t(1 - .025/10, R - 1) x SE, as in Supplement D and in\n",
  "the rule of csdg_check() for the largest reversal when every fold is required; class under the default criteria):\n",
  sep = "")
print(precise_folds[, -"estimate"], digits = 4L, nrows = 100L)
cat(sprintf("Fold 9, 500 permutations: difference %s, SE %s, per-fold threshold %s, Holm threshold %s.\n",
  num(fold9$difference), num(fold9$mc_se), num(fold9$threshold), num(fold9$holm_threshold)))
cat("\nAssessment under the default and neighboring criteria (one criterion varied at a time):\n")
print(precise_summary[, .(n_permutations, criterion, smallest_relevant_difference, folds_required, difference, lower,
  upper, sd_fold_differences, folds_A2_larger, folds_failing, content, minimum_importance, stability, assessment)],
  digits = 4L, nrows = 100L)
cat("\n== Held-out sampling uncertainty of the fold differences (fold models held fixed) ==\n")
cat(sprintf(paste("Stratified bootstrap of each fold's held-out respondents (B = %d), PFI difference A2 - D2 with %d",
  "permutations per item\non each resample; z: difference of the 500-permutation run divided by the bootstrap SE;",
  "beyond_1_96 and beyond_holm_2_81:\n|z| above 1.96 and above %s (Holm for 10 folds):\n"), B, R_boot,
  num(stats::qnorm(1 - 0.025 / fits$K), 3L)))
print(fold_bootstrap, digits = 4L)
cat(sprintf(paste("Fold 9: difference %s (500 permutations), bootstrap SE %s (%s without the Monte Carlo error of",
  "%d permutations),\n95%% percentile interval [%s, %s]; the reversal is %s bootstrap SEs, %s 1.96 and %s 2.81.\n"),
  num(boot9$difference_500), num(boot9$bootstrap_se), num(boot9$bootstrap_se_without_mc), R_boot, num(boot9$lower),
  num(boot9$upper), num(abs(boot9$z), 3L), if (boot9$beyond_1_96) "above" else "below",
  if (boot9$beyond_holm_2_81) "above" else "below"))
cat(sprintf("SD of the fold differences (500 permutations): %s.\n", num(precise$sd_fold_differences)))
cat("\n== Monte Carlo precision rule (default of csdg_check(), mc_precision = 0.1) ==\n")
cat(sprintf(paste("Statement (a) and the stronger claim with the 20 permutations of csdg_importance(), then the next",
  "step: 500 permutations per fold\nof the items of the comparisons above the bound (csdg_fold_pfi(), seed %d, %.1f",
  "minutes; for the stronger claim, the 500 permutations of A2\nand D2 above); mc_ratio: Monte Carlo SE of a",
  "comparison over its doubled SE:\n"), precision_seed, minutes_500))
print(precision_summary, digits = 4L)
cat("\nStatement (a), 20 permutations: the comparisons with the largest mc_ratio:\n")
print(comparisons_a_20[order(-mc_ratio)][1:5, .(predictor, versus, estimate, lower, upper, se, mc_se, mc_ratio,
  status, reason)], digits = 4L)
cat("\nStatement (a), next step: the comparisons above the bound with 500 permutations per fold of their items:\n")
print(next_step, digits = 4L)
cat("\n== Summary of this run ==\n")
print(comparison, nrows = nrow(comparison))
sink()

fwrite(as.data.table(check_a), file.path(output_dir, "check_statement_a.csv"))
fwrite(as.data.table(check_b), file.path(output_dir, "check_stronger_claim.csv"))
fwrite(content_a$comparisons, file.path(output_dir, "statement_a_comparisons.csv"))
fwrite(as.data.table(imp, interval = TRUE)[learner == "xgboost"], file.path(output_dir, "importance_xgboost.csv"))
fwrite(comparison, file.path(output_dir, "assessment_summary.csv"))
fwrite(permutation_sets, file.path(output_dir, "stronger_claim_permutations.csv"))
fwrite(precise_folds, file.path(output_dir, "stronger_claim_precise_folds.csv"))
fwrite(precise_summary, file.path(output_dir, "stronger_claim_precise_summary.csv"))
fwrite(fold_bootstrap, file.path(output_dir, "stronger_claim_fold_bootstrap.csv"))
fwrite(precision_summary, file.path(output_dir, "precision_rule_summary.csv"))
fwrite(as.data.table(check_a_interval), file.path(output_dir, "check_statement_a_interval_rule.csv"))
fwrite(next_step, file.path(output_dir, "precision_rule_next_step.csv"))
for (path in exports) {
  stopifnot(file.copy(path, output_dir, recursive = TRUE, overwrite = TRUE))
}
report_file = file.path(output_dir, "package_check.txt")
writeLines(trimws(readLines(report_file), which = "right"), report_file)
writeLines(trimws(capture.output(sessionInfo()), which = "right"), file.path(output_dir, "sessionInfo.txt"))
message(sprintf("Runtime: %.1f minutes", as.numeric(difftime(Sys.time(), started, units = "mins"))))
