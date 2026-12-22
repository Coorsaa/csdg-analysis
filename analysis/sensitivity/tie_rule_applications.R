# The tie rule of the article (main-text Step 4) applied to every comparison of the applications that it covers: a
# comparison without a ratio margin (order; top-k, including top-1) between two single predictors that predict each
# other with a pairwise R^2 of at least .16. The final rule (default, --tie-rule=ratio) decides such a comparison by the
# two mirrored contrasts with the tripled standard error. Exactly one interval must clear the smallest relevant
# difference, and the corresponding predictor must have a positive and strictly larger mean PFI. Otherwise the
# order remains open. The earlier rule (every such comparison open) and no tie
# rule (the comparison's own interval with the factor 3) are reported alongside. Comparisons that involve a group and
# LOCO comparisons are outside the tie rule; cross-fitted intervals are outside both rules.
#
# Computed from stored fold-level aggregates only (no data, no refitting); the stored results stay unchanged:
#   SHILD stronger claim     analysis/shild/results/round6/pfi_comparisons.csv (the ratio comparisons are those of
#                            Statement [a], self-rated health minus twice another item, with the factor 3), checked
#                            against the fold values of claim_extensions/importance_fold_pfi.csv (primary run) and
#                            round6/pfi_fold_item_repeated_cv.csv (10 x 10); the reverse comparisons from the same.
#   K1 (Khan et al., 2024)   analysis/sensitivity/results/khan_k1_brier_{comparisons,folds,summary}.csv and, for the
#                            ratio comparisons, the optional --k1-fold-file=<path> from a new khan_k1_brier.R run.
#                            The original analysis lacked these fold values. Without the option the comparison
#                            uses its exact estimate and the largest standard error that any correlation of the fold
#                            values allows, se(A2 - 2X) <= 2 se(A2 - X) + se(A2) (a conservative interval).
#   PISA C1, C2, C2 with the complete family, the plausible-value claim (the C1 comparisons in the exploratory sample)
#                            analysis/pisa/results/ses_reanalysis/{exploratory,confirmatory}/pfi_fold.csv and
#                            without_spain/{exploratory,confirmatory}/pfi_fold.csv, with the stored intervals of
#                            analysis/pisa/results/posthoc_intervals/comparisons.csv.
#   PISA model agreement     the same exploratory pfi_fold.csv, complete family as one unit (34 units), four learners.
#   PISA tuned learners      analysis/pisa/results/tuned_learners_budget100/pfi_fold.csv and comparison/*.csv
#                            (100 evaluations; analogues of C1, C2, and the second exploratory claim).
# Intervals as in the article: SHILD and K1, the corrected resampled t interval of the fold values (10 folds; 10 x 10
# with the variance (1/K + n_test/n_train) s^2, and the variance of Bouckaert and Frank as reported); PISA, Rubin's rules
# across the 10 plausible values with the within-imputation standard error multiplied by the factor of the interval
# rule and the degrees of freedom of Barnard and Rubin (1999; complete-data df K - 1 = 4), with the fold-level corrected
# interval of the five fold values (each averaged over the plausible values) reported alongside. Statuses: SHILD and K1
# as csdg_check() (beyond Monte Carlo error and the interval above the smallest relevant difference); PISA as
# analysis/pisa/posthoc_intervals.R (lower limit above the smallest relevant difference).
#
# Only aggregate tables are written, to analysis/sensitivity/results/tie_rule_applications/ (with --tie-rule=open or
# none, to tie_rule_applications_<mode>/):
#   comparisons.csv          every covered comparison: pair R^2, own interval (factor 3), forward and reverse ratio
#                            intervals (factor 3), status under each rule
#   claims.csv               claims and properties: status under each rule
#   model_agreement.csv      units certainly inside or outside a learner's top five, under each rule
#   robustness_factors.csv   for each status that decides a claim or that the final rule changes: the pair R^2 and
#                            the largest factor of the standard error at which the status still holds
#   tie_rule_applications.txt, sessionInfo.txt
#
# Usage (from the repository root): Rscript analysis/sensitivity/tie_rule_applications.R [--tie-rule=ratio|open|none]
# Runtime: under a minute on one core.

suppressPackageStartupMessages(library(data.table))
setDTthreads(1L)
options(width = 200, datatable.print.nrows = 200)
args = commandArgs(trailingOnly = TRUE)
root = normalizePath(".", mustWork = TRUE)
source(file.path(root, "analysis/shared/interval_rule.R"), local = FALSE)
rule = .interval_rule(character())
stopifnot(identical(rule$mode, "graded"))
tie = .tie_rule(args)
modes = c("none", "open", "ratio")
tie_of = lapply(stats::setNames(modes, modes), function(m) .tie_rule(paste0("--tie-rule=", m)))
k1_option = grep("^--k1-fold-file=", args, value = TRUE)
stopifnot(length(k1_option) <= 1L)
k1_exact = length(k1_option) == 1L
if (k1_exact) k1_fold_file = normalizePath(sub("^--k1-fold-file=", "", k1_option), mustWork = TRUE)
output_dir = file.path(root, "analysis/sensitivity/results",
  if (identical(tie$mode, "ratio")) "tie_rule_applications" else paste0("tie_rule_applications_", tie$mode))
if (k1_exact) output_dir = paste0(output_dir, "_k1_exact")
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
report = file.path(output_dir, "tie_rule_applications.txt")
sink(report)
say = function(...) cat(sprintf(...), "\n", sep = "")
base_status = function(s) sub(" \\(.*$", "", s)
worst = function(s) {
  s = base_status(s)
  if (any(s == "contradicted")) "contradicted" else if (any(s == "open")) "open" else "supported"
}
fmt = function(x, digits = 4L) formatC(x, digits = digits, format = "f")
interval_text = function(e, l, u, digits = 4L) sprintf("%s [%s, %s]", fmt(e, digits), fmt(l, digits), fmt(u, digits))
comparison_rows = list()
claim_rows = list()
add_claim = function(...) claim_rows[[length(claim_rows) + 1L]] <<- data.table(...)
# Statuses of a covered comparison under the three rules (`forward`, `reverse`, `own`: statuses of the ratio
# comparisons and of its own interval).
statuses = function(forward, reverse, own, f, r) {
  as.data.table(lapply(tie_of, function(t) .tie_rule_status(forward, reverse, own, t, f, r)))[,
    stats::setNames(.SD, paste0("status_", modes))]
}
say("Tie rule (selected mode: %s); ratio comparisons with the factor %d and the standard error tripled.", tie$mode,
  tie$ratio)

# ======================================================================================================================
# SHILD: the stronger claim ("Self-rated health is the most important item"), XGBoost, log loss
# ======================================================================================================================

say("\n== SHILD stronger claim (top-1; A2 minus each of the 26 other items)")
sh = file.path(root, "analysis/shild/results")
cmp = fread(file.path(sh, "round6/pfi_comparisons.csv"))
losses = fread(file.path(sh, "round6/pfi_fold_losses.csv"))
q_t = function(df) stats::qt(0.975, df)
# Margin status of csdg_check() (as round6_checks.R): beyond Monte Carlo error and the interval beyond the margin.
margin_status = function(estimate, lower, upper, mc_threshold, delta, strict) {
  point = if (strict) estimate > 0 else estimate >= 0
  beyond = abs(estimate) > mc_threshold
  fifelse(!point & beyond & upper <= -delta, "contradicted", fifelse(point & beyond & lower >= delta, "supported",
    fifelse(lower >= -delta & upper <= delta, "open (negligible difference)", "open")))
}
# Corrected interval of fold values (first_term 1/(rK) or 1/K), factor 3 (R^2 >= .16), with Monte Carlo threshold.
shild_ratio = function(P, M, j, l, ratio, delta, first_term, R = 20L, folds = 10L) {
  values = P[, j] - 2 * P[, l]
  se = sqrt((first_term + ratio) * stats::var(values))
  mc_se = sqrt(sum(M[, j]^2 + 4 * M[, l]^2)) / length(values)
  est = mean(values)
  lower = est - q_t(folds - 1L) * 3 * se
  upper = est + q_t(folds - 1L) * 3 * se
  data.table(estimate = est, se = se, lower = lower, upper = upper, mc_se = mc_se,
    status = margin_status(est, lower, upper, q_t(R - 1L) * mc_se, delta, strict = FALSE))
}
as_matrices = function(x) {
  x[, fit := sprintf("%02d-%02d", repetition, fold)]
  P = as.matrix(dcast(x, fit ~ item, value.var = "pfi")[, -1L])
  M = as.matrix(dcast(x, fit ~ item, value.var = "mc_se")[, -1L])
  list(P = P, M = M)
}
primary = fread(file.path(sh, "claim_extensions/importance_fold_pfi.csv"))[, repetition := 0L]
repeated = fread(file.path(sh, "round6/pfi_fold_item_repeated_cv.csv"))
perf0 = losses[repetition == 0L]
perf1 = losses[repetition > 0L]
fold_data = list(
  "primary run, 2 x 10 permutations pooled" = c(as_matrices(primary[, .(repetition, fold, item, pfi, mc_se)]),
    list(ratio = mean(perf0$n_test) / mean(perf0$n_train), delta = 0.01 * mean(perf0$loss_baseline - perf0$loss),
      first_term = 1 / 10)),
  "csdg_importance(), 20 permutations; variance 1/K + n_test/n_train" = c(as_matrices(repeated[,
    .(repetition, fold, item, pfi, mc_se)]), list(ratio = mean(perf1$n_test) / mean(perf1$n_train),
    delta = 0.01 * mean(perf1$loss_baseline - perf1$loss), first_term = 1 / 10)),
  "csdg_importance(), 20 permutations; variance 1/(rK) + n_test/n_train (comparison)" = c(as_matrices(repeated[,
    .(repetition, fold, item, pfi, mc_se)]), list(ratio = mean(perf1$n_test) / mean(perf1$n_train),
    delta = 0.01 * mean(perf1$loss_baseline - perf1$loss), first_term = 1 / 100)))
stronger = cmp[claim == "stronger_claim"]
ratio_a = cmp[claim == "statement_a" & predictor == "A2", .(design, source, versus, f_estimate = estimate,
  f_lower = lower, f_upper = upper, f_factor = se_factor, f_status = status)]
stronger = merge(stronger, ratio_a, by = c("design", "source", "versus"), all.x = TRUE)
stronger[, covered := .tie_rule_applies(pair_r2, factor, TRUE, tie_of$ratio)]
stopifnot(all(!is.na(stronger[covered == TRUE, f_status])), all(stronger[covered == TRUE, f_factor] == 3))
# Reverse ratio comparison (the other item minus twice self-rated health): estimate from the identity
# (X - 2 A2) = (A2 - 2X) - 3 (A2 - X); interval from the fold values where they are stored.
stronger[covered == TRUE, `:=`(r_estimate = f_estimate - 3 * estimate, r_lower = NA_real_, r_upper = NA_real_,
  r_status = fifelse(f_estimate - 3 * estimate < 0, "open", NA_character_))]
for (i in which(stronger$covered)) {
  fd = fold_data[[stronger$source[[i]]]]
  if (is.null(fd)) next
  fwd = shild_ratio(fd$P, fd$M, "A2", stronger$versus[[i]], fd$ratio, fd$delta, fd$first_term)
  rev = shild_ratio(fd$P, fd$M, stronger$versus[[i]], "A2", fd$ratio, fd$delta, fd$first_term)
  stopifnot(abs(fwd$estimate - stronger$f_estimate[[i]]) < 1e-10, abs(fwd$lower - stronger$f_lower[[i]]) < 1e-8,
    fwd$status == stronger$f_status[[i]], abs(rev$estimate - stronger$r_estimate[[i]]) < 1e-10)
  set(stronger, i, c("r_lower", "r_upper", "r_status"), list(rev$lower, rev$upper, rev$status))
}
stronger[, status_own := status]
stronger = cbind(stronger, stronger[, statuses(fifelse(covered, f_status, NA_character_),
  fifelse(covered, r_status, NA_character_), status_own, f_estimate, r_estimate)])
for (m in modes) stronger[covered == FALSE, (paste0("status_", m)) := status_own]
say("Covered comparisons (factor 1, pairwise R^2 >= .16); own interval with the factor 3; ratio A2 - 2X and X - 2 A2:")
print(stronger[covered == TRUE, .(source = substr(source, 1, 40), versus, r2 = round(pair_r2, 3),
  own = interval_text(estimate, lower, upper), ratio = interval_text(f_estimate, f_lower, f_upper),
  reverse = if (all(is.na(r_lower))) fmt(r_estimate) else interval_text(r_estimate, r_lower, r_upper),
  status_none, status_open, status_ratio)])
comparison_rows$shild = stronger[covered == TRUE, .(application = "SHILD", claim = "stronger claim",
  version = sprintf("%s; %s", design, source), learner = "xgboost", a = predictor, b = versus, pair_r2,
  interval = "corrected resampled t", own_estimate = estimate, own_lower = lower, own_upper = upper, factor = se_factor,
  ratio_estimate = f_estimate, ratio_lower = f_lower, ratio_upper = f_upper, ratio_status = f_status,
  reverse_estimate = r_estimate, reverse_lower = r_lower, reverse_upper = r_upper, reverse_status = r_status,
  srd = NA_real_, status_none, status_open, status_ratio)]
sc = stronger[, c(list(n = .N, n_covered = sum(covered)),
  lapply(stats::setNames(paste0("status_", modes), paste0("supported_", modes)), function(v) sum(base_status(get(v)) ==
    "supported")),
  lapply(stats::setNames(paste0("status_", modes), paste0("content_", modes)), function(v) worst(get(v))),
  list(not_supported_ratio = paste(versus[base_status(status_ratio) != "supported"], collapse = " "))),
  by = .(design, source)]
print(sc[, -1L])
for (i in seq_len(nrow(sc))) add_claim(application = "SHILD", claim = "stronger claim",
  property = sprintf("G2 content, %s; %s", sc$design[[i]], sc$source[[i]]),
  status_none = sc$content_none[[i]], status_open = sc$content_open[[i]], status_ratio = sc$content_ratio[[i]],
  detail = sprintf("supported comparisons %d / %d / %d of %d (none/open/ratio); not supported under the ratio rule: %s",
    sc$supported_none[[i]], sc$supported_open[[i]], sc$supported_ratio[[i]], sc$n[[i]], sc$not_supported_ratio[[i]]))
say("Under the ratio rule the only comparison that is not supported is A2 - D2 (pair R^2 %.3f, factor 2, outside the tie rule).",
  stronger[versus == "D2", pair_r2][[1L]])

# ======================================================================================================================
# K1 (Khan et al., 2024): random forest, Brier score (the claim) and clipped log loss (context)
# ======================================================================================================================

say("\n== K1 (Khan et al.): random forest, A2 minus each other item")
ks = file.path(root, "analysis/sensitivity/results")
k1 = fread(file.path(ks, "khan_k1_brier_comparisons.csv"))
k1_folds = fread(file.path(ks, "khan_k1_brier_folds.csv"))
k1_summary = fread(file.path(ks, "khan_k1_brier_summary.csv"))
ratio_k1 = mean(perf0$n_test) / mean(perf0$n_train)  # the 10 folds of the article
k1 = merge(k1, k1_summary[, .(loss, delta = smallest_relevant_difference, mean_A2 = mean_pfi_A2)], by = "loss")
se_A2 = k1_folds[, .(se_A2 = sqrt((1 / .N + ratio_k1) * stats::var(pfi_A2)), mean_A2_folds = mean(pfi_A2)), by = loss]
k1 = merge(k1, se_A2, by = "loss")
stopifnot(all(abs(k1$mean_A2 - k1$mean_A2_folds) < 1e-12))
k1[, covered := .tie_rule_applies(pair_r2, 1, TRUE, tie_of$ratio)]
# Ratio comparison A2 - 2X: exact estimate 2 (A2 - X) - A2. Its fold-level variance is 2 Var(A2 - X) - Var(A2) +
# 2 Var(X) (an identity), and Var(X), not stored, lies between (sd(A2) - sd(A2 - X))^2 and (sd(A2) + sd(A2 - X))^2, so
# the standard error lies between |se(A2) - se(A2 - X)| ... and 2 se(A2 - X) + se(A2); the conservative interval uses the
# largest. `x_sd_critical`: the fold-level SD of X above which the lower limit of the ratio interval falls below the
# smallest relevant difference. Monte Carlo standard error from the shares of the two units.
k1[, `:=`(f_estimate = 2 * estimate - mean_A2, f_mc_se = sqrt(mc_share_A2 * mc_se^2 + 4 * (1 - mc_share_A2) * mc_se^2))]
k1[, `:=`(f_se_bound = 2 * se + se_A2, f_se_min = sqrt(pmax(0, 2 * se^2 - se_A2^2 + 2 * (se_A2 - se)^2)))]
k1[, `:=`(f_lower = f_estimate - q_t(9L) * 3 * f_se_bound, f_upper = f_estimate + q_t(9L) * 3 * f_se_bound,
  f_lower_narrowest = f_estimate - q_t(9L) * 3 * f_se_min)]
k1[, x_sd_critical := sqrt(pmax(0, (((f_estimate - delta) / (q_t(9L) * 3))^2 - 2 * se^2 + se_A2^2) / 2)) /
  sqrt(1 / 10 + ratio_k1)]
k1[, `:=`(x_sd_max = (se_A2 + se) / sqrt(1 / 10 + ratio_k1), x_sd_min = abs(se_A2 - se) / sqrt(1 / 10 + ratio_k1),
  x_mc_se_fold = sqrt((1 - mc_share_A2) * mc_se^2) * sqrt(10))]
k1[, f_status := margin_status(f_estimate, f_lower, f_upper, q_t(pmin(n_permutations_A2, n_permutations_other) - 1L) *
  f_mc_se, delta, strict = FALSE)]
# Reverse X - 2 A2: estimate -(A2 - X) - A2, below zero, so it cannot be supported.
k1[, `:=`(r_estimate = -estimate - mean_A2)]
k1[, r_status := fifelse(r_estimate < delta, "open", NA_character_)]
# A new run of analysis/sensitivity/khan_k1_brier.R also saves khan_k1_brier_fold_pfi.csv. An optional
# sensitivity check can use these newly available values. The values after the Monte Carlo rule are those
# of the stored comparisons, which they must reproduce (estimate, standard error, Monte Carlo standard error). The bounds
# above are kept as f_*_bound.
k1[, `:=`(f_lower_bound = f_lower, f_upper_bound = f_upper, f_status_bound = f_status, f_se = NA_real_,
  f_precision_ratio = NA_real_, r_lower = NA_real_, r_upper = NA_real_)]
if (k1_exact) {
  fp = fread(k1_fold_file)[stage == "after the Monte Carlo rule"]
  exact_cols = c("f_estimate", "f_se", "f_lower", "f_upper", "f_mc_se", "f_precision_ratio", "f_status", "r_estimate",
    "r_lower", "r_upper", "r_status")
  for (i in seq_len(nrow(k1))) {
    v = fp[loss == k1$loss[[i]]]
    a = v[unit == "A2"][order(fold)]
    x = v[unit == k1$other[[i]]][order(fold)]
    stopifnot(nrow(a) == 10L, identical(a$fold, x$fold))
    ratio = v$ratio_test_train[[1L]]
    R = min(a$n_permutations, x$n_permutations)
    ci = function(values, f, mc_se) {
      se = sqrt((1 / length(values) + ratio) * stats::var(values))
      e = mean(values)
      list(e = e, se = se, lo = e - q_t(length(values) - 1L) * f * se, hi = e + q_t(length(values) - 1L) * f * se,
        mc_se = mc_se, thr = q_t(R - 1L) * mc_se, pr = mc_se / (0.1 * 2 * se))
    }
    own = ci(a$pfi - x$pfi, k1$se_factor[[i]], sqrt(sum(a$mc_se^2) + sum(x$mc_se^2)) / 10)
    stopifnot(abs(own$e - k1$estimate[[i]]) < 1e-12, abs(own$se / k1$se[[i]] - 1) < 1e-9,
      abs(own$mc_se / k1$mc_se[[i]] - 1) < 1e-9)
    fw = ci(a$pfi - 2 * x$pfi, 3, sqrt(sum(a$mc_se^2) + 4 * sum(x$mc_se^2)) / 10)
    rv = ci(x$pfi - 2 * a$pfi, 3, sqrt(4 * sum(a$mc_se^2) + sum(x$mc_se^2)) / 10)
    # The Monte Carlo rule: a ratio comparison whose Monte Carlo ratio exceeds 1 is open until 500 permutations.
    st = function(r) if (r$pr > 1) "open (Monte Carlo rule)" else margin_status(r$e, r$lo, r$hi, r$thr, k1$delta[[i]],
      strict = FALSE)
    set(k1, i, exact_cols, list(fw$e, fw$se, fw$lo, fw$hi, fw$mc_se, fw$pr, st(fw), rv$e, rv$lo, rv$hi, st(rv)))
  }
  stopifnot(all(abs(k1$f_estimate - (2 * k1$estimate - k1$mean_A2)) < 1e-12))
}
say("K1 ratio comparisons: %s", if (k1_exact) "exact, from the fold-level PFI of every item (khan_k1_brier_fold_values)"
  else "bounds only (the fold values of the other items are not stored)")
k1[, status_own := status]
k1 = cbind(k1, k1[, statuses(fifelse(covered, f_status, NA_character_), fifelse(covered, r_status, NA_character_),
  status_own, f_estimate, r_estimate)])
for (m in modes) k1[covered == FALSE, (paste0("status_", m)) := status_own]
print(k1[covered == TRUE, .(loss, other, r2 = round(pair_r2, 3), own = interval_text(estimate, lower, upper),
  ratio = if (k1_exact) interval_text(f_estimate, f_lower, f_upper) else NA_character_,
  ratio_mc = if (k1_exact) round(f_precision_ratio, 2) else NA_real_,
  ratio_conservative_bound = interval_text(f_estimate, f_lower_bound, f_upper_bound),
  ratio_narrowest_lower = fmt(f_lower_narrowest),
  reverse = if (k1_exact) interval_text(r_estimate, r_lower, r_upper) else fmt(r_estimate), delta = fmt(delta, 5),
  status_none, status_open, status_ratio)])
say("Fold-level SD of the other item that would leave the ratio comparison open (critical), against the range the stored")
say("aggregates allow and the item's own Monte Carlo standard error per fold (the fold values of X are not stored):")
print(k1[covered == TRUE, .(loss, other, x_sd_critical = signif(x_sd_critical, 3), x_sd_min = signif(x_sd_min, 3),
  x_sd_max = signif(x_sd_max, 3), x_mc_se_per_fold = signif(x_mc_se_fold, 3))])
comparison_rows$k1 = k1[covered == TRUE, .(application = "SHILD (K1, Khan et al.)", claim = "K1",
  version = sprintf("%s (%s)", loss, fifelse(loss == "brier", "the claim", "context")), learner = "random_forest",
  a = "A2", b = other, pair_r2, interval = if (k1_exact) "corrected resampled t (fold values of every item)" else
    "corrected resampled t; ratio with the largest standard error any fold correlation allows",
  own_estimate = estimate, own_lower = lower, own_upper = upper, factor = se_factor, ratio_estimate = f_estimate,
  ratio_lower = f_lower, ratio_upper = f_upper, ratio_status = f_status, reverse_estimate = r_estimate,
  reverse_lower = r_lower, reverse_upper = r_upper, reverse_status = r_status, srd = delta, status_none, status_open,
  status_ratio, ratio_lower_narrowest = f_lower_narrowest, ratio_lower_bound = f_lower_bound,
  ratio_monte_carlo_ratio = f_precision_ratio, other_fold_sd_critical = x_sd_critical, other_fold_sd_min = x_sd_min,
  other_fold_sd_max = x_sd_max)]
kc = k1[, c(list(n = .N), lapply(stats::setNames(paste0("status_", modes), modes), function(v) worst(get(v))),
  list(not_supported_ratio = paste(other[base_status(status_ratio) != "supported"], collapse = " "))), by = loss]
print(kc)
for (i in seq_len(nrow(kc))) add_claim(application = "SHILD (K1)", claim = sprintf("K1, %s", kc$loss[[i]]),
  property = "G2 content", status_none = kc$none[[i]], status_open = kc$open[[i]], status_ratio = kc$ratio[[i]],
  detail = sprintf("not supported under the ratio rule: %s", kc$not_supported_ratio[[i]]))

# ======================================================================================================================
# PISA: C1, C2, C2 with the complete family (initial learners; four samples), the plausible-value claim
# ======================================================================================================================

say("\n== PISA: C1, C2, C2 with the complete family; the plausible-value claim (C1 comparisons, exploratory sample)")
pisa = file.path(root, "analysis/pisa/results")
K = 5L
M = 10L
q4 = stats::qt(0.975, K - 1L)
groups = c("socioeconomic_joint_block", "ses_family", "homepos_family", "ses_components")
ses_family = c("ESCS", "HISEI", "PARED", "HOMEPOS", "WEALTH", "HEDRES", "CULTPOSS", "ICTRES")
group_members = list(socioeconomic_joint_block = c("ESCS", "HISEI", "HOMEPOS"), ses_family = ses_family,
  homepos_family = c("HOMEPOS", "WEALTH", "HEDRES", "CULTPOSS", "ICTRES"))
folder_of = c(exploratory = "ses_reanalysis/exploratory", confirmatory = "ses_reanalysis/confirmatory",
  exploratory_without_spain = "ses_reanalysis/without_spain/exploratory",
  confirmatory_without_spain = "ses_reanalysis/without_spain/confirmatory")
pisa_pfi = lapply(folder_of, function(f) fread(file.path(pisa, f, "pfi_fold.csv"))[design == "full",
  .(learner, outcome_id, fold, feature_group, importance)])
pisa_status = function(lower, upper, margin) fifelse(lower > margin, "supported", fifelse(upper < -margin,
  "contradicted", fifelse(lower >= -margin & upper <= margin, "open (negligible difference)", "open")))
# Ratio comparison of a over twice b within one learner: Rubin's rules (Barnard-Rubin df) and fold-level interval.
pisa_ratio = function(pfi, learner_id, a, b, srd, f = 3) {
  x = merge(pfi[learner == learner_id & feature_group == a, .(outcome_id, fold, va = importance)],
    pfi[learner == learner_id & feature_group == b, .(outcome_id, fold, vb = importance)], by = c("outcome_id", "fold"))
  stopifnot(nrow(x) == M * K)
  out = list()
  for (dir in c("forward", "reverse")) {
    tab = if (dir == "forward") x[, .(outcome_id, fold, d = va - 2 * vb)] else x[, .(outcome_id, fold, d = vb - 2 * va)]
    r = .rubin_interval(tab, f)
    fv = tab[, .(d = mean(d)), keyby = fold]$d
    se = sqrt((1 / K + 1 / (K - 1)) * stats::var(fv))
    out[[dir]] = data.table(estimate = r[["estimate"]], rubin_lower = r[["lower"]], rubin_upper = r[["upper"]],
      rubin_df = r[["df"]], rubin_lambda = r[["lambda"]], fold_lower = mean(fv) - f * q4 * se,
      fold_upper = mean(fv) + f * q4 * se)[, `:=`(status_rubin = pisa_status(rubin_lower, rubin_upper, srd),
      status_fold = pisa_status(fold_lower, fold_upper, srd))]
  }
  out
}
pc = fread(file.path(pisa, "posthoc_intervals/comparisons.csv"))
pc[, single := !(a %in% groups) & !(b %in% groups) & claim != "C3"]
pc[, covered := single & .tie_rule_applies(pair_r2, factor, TRUE, tie_of$ratio)]
stopifnot(all(pc[covered == TRUE, se_factor] == 3))
ratio_cols = c("f_estimate", "f_rubin_lower", "f_rubin_upper", "f_rubin_df", "f_fold_lower", "f_fold_upper",
  "f_status_rubin", "f_status_fold", "r_estimate", "r_rubin_lower", "r_rubin_upper", "r_status_rubin", "r_status_fold")
for (i in which(pc$covered)) {
  rr = pisa_ratio(pisa_pfi[[pc$version[[i]]]], pc$learner[[i]], pc$a[[i]], pc$b[[i]], pc$srd[[i]])
  set(pc, i, ratio_cols, list(rr$forward$estimate, rr$forward$rubin_lower, rr$forward$rubin_upper, rr$forward$rubin_df,
    rr$forward$fold_lower, rr$forward$fold_upper, rr$forward$status_rubin, rr$forward$status_fold,
    rr$reverse$estimate, rr$reverse$rubin_lower, rr$reverse$rubin_upper, rr$reverse$status_rubin,
    rr$reverse$status_fold))
}
pc = cbind(pc, pc[, statuses(fifelse(covered, f_status_rubin, NA_character_), fifelse(covered, r_status_rubin,
  NA_character_), status_rubin, f_estimate, r_estimate)])
fold_statuses = pc[, statuses(fifelse(covered, f_status_fold, NA_character_), fifelse(covered, r_status_fold,
  NA_character_), status, f_estimate, r_estimate)]
setnames(fold_statuses, paste0(names(fold_statuses), "_fold"))
pc = cbind(pc, fold_statuses)
for (m in modes) {
  pc[covered == FALSE, (paste0("status_", m)) := status_rubin]
  pc[covered == FALSE, (paste0("status_", m, "_fold")) := status]
}
say("Covered comparisons (Rubin's rules, Barnard-Rubin df; own interval with the factor 3; ratio intervals factor 3):")
print(pc[covered == TRUE, .(version, claim, learner, a, b, r2 = round(pair_r2, 4), srd = round(srd, 3),
  own = interval_text(rubin_estimate, rubin_lower, rubin_upper, 2L),
  ratio = interval_text(f_estimate, f_rubin_lower, f_rubin_upper, 2L), df = round(f_rubin_df, 2),
  reverse = interval_text(r_estimate, r_rubin_lower, r_rubin_upper, 2L), status_none, status_open, status_ratio,
  ratio_fold = sprintf("[%.2f, %.2f] %s", f_fold_lower, f_fold_upper, status_ratio_fold))])
comparison_rows$pisa = pc[covered == TRUE, .(application = "PISA", claim, version, learner, a, b, pair_r2,
  interval = "Rubin's rules, Barnard-Rubin df", own_estimate = rubin_estimate, own_lower = rubin_lower,
  own_upper = rubin_upper, factor = se_factor, ratio_estimate = f_estimate, ratio_lower = f_rubin_lower,
  ratio_upper = f_rubin_upper, ratio_status = f_status_rubin, reverse_estimate = r_estimate,
  reverse_lower = r_rubin_lower, reverse_upper = r_rubin_upper, reverse_status = r_status_rubin, srd, status_none,
  status_open, status_ratio, ratio_fold_lower = f_fold_lower, ratio_fold_upper = f_fold_upper,
  status_ratio_fold)]
claim_of = function(s) worst(s)
pcs = pc[, c(list(n = .N, n_covered = sum(covered)),
  lapply(stats::setNames(paste0("status_", modes), paste0("rubin_", modes)), function(v) claim_of(get(v))),
  lapply(stats::setNames(paste0("status_", modes, "_fold"), paste0("fold_", modes)), function(v) claim_of(get(v)))),
  by = .(version, claim)]
say("\nClaim statuses over all learners (Rubin; fold-level):")
print(pcs)
pcl = pc[claim %in% c("C2", "C2 with the complete family"), c(list(n = .N, n_covered = sum(covered)),
  lapply(stats::setNames(paste0("status_", modes), paste0("rubin_", modes)), function(v) claim_of(get(v))),
  list(not_supported_ratio = paste(b[base_status(status_ratio) != "supported"], collapse = " "))),
  by = .(version, claim, learner)]
say("\nC2 and C2 with the complete family per learner (Rubin):")
print(pcl)
for (i in seq_len(nrow(pcs))) add_claim(application = "PISA", claim = pcs$claim[[i]],
  property = sprintf("all decisive comparisons, %s (Rubin)", pcs$version[[i]]), status_none = pcs$rubin_none[[i]],
  status_open = pcs$rubin_open[[i]], status_ratio = pcs$rubin_ratio[[i]],
  detail = sprintf("fold-level: %s / %s / %s (none/open/ratio); covered comparisons %d", pcs$fold_none[[i]],
    pcs$fold_open[[i]], pcs$fold_ratio[[i]], pcs$n_covered[[i]]))
for (i in seq_len(nrow(pcl))) add_claim(application = "PISA", claim = pcl$claim[[i]],
  property = sprintf("per learner, %s, %s (Rubin)", pcl$learner[[i]], pcl$version[[i]]),
  status_none = pcl$rubin_none[[i]], status_open = pcl$rubin_open[[i]], status_ratio = pcl$rubin_ratio[[i]],
  detail = sprintf("not supported under the ratio rule: %s", pcl$not_supported_ratio[[i]]))
# Weakest comparison of each claim under the ratio rule (Rubin), relative to its margin.
weak = pc[, {
  lw = fifelse(covered & base_status(status_ratio) == "supported", f_rubin_lower, rubin_lower) - srd
  i = which.min(lw)
  .(weakest = sprintf("%s %s - %s%s: %s", learner[i], a[i], if (covered[i]) "2 x " else "", b[i],
    if (covered[i]) interval_text(f_estimate[i], f_rubin_lower[i], f_rubin_upper[i], 2L) else
      interval_text(rubin_estimate[i], rubin_lower[i], rubin_upper[i], 2L)), srd = round(srd[i], 3))
}, by = .(version, claim)]
say("\nWeakest comparison of each claim under the ratio rule (Rubin; for a covered comparison, its ratio comparison):")
print(weak)

# Plausible-value shares: in how many plausible values all decisive comparisons of C1 are supported (per-value fold
# interval with the factor of the interval rule), under each rule.
say("\nC1: plausible values in which every decisive comparison is supported (per plausible value, fold-level interval):")
pv_share = rbindlist(lapply(names(folder_of), function(v) {
  pfi = pisa_pfi[[v]][learner == "xgboost"]
  rows = pc[version == v & claim == "C1"]
  per = rbindlist(lapply(seq_len(nrow(rows)), function(i) {
    a = rows$a[[i]]; b = rows$b[[i]]; f = rows$se_factor[[i]]; srd = rows$srd[[i]]
    x = merge(pfi[feature_group == a, .(outcome_id, fold, va = importance)], pfi[feature_group == b,
      .(outcome_id, fold, vb = importance)], by = c("outcome_id", "fold"))
    ci = function(d) list(lower = mean(d) - f * q4 * sqrt((1 / K + 1 / (K - 1)) * stats::var(d)))
    x[, {
      own = ci(va - vb)$lower > srd
      ratio = if (rows$covered[[i]]) {
        .mirrored_order(ci(va - 2 * vb)$lower > srd, ci(vb - 2 * va)$lower > srd,
          mean(va), mean(vb)) == "supported"
      } else own
      .(own = own, ratio = ratio, open = if (rows$covered[[i]]) FALSE else own)
    }, by = outcome_id]
  }))
  per[, .(all_none = all(own), all_open = all(open), all_ratio = all(ratio)), by = outcome_id][,
    .(version = v, pv_all_supported_none = sum(all_none), pv_all_supported_open = sum(all_open),
      pv_all_supported_ratio = sum(all_ratio))]
}))
print(pv_share)

# ======================================================================================================================
# PISA model agreement (exploratory claim 2): complete family as one unit, initial learners, Rubin intervals
# ======================================================================================================================

say("\n== PISA model agreement (initial learners; complete family as one unit; Rubin intervals)")
pair_table = fread(file.path(pisa, "predictor_dependence/pair_r2.csv"))[data == "pairwise complete observations"]
pair_r2_exploratory = .pair_r2_from_table(pair_table[sample == "exploratory",
  .(a = predictor_a, b = predictor_b, r2 = r2_max)], group_members)
pooled = fread(file.path(pisa, "ses_reanalysis/exploratory/pooled_rmse.csv"))[design == "full"]
mean_rmse = pooled[, .(mean_rmse = mean(pooled_rmse)), by = learner]
baseline_rmse = mean_rmse[learner == "featureless", mean_rmse]
mean_rmse[, srd := 0.01 * (baseline_rmse - mean_rmse)]
initial = c("xgboost", "random_forest", "ridge_fixed", "ridge_cv")
claim_learners = c("xgboost", "random_forest", "ridge_fixed")
# All ordered comparisons of the units for the given learners from fold-level PFI (`pfi`), with own and ratio
# intervals (Rubin, Barnard-Rubin df); `srd_of`: learner -> smallest relevant difference; `threat`: units whose
# comparisons are open under an unresolved threat (single overlapping indices).
unit_comparisons = function(pfi, learners, units, srd_of, threat = character()) {
  res = rbindlist(lapply(learners, function(l) {
    wide = dcast(pfi[learner == l & feature_group %in% units], outcome_id + fold ~ feature_group,
      value.var = "importance")
    rbindlist(lapply(units, function(a) rbindlist(lapply(setdiff(units, a), function(b) {
      r2 = pair_r2_exploratory(a, b)
      f = .interval_factor(r2, rule)
      own = .rubin_interval(wide[, .(outcome_id, fold, d = get(a) - get(b))], f)
      out = data.table(learner = l, a = a, b = b, r2 = r2, f = f, srd = srd_of(l), est = own[["estimate"]],
        lo = own[["lower"]], hi = own[["upper"]])
      if (isTRUE(.tie_rule_applies(r2, 1, !(a %in% groups) & !(b %in% groups), tie_of$ratio))) {
        fw = .rubin_interval(wide[, .(outcome_id, fold, d = get(a) - 2 * get(b))], 3)
        rv = .rubin_interval(wide[, .(outcome_id, fold, d = get(b) - 2 * get(a))], 3)
        out[, `:=`(f_est = fw[["estimate"]], f_lo = fw[["lower"]], f_hi = fw[["upper"]], r_est = rv[["estimate"]],
          r_lo = rv[["lower"]], r_hi = rv[["upper"]])]
      }
      out
    }), fill = TRUE)), fill = TRUE)
  }), fill = TRUE)
  if (!"f_lo" %in% names(res)) res[, `:=`(f_est = NA_real_, f_lo = NA_real_, f_hi = NA_real_, r_est = NA_real_,
    r_lo = NA_real_, r_hi = NA_real_)]
  res[, covered := !is.na(f_lo)]
  res[, st_own := pisa_status(lo, hi, srd)]
  res[, `:=`(f_st = fifelse(covered, pisa_status(f_lo, f_hi, srd), NA_character_),
    r_st = fifelse(covered, pisa_status(r_lo, r_hi, srd), NA_character_))]
  res = cbind(res, res[, statuses(f_st, r_st, st_own, f_est, r_est)])
  for (m in modes) {
    res[covered == FALSE, (paste0("status_", m)) := st_own]
    res[(a %in% threat) | (b %in% threat), (paste0("status_", m)) := "open (overlapping index)"]
  }
  res
}
# A unit is certainly inside a learner's top five if it leads (supported) at least n - 5 other units, and certainly
# outside if at least 5 units lead it; the claim is contradicted if a unit is certainly inside one learner's top five
# and certainly outside another's.
certainty = function(res, n_units, mode) {
  s = base_status(res[[paste0("status_", mode)]])
  below = res[, .(below = sum(s[.I] == "supported")), by = .(learner, unit = a)]
  above = res[s == "supported", .(above = .N), by = .(learner, unit = b)]
  out = merge(below, above, by = c("learner", "unit"), all.x = TRUE)
  out[is.na(above), above := 0L]
  out[, `:=`(certainly_in = below >= n_units - 5L, certainly_out = above >= 5L, rule = mode)]
  out
}
contradictions = function(cert, learners) {
  out = list()
  for (A in learners) for (B in setdiff(learners, A)) {
    hit = intersect(cert[learner == A & certainly_in == TRUE, unit], cert[learner == B & certainly_out == TRUE, unit])
    if (length(hit)) out[[length(out) + 1L]] = data.table(in_learner = A, out_learner = B, unit = hit)
  }
  rbindlist(out)
}
pfi_exp = pisa_pfi$exploratory[learner %in% initial]
individual = setdiff(unique(pfi_exp$feature_group), groups)
stopifnot(length(individual) == 41L)
units_family = c(setdiff(individual, ses_family), "ses_family")
srd_initial = function(l) mean_rmse[learner == l, srd]
ma = unit_comparisons(pfi_exp, initial, units_family, srd_initial)
say("Covered comparisons among the 33 non-family predictors (each ordered pair, four learners): %d; pairs: %s",
  sum(ma$covered), paste(unique(ma[covered == TRUE & a < b, sprintf("%s-%s %.2f", a, b, r2)]), collapse = "; "))
say("Status changes of covered comparisons, none -> open -> ratio:")
print(ma[covered == TRUE, .N, by = .(status_none = base_status(status_none), status_ratio = base_status(status_ratio))])
ma_cert = rbindlist(lapply(modes, function(m) certainty(ma, length(units_family), m)))
ma_summary = rbindlist(lapply(modes, function(m) {
  cert = ma_cert[rule == m]
  c3 = contradictions(cert, claim_learners)
  c4 = contradictions(cert, initial)
  data.table(rule = m, contradictions_three = nrow(c3), contradictions_with_ridge = nrow(c4),
    detail = if (nrow(c4)) paste(sprintf("%s in %s, out of %s", c4$unit, c4$in_learner, c4$out_learner),
      collapse = "; ") else "none")
}))
print(ma_summary)
top = pfi_exp[feature_group %in% units_family, .(pfi = mean(importance)), by = .(learner, feature_group)][
  order(learner, -pfi)][, rank := seq_len(.N), by = learner]
in_any = unique(top[rank <= 5L, feature_group])
say("Units in some learner's top five: certainty under each rule (below = units it leads, above = units leading it):")
print(dcast(ma_cert[unit %in% in_any], learner + unit ~ rule, value.var = c("below", "above"))[order(unit, learner)])
for (i in seq_len(nrow(ma_summary))) NULL
add_claim(application = "PISA", claim = "model agreement (initial learners)", property = "G6a models (Rubin)",
  status_none = if (ma_summary[rule == "none", contradictions_three] > 0) "contradicted" else "open",
  status_open = if (ma_summary[rule == "open", contradictions_three] > 0) "contradicted" else "open",
  status_ratio = if (ma_summary[rule == "ratio", contradictions_three] > 0) "contradicted" else "open",
  detail = sprintf("contradictions (three learners / with ridge): none %d/%d, open %d/%d, ratio %d/%d",
    ma_summary$contradictions_three[[1]], ma_summary$contradictions_with_ridge[[1]],
    ma_summary$contradictions_three[[2]], ma_summary$contradictions_with_ridge[[2]],
    ma_summary$contradictions_three[[3]], ma_summary$contradictions_with_ridge[[3]]))
comparison_rows$agreement = ma[covered == TRUE, .(application = "PISA", claim = "model agreement (initial learners)",
  version = "exploratory", learner, a, b, pair_r2 = r2, interval = "Rubin's rules, Barnard-Rubin df",
  own_estimate = est, own_lower = lo, own_upper = hi, factor = f, ratio_estimate = f_est, ratio_lower = f_lo,
  ratio_upper = f_hi, ratio_status = f_st, reverse_estimate = r_est, reverse_lower = r_lo, reverse_upper = r_hi,
  reverse_status = r_st, srd, status_none, status_open, status_ratio)]
ctx = ma[learner == "ridge_fixed" & a == "ST001D01T" & b == "JOYREAD"]
say("Context: grade minus enjoyment of reading in linear regression %s, R^2 %.3f (covered: %s)",
  interval_text(ctx$est, ctx$lo, ctx$hi, 2L), ctx$r2, ctx$covered)

# ======================================================================================================================
# PISA tuned learners (100 evaluations): analogues of C1, C2, and the second exploratory claim
# ======================================================================================================================

say("\n== PISA tuned learners (100 evaluations)")
tl = file.path(pisa, "tuned_learners_budget100")
tc = fread(file.path(tl, "comparison/comparisons.csv"))[run == "evaluations_100"]
pfi_t = fread(file.path(tl, "pfi_fold.csv"))[design == "full", .(learner, outcome_id, fold, feature_group, importance)]
srd_t = fread(file.path(tl, "comparison/rmse.csv"))[run == "evaluations_100", .(learner, srd)]
tc[, learner_of := fifelse(grepl("^(xgboost_tuned|random_forest_tuned|ridge_fixed|ridge_cv) ", label),
  sub(" .*$", "", label), "xgboost_tuned")]
tc[, pair := sub("^(xgboost_tuned|random_forest_tuned|ridge_fixed|ridge_cv) ", "", label)]
tc[, `:=`(a = sub(" - .*$", "", pair), b = sub("^.* - ", "", pair))]
tc[, single := grepl("^C1 analog|^C2 analog", claim) & !(a %in% groups) & !(b %in% groups) & !grepl("block|family", label)]
tc[, covered := single & .tie_rule_applies(r2, 1, TRUE, tie_of$ratio)]
for (i in which(tc$covered)) {
  rr = pisa_ratio(pfi_t, tc$learner_of[[i]], tc$a[[i]], tc$b[[i]], tc$srd[[i]])
  set(tc, i, ratio_cols, list(rr$forward$estimate, rr$forward$rubin_lower, rr$forward$rubin_upper, rr$forward$rubin_df,
    rr$forward$fold_lower, rr$forward$fold_upper, rr$forward$status_rubin, rr$forward$status_fold,
    rr$reverse$estimate, rr$reverse$rubin_lower, rr$reverse$rubin_upper, rr$reverse$status_rubin,
    rr$reverse$status_fold))
}
tc = cbind(tc, tc[, statuses(fifelse(covered, f_status_rubin, NA_character_), fifelse(covered, r_status_rubin,
  NA_character_), status_rubin, f_estimate, r_estimate)])
for (m in modes) tc[covered == FALSE, (paste0("status_", m)) := status_rubin]
# Single overlapping indices (E3): a claim naming one leaves procedure open; reported, not applied to the statuses.
tc[, overlapping_index := a %in% ses_family | b %in% ses_family]
print(tc[covered == TRUE, .(admitted_rule, claim = substr(claim, 1, 10), learner_of, pair, r2 = round(r2, 3),
  own = sprintf("%.2f [%.2f, %.2f]", estimate, rubin_lower, rubin_upper),
  ratio = interval_text(f_estimate, f_rubin_lower, f_rubin_upper, 2L), reverse = interval_text(r_estimate,
  r_rubin_lower, r_rubin_upper, 2L), srd = round(srd, 3), overlapping_index, status_none, status_open,
  status_ratio)])
comparison_rows$tuned = tc[covered == TRUE, .(application = "PISA tuned learners", claim = sub(":.*$", "", claim),
  version = sprintf("exploratory, admitted %s", admitted_rule), learner = learner_of, a, b, pair_r2 = r2,
  interval = "Rubin's rules, Barnard-Rubin df", own_estimate = estimate, own_lower = rubin_lower,
  own_upper = rubin_upper, factor, ratio_estimate = f_estimate, ratio_lower = f_rubin_lower,
  ratio_upper = f_rubin_upper, ratio_status = f_status_rubin, reverse_estimate = r_estimate,
  reverse_lower = r_rubin_lower, reverse_upper = r_rubin_upper, reverse_status = r_status_rubin, srd, status_none,
  status_open, status_ratio, ratio_fold_lower = f_fold_lower, ratio_fold_upper = f_fold_upper,
  status_ratio_fold = .order_from_contrasts(f_status_fold == "supported", r_status_fold == "supported",
    f_estimate, r_estimate))]
ta = tc[grepl("^C1 analog|^C2 analog", claim), c(list(n = .N, n_covered = sum(covered)),
  lapply(stats::setNames(paste0("status_", modes), modes), function(v) claim_of(get(v))),
  list(not_supported_ratio = paste(label[base_status(status_ratio) != "supported"], collapse = "; "))),
  by = .(admitted_rule, claim)]
print(ta)
for (i in seq_len(nrow(ta))) add_claim(application = "PISA tuned learners", claim = sub(":.*$", "", ta$claim[[i]]),
  property = sprintf("analogue status (Rubin), admitted %s", ta$admitted_rule[[i]]), status_none = ta$none[[i]],
  status_open = ta$open[[i]], status_ratio = ta$ratio[[i]],
  detail = sprintf("not supported under the ratio rule: %s", ta$not_supported_ratio[[i]]))
# Leads quoted in D.12 and their pairwise R^2 (whether the tie rule covers them).
quoted = rbind(data.table(learner = "xgboost_tuned", a = c("SCREADDIFF", "METASPAM"), b = c("WEALTH", "HOMEPOS")),
  data.table(learner = c("random_forest_tuned", "xgboost_tuned"), a = c("JOYREAD", "SCREADDIFF"),
    b = c("UNDREM", "JOYREAD")))
quoted[, r2 := pair_r2_exploratory(a, b)]
say("Pairwise R^2 of leads quoted in D.12 (tie rule covers R^2 >= .16):")
print(quoted)

# Tuned model-agreement analogue (admitted under the 5-point tolerance: tuned XGBoost and tuned random forest).
tuned_two = c("xgboost_tuned", "random_forest_tuned")
srd_tuned = function(l) srd_t[learner == l, srd]
individual_t = setdiff(unique(pfi_t$feature_group), groups)
stopifnot(length(individual_t) == 41L)
tma_family = unit_comparisons(pfi_t, tuned_two, c(setdiff(individual_t, ses_family), "ses_family"), srd_tuned)
tma_single = unit_comparisons(pfi_t, tuned_two, individual_t, srd_tuned, threat = ses_family)
for (label in c("family", "single")) {
  res = if (label == "family") tma_family else tma_single
  n_units = length(unique(res$a))
  cert = rbindlist(lapply(modes, function(m) certainty(res, n_units, m)))
  summ = rbindlist(lapply(modes, function(m) {
    con = contradictions(cert[rule == m], tuned_two)
    data.table(rule = m, contradictions = nrow(con), detail = if (nrow(con)) paste(sprintf("%s in %s, out of %s",
      con$unit, con$in_learner, con$out_learner), collapse = "; ") else "none")
  }))
  say("Tuned model-agreement analogue, %s (%d units): covered comparisons %d", if (label == "family")
    "complete family as one unit" else "41 single predictors, overlapping indices open (E3)", n_units, sum(res$covered))
  print(summ)
  tops = pfi_t[learner %in% tuned_two & feature_group %in% unique(res$a), .(pfi = mean(importance)),
    by = .(learner, feature_group)][order(learner, -pfi)][, rank := seq_len(.N), by = learner]
  diff_units = unique(c(setdiff(tops[learner == tuned_two[1] & rank <= 5L, feature_group],
    tops[learner == tuned_two[2] & rank <= 5L, feature_group]), setdiff(tops[learner == tuned_two[2] & rank <= 5L,
    feature_group], tops[learner == tuned_two[1] & rank <= 5L, feature_group])))
  print(dcast(cert[unit %in% diff_units], learner + unit ~ rule, value.var = c("below", "above"))[order(unit, learner)])
  add_claim(application = "PISA tuned learners", claim = "model-agreement analogue (5-point tolerance)",
    property = sprintf("G6a models (Rubin), %s", if (label == "family") "complete family as one unit" else
      "41 single predictors, overlapping indices open"),
    status_none = if (summ[rule == "none", contradictions] > 0) "contradicted" else "open",
    status_open = if (summ[rule == "open", contradictions] > 0) "contradicted" else "open",
    status_ratio = if (summ[rule == "ratio", contradictions] > 0) "contradicted" else "open",
    detail = sprintf("contradictions none/open/ratio: %d/%d/%d", summ$contradictions[[1]], summ$contradictions[[2]],
      summ$contradictions[[3]]))
  comparison_rows[[paste0("tuned_agreement_", label)]] = res[covered == TRUE, .(application = "PISA tuned learners",
    claim = sprintf("model-agreement analogue (%s)", label), version = "exploratory, admitted points_5", learner, a, b,
    pair_r2 = r2, interval = "Rubin's rules, Barnard-Rubin df", own_estimate = est, own_lower = lo, own_upper = hi,
    factor = f, ratio_estimate = f_est, ratio_lower = f_lo, ratio_upper = f_hi, ratio_status = f_st,
    reverse_estimate = r_est, reverse_lower = r_lo, reverse_upper = r_hi, reverse_status = r_st, srd, status_none,
    status_open, status_ratio)]
}

# ======================================================================================================================
# Largest standard-error factor at which each status that decides a claim, or that the final rule changes, still holds
# ======================================================================================================================

say("\n== Largest factor of the standard error at which each deciding status holds")
# Fold-level corrected interval (t with K - 1 df): supported while est - t f se >= srd, contradicted while
# est + t f se <= -srd, so the largest factor is (|est| - srd) / (t se). For an open comparison with est > srd, the
# factor below which it would be supported (`open_from`).
fold_factor = function(est, se, srd, df) (abs(est) - srd) / (stats::qt(0.975, df) * se)
# Rubin's rules with Barnard-Rubin df: the bounds at factor f from W, B, and the estimate (the df depend on f through
# lambda); the largest factor f >= 1 at which the bound stays beyond the margin, by a grid of step 0.001 refined by
# uniroot (the bound need not be monotone in f below 1).
rubin_bounds = function(W, B, est, f) {
  total = f^2 * W + (1 + 1 / M) * B
  lambda = (1 + 1 / M) * B / total
  df_m = ifelse(lambda > 0, (M - 1) / lambda^2, Inf)
  df_o = (K - 1 + 1) / (K - 1 + 3) * (K - 1) * (1 - lambda)
  half = stats::qt(0.975, 1 / (1 / df_m + 1 / df_o)) * sqrt(total)
  list(lower = est - half, upper = est + half)
}
rubin_factor = function(W, B, est, srd, direction = c("supported", "contradicted")) {
  direction = match.arg(direction)
  g = function(f) {
    b = rubin_bounds(W, B, est, f)
    if (direction == "supported") b$lower - srd else -srd - b$upper
  }
  grid = seq(1, 30, by = 0.001)
  ok = g(grid) > 0
  if (!any(ok)) return(NA_real_)
  last = max(which(ok))
  if (last == length(grid)) return(Inf)
  stats::uniroot(g, c(grid[last], grid[last + 1L]), tol = 1e-9)$root
}
wb_of = function(tab) {
  r = .rubin_interval(tab, 1)
  list(W = r[["W"]], B = r[["B"]], est = r[["estimate"]])
}
robust = list()
add_robust = function(...) robust[[length(robust) + 1L]] <<- data.table(...)

# SHILD Statement (a): every comparison (A2 or D2 minus twice another item), per source; the binding one.
esc = fread(file.path(sh, "round6/pfi_escalation_comparisons.csv"))
sa = rbind(esc, cmp[claim == "statement_a" & !grepl("^primary run", source)], fill = TRUE)
delta_of = function(design) if (grepl("^\\(ii\\)", design)) fold_data[[2L]]$delta else fold_data[[1L]]$delta
sa[, delta := vapply(design, delta_of, numeric(1L))]
sa[, f_max := fold_factor(estimate, se, delta, 9L)]
sa_bind = sa[, .SD[which.min(f_max)], by = .(design, source)]
for (i in seq_len(nrow(sa_bind))) add_robust(application = "SHILD", claim = "Statement (a)",
  comparison = sprintf("%s - 2 x %s (binding of 50)", sa_bind$predictor[[i]], sa_bind$versus[[i]]),
  version = sprintf("%s; %s", sa_bind$design[[i]], sa_bind$source[[i]]), interval = "fold-level corrected",
  pair_r2 = sa_bind$pair_r2[[i]], rule_factor = sa_bind$se_factor[[i]], status = sa_bind$status[[i]],
  value = interval_text(sa_bind$estimate[[i]], sa_bind$lower[[i]], sa_bind$upper[[i]]), largest_factor = sa_bind$f_max[[i]],
  note = "the claim holds up to this factor (all 50 comparisons)")
sa_dep = sa[pair_r2 >= 0.16 - 1e-12]
for (i in seq_len(nrow(sa_dep))) add_robust(application = "SHILD", claim = "Statement (a); stronger claim (final rule)",
  comparison = sprintf("%s - 2 x %s", sa_dep$predictor[[i]], sa_dep$versus[[i]]),
  version = sprintf("%s; %s", sa_dep$design[[i]], sa_dep$source[[i]]), interval = "fold-level corrected",
  pair_r2 = sa_dep$pair_r2[[i]], rule_factor = sa_dep$se_factor[[i]], status = sa_dep$status[[i]],
  value = interval_text(sa_dep$estimate[[i]], sa_dep$lower[[i]], sa_dep$upper[[i]]), largest_factor = sa_dep$f_max[[i]],
  note = "ratio comparison; under the final rule it also decides the stronger claim's comparison with this item")
d2 = stronger[versus == "D2"]
for (i in seq_len(nrow(d2))) add_robust(application = "SHILD", claim = "stronger claim",
  comparison = "A2 - D2 (decisive, open)", version = sprintf("%s; %s", d2$design[[i]], d2$source[[i]]),
  interval = "fold-level corrected", pair_r2 = d2$pair_r2[[i]], rule_factor = d2$se_factor[[i]], status = d2$status[[i]],
  value = interval_text(d2$estimate[[i]], d2$lower[[i]], d2$upper[[i]]),
  largest_factor = NA_real_, note = sprintf("open at the rule's factor; supported only below a factor of %.2f",
    fold_factor(d2$estimate[[i]], d2$se[[i]], fold_data[[if (grepl("^\\(ii\\)", d2$design[[i]])) 2L else 1L]]$delta, 9L)))

# K1: ratio comparisons (exact, or bounds) and the decisive comparison with depressiveness.
if (k1_exact) for (i in which(k1$covered)) add_robust(application = "SHILD (K1)", claim = sprintf("K1 (%s)", k1$loss[[i]]),
  comparison = sprintf("A2 - 2 x %s", k1$other[[i]]), version = "random forest, 10 folds", interval = "fold-level corrected",
  pair_r2 = k1$pair_r2[[i]], rule_factor = 3, status = k1$f_status[[i]],
  value = interval_text(k1$f_estimate[[i]], k1$f_lower[[i]], k1$f_upper[[i]]),
  largest_factor = if (base_status(k1$f_status[[i]]) == "supported") fold_factor(k1$f_estimate[[i]], k1$f_se[[i]],
    k1$delta[[i]], 9L) else NA_real_,
  note = sprintf("final rule: open (tie rule) -> %s; Monte Carlo ratio %.2f", base_status(k1$status_ratio[[i]]),
    k1$f_precision_ratio[[i]]))
if (!k1_exact) for (i in which(k1$covered & k1$loss == "brier")) add_robust(application = "SHILD (K1)", claim = "K1 (Brier)",
  comparison = sprintf("A2 - 2 x %s", k1$other[[i]]), version = "random forest, 10 folds", interval = "fold-level corrected",
  pair_r2 = k1$pair_r2[[i]], rule_factor = 3, status = "supported unless the item's fold SD is large (see note)",
  value = sprintf("%s; lower limit %s to %s", fmt(k1$f_estimate[[i]]), fmt(k1$f_lower[[i]]), fmt(k1$f_lower_narrowest[[i]])),
  largest_factor = (k1$f_estimate[[i]] - k1$delta[[i]]) / (q_t(9L) * k1$f_se_min[[i]]),
  note = sprintf("largest factor with the smallest standard error the aggregates allow; at least %.2f with the largest",
    (k1$f_estimate[[i]] - k1$delta[[i]]) / (q_t(9L) * k1$f_se_bound[[i]])))
k1d = k1[loss == "brier" & other == "D2"]
add_robust(application = "SHILD (K1)", claim = "K1 (Brier)", comparison = "A2 - D2 (decisive, open)",
  version = "random forest, 10 folds", interval = "fold-level corrected", pair_r2 = k1d$pair_r2, rule_factor = 2,
  status = k1d$status, value = interval_text(k1d$estimate, k1d$lower, k1d$upper), largest_factor = NA_real_,
  note = sprintf("open at the rule's factor; supported only below a factor of %.2f",
    fold_factor(k1d$estimate, k1d$se, k1d$delta, 9L)))

# PISA C4, C2 against the complete family (linear regression), the weakest comparisons of C1 to C3 (open).
for (i in which(pc$claim == "C4" | (pc$claim == "C2 with the complete family" & pc$learner == "ridge_fixed" &
  pc$b == "ses_family"))) {
  st = base_status(pc$status_rubin[[i]])
  add_robust(application = "PISA", claim = pc$claim[[i]], comparison = sprintf("%s %s - %s%s", pc$learner[[i]],
    pc$a[[i]], if (pc$factor[[i]] != 1) "2 x " else "", pc$b[[i]]), version = pc$version[[i]],
    interval = "Rubin, Barnard-Rubin df", pair_r2 = pc$pair_r2[[i]], rule_factor = pc$se_factor[[i]], status = st,
    value = interval_text(pc$rubin_estimate[[i]], pc$rubin_lower[[i]], pc$rubin_upper[[i]], 2L),
    largest_factor = if (st %in% c("supported", "contradicted")) rubin_factor(pc$W[[i]], pc$B[[i]],
      pc$rubin_estimate[[i]], pc$srd[[i]], st) else NA_real_,
    note = sprintf("fold-level: largest factor %.2f", fold_factor(pc$estimate[[i]], pc$se[[i]], pc$srd[[i]], K - 1L)))
}
# C5: ALE difference against the minimum change of 10 (factor 2), the binding learner per sample; W and B recovered
# from the stored Rubin interval, df, and lambda.
c5 = fread(file.path(pisa, "posthoc_intervals/c5_ale.csv"))
c5[, total := ((rubin_upper - rubin_lower) / 2 / stats::qt(0.975, rubin_df))^2]
c5[, `:=`(B = rubin_lambda * total / (1 + 1 / M), W = (1 - rubin_lambda) * total / 4)]
c5[, f_max := mapply(function(W, B, e) rubin_factor(W, B, e - 10, 0, "supported"), W, B, rubin_estimate)]
chk = c5[, mapply(function(W, B, e) rubin_bounds(W, B, e, 2)$lower, W, B, rubin_estimate)]
stopifnot(max(abs(chk - c5$rubin_lower)) < 1e-6)
c5_bind = c5[, .SD[which.min(f_max)], by = version]
for (i in seq_len(nrow(c5_bind))) add_robust(application = "PISA", claim = "C5",
  comparison = sprintf("%s ALE q90 - q10 against 10 points (binding learner)", c5_bind$learner[[i]]),
  version = c5_bind$version[[i]], interval = "Rubin, Barnard-Rubin df", pair_r2 = NA_real_, rule_factor = 2,
  status = c5_bind$status_rubin[[i]], value = interval_text(c5_bind$rubin_estimate[[i]], c5_bind$rubin_lower[[i]],
    c5_bind$rubin_upper[[i]], 1L), largest_factor = c5_bind$f_max[[i]],
  note = sprintf("fold-level: largest factor %.2f", fold_factor(c5_bind$estimate[[i]] - 10, c5_bind$se[[i]], 0, K - 1L)))
for (cl in c("C1", "C2", "C3")) for (v in names(folder_of)) {
  x = pc[claim == cl & version == v]
  i = which.min(x$rubin_lower - x$srd)
  open_from = rubin_factor(x$W[[i]], x$B[[i]], x$rubin_estimate[[i]], x$srd[[i]], "supported")
  add_robust(application = "PISA", claim = cl, comparison = sprintf("%s %s - %s (weakest, open)", x$learner[[i]], x$a[[i]],
    x$b[[i]]), version = v, interval = "Rubin, Barnard-Rubin df", pair_r2 = x$pair_r2[[i]], rule_factor = x$se_factor[[i]],
    status = base_status(x$status_rubin[[i]]), value = interval_text(x$rubin_estimate[[i]], x$rubin_lower[[i]],
      x$rubin_upper[[i]], 2L), largest_factor = NA_real_,
    note = if (is.na(open_from)) "open at every factor >= 1" else sprintf("supported only below a factor of %.2f", open_from))
}
# Comparisons that the final rule decides (ratio comparisons of covered pairs), PISA initial and tuned learners.
pisa_d = function(pfi, l, a, b, k) {
  x = merge(pfi[learner == l & feature_group == a, .(outcome_id, fold, va = importance)],
    pfi[learner == l & feature_group == b, .(outcome_id, fold, vb = importance)], by = c("outcome_id", "fold"))
  x[, .(outcome_id, fold, d = va - k * vb)]
}
moved = comparisons_so_far = rbindlist(comparison_rows, fill = TRUE)[application %in% c("PISA", "PISA tuned learners") &
  base_status(status_ratio) %in% c("supported", "contradicted")]
moved = unique(moved, by = c("claim", "version", "learner", "a", "b"))
for (i in seq_len(nrow(moved))) {
  r = moved[i]
  pfi = if (r$application == "PISA tuned learners") pfi_t else pisa_pfi[[if (r$version %in% names(folder_of)) r$version else
    "exploratory"]]
  st = base_status(r$status_ratio)
  tab = if (st == "supported") pisa_d(pfi, r$learner, r$a, r$b, 2) else pisa_d(pfi, r$learner, r$b, r$a, 2)
  w = wb_of(tab)
  add_robust(application = r$application, claim = r$claim, comparison = if (st == "supported")
    sprintf("%s %s - 2 x %s", r$learner, r$a, r$b) else sprintf("%s %s - 2 x %s (contradicts %s over %s)", r$learner, r$b,
    r$a, r$a, r$b), version = r$version, interval = "Rubin, Barnard-Rubin df", pair_r2 = r$pair_r2, rule_factor = 3,
    status = st, value = if (st == "supported") interval_text(r$ratio_estimate, r$ratio_lower, r$ratio_upper, 2L) else
      interval_text(r$reverse_estimate, r$reverse_lower, r$reverse_upper, 2L),
    largest_factor = rubin_factor(w$W, w$B, w$est, r$srd, "supported"),
    note = sprintf("final rule: open (tie rule) -> %s", st))
}
# Tuned learners: block against the complete family (supported) and the C4 analogue in the tuned random forest
# (contradicted), groups within the family (R^2 1).
for (spec in list(list("xgboost_tuned", 1, "block - complete family"), list("random_forest_tuned", 2,
  "block - 2 x complete family (C4 analogue)"))) {
  tab = pisa_d(pfi_t, spec[[1]], "socioeconomic_joint_block", "ses_family", spec[[2]])
  w = wb_of(tab)
  srd = srd_t[learner == spec[[1]], srd]
  b3 = rubin_bounds(w$W, w$B, w$est, 3)
  st = pisa_status(b3$lower, b3$upper, srd)
  add_robust(application = "PISA tuned learners", claim = if (spec[[2]] == 1) "block versus complete family" else "C4 analog",
    comparison = sprintf("%s %s", spec[[1]], spec[[3]]), version = "exploratory", interval = "Rubin, Barnard-Rubin df",
    pair_r2 = 1, rule_factor = 3, status = st, value = interval_text(w$est, b3$lower, b3$upper, 2L),
    largest_factor = if (base_status(st) %in% c("supported", "contradicted")) rubin_factor(w$W, w$B, w$est, srd, st) else NA,
    note = "group comparison (outside the tie rule)")
}
robust = rbindlist(robust, fill = TRUE)
robust[, within_correlated_pair := !is.na(pair_r2) & pair_r2 >= 0.16 - 1e-12]
print(robust[, .(application, claim = substr(claim, 1, 28), comparison = substr(comparison, 1, 58),
  version = substr(version, 1, 44), r2 = round(pair_r2, 3), within_correlated_pair, rule_factor, status = substr(status, 1, 14),
  value, largest_factor = round(largest_factor, 2), note = substr(note, 1, 70))])
fwrite(robust, file.path(output_dir, "robustness_factors.csv"))

# ======================================================================================================================
# Outputs
# ======================================================================================================================

comparisons = rbindlist(comparison_rows, fill = TRUE)
comparisons[, status_selected := get(paste0("status_", tie$mode))]
claims = rbindlist(claim_rows, fill = TRUE)
claims[, status_selected := get(paste0("status_", tie$mode))]
say("\n== Claims and properties under each rule (none: no tie rule; open: earlier rule; ratio: final rule)")
print(claims[, .(application, claim = substr(claim, 1, 40), property = substr(property, 1, 70), status_none,
  status_open, status_ratio)])
say("\nCovered comparisons whose status differs between the earlier rule (open) and the final rule (ratio): %d of %d",
  comparisons[base_status(status_open) != base_status(status_ratio), .N], nrow(comparisons))
fwrite(comparisons, file.path(output_dir, "comparisons.csv"))
fwrite(claims, file.path(output_dir, "claims.csv"))
fwrite(ma_cert, file.path(output_dir, "model_agreement.csv"))
sink()
writeLines(capture.output(sessionInfo()), file.path(output_dir, "sessionInfo.txt"))
cat(readLines(report), sep = "\n")
