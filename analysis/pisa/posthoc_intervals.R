# PISA: the interval rule applied after the confirmatory stage to the claims C1-C5, the lead of assessing credibility
# over the complete family of socioeconomic indices, admission under the cautious rule, the ALE condition for "rise"
# of the tuned XGBoost, and the position of the tuned configurations in the search space.
#
# Computed from stored aggregates only (no data, no refitting): the exploratory and confirmatory stages
# (analysis/pisa/results/ses_reanalysis/{exploratory,confirmatory}/), the same stages without Spain
# (.../without_spain/{exploratory,confirmatory}/), the tuned learners (.../tuned_learners/), and the tuning check
# (.../tuning_check/). Rules:
#   * Smallest relevant difference (SRD): 1% of the improvement of the learner whose PFI values are compared over the
#     model without predictors (mean over plausible values of the pooled held-out RMSE), per sample; for comparisons
#     across learners (C3), 1% of XGBoost's improvement. For C5, the minimum change of 10 points takes its place.
#   * Fold-level interval: corrected resampled t interval (Nadeau & Bengio, 2003) of the five fold values, each
#     averaged over the 10 plausible values, with the standard error multiplied by the factor f of the interval rule:
#     mean +- t(.975, 4) x f x sqrt((1/5 + 1/4) s^2). f = 2, or 3 for a comparison of two predictors whose pairwise R^2
#     is at least .16 (graded factor; `pair_r2` and `se_factor` per comparison); for a comparison that involves a group
#     (a predictor and a group, or two groups as in C4), the largest pairwise R^2 between a member of one side and a
#     member of the other counts, 1 if a predictor is on both sides. The R^2 is r2_max of
#     analysis/pisa/results/predictor_dependence/pair_r2.csv (pairwise complete observations) in the sample of the
#     comparison; the samples without Spain use the R^2 of the full sample. Comparisons of learners (C3) and C5 keep
#     f = 2. --interval-factor=uniform gives every comparison f = 2 (the rule before the graded factor).
#   * Rubin interval: total variance T = f^2 W + (1 + 1/M) B (Rubin, 1987), with W the mean over plausible values of the
#     corrected resampled variance (1/5 + 1/4) s^2 of the five fold values of one plausible value (standard error
#     multiplied by f), B the variance of the M = 10 plausible-value means, and t with the small-sample degrees of
#     freedom of Barnard & Rubin (1999) for complete-data degrees of freedom K - 1 = 4. `lambda` = (1 + 1/M) B / T.
#   * Status of a comparison: supported if the lower limit exceeds the SRD, contradicted if the upper limit lies below
#     -SRD, otherwise open ("negligible difference" if the whole interval lies within +-SRD). A claim is supported if
#     all its decisive comparisons are, contradicted if one is, and open otherwise.
#   * Admission under the cautious rule: a learner is admitted unless the lower limit of its RMSE difference from the
#     explained learner exceeds the tolerance of 5 points.
# Only aggregate tables are written.
#
# Usage (from the repository root): Rscript analysis/pisa/posthoc_intervals.R [--interval-factor=uniform]
# Runtime: under one minute on one core.

suppressPackageStartupMessages(library(data.table))
setDTthreads(1L)
root = normalizePath(".", mustWork = TRUE)
source(file.path(root, "analysis/shared/interval_rule.R"), local = FALSE)
interval_rule = .interval_rule(commandArgs(trailingOnly = TRUE))
base = file.path(root, "analysis/pisa/results/ses_reanalysis")
output_dir = file.path(root, "analysis/pisa/results/posthoc_intervals")
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

K = 5L
M = 10L
tolerance = 5
minimum_change = 10
q4 = stats::qt(0.975, K - 1L)
versions = data.table(
  version = c("exploratory", "confirmatory", "exploratory_without_spain", "confirmatory_without_spain"),
  folder = file.path(base, c("exploratory", "confirmatory", "without_spain/exploratory", "without_spain/confirmatory")),
  r2_sample = c("exploratory", "confirmatory", "exploratory", "confirmatory"))
learners = c("xgboost", "random_forest", "ridge_fixed", "ridge_cv")
named_five = c("METASPAM", "METASUM", "SCREADCOMP", "JOYREAD", "SCREADDIFF")
ses_family = c("ESCS", "HISEI", "PARED", "HOMEPOS", "WEALTH", "HEDRES", "CULTPOSS", "ICTRES")
groups = c("socioeconomic_joint_block", "ses_family", "homepos_family")
group_members = list(socioeconomic_joint_block = c("ESCS", "HISEI", "HOMEPOS"), ses_family = ses_family,
  homepos_family = c("HOMEPOS", "WEALTH", "HEDRES", "CULTPOSS", "ICTRES"))

# Pairwise R^2 of the predictors (tie rule; pairwise complete observations) per sample, for the factor of the interval.
pair_r2_table = fread(file.path(root, "analysis/pisa/results/predictor_dependence/pair_r2.csv"))[
  data == "pairwise complete observations"]
pair_r2_of = lapply(stats::setNames(unique(versions$r2_sample), unique(versions$r2_sample)), function(s) {
  .pair_r2_from_table(pair_r2_table[sample == s, .(a = predictor_a, b = predictor_b, r2 = r2_max)], group_members)
})
r2_sample_of = stats::setNames(versions$r2_sample, versions$version)

# ---- Interval helpers ----

# `f`: factor of the standard error (interval rule).
fold_interval = function(values, f = 2) {
  se = sqrt((1 / K + 1 / (K - 1)) * stats::var(values))
  c(estimate = mean(values), se = se, lower = mean(values) - f * q4 * se, upper = mean(values) + f * q4 * se)
}
# `table`: one row per plausible value and fold with the value `d`.
rubin_interval = function(table, f = 2) {
  per_value = table[, .(q = mean(d), u = (1 / K + 1 / (K - 1)) * stats::var(d)), by = outcome_id]
  stopifnot(nrow(per_value) == M)
  within = mean(per_value$u)
  between = stats::var(per_value$q)
  total = f^2 * within + (1 + 1 / M) * between
  lambda = (1 + 1 / M) * between / total
  df_complete = K - 1
  df_m = if (lambda > 0) (M - 1) / lambda^2 else Inf
  df_observed = (df_complete + 1) / (df_complete + 3) * df_complete * (1 - lambda)
  df = 1 / (1 / df_m + 1 / df_observed)
  half = stats::qt(0.975, df) * sqrt(total)
  c(rubin_estimate = mean(per_value$q), rubin_lower = mean(per_value$q) - half, rubin_upper = mean(per_value$q) + half,
    rubin_df = df, rubin_lambda = lambda, W = within, B = between)
}
status = function(lower, upper, margin) {
  fifelse(lower > margin, "supported", fifelse(upper < -margin, "contradicted",
    fifelse(lower >= -margin & upper <= margin, "open (negligible difference)", "open")))
}
claim_status = function(statuses) {
  if (all(statuses == "supported")) "supported" else if (any(statuses == "contradicted")) "contradicted" else "open"
}
# Summaries of fold-level differences `d` (one row per comparison, plausible value, and fold) with Monte Carlo
# variance `mc_var` and the factor `se_factor` of the interval rule.
summarize_comparisons = function(table, by) {
  table[, {
    f = se_factor[[1L]]
    fold_values = .SD[, .(d = mean(d)), keyby = fold]$d
    a = fold_interval(fold_values, f)
    r = rubin_interval(.SD[, .(outcome_id, fold, d)], f)
    per_value = .SD[, .(lower = mean(d) - f * q4 * sqrt((1 / K + 1 / (K - 1)) * stats::var(d))), by = outcome_id]
    c(as.list(a), as.list(r), list(fold_values = paste(sprintf("%.3f", fold_values), collapse = "; "),
      monte_carlo_se = if (all(is.na(mc_var))) NA_real_ else sqrt(sum(mc_var)) / .N,
      n_pv_lower_above_srd = sum(per_value$lower > srd[[1L]]), srd = srd[[1L]], pair_r2 = pair_r2[[1L]],
      se_factor = f))
  }, by = by]
}

# ---- Inputs per sample ----

read_version = function(folder) {
  pooled = fread(file.path(folder, "pooled_rmse.csv"))[design == "full"]
  pfi = fread(file.path(folder, "pfi_fold.csv"))[design == "full",
    .(learner, outcome_id, fold, feature_group, features, importance, monte_carlo_se)]
  rmse = fread(file.path(folder, "fold_rmse.csv"))[design == "full", .(learner, outcome_id, fold, rmse)]
  ale = fread(file.path(folder, "ale.csv"))[feature == "METASPAM"]
  mean_rmse = pooled[, .(mean_rmse = mean(pooled_rmse)), by = learner]
  baseline = mean_rmse[learner == "featureless", mean_rmse]
  mean_rmse[, srd := 0.01 * (baseline - mean_rmse)]
  list(pfi = pfi, rmse = rmse, ale = ale, mean_rmse = mean_rmse)
}
data_by_version = setNames(lapply(versions$folder, read_version), versions$version)
srd_of = function(version, learner_id) data_by_version[[version]]$mean_rmse[learner == learner_id, srd]

pair_differences = function(version, learner_id, a, b, factor = 1) {
  pfi = data_by_version[[version]]$pfi[learner == learner_id]
  left = pfi[feature_group == a, .(outcome_id, fold, va = importance, sa = monte_carlo_se)]
  right = pfi[feature_group == b, .(outcome_id, fold, vb = importance, sb = monte_carlo_se)]
  joined = merge(left, right, by = c("outcome_id", "fold"))
  stopifnot(nrow(joined) == M * K)
  joined[, .(outcome_id, fold, d = va - factor * vb, mc_var = sa^2 + factor^2 * sb^2)]
}

# ---- C1, C2, C2 against the complete family, C4 (comparisons within one learner) ----

comparisons = list()
# `factor` multiplies the PFI of `b` (C4: twice the complete family); `pair_r2` and `se_factor` set the interval.
add_comparison = function(version, claim, learner_id, a, b, factor = 1, srd = srd_of(version, learner_id)) {
  r2 = pair_r2_of[[r2_sample_of[[version]]]](a, b)
  comparisons[[length(comparisons) + 1L]] <<- cbind(data.table(version = version, claim = claim, learner = learner_id,
    a = a, b = b, factor = factor, srd = srd, pair_r2 = r2, se_factor = .interval_factor(r2, interval_rule)),
    pair_differences(version, learner_id, a, b, factor))
}
for (version in versions$version) {
  individual = setdiff(unique(data_by_version[[version]]$pfi$feature_group), groups)
  stopifnot(length(individual) == 41L)
  for (a in named_five) for (b in setdiff(individual, named_five)) add_comparison(version, "C1", "xgboost", a, b)
  for (learner_id in learners) {
    for (b in setdiff(individual, "METASPAM")) add_comparison(version, "C2", learner_id, "METASPAM", b)
    for (b in c(setdiff(individual, c("METASPAM", ses_family)), "ses_family")) {
      add_comparison(version, "C2 with the complete family", learner_id, "METASPAM", b)
    }
  }
  add_comparison(version, "C4", "ridge_fixed", "socioeconomic_joint_block", "ses_family", factor = 2)
}

# ---- C3: none of the learners has more than twice the complete-family PFI of another (2 x b - a > SRD) ----

for (version in versions$version) {
  pfi = data_by_version[[version]]$pfi[feature_group == "ses_family"]
  for (a in learners) for (b in setdiff(learners, a)) {
    left = pfi[learner == a, .(outcome_id, fold, va = importance, sa = monte_carlo_se)]
    right = pfi[learner == b, .(outcome_id, fold, vb = importance, sb = monte_carlo_se)]
    joined = merge(left, right, by = c("outcome_id", "fold"))
    comparisons[[length(comparisons) + 1L]] = cbind(data.table(version = version, claim = "C3",
      learner = paste(b, "vs", a), a = paste("2 x", b), b = a, factor = 1, srd = srd_of(version, "xgboost"),
      pair_r2 = NA_real_, se_factor = 2), joined[, .(outcome_id, fold, d = 2 * vb - va, mc_var = 4 * sb^2 + sa^2)])
  }
}
comparisons = rbindlist(comparisons)
# For C3, `d` is twice the complete-family PFI of learner b minus that of learner a (a and b in the `learner` label).

# ---- C5: ALE of assessing credibility, 90th minus 10th percentile, against the minimum change of 10 ----

c5_rows = list()
for (version in versions$version) {
  ale = data_by_version[[version]]$ale
  values = unique(ale[, .(learner, outcome_id, fold, q10_to_q90)])
  for (learner_id in learners) {
    rows = values[learner == learner_id, .(outcome_id, fold, d = q10_to_q90, mc_var = NA_real_)]
    c5_rows[[length(c5_rows) + 1L]] = cbind(data.table(version = version, claim = "C5", learner = learner_id,
      a = "METASPAM ALE q90 - q10", b = "minimum change 10", factor = NA_real_, srd = minimum_change,
      pair_r2 = NA_real_, se_factor = 2), rows)
  }
}
c5_long = rbindlist(c5_rows)

summary_keys = c("version", "claim", "learner", "a", "b", "factor")
results = summarize_comparisons(comparisons, summary_keys)
c5 = summarize_comparisons(c5_long, summary_keys)
# For C5 the bound is the minimum change itself: supported if the lower limit exceeds 10, contradicted if the upper
# limit lies below 10.
status_c5 = function(lower, upper) fifelse(lower > minimum_change, "supported",
  fifelse(upper < minimum_change, "contradicted", "open"))
results[, `:=`(status = status(lower, upper, srd), status_rubin = status(rubin_lower, rubin_upper, srd),
  status_rubin_full_doubling = NA_character_)]
c5[, `:=`(status = status_c5(lower, upper), status_rubin = status_c5(rubin_lower, rubin_upper))]
# Check of the doubling convention: the factor applied to the whole Rubin standard error, T = f^2 W + f^2 (1 + 1/M) B.
full_doubling = function(estimate, W, B, df, f) {
  half = stats::qt(0.975, df) * sqrt(f^2 * W + f^2 * (1 + 1 / M) * B)
  list(estimate - half, estimate + half)
}
results[, c("rubin_lower_full", "rubin_upper_full") := full_doubling(rubin_estimate, W, B, rubin_df, se_factor)]
results[, status_rubin_full_doubling := status(rubin_lower_full, rubin_upper_full, srd)]
results[, monte_carlo_ratio := monte_carlo_se / (2 * se)]

# ---- Claim-level statuses ----

claim_rows = rbind(results[, .(version, claim, learner, a, b, estimate, lower, upper, rubin_estimate, rubin_lower,
  rubin_upper, srd, status, status_rubin, status_rubin_full_doubling, n_pv_lower_above_srd, monte_carlo_ratio)],
  c5[, .(version, claim, learner, a, b, estimate, lower, upper, rubin_estimate, rubin_lower, rubin_upper, srd, status,
    status_rubin, status_rubin_full_doubling = status_rubin, n_pv_lower_above_srd = NA_integer_,
    monte_carlo_ratio = NA_real_)])
weakest = claim_rows[order(lower - srd), .SD[1L], by = .(version, claim)]
weakest_rubin = claim_rows[order(rubin_lower - srd), .SD[1L], by = .(version, claim)]
statuses = claim_rows[, .(n_comparisons = .N, status = claim_status(status), status_rubin = claim_status(status_rubin),
  status_rubin_full_doubling = claim_status(status_rubin_full_doubling),
  largest_monte_carlo_ratio = suppressWarnings(max(monte_carlo_ratio, na.rm = TRUE))), by = .(version, claim)]
statuses = merge(statuses, weakest[, .(version, claim, weakest_learner = learner, weakest_a = a, weakest_b = b,
  weakest_estimate = estimate, weakest_lower = lower, weakest_upper = upper, srd)], by = c("version", "claim"))
statuses = merge(statuses, weakest_rubin[, .(version, claim, weakest_rubin_a = a, weakest_rubin_b = b,
  weakest_rubin_learner = learner, weakest_rubin_estimate = rubin_estimate, weakest_rubin_lower = rubin_lower,
  weakest_rubin_upper = rubin_upper)], by = c("version", "claim"))
statuses[is.infinite(largest_monte_carlo_ratio), largest_monte_carlo_ratio := NA_real_]
# Per plausible value: number of plausible values in which every decisive comparison of the claim has its fold-level
# lower limit (interval rule) above the SRD (C1-C4).
per_value = rbind(comparisons)[, .(lower = mean(d) - se_factor[[1L]] * q4 * sqrt((1 / K + 1 / (K - 1)) * stats::var(d)),
  srd = srd[[1L]]), by = c(summary_keys, "outcome_id")]
per_value_claim = per_value[, .(all_supported = all(lower > srd)), by = .(version, claim, outcome_id)][,
  .(n_pv_all_comparisons_supported = sum(all_supported)), by = .(version, claim)]
statuses = merge(statuses, per_value_claim, by = c("version", "claim"), all.x = TRUE)

# Runner-up of assessing credibility per learner (largest other individual predictor on average).
runner_up = rbindlist(lapply(versions$version, function(version) {
  pfi = data_by_version[[version]]$pfi[!feature_group %in% groups]
  averaged = pfi[, .(value = mean(importance)), by = .(learner, feature_group)]
  averaged[learner %in% learners][order(-value), .(first = feature_group[[1L]], first_value = value[[1L]],
    runner_up = feature_group[[2L]], runner_up_value = value[[2L]],
    complete_family = data_by_version[[version]]$pfi[learner == .BY$learner & feature_group == "ses_family",
      mean(importance)]), by = learner][, version := version][]
}))
setcolorder(runner_up, "version")
family_lead = results[claim == "C2 with the complete family" & b == "ses_family",
  .(version, learner, estimate, lower, upper, fold_values, rubin_estimate, rubin_lower, rubin_upper, srd, status,
    status_rubin)]
family_lead = merge(family_lead, runner_up, by = c("version", "learner"))

# C3 as a ratio (as in Supplement D): per fold, largest over smallest complete-family PFI across the learners whose
# averages are largest and smallest, each averaged over plausible values.
c3_ratio = rbindlist(lapply(versions$version, function(version) {
  pfi = data_by_version[[version]]$pfi[feature_group == "ses_family" & learner %in% learners]
  averaged = pfi[, .(value = mean(importance)), by = learner]
  largest = averaged[which.max(value), learner]
  smallest = averaged[which.min(value), learner]
  fold_ratio = pfi[, .(value = mean(importance)), by = .(learner, fold)][, .(ratio = value[learner == largest] /
    value[learner == smallest]), keyby = fold]$ratio
  bounds = fold_interval(fold_ratio)
  data.table(version = version, largest = largest, smallest = smallest, ratio_of_averages =
    averaged[learner == largest, value] / averaged[learner == smallest, value], fold_ratio_mean = bounds[["estimate"]],
    lower = bounds[["lower"]], upper = bounds[["upper"]], fold_values = paste(sprintf("%.3f", fold_ratio),
      collapse = "; "))
}))

# ALE condition for "rise": largest decrease between adjacent quantiles (Table S8: no decrease beyond the minimum
# change of 10 points).
rise = rbindlist(lapply(versions$version, function(version) {
  ale = data_by_version[[version]]$ale[learner %in% learners]
  single = ale[order(grid), .(decrease = max(c(0, -diff(ale)))), by = .(learner, outcome_id, fold)]
  fold_averaged = ale[, .(ale = mean(ale), n = .N), by = .(learner, outcome_id, grid)][order(grid),
    .(decrease = if (all(n == K)) max(c(0, -diff(ale))) else NA_real_), by = .(learner, outcome_id)]
  merge(single[, .(largest_decrease_single_fold = max(decrease)), by = learner],
    fold_averaged[, .(largest_decrease_fold_averaged = max(decrease)), by = learner], by = "learner")[,
    version := version][]
}))

# ---- Admission: point-estimate rule and cautious rule ----

admission_rows = list()
admit = function(version, rmse, explained, comparison_learners) {
  for (learner_id in comparison_learners) {
    left = rmse[learner == learner_id, .(outcome_id, fold, a = rmse)]
    right = rmse[learner == explained, .(outcome_id, fold, b = rmse)]
    joined = merge(left, right, by = c("outcome_id", "fold"))
    stopifnot(nrow(joined) == M * K)
    joined[, d := a - b]
    fold_values = joined[, .(d = mean(d)), keyby = fold]$d
    bounds = fold_interval(fold_values)
    r = rubin_interval(joined[, .(outcome_id, fold, d)])
    admission_rows[[length(admission_rows) + 1L]] <<- data.table(analysis = version, explained = explained,
      learner = learner_id, difference = bounds[["estimate"]], se = bounds[["se"]], lower = bounds[["lower"]],
      upper = bounds[["upper"]], rubin_lower = r[["rubin_lower"]], rubin_upper = r[["rubin_upper"]],
      fold_values = paste(sprintf("%.3f", fold_values), collapse = "; "),
      admitted_point_estimate = bounds[["estimate"]] <= tolerance,
      admitted_cautious = !(bounds[["lower"]] > tolerance),
      admitted_cautious_rubin = !(r[["rubin_lower"]] > tolerance))
  }
}
for (version in versions$version) {
  admit(version, data_by_version[[version]]$rmse, "xgboost", setdiff(learners, "xgboost"))
}
tuned_dir = file.path(base, "tuned_learners")
tuned_rmse = fread(file.path(tuned_dir, "fold_rmse.csv"))[design == "full", .(learner, outcome_id, fold, rmse)]
admit("tuned", tuned_rmse, "xgboost_tuned", c("random_forest_tuned", "ridge_fixed", "ridge_cv"))
admission = rbindlist(admission_rows)

# Tuned analysis with the cautiously admitted set: analogs of the second exploratory claim, C2, C3, and C5
# (point-estimate criteria, as in the tuned analysis).
tuned_set = c("xgboost_tuned", admission[analysis == "tuned" & admitted_cautious == TRUE, learner])
tuned_pfi = fread(file.path(tuned_dir, "pfi_summary.csv"))[design == "full" & learner %in% tuned_set]
tuned_individual = tuned_pfi[!feature_group %in% groups]
tuned_individual[, rank_pv := frank(-mean_importance, ties.method = "min"), by = .(learner, outcome_id)]
tuned_average = tuned_individual[, .(value = mean(mean_importance)), by = .(learner, feature_group)][order(-value)]
tuned_top5 = tuned_average[, .(top5 = paste(sort(feature_group[1:5]), collapse = ","),
  largest = feature_group[[1L]]), by = learner]
tuned_c2 = tuned_individual[rank_pv == 1L, .(n_pv_metaspam_largest = sum(feature_group == "METASPAM")), by = learner]
tuned_family = tuned_pfi[feature_group == "ses_family"]
tuned_c3_pv = tuned_family[, .(ratio = max(mean_importance) / min(mean_importance)), by = outcome_id]
tuned_c3_average = tuned_family[, .(value = mean(mean_importance)), by = learner][, max(value) / min(value)]
tuned_ale = unique(fread(file.path(tuned_dir, "ale.csv"))[feature == "METASPAM" & learner %in% tuned_set,
  .(learner, outcome_id, fold, q10_to_q90)])[, .(difference = mean(q10_to_q90)), by = .(learner, outcome_id)]
tuned_analogs = merge(merge(tuned_top5, tuned_c2, by = "learner"),
  tuned_ale[, .(c5_min_difference = min(difference), c5_max_difference = max(difference)), by = learner],
  by = "learner")
tuned_analogs[, `:=`(admitted_set = paste(tuned_set, collapse = ","),
  same_top5_as_all = uniqueN(top5) == 1L, c3_ratio_average = tuned_c3_average,
  c3_n_pv_at_most_2 = sum(tuned_c3_pv$ratio <= 2), c3_ratio_min = min(tuned_c3_pv$ratio),
  c3_ratio_max = max(tuned_c3_pv$ratio))]

# ALE of the tuned XGBoost: curve averaged over folds and plausible values, and its steps.
tuned_curve = fread(file.path(tuned_dir, "ale.csv"))[feature == "METASPAM" & learner == "xgboost_tuned"]
stopifnot(tuned_curve[, uniqueN(grid)] == 7L)
tuned_steps = tuned_curve[, .(ale = mean(ale)), by = grid][order(grid)][, step := c(NA_real_, diff(ale))][]
tuned_single = tuned_curve[order(grid), .(decrease = max(c(0, -diff(ale)))), by = .(outcome_id, fold)]
tuned_pv = tuned_curve[, .(ale = mean(ale)), by = .(outcome_id, grid)][order(grid),
  .(decrease = max(c(0, -diff(ale)))), by = outcome_id]
tuned_steps[, `:=`(largest_decrease_fold_averaged_single_pv = max(tuned_pv$decrease),
  largest_decrease_single_fold = max(tuned_single$decrease), minimum_change = minimum_change)]

# ---- Tuning budget and the position of the chosen configurations in the search space ----

search_space = data.table(
  learner = c(rep("xgboost", 6L), rep("random_forest", 3L)),
  parameter = c("nrounds", "eta", "max_depth", "min_child_weight", "subsample", "colsample_bytree", "mtry", "size",
    "fraction"),
  name = c("nrounds", "eta", "max_depth", "min_child_weight", "subsample", "colsample_bytree", "mtry",
    "min.node.size", "sample.fraction"),
  lower = c(50, 0.01, 2, 1, 0.5, 0.5, 3, 5, 0.5), upper = c(1000, 0.3, 8, 50, 1, 1, 40, 100, 1),
  scale = c("linear", "log", "linear", "log", "linear", "linear", "linear", "log", "linear"),
  evaluations = c(rep(30L, 6L), rep(20L, 3L)))
tuning = fread(file.path(base, "tuning_check/tuning_check_folds.csv"))[version == "tuned"]
chosen = rbindlist(lapply(seq_len(nrow(tuning)), function(i) {
  parts = strsplit(strsplit(tuning$chosen[[i]], "; ", fixed = TRUE)[[1L]], "=", fixed = TRUE)
  data.table(learner = tuning$learner[[i]], fold = tuning$fold[[i]], parameter = vapply(parts, `[[`, "", 1L),
    value = as.numeric(vapply(parts, `[[`, "", 2L)))
}))
budget = merge(chosen, search_space, by = c("learner", "parameter"))
budget[, position := fifelse(scale == "log", (log(value) - log(lower)) / (log(upper) - log(lower)),
  (value - lower) / (upper - lower))]
budget[, parameter := NULL]
setcolorder(budget, c("learner", "fold", "name", "value", "lower", "upper", "scale", "position", "evaluations"))
setorder(budget, learner, name, fold)

# ---- Write ----

comparison_columns = c(summary_keys, "estimate", "se", "lower", "upper", "fold_values", "rubin_estimate",
  "rubin_lower", "rubin_upper", "rubin_df", "rubin_lambda", "W", "B", "srd", "status", "status_rubin",
  "rubin_lower_full", "rubin_upper_full", "status_rubin_full_doubling", "n_pv_lower_above_srd", "monte_carlo_se",
  "monte_carlo_ratio", "pair_r2", "se_factor")
fwrite(results[, ..comparison_columns], file.path(output_dir, "comparisons.csv"))
fwrite(c5[, c(summary_keys, "estimate", "se", "lower", "upper", "fold_values", "rubin_estimate", "rubin_lower",
  "rubin_upper", "rubin_df", "rubin_lambda", "srd", "status", "status_rubin", "n_pv_lower_above_srd"), with = FALSE],
  file.path(output_dir, "c5_ale.csv"))
fwrite(statuses, file.path(output_dir, "claim_status.csv"))
fwrite(family_lead, file.path(output_dir, "c2_complete_family.csv"))
fwrite(c3_ratio, file.path(output_dir, "c3_ratio.csv"))
fwrite(rise, file.path(output_dir, "rise_condition.csv"))
fwrite(admission, file.path(output_dir, "admission.csv"))
fwrite(tuned_analogs, file.path(output_dir, "tuned_cautious_analogs.csv"))
fwrite(tuned_steps, file.path(output_dir, "tuned_xgboost_ale_steps.csv"))
fwrite(budget, file.path(output_dir, "tuning_budget.csv"))
writeLines(capture.output(sessionInfo()), file.path(output_dir, "sessionInfo.txt"))
print(statuses[, .(version, claim, status, status_rubin, status_rubin_full_doubling, weakest_learner, weakest_a,
  weakest_b, est = round(weakest_estimate, 2), lo = round(weakest_lower, 2), up = round(weakest_upper, 2),
  srd = round(srd, 3), n_pv_all_comparisons_supported)])
