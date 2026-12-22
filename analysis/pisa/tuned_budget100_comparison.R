# PISA: the tuned learners with 100 evaluations per learner compared with those of the tuning check (30 and 20
# evaluations), from the stored aggregates of analysis/pisa/tuned_learners.R (no data, no refitting).
#
# Inputs: analysis/pisa/results/ses_reanalysis/tuned_learners/ (configurations of analysis/pisa/tuning_check.R) and
# analysis/pisa/results/tuned_learners_budget100/ (configurations of analysis/pisa/tuning_budget100.R, in its tuning/
# subfolder). For each run: held-out RMSE and the improvement over the model without predictors; admission relative to
# the tuned XGBoost under a tolerance of 5 points and of 10% of the tuned XGBoost's improvement, each on the point
# estimate and under the cautious rule (admitted unless the lower limit of the doubled interval exceeds the
# tolerance); top fives; the block of ESCS, parental occupation, and home possessions against the complete family of
# eight indices; the analogs of the second exploratory claim, C1-C5, and the initial socioeconomic claim, on point
# estimates and under the interval rule; and the position of the chosen configurations in the search ranges.
# Rules as in analysis/pisa/posthoc_intervals.R: smallest relevant difference (SRD) 1% of the improvement of the
# learner whose PFI values are compared (of the tuned XGBoost for comparisons across learners; the minimum change of
# 10 points for C5); fold-level interval: corrected resampled t interval of the five fold values, each averaged over
# the 10 plausible values, with the standard error multiplied by the factor of the interval rule: 2, and 3 for a
# comparison of two predictors whose pairwise R^2 is at least .16 (the tie rule's estimate in the exploratory sample,
# analysis/pisa/results/predictor_dependence/pair_r2.csv, pairwise complete observations; for two groups the largest
# R^2 between a member of one and a member of the other, 1 if a predictor belongs to both); single-predictor
# properties and comparisons of two learners keep factor 2. Rubin interval: T = f^2 W + (1 + 1/M)B with the same factor
# f and Barnard-Rubin degrees of freedom (complete-data df 4). Every comparison also carries its factor-2 and factor-3
# intervals. Only aggregate tables are written.
#
# Usage (from the repository root): Rscript analysis/pisa/tuned_budget100_comparison.R
# Runtime: a few seconds on one core.

suppressPackageStartupMessages(library(data.table))
setDTthreads(1L)
root = normalizePath(".", mustWork = TRUE)
runs = data.table(run = c("evaluations_30", "evaluations_100"),
  folder = file.path(root, "analysis/pisa/results", c("ses_reanalysis/tuned_learners", "tuned_learners_budget100")))
output_dir = file.path(root, "analysis/pisa/results/tuned_learners_budget100/comparison")
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
K = 5L
M = 10L
q4 = stats::qt(0.975, K - 1L)
minimum_change = 10
explained = "xgboost_tuned"
learners = c("xgboost_tuned", "random_forest_tuned", "ridge_fixed", "ridge_cv")
groups = c("socioeconomic_joint_block", "ses_family", "homepos_family")

fold_interval = function(values, factor = 2) {
  se = sqrt((1 / K + 1 / (K - 1)) * stats::var(values))
  c(estimate = mean(values), se = se, lower = mean(values) - factor * q4 * se, upper = mean(values) + factor * q4 * se)
}
rubin_interval = function(table, factor = 2) {
  per_value = table[, .(q = mean(d), u = (1 / K + 1 / (K - 1)) * stats::var(d)), by = outcome_id]
  within = mean(per_value$u)
  between = stats::var(per_value$q)
  total = factor^2 * within + (1 + 1 / M) * between
  lambda = (1 + 1 / M) * between / total
  df_m = if (lambda > 0) (M - 1) / lambda^2 else Inf
  df_observed = (K - 1 + 1) / (K - 1 + 3) * (K - 1) * (1 - lambda)
  df = 1 / (1 / df_m + 1 / df_observed)
  half = stats::qt(0.975, df) * sqrt(total)
  c(rubin_lower = mean(per_value$q) - half, rubin_upper = mean(per_value$q) + half)
}
status = function(lower, upper, margin) fifelse(lower > margin, "supported", fifelse(upper < -margin, "contradicted",
  fifelse(lower >= -margin & upper <= margin, "open (negligible difference)", "open")))
claim_status = function(x) if (all(x == "supported")) "supported" else if (any(x == "contradicted")) "contradicted" else
  "open"
# `factor`: the factor of the interval rule for this comparison; the factor-2 and factor-3 intervals are also kept.
summarize_difference = function(table, margin, factor = 2, r2 = NA_real_) {
  fold_values = table[, .(d = mean(d)), keyby = fold]$d
  a = fold_interval(fold_values, factor)
  r = rubin_interval(table, factor)
  a2 = fold_interval(fold_values, 2)
  a3 = fold_interval(fold_values, 3)
  data.table(estimate = a[["estimate"]], se = a[["se"]], factor = factor, r2 = r2, lower = a[["lower"]],
    upper = a[["upper"]], rubin_lower = r[["rubin_lower"]], rubin_upper = r[["rubin_upper"]], srd = margin,
    status = status(a[["lower"]], a[["upper"]], margin), status_rubin = status(r[["rubin_lower"]], r[["rubin_upper"]],
      margin), lower_factor2 = a2[["lower"]], upper_factor2 = a2[["upper"]],
    status_factor2 = status(a2[["lower"]], a2[["upper"]], margin), lower_factor3 = a3[["lower"]],
    upper_factor3 = a3[["upper"]], status_factor3 = status(a3[["lower"]], a3[["upper"]], margin),
    monte_carlo_se = if ("mc_var" %in% names(table)) sqrt(sum(table$mc_var)) / nrow(table) else NA_real_,
    fold_values = paste(sprintf("%.3f", fold_values), collapse = "; "))[,
    monte_carlo_ratio := monte_carlo_se / (2 * se)][]
}
# Graded factor of the interval rule (analysis/shared/interval_rule.R): 3 for a comparison whose sides predict each
# other with a pairwise R^2 of at least .16 (for groups: the largest R^2 between a member of one side and a member of
# the other, 1 if a predictor is on both sides), otherwise 2; comparisons of learners keep 2. Pairwise R^2 from the
# tie-rule estimate in the exploratory sample (analysis/pisa/results/predictor_dependence/pair_r2.csv, pairwise
# complete observations). --interval-factor=uniform gives every comparison the factor 2.
source(file.path(root, "analysis/shared/interval_rule.R"))
rule = .interval_rule()
pair_table = fread(file.path(root, "analysis/pisa/results/predictor_dependence/pair_r2.csv"))[sample == "exploratory" &
  data == "pairwise complete observations", .(a = predictor_a, b = predictor_b, r2 = r2_max)]
group_members = list(socioeconomic_joint_block = c("ESCS", "HISEI", "HOMEPOS"),
  ses_family = c("ESCS", "HISEI", "PARED", "HOMEPOS", "WEALTH", "HEDRES", "CULTPOSS", "ICTRES"),
  homepos_family = c("HOMEPOS", "WEALTH", "HEDRES", "CULTPOSS", "ICTRES"))
pair_r2_lookup = .pair_r2_from_table(pair_table, group_members)
pair_r2 = function(first, second) {
  value = pair_r2_lookup(first, second)
  if (length(value) != 1L || is.na(value)) stop("No pairwise R^2 for ", first, " and ", second, call. = FALSE)
  value
}
factor_for = function(first, second) .interval_factor(pair_r2(first, second), rule)

read_run = function(folder) {
  list(pooled = fread(file.path(folder, "pooled_rmse.csv"))[design == "full"],
    rmse = fread(file.path(folder, "fold_rmse.csv"))[design == "full", .(learner, outcome_id, fold, rmse)],
    pfi = fread(file.path(folder, "pfi_fold.csv"))[design == "full",
      .(learner, outcome_id, fold, feature_group, importance, monte_carlo_se)],
    summary = fread(file.path(folder, "pfi_summary.csv"))[design == "full"],
    ale = fread(file.path(folder, "ale.csv"))[feature == "METASPAM"],
    per_pv = fread(file.path(folder, "per_pv_summary.csv")),
    learner_summary = fread(file.path(folder, "learner_summary.csv")))
}
data_by_run = setNames(lapply(runs$folder, read_run), runs$run)

pfi_difference = function(run, learner_a, a, learner_b, b, factor = 1) {
  pfi = data_by_run[[run]]$pfi
  joined = merge(pfi[learner == learner_a & feature_group == a, .(outcome_id, fold, va = importance, sa = monte_carlo_se)],
    pfi[learner == learner_b & feature_group == b, .(outcome_id, fold, vb = importance, sb = monte_carlo_se)],
    by = c("outcome_id", "fold"))
  stopifnot(nrow(joined) == M * K)
  joined[, .(outcome_id, fold, d = va - factor * vb, mc_var = sa^2 + factor^2 * sb^2)]
}

rmse_rows = list(); admission_rows = list(); top_rows = list(); ses_rows = list(); analog_rows = list()
comparison_rows = list()
for (run in runs$run) {
  x = data_by_run[[run]]
  mean_rmse = x$pooled[, .(mean_rmse = mean(pooled_rmse), min_rmse = min(pooled_rmse), max_rmse = max(pooled_rmse)),
    by = learner]
  baseline = mean_rmse[learner == "featureless", mean_rmse]
  mean_rmse[, improvement := baseline - mean_rmse]
  mean_rmse[, retained_share := improvement / improvement[learner == explained]]
  mean_rmse[, srd := 0.01 * improvement]
  rmse_rows[[run]] = cbind(run = run, mean_rmse)
  improvement_explained = mean_rmse[learner == explained, improvement]
  srd_of = function(learner_id) mean_rmse[learner == learner_id, srd]

  # Admission relative to the tuned XGBoost.
  for (learner_id in setdiff(learners, explained)) {
    joined = merge(x$rmse[learner == learner_id, .(outcome_id, fold, a = rmse)],
      x$rmse[learner == explained, .(outcome_id, fold, b = rmse)], by = c("outcome_id", "fold"))
    joined[, d := a - b]
    s = summarize_difference(joined[, .(outcome_id, fold, d)], NA_real_)
    tolerance_share = 0.10 * improvement_explained
    admission_rows[[length(admission_rows) + 1L]] = data.table(run = run, learner = learner_id,
      difference = s$estimate, se = s$se, lower = s$lower, upper = s$upper, rubin_lower = s$rubin_lower,
      rubin_upper = s$rubin_upper, fold_values = s$fold_values, tolerance_10pct = tolerance_share,
      admitted_point_5 = s$estimate <= 5, admitted_cautious_5 = !(s$lower > 5),
      admitted_point_10pct = s$estimate <= tolerance_share, admitted_cautious_10pct = !(s$lower > tolerance_share),
      admitted_cautious_10pct_rubin = !(s$rubin_lower > tolerance_share))
  }

  # Top fives (PFI averaged over plausible values; individual predictors).
  individual = x$summary[!feature_group %in% groups & learner %in% learners]
  individual[, rank_pv := frank(-mean_importance, ties.method = "min"), by = .(learner, outcome_id)]
  averaged = individual[, .(mean_pfi = mean(mean_importance), min_pfi = min(mean_importance),
    max_pfi = max(mean_importance), n_pv_top5 = sum(rank_pv <= 5L)), by = .(learner, feature_group)]
  averaged[, rank := frank(-mean_pfi, ties.method = "first"), by = learner]
  averaged = merge(averaged, mean_rmse[, .(learner, improvement)], by = "learner")
  averaged[, share_of_improvement := mean_pfi / improvement]
  top5_set = function(learner_id) sort(averaged[learner == learner_id & rank <= 5L, feature_group])
  recurrence = individual[rank_pv <= 5L, .(set = paste(sort(feature_group), collapse = "|")), by = .(learner,
    outcome_id)][, .(n_pv_same_top5 = sum(set == paste(top5_set(.BY$learner), collapse = "|"))), by = learner]
  top_rows[[run]] = merge(cbind(run = run, averaged[rank <= 8L]), recurrence, by = "learner")

  # Block against complete family per learner.
  for (learner_id in learners) {
    s = summarize_difference(pfi_difference(run, learner_id, "socioeconomic_joint_block", learner_id, "ses_family"),
      srd_of(learner_id), factor_for("socioeconomic_joint_block", "ses_family"),
      pair_r2("socioeconomic_joint_block", "ses_family"))
    values = x$per_pv[learner == learner_id]
    ses_rows[[length(ses_rows) + 1L]] = cbind(data.table(run = run, learner = learner_id,
      block = mean(values$block), complete_family = mean(values$ses_family),
      homepos_family = mean(values$homepos_family), ratio_of_means = mean(values$block) / mean(values$ses_family),
      ratio_min = min(values$block_to_family), ratio_max = max(values$block_to_family),
      n_pv_ratio_at_least_2 = sum(values$block_to_family >= 2),
      escs_composite_only = mean(values$escs_composite_only), components_jointly = mean(values$components_jointly)),
      s[, .(difference = estimate, r2, factor, lower, upper, rubin_lower, rubin_upper, srd, status, status_rubin,
        lower_factor2, upper_factor2, status_factor2, monte_carlo_se, monte_carlo_ratio, fold_values)])
  }

  # Analogs for the admitted sets under the two cautious rules.
  current_run = run
  admission_run = rbindlist(admission_rows)[run == current_run]
  sets = list(default_10pct = c(explained, admission_run[admitted_cautious_10pct == TRUE, learner]),
    points_5 = c(explained, admission_run[admitted_cautious_5 == TRUE, learner]))
  individual_names = setdiff(unique(x$pfi$feature_group), groups)
  for (set_name in names(sets)) {
    admitted = sets[[set_name]]
    add = function(claim, point, comparisons) {
      if (!is.null(comparisons)) {
        comparison_rows[[length(comparison_rows) + 1L]] <<- cbind(data.table(run = run, admitted_rule = set_name,
          claim = claim), comparisons[, .(label, r2, factor, estimate, lower, upper, rubin_lower, rubin_upper, srd,
          status, status_rubin, lower_factor2, upper_factor2, status_factor2, lower_factor3, upper_factor3,
          status_factor3, monte_carlo_se, monte_carlo_ratio)])
      }
      analog_rows[[length(analog_rows) + 1L]] <<- data.table(run = run, admitted_rule = set_name,
        admitted = paste(admitted, collapse = ","), claim = claim, point_estimate = point,
        n_comparisons = if (is.null(comparisons)) NA_integer_ else nrow(comparisons),
        n_supported = if (is.null(comparisons)) NA_integer_ else sum(comparisons$status == "supported"),
        n_supported_rubin = if (is.null(comparisons)) NA_integer_ else sum(comparisons$status_rubin == "supported"),
        n_factor3 = if (is.null(comparisons)) NA_integer_ else sum(comparisons$factor == 3),
        largest_monte_carlo_ratio = if (is.null(comparisons)) NA_real_ else
          suppressWarnings(max(comparisons$monte_carlo_ratio, na.rm = TRUE)),
        n_status_differs_from_factor2 = if (is.null(comparisons)) NA_integer_ else
          sum(comparisons$status != comparisons$status_factor2),
        status_factor2 = if (is.null(comparisons)) NA_character_ else claim_status(comparisons$status_factor2),
        status = if (is.null(comparisons)) NA_character_ else claim_status(comparisons$status),
        status_rubin = if (is.null(comparisons)) NA_character_ else claim_status(comparisons$status_rubin),
        weakest = if (is.null(comparisons)) NA_character_ else comparisons[order(lower - srd)][1L,
          sprintf("%s: %.2f [%.2f, %.2f]; Rubin [%.2f, %.2f]; SRD %.3f", label, estimate, lower, upper, rubin_lower,
            rubin_upper, srd)])
    }
    # Second exploratory claim: same top five.
    sets_admitted = lapply(admitted, top5_set)
    add("second exploratory claim: same top five", sprintf("%s (%s)",
      if (all(vapply(sets_admitted, identical, logical(1L), sets_admitted[[1L]]))) "holds" else "fails",
      paste(sprintf("%s: %s", admitted, vapply(sets_admitted, paste, "", collapse = ",")), collapse = "; ")), NULL)
    # C1 analog: the tuned XGBoost's own top five against every other predictor.
    named = top5_set(explained)
    c1 = rbindlist(lapply(named, function(a) rbindlist(lapply(setdiff(individual_names, named), function(b) {
      cbind(label = paste(a, "-", b), summarize_difference(pfi_difference(run, explained, a, explained, b),
        srd_of(explained), factor_for(a, b), pair_r2(a, b)))
    }))))
    add("C1 analog: tuned XGBoost top five in every plausible value", sprintf("same set in %d of 10 (%s)",
      recurrence[learner == explained, n_pv_same_top5], paste(averaged[learner == explained & rank <= 5L][order(rank),
        feature_group], collapse = ", ")), c1)
    # C2 analog: assessing credibility the largest predictor of every admitted learner.
    c2 = rbindlist(lapply(admitted, function(learner_id) rbindlist(lapply(setdiff(individual_names, "METASPAM"),
      function(b) cbind(label = paste(learner_id, "METASPAM -", b), summarize_difference(pfi_difference(run, learner_id,
        "METASPAM", learner_id, b), srd_of(learner_id), factor_for("METASPAM", b), pair_r2("METASPAM", b)))))))
    c2_point = averaged[learner %in% admitted][order(rank), .(largest = feature_group[[1L]]), by = learner]
    c2_pv = individual[learner %in% admitted & rank_pv == 1L, .(n = sum(feature_group == "METASPAM")), by = learner]
    add("C2 analog: assessing credibility the largest predictor of every admitted learner",
      paste(sprintf("%s: largest %s, in %d of 10", c2_point$learner, c2_point$largest,
        c2_pv[match(c2_point$learner, learner), n]), collapse = "; "), c2)
    # C3 analog: complete family, no admitted learner more than twice another.
    family = x$per_pv[learner %in% admitted, .(learner, outcome_id, ses_family)]
    ratio_average = family[, .(v = mean(ses_family)), by = learner][, max(v) / min(v)]
    ratio_pv = family[, .(r = max(ses_family) / min(ses_family)), by = outcome_id]$r
    c3 = if (length(admitted) < 2L) NULL else rbindlist(lapply(admitted, function(a) rbindlist(lapply(setdiff(admitted,
      a), function(b) cbind(label = paste("2 x", b, "-", a), summarize_difference(pfi_difference(run, b, "ses_family",
        a, "ses_family", factor = 0.5)[, .(outcome_id, fold, d = 2 * d, mc_var = 4 * mc_var)], srd_of(explained)))))))
    add("C3 analog: complete-family PFI at most twice across admitted learners",
      sprintf("ratio %.2f on average; at most 2 in %d of 10 (%.2f-%.2f)", ratio_average, sum(ratio_pv <= 2),
        min(ratio_pv), max(ratio_pv)), c3)
    # C4 analog: block at least twice the complete family, per admitted learner.
    c4 = rbindlist(lapply(admitted, function(learner_id) cbind(label = paste(learner_id, "block - 2 x family"),
      summarize_difference(pfi_difference(run, learner_id, "socioeconomic_joint_block", learner_id, "ses_family",
        factor = 2), srd_of(learner_id), factor_for("socioeconomic_joint_block", "ses_family"),
        pair_r2("socioeconomic_joint_block", "ses_family")))))
    c4[, learner := sub(" block.*", "", label)]
    add("C4 analog: block at least twice the complete family (per admitted learner)",
      paste(sprintf("%s: ratio %.2f-%.2f", admitted, vapply(admitted, function(l) min(x$per_pv[learner == l,
        block_to_family]), 0), vapply(admitted, function(l) max(x$per_pv[learner == l, block_to_family]), 0)),
        collapse = "; "), c4)
    # C5 analog: ALE of METASPAM, 90th minus 10th percentile, at least 10; rise condition.
    ale = x$ale[learner %in% admitted]
    values = unique(ale[, .(learner, outcome_id, fold, q10_to_q90)])
    c5 = rbindlist(lapply(admitted, function(learner_id) {
      s = summarize_difference(values[learner == learner_id, .(outcome_id, fold, d = q10_to_q90)], minimum_change)
      s[, `:=`(status = fifelse(lower > minimum_change, "supported", fifelse(upper < minimum_change, "contradicted",
        "open")), status_rubin = fifelse(rubin_lower > minimum_change, "supported", fifelse(rubin_upper <
        minimum_change, "contradicted", "open")))]
      cbind(label = paste(learner_id, "ALE q90 - q10"), s)
    }))
    decrease = ale[order(grid), .(dec = max(c(0, -diff(ale)))), by = .(learner, outcome_id, fold)][,
      .(largest_single = max(dec)), by = learner]
    averaged_curve = ale[, .(ale = mean(ale)), by = .(learner, outcome_id, grid)][order(grid),
      .(dec = max(c(0, -diff(ale)))), by = .(learner, outcome_id)][, .(largest_pv = max(dec)), by = learner]
    point_c5 = values[, .(d = mean(q10_to_q90)), by = .(learner, outcome_id)][, .(mn = min(d), mx = max(d)), by = learner]
    add("C5 analog: ALE rise of at least 10 points in every admitted learner and plausible value",
      paste(sprintf("%s: %.1f-%.1f; largest decrease %.2f (one plausible value, fold average), %.2f (single fold)",
        point_c5$learner, point_c5$mn, point_c5$mx, averaged_curve[match(point_c5$learner, learner), largest_pv],
        decrease[match(point_c5$learner, learner), largest_single]), collapse = "; "), c5)
    # Initial socioeconomic claim with tuned comparators: linear regression's block at least twice theirs.
    initial = rbindlist(lapply(c("xgboost_tuned", "random_forest_tuned"), function(b) cbind(label = paste(
      "linear block - 2 x", b, "block"), summarize_difference(pfi_difference(run, "ridge_fixed",
        "socioeconomic_joint_block", b, "socioeconomic_joint_block", factor = 2), srd_of("ridge_fixed")))))
    blocks = x$per_pv[, .(learner, outcome_id, block)]
    ratio_xgb = blocks[learner == "ridge_fixed", block] / blocks[learner == "xgboost_tuned", block]
    ratio_rf = blocks[learner == "ridge_fixed", block] / blocks[learner == "random_forest_tuned", block]
    add("Initial socioeconomic claim with tuned comparators", sprintf(
      "holds in %d of 10 (ratio to tuned XGBoost %.2f-%.2f, to tuned random forest %.2f-%.2f)",
      sum(ratio_xgb >= 2 & ratio_rf >= 2), min(ratio_xgb), max(ratio_xgb), min(ratio_rf), max(ratio_rf)), initial)
  }
}

# Configurations and their position in the search ranges.
ranges_30 = data.table(learner = c(rep("xgboost", 6L), rep("random_forest", 3L)),
  name = c("nrounds", "eta", "max_depth", "min_child_weight", "subsample", "colsample_bytree", "mtry", "size",
    "fraction"),
  lower = c(50, 0.01, 2, 1, 0.5, 0.5, 3, 5, 0.5), upper = c(1000, 0.3, 8, 50, 1, 1, 40, 100, 1),
  scale = c("linear", "log", "linear", "log", "linear", "linear", "linear", "log", "linear"))
parse_chosen = function(file) {
  folds = fread(file)[version == "tuned"]
  rbindlist(lapply(seq_len(nrow(folds)), function(i) {
    parts = strsplit(strsplit(folds$chosen[[i]], "; ", fixed = TRUE)[[1L]], "=", fixed = TRUE)
    data.table(learner = folds$learner[[i]], fold = folds$fold[[i]], name = vapply(parts, `[[`, "", 1L),
      value = as.numeric(vapply(parts, `[[`, "", 2L)), outer_rmse_pv1 = folds$rmse[[i]])
  }))
}
configurations_30 = merge(parse_chosen(file.path(root,
  "analysis/pisa/results/ses_reanalysis/tuning_check/tuning_check_folds.csv")), ranges_30, by = c("learner", "name"))
configurations_30[, position := fifelse(scale == "log", (log(value) - log(lower)) / (log(upper) - log(lower)),
  (value - lower) / (upper - lower))]
configurations_100 = fread(file.path(runs$folder[[2L]], "tuning/chosen_bounds.csv"))
configurations = rbind(cbind(run = "evaluations_30", configurations_30[, .(learner, fold, name, value, lower, upper,
  scale, position)]), cbind(run = "evaluations_100", configurations_100[, .(learner, fold, name, value, lower, upper,
  scale, position)]))
configurations[, at_bound := position <= 0.02 | position >= 0.98]

fwrite(rbindlist(rmse_rows), file.path(output_dir, "rmse.csv"))
fwrite(rbindlist(admission_rows), file.path(output_dir, "admission.csv"))
fwrite(rbindlist(top_rows), file.path(output_dir, "top_predictors.csv"))
fwrite(rbindlist(ses_rows), file.path(output_dir, "socioeconomic.csv"))
fwrite(rbindlist(analog_rows), file.path(output_dir, "analogs.csv"))
# Every decisive comparison of the analogs in both runs, and the comparisons whose status differs between the runs
# (C1: the named predictors are each run's own top five, so its comparisons are matched by label only where they
# coincide).
comparisons_all = rbindlist(comparison_rows)
fwrite(comparisons_all, file.path(output_dir, "comparisons.csv"))
paired = merge(comparisons_all[run == "evaluations_30"], comparisons_all[run == "evaluations_100"],
  by = c("admitted_rule", "claim", "label"), suffixes = c("_30", "_100"))
fwrite(paired[status_30 != status_100 | status_rubin_30 != status_rubin_100, .(admitted_rule, claim, label,
  estimate_30, lower_30, upper_30, status_30, estimate_100, lower_100, upper_100, status_100, status_rubin_30,
  status_rubin_100)], file.path(output_dir, "status_changes.csv"))
fwrite(configurations, file.path(output_dir, "configurations.csv"))
writeLines(capture.output(sessionInfo()), file.path(output_dir, "sessionInfo.txt"))
print(rbindlist(rmse_rows))
print(rbindlist(admission_rows)[, .(run, learner, difference, lower, upper, tolerance_10pct, admitted_cautious_5,
  admitted_cautious_10pct)])
print(rbindlist(analog_rows)[, .(run, admitted_rule, claim, status, status_rubin)])
