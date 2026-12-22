# PISA sensitivity analysis without Spain: the confirmatory claims C1-C5 and their decisive numbers with and without
# Spain's students. The OECD did not publish Spain's PISA 2018 reading results because of implausible response
# behavior; Spain's students are part of both samples of the stored analysis.
#
# Inputs: the stored aggregates (analysis/pisa/results/ses_reanalysis/{exploratory,confirmatory}/ and
# confirmatory_*.csv) and those of the run without Spain, made by
#   Rscript analysis/pisa/ses_reanalysis.R --stage=<stage> --exclude-country=ESP \
#     --learners=xgboost,random_forest,ridge_fixed,ridge_cv,featureless --designs=full \
#     --output-dir=analysis/pisa/results/ses_reanalysis/without_spain/<stage>
#   Rscript analysis/pisa/evaluate_confirmatory.R --results-dir=analysis/pisa/results/ses_reanalysis/without_spain
# Output: analysis/pisa/results/ses_reanalysis/without_spain/comparison.csv (one row per stage, claim, and quantity;
# columns original, without_spain, changed) and sessionInfo.txt. The quantities are those of the prespecified criteria
# in analysis/pisa/confirmatory_claims.md, recomputed as in evaluate_confirmatory.R and checked against its
# observations, plus margins for context (C1: gap between XGBoost's fifth and sixth predictor; C2: fold-level lead of
# assessing credibility in linear regression with corrected intervals, and plausible values in which the order is
# within Monte Carlo error; C5: largest decrease between adjacent ALE grid points). The interval rule of the C2 lead
# doubles the standard error, or triples it if the two predictors have a pairwise R^2 of at least .16 (graded factor;
# r2_max of analysis/pisa/results/predictor_dependence/pair_r2.csv, pairwise complete observations, in the full sample
# of the stage, also for the run without Spain); --interval-factor=uniform doubles it in every case. Needs only
# data.table; runtime a few seconds.
# Usage (from the repository root):
#   Rscript analysis/pisa/compare_without_spain.R [--interval-factor=uniform]

suppressPackageStartupMessages(library(data.table))
args = commandArgs(trailingOnly = TRUE)
arg_value = function(name, default) {
  hit = grep(paste0("^--", name, "="), args, value = TRUE)
  if (length(hit)) sub(paste0("^--", name, "="), "", hit[[1L]]) else default
}
original_dir = arg_value("original-dir", "analysis/pisa/results/ses_reanalysis")
without_dir = arg_value("without-dir", file.path(original_dir, "without_spain"))
source("analysis/shared/interval_rule.R", local = FALSE)
interval_rule = .interval_rule(args)
pair_r2_table = fread("analysis/pisa/results/predictor_dependence/pair_r2.csv")[data == "pairwise complete observations"]
pair_r2_of = lapply(c(exploratory = "exploratory", confirmatory = "confirmatory"), function(s) {
  .pair_r2_from_table(pair_r2_table[sample == s, .(a = predictor_a, b = predictor_b, r2 = r2_max)])
})
rule_label = if (identical(interval_rule$mode, "uniform")) "corrected 95% interval with doubled standard error" else
  "corrected 95% interval under the interval rule (standard error doubled; tripled for pairwise R^2 >= .16)"
blocks = c("socioeconomic_joint_block", "ses_family", "homepos_family")
named = c("METASPAM", "METASUM", "SCREADCOMP", "JOYREAD", "SCREADDIFF")
learners = c("xgboost", "random_forest", "ridge_fixed", "ridge_cv")
learner_names = c(xgboost = "XGBoost", random_forest = "random forest", ridge_fixed = "linear regression",
  ridge_cv = "ridge regression", featureless = "model without predictors")

decisive_numbers = function(dir, which_stage) {
  read = function(...) fread(file.path(dir, ...))
  sample = read(which_stage, "sample_description.csv")
  admission = read("confirmatory_admission.csv")[stage == which_stage]
  assessment = read("confirmatory_assessment.csv")[stage == which_stage]
  detail_c2 = read("confirmatory_detail_c2.csv")[stage == which_stage]
  detail_c4 = read("confirmatory_detail_c4.csv")[stage == which_stage]
  detail_c5 = read("confirmatory_detail_c5.csv")[stage == which_stage]
  pfi = read(which_stage, "pfi_summary.csv")[design == "full"]
  ale = read(which_stage, "ale.csv")[design == "full" & feature == "METASPAM"]
  admitted = admission[learner != "featureless" & admitted == TRUE, learner]
  reference = admission[learner == "xgboost", mean_rmse]
  observation = function(claim_id) assessment[claim == claim_id, observation]
  rows = list()
  # Counts are integers, assessments and admissions logical (verdict rows), everything else has four decimals.
  add = function(claim, quantity, value) {
    stopifnot(length(value) == 1L, !is.na(value))
    text = if (is.logical(value)) as.character(value) else if (is.integer(value)) sprintf("%d", value) else
      sprintf("%.4f", round(value, 4L) + 0)
    rows[[length(rows) + 1L]] <<- data.table(stage = which_stage, claim = claim, quantity = quantity, value = text,
      verdict = is.logical(value))
  }

  add("sample", "students", sample$n_students)
  add("sample", "countries", sample$n_countries)
  add("sample", "schools", sample$n_schools)
  if (which_stage == "confirmatory") add("sample", "schools shared with the exploratory sample",
    sample$n_schools_shared_with_exploratory)

  for (model in c(learners, "featureless")) {
    add("admission", sprintf("%s: mean held-out RMSE", learner_names[[model]]), admission[learner == model, mean_rmse])
  }
  for (model in setdiff(learners, "xgboost")) {
    add("admission", sprintf("%s: RMSE minus XGBoost", learner_names[[model]]),
      admission[learner == model, mean_rmse] - reference)
    add("admission", sprintf("%s: admitted (at most 5 points above XGBoost)", learner_names[[model]]),
      admission[learner == model, admitted])
  }

  individual = pfi[!feature_group %in% blocks]
  stopifnot(individual[, .N, by = .(learner, outcome_id)][, all(N == 41L)])
  individual[, rank := frank(-mean_importance, ties.method = "min"), by = .(learner, outcome_id)]
  xgb = individual[learner == "xgboost"][order(outcome_id, -mean_importance)]
  c1 = xgb[, .(named_top5 = identical(sort(feature_group[rank <= 5]), sort(named)),
    gap_5_6 = mean_importance[[5L]] - mean_importance[[6L]]), by = outcome_id]
  stopifnot(identical(observation("C1"), sprintf("named top five in %d of 10 plausible values", sum(c1$named_top5))))
  add("C1", "plausible values in which the named five are XGBoost's top five (of 10)", sum(c1$named_top5))
  add("C1", "smallest PFI gap between XGBoost's fifth and sixth predictor across plausible values (RMSE points)",
    min(c1$gap_5_6))
  add("C1", "met", assessment[claim == "C1", met])

  stopifnot(setequal(detail_c2$learner, admitted))
  for (model in intersect(learners, admitted)) {
    row = detail_c2[learner == model]
    add("C2", sprintf("%s: assessing credibility largest on average", learner_names[[model]]), row$largest_on_average)
    add("C2", sprintf("%s: lead of assessing credibility over the second predictor on average (RMSE points)",
      learner_names[[model]]), row$gap_on_average)
    add("C2", sprintf("%s: plausible values in which assessing credibility is largest (of 10)",
      learner_names[[model]]), row$n_pv_largest)
  }
  add("C2", "met", assessment[claim == "C2", met])

  # Context for C2 (not part of the criterion), linear regression: the lead of assessing credibility over the
  # predictor that is second on average, per fold and averaged over plausible values, with the corrected resampled t
  # interval (Nadeau & Bengio, 2003), plain and under the interval rule of the article (standard error doubled, or
  # tripled for a pairwise R^2 of at least .16); and the plausible values in which assessing credibility and its strongest rival differ by less than the 95% t
  # threshold of their Monte Carlo error.
  linear = read(which_stage, "pfi_fold.csv")[design == "full" & learner == "ridge_fixed" & !feature_group %in% blocks]
  ranked = linear[, .(pfi = mean(importance)), by = feature_group][order(-pfi)]
  stopifnot(ranked$feature_group[[1L]] == "METASPAM")
  runner = ranked$feature_group[[2L]]
  by_fold = dcast(linear[feature_group %in% c("METASPAM", runner), .(pfi = mean(importance)),
    by = .(fold, feature_group)], fold ~ feature_group, value.var = "pfi")
  gap = by_fold[["METASPAM"]] - by_fold[[runner]]
  k = length(gap)
  se = sqrt((1 / k + 1 / (k - 1)) * stats::var(gap))
  q = stats::qt(0.975, k - 1L)
  label = "linear regression (context): fold-level lead of assessing credibility over the second predictor on average"
  add("C2", paste0(label, ", mean (RMSE points)"), mean(gap))
  add("C2", paste0(label, ", corrected 95% interval, lower"), mean(gap) - q * se)
  add("C2", paste0(label, ", corrected 95% interval, upper"), mean(gap) + q * se)
  r2 = pair_r2_of[[which_stage]]("METASPAM", runner)
  factor = .interval_factor(r2, interval_rule)
  add("C2", paste0(label, ", ", rule_label, ", lower"), mean(gap) - factor * q * se)
  add("C2", paste0(label, ", ", rule_label, ", upper"), mean(gap) + factor * q * se)
  add("C2", paste0(label, ", pairwise R^2 of the two predictors"), r2)
  add("C2", paste0(label, ", factor of the standard error under the interval rule"), as.integer(factor))
  within = vapply(unique(linear$outcome_id), function(id) {
    pv = linear[outcome_id == id]
    rival = pv[feature_group != "METASPAM", .(pfi = mean(importance)), by = feature_group][order(-pfi),
      feature_group][[1L]]
    a = pv[feature_group == "METASPAM"]
    b = pv[feature_group == rival]
    mc_se = sqrt(sum(a$monte_carlo_se^2) + sum(b$monte_carlo_se^2)) / nrow(a)
    abs(mean(a$importance) - mean(b$importance)) <=
      stats::qt(0.975, min(a$n_permutations, b$n_permutations) - 1L) * mc_se
  }, logical(1L))
  add("C2", paste("linear regression (context): plausible values in which assessing credibility and its strongest",
    "rival differ by less than their Monte Carlo error (of 10)"), sum(within))

  family = pfi[feature_group == "ses_family" & learner %in% admitted]
  averaged = family[, .(importance = mean(mean_importance)), by = learner]
  ratio_average = max(averaged$importance) / min(averaged$importance)
  ratio_pv = family[, .(ratio = max(mean_importance) / min(mean_importance)), by = outcome_id]
  stopifnot(identical(observation("C3"), sprintf(
    "ratio largest/smallest %.2f on average; <= 2 in %d of 10 plausible values (range %.2f-%.2f)",
    ratio_average, sum(ratio_pv$ratio <= 2), min(ratio_pv$ratio), max(ratio_pv$ratio))))
  for (model in intersect(learners, admitted)) {
    add("C3", sprintf("%s: grouped PFI of the complete family, averaged over plausible values (RMSE points)",
      learner_names[[model]]), averaged[learner == model, importance])
  }
  add("C3", "ratio largest/smallest, averaged over plausible values (at most 2)", ratio_average)
  add("C3", "plausible values with ratio at most 2 (of 10)", sum(ratio_pv$ratio <= 2))
  add("C3", "largest ratio across plausible values", max(ratio_pv$ratio))
  add("C3", "met", assessment[claim == "C3", met])

  stopifnot(identical(observation("C4"), sprintf("ratio %.2f-%.2f across plausible values", min(detail_c4$ratio),
    max(detail_c4$ratio))))
  add("C4", "linear regression: grouped PFI of the block, smallest across plausible values (RMSE points)",
    min(detail_c4$socioeconomic_joint_block))
  add("C4", "linear regression: grouped PFI of the complete family, largest across plausible values (RMSE points)",
    max(detail_c4$ses_family))
  add("C4", "smallest ratio block/complete family across plausible values (at least 2)", min(detail_c4$ratio))
  add("C4", "largest ratio block/complete family across plausible values", max(detail_c4$ratio))
  add("C4", "met", assessment[claim == "C4", met])

  stopifnot(identical(observation("C5"), sprintf(
    "minimum %.1f points (range across learners and plausible values %.1f-%.1f)",
    min(detail_c5$difference), min(detail_c5$difference), max(detail_c5$difference))))
  steps = ale[learner %in% admitted][order(learner, outcome_id, fold, grid)][, .(step = diff(ale)),
    by = .(learner, outcome_id, fold)]
  add("C5", paste("smallest ALE difference, 90th minus 10th percentile, across admitted learners and plausible",
    "values (points; at least 10)"), min(detail_c5$difference))
  add("C5", "largest ALE difference across admitted learners and plausible values (points)", max(detail_c5$difference))
  add("C5", paste("largest decrease between adjacent ALE grid points in any admitted learner, plausible value,",
    "and fold (points; negative if every curve rises throughout)"), max(-steps$step))
  add("C5", "met", assessment[claim == "C5", met])
  rbindlist(rows)
}

stages = c("exploratory", "confirmatory")
original = rbindlist(lapply(stages, function(stage) decisive_numbers(original_dir, stage)))
without = rbindlist(lapply(stages, function(stage) decisive_numbers(without_dir, stage)))
stopifnot(!anyDuplicated(original[, .(stage, claim, quantity)]), !anyDuplicated(without[, .(stage, claim, quantity)]))
comparison = merge(original, without, by = c("stage", "claim", "quantity", "verdict"), all = TRUE, sort = FALSE,
  suffixes = c("_original", "_without_spain"))
stopifnot(!anyNA(comparison$value_original), !anyNA(comparison$value_without_spain))
setnames(comparison, c("value_original", "value_without_spain"), c("original", "without_spain"))
comparison[, changed := fifelse(verdict, original != without_spain, NA)]
comparison[, verdict := NULL]
fwrite(comparison, file.path(without_dir, "comparison.csv"))
writeLines(capture.output(sessionInfo()), file.path(without_dir, "sessionInfo.txt"))

verdicts = comparison[!is.na(changed)]
options(width = 160L)
print(verdicts[, .(stage, claim, quantity = substr(quantity, 1L, 60L), original, without_spain, changed)],
  nrows = 100L, class = FALSE)
message(sprintf("Assessments or admissions that change without Spain: %d of %d", sum(verdicts$changed),
  nrow(verdicts)))
