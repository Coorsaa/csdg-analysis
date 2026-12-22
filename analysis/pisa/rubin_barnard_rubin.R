# PISA: Rubin's rules across the 10 plausible values for the PFI of assessing credibility, the block (ESCS, parental
# occupation, home possessions), the complete family of eight socioeconomic indices, and the home-possession family,
# with the degrees of freedom of Barnard and Rubin (1999), as in analysis/pisa/posthoc_intervals.R (Supplement D.13),
# in place of Rubin's (1987) large-sample degrees of freedom that analysis/sensitivity/article_derivations.R (Table S27,
# learners with the initial settings) and analysis/pisa/tuned_learners.R (rubin_intervals.csv of the tuned learners)
# use. Their stored outputs stay unchanged.
#
# Computed from stored fold-level aggregates only (no data, no refitting): pfi_fold.csv of
# analysis/pisa/results/ses_reanalysis/exploratory/ (initial learners), analysis/pisa/results/tuned_learners_budget100/
# (100 evaluations, the tuned learners of the article), and analysis/pisa/results/ses_reanalysis/tuned_learners/ (30
# evaluations, the tuning check). For one learner and group: within-imputation variance W, the mean over plausible
# values of the corrected resampled variance (1/5 + 1/4) s^2 of the five fold values; between-imputation variance B of
# the 10 plausible-value means; T = W + (1 + 1/M) B (descriptive, without the factor of the interval rule, as Table S27);
# lambda = (1 + 1/M) B / T (here the within-imputation variance is not widened, so the lambda of the degrees of freedom
# and the undoubled lambda coincide); Barnard-Rubin degrees of freedom with complete-data degrees of freedom K - 1 = 4;
# 95% interval mean +- t(df) sqrt(T). The large-sample interval is recomputed as a check against the stored values.
# With the factor 2 of the interval rule on the within-imputation standard error (T = 4 W + (1 + 1/M) B), the degrees of
# freedom use lambda computed with the widened variance, as in D.13; these intervals are reported alongside.
#
# The claim statuses of D.13 are also recomputed with Rubin's large-sample degrees of freedom (d13_large_sample_df.csv).
# Writes analysis/pisa/results/rubin_barnard_rubin/{rubin_intervals.csv, d13_large_sample_df.csv,
# rubin_barnard_rubin.txt, sessionInfo.txt}.
# Usage (from the repository root): Rscript analysis/pisa/rubin_barnard_rubin.R
# Runtime: a few seconds on one core.

suppressPackageStartupMessages(library(data.table))
setDTthreads(1L)
options(width = 200, datatable.print.nrows = 200)
root = normalizePath(".", mustWork = TRUE)
source(file.path(root, "analysis/shared/interval_rule.R"), local = FALSE)
output_dir = file.path(root, "analysis/pisa/results/rubin_barnard_rubin")
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
pisa = file.path(root, "analysis/pisa/results")
groups = c("METASPAM", "socioeconomic_joint_block", "ses_family", "homepos_family")
runs = data.table(run = c("initial settings (exploratory sample)", "tuned, 100 evaluations", "tuned, 30 evaluations"),
  folder = file.path(pisa, c("ses_reanalysis/exploratory", "tuned_learners_budget100", "ses_reanalysis/tuned_learners")),
  stored = c(NA, file.path(pisa, c("tuned_learners_budget100", "ses_reanalysis/tuned_learners"), "rubin_intervals.csv")))
learners_of = list(c("xgboost", "random_forest", "ridge_fixed", "ridge_cv"),
  c("xgboost_tuned", "random_forest_tuned", "ridge_fixed", "ridge_cv"),
  c("xgboost_tuned", "random_forest_tuned", "ridge_fixed", "ridge_cv"))
rows = list()
for (i in seq_len(nrow(runs))) {
  pfi = fread(file.path(runs$folder[[i]], "pfi_fold.csv"))[design == "full" & feature_group %in% groups]
  for (l in learners_of[[i]]) for (g in groups) {
    tab = pfi[learner == l & feature_group == g, .(outcome_id, fold, d = importance)]
    stopifnot(nrow(tab) == 50L)
    br = .rubin_interval(tab, 1, "barnard_rubin")
    ls = .rubin_interval(tab, 1, "large_sample")
    br2 = .rubin_interval(tab, 2, "barnard_rubin")
    rows[[length(rows) + 1L]] = data.table(run = runs$run[[i]], learner = l, feature_group = g,
      mean = br[["estimate"]], W = br[["W"]], B = br[["B"]], T = br[["T"]], lambda = br[["lambda"]],
      df_large_sample = ls[["df"]], lower_large_sample = ls[["lower"]], upper_large_sample = ls[["upper"]],
      df_barnard_rubin = br[["df"]], lower_barnard_rubin = br[["lower"]], upper_barnard_rubin = br[["upper"]],
      width_ratio = (br[["upper"]] - br[["lower"]]) / (ls[["upper"]] - ls[["lower"]]),
      lambda_factor2 = br2[["lambda"]], df_factor2 = br2[["df"]], lower_factor2 = br2[["lower"]],
      upper_factor2 = br2[["upper"]])
  }
}
res = rbindlist(rows)
# Check: the large-sample intervals reproduce the stored ones (tuned runs) and the Table S27 values (initial learners).
for (i in which(!is.na(runs$stored))) {
  st = fread(runs$stored[[i]])
  x = merge(res[run == runs$run[[i]]], st[, .(learner, feature_group, lower_s = lower, upper_s = upper, df_s = df)],
    by = c("learner", "feature_group"))
  stopifnot(nrow(x) == 16L, max(abs(x$lower_large_sample - x$lower_s)) < 1e-8, max(abs(x$df_large_sample - x$df_s)) < 1e-6)
}
fwrite(res, file.path(output_dir, "rubin_intervals.csv"))
# D.13 under Rubin's large-sample degrees of freedom: the decisive comparisons of C1 to C4 (stored W, B, and factor of
# analysis/pisa/results/posthoc_intervals/comparisons.csv) and C5 (W and B recovered from the stored interval, df, and
# lambda of c5_ale.csv), statuses with the Barnard-Rubin df (stored) and with the large-sample df.
M = 10L
pc = fread(file.path(pisa, "posthoc_intervals/comparisons.csv"))
pc[, total := se_factor^2 * W + (1 + 1 / M) * B]
pc[, lambda_w := (1 + 1 / M) * B / total]
pc[, df_ls := fifelse(lambda_w > 0, (M - 1) / lambda_w^2, Inf)]
pc[, `:=`(lower_ls = rubin_estimate - stats::qt(0.975, df_ls) * sqrt(total),
  upper_ls = rubin_estimate + stats::qt(0.975, df_ls) * sqrt(total))]
status_of = function(lower, upper, margin) fifelse(lower > margin, "supported", fifelse(upper < -margin, "contradicted",
  "open"))
pc[, `:=`(status_br = status_of(rubin_lower, rubin_upper, srd), status_ls = status_of(lower_ls, upper_ls, srd))]
c5 = fread(file.path(pisa, "posthoc_intervals/c5_ale.csv"))
c5[, total := ((rubin_upper - rubin_lower) / 2 / stats::qt(0.975, rubin_df))^2]
c5[, df_ls := (M - 1) / rubin_lambda^2]
c5[, `:=`(lower_ls = rubin_estimate - stats::qt(0.975, df_ls) * sqrt(total),
  upper_ls = rubin_estimate + stats::qt(0.975, df_ls) * sqrt(total))]
c5[, `:=`(status_br = status_of(rubin_lower - 10, rubin_upper - 10, 0), status_ls = status_of(lower_ls - 10, upper_ls - 10,
  0), claim = "C5")]
worst = function(s) if (any(s == "contradicted")) "contradicted" else if (any(s == "open")) "open" else "supported"
d13 = rbind(pc[claim %in% c("C1", "C2", "C3", "C4"), .(n = .N, status_barnard_rubin = worst(status_br),
  status_large_sample = worst(status_ls), comparisons_changed = sum(status_br != status_ls)), by = .(version, claim)],
  c5[, .(n = .N, status_barnard_rubin = worst(status_br), status_large_sample = worst(status_ls),
    comparisons_changed = sum(status_br != status_ls)), by = .(version, claim)])
fwrite(d13, file.path(output_dir, "d13_large_sample_df.csv"))
sink(file.path(output_dir, "rubin_barnard_rubin.txt"))
cat("Rubin's rules across 10 plausible values, T = W + (1 + 1/M) B (descriptive, no factor), 95% intervals\n")
cat("Large-sample df (Rubin 1987; stored tables) and Barnard-Rubin df (complete-data df 4; as D.13)\n\n")
print(res[, .(run = substr(run, 1, 22), learner, feature_group, mean = round(mean, 2), lambda = round(lambda, 3),
  df_ls = round(df_large_sample, 1), large_sample = sprintf("[%.2f, %.2f]", lower_large_sample, upper_large_sample),
  df_br = round(df_barnard_rubin, 2), barnard_rubin = sprintf("[%.2f, %.2f]", lower_barnard_rubin, upper_barnard_rubin),
  width_ratio = round(width_ratio, 2), factor2 = sprintf("[%.2f, %.2f] df %.2f", lower_factor2, upper_factor2,
    df_factor2))])
cat(sprintf("\nTable S25 rows (initial learners, tuned run of 100 evaluations): Barnard-Rubin df %.2f to %.2f, large-sample df %.0f to %.0f; widths %.1f to %.1f times the large-sample widths\n",
  min(res[run != "tuned, 30 evaluations" & feature_group != "homepos_family", df_barnard_rubin]),
  max(res[run != "tuned, 30 evaluations" & feature_group != "homepos_family", df_barnard_rubin]),
  min(res[run != "tuned, 30 evaluations" & feature_group != "homepos_family", df_large_sample]),
  max(res[run != "tuned, 30 evaluations" & feature_group != "homepos_family", df_large_sample]),
  min(res[run != "tuned, 30 evaluations" & feature_group != "homepos_family", width_ratio]),
  max(res[run != "tuned, 30 evaluations" & feature_group != "homepos_family", width_ratio])))
cat("\nD.13 decisive comparisons (C1 to C5, interval rule): claim statuses with Barnard-Rubin df and with Rubin's large-sample df\n")
print(d13[order(version, claim)])
sink()
writeLines(capture.output(sessionInfo()), file.path(output_dir, "sessionInfo.txt"))
cat(readLines(file.path(output_dir, "rubin_barnard_rubin.txt")), sep = "\n")
