# Validation simulation, Part A (validation_plan.md): summary of the boundary claims of the validation cells and of the
# L.4 cells, from the tables of out_of_design_simulation.R. Writes
#   * results/validation/validation_cells.csv: per cell and claim, the share met by the defaults with the frozen tie
#     rule of the plan (R^2 >= .50, columns frozen_*), with the tie rule at R^2 >= .16 that leaves a dependent
#     comparison open (open16_*), with the ratio decision for every learner (R^2 >= .16, scope "no_ratio"; ratio_*),
#     and under the final rule (final_* and class: scope "all" for the lasso, the default for a sparse learner, and the
#     ratio decision for the random forest and XGBoost), each with Wilson 95% interval and its class against the
#     nominal .025; the defaults without the tie rule, without doubling, and in two independent samples (squares;
#     ratio_both for the ratio decision); the alternatives for dependent predictors at
#     R^2 >= .16 (scope "all" and scope "order"); the interval alone undoubled, doubled, and at the rule's factors;
#     the shares of analyses with factor 3 and with mixed factors; and the factor needed with its bootstrap standard
#     error and distribution-free 95% interval;
#   * results/validation/validation_n_trend.csv: for the D tie (R^2 .25), the T tie (R^2 .36), and the D relies-mainly
#     claim, the factor needed and the variance ratio of the decisive comparison (with bootstrap 95% intervals) by
#     learner and n (n = 1,000 from the L.4 cells).
# Usage (from the repository root): Rscript analysis/simulation/validation_summary.R
suppressPackageStartupMessages(library(data.table))
root = normalizePath(".", mustWork = TRUE)
results = file.path(root, "analysis/simulation/results")
sources = c(l4_default = "out_of_design", l4_second = "out_of_design/xgboost_and_design_p",
  validation = "validation/out_of_design")
read_set = function(file) rbindlist(lapply(names(sources), function(s) {
  f = file.path(results, sources[[s]], file)
  if (file.exists(f)) fread(f)[, set := s] else NULL
}), fill = TRUE)
claims = read_set("ood_claims.csv")
comparisons = read_set("ood_comparisons.csv")
n_of = function(cell) {
  out = rep(1000L, length(cell))
  hit = grepl("_n[0-9]+$", cell)
  out[hit] = as.integer(sub("^.*_n", "", cell[hit]))
  out
}
design_of = function(cell) sub("_.*$", "", cell)
class_of = function(estimate, lower) fifelse(estimate <= 0.025, "at or below", fifelse(lower <= 0.025,
  "above, within Monte Carlo error", "exceeds"))

# The defaults under the final rule (all_defaults_final), under the ratio decision for every learner
# (all_defaults_rule), under the tie rule at .16 that leaves a dependent comparison open (all_defaults_open), and under
# the frozen rule of the validation plan (R^2 >= .50; all_defaults_tie50), each with its class.
cells = claims[, .(set, cell, design = design_of(cell), learner, n = n_of(cell), claim, kind, analyses, true_margin,
  pair_r2, dependent, dependent_broad, ratio_available, share_factor_3, share_mixed_factors,
  frozen_met = all_defaults_tie50_met, frozen_rate = all_defaults_tie50_rate, frozen_lower = all_defaults_tie50_lower,
  frozen_upper = all_defaults_tie50_upper,
  frozen_class = class_of(all_defaults_tie50_rate, all_defaults_tie50_lower), open16_met = all_defaults_open_met,
  open16_rate = all_defaults_open_rate, open16_lower = all_defaults_open_lower, open16_upper = all_defaults_open_upper,
  open16_class = class_of(all_defaults_open_rate, all_defaults_open_lower), ratio_met = all_defaults_rule_met,
  ratio_rate = all_defaults_rule_rate, ratio_lower = all_defaults_rule_lower, ratio_upper = all_defaults_rule_upper,
  ratio_class = class_of(all_defaults_rule_rate, all_defaults_rule_lower), contradicted_rate = ratio_contradicted_rate,
  contradicted_upper = ratio_contradicted_upper, final_met = all_defaults_final_met,
  final_rate = all_defaults_final_rate, final_lower = all_defaults_final_lower,
  final_upper = all_defaults_final_upper, class = class_of(all_defaults_final_rate, all_defaults_final_lower),
  final_both = all_defaults_final_both_rate, final_both_upper = all_defaults_final_both_upper,
  without_tie_rule = all_defaults_rate, undoubled = all_defaults_undoubled_rate,
  undoubled_upper = all_defaults_undoubled_upper, ratio_both = all_defaults_rule_both_rate,
  ratio_both_upper = all_defaults_rule_both_upper, undoubled_both = all_defaults_undoubled_both_rate,
  undoubled_both_upper = all_defaults_undoubled_both_upper, frozen_both = all_defaults_tie50_both_rate,
  frozen_undoubled_both = all_defaults_undoubled_tie50_both_rate, dependence_all_16 = dependence_all_16_rate,
  dependence_order_16 = dependence_order_16_rate, interval_undoubled = interval_undoubled_rate,
  interval_doubled = interval_doubled_rate, interval_rule = interval_rule_rate, factor_needed, factor_needed_mc_se,
  factor_needed_lower, factor_needed_upper, factor_needed_delta, factor_needed_delta_mc_se, factor_needed_delta_lower,
  factor_needed_delta_upper)]
# Cells added after the validation (addendum of validation_plan.md), the population R^2 of each tie, and for a
# relies-mainly claim the largest population R^2 between a named and another predictor.
added = c("P_xgboost_n5000", "P_lasso_n5000", "D35_xgboost_n5000", "D35_lasso_n5000", "Dpair_xgboost_n5000",
  "Dpair_lasso_n5000", "D14_xgboost", "D14_lasso", "D14_xgboost_n5000", "D14_lasso_n5000", "D35_lasso_n20000",
  "Dpair_lasso_n20000", "D14_lasso_n20000", "D0_xgboost_tuned", "Dpair_xgboost_tuned")
tie_r2 = c(O_r0 = 0, O_r04 = 0.04, O_r12 = 0.1225, O_r14 = 0.1399, O_r20 = 0.2025, O_r25 = 0.25, O_r36 = 0.36,
  O_r64 = 0.64)
named_r2 = c(D = 0.25, D0 = 0, D35 = 0.1225, D45 = 0.2025, Dpair = 0.25, D14 = 0.1399, P = 0.64)
cells[, `:=`(group = fifelse(set != "validation", "L.4", fifelse(cell %in% added, "added",
  fifelse(learner == "ranger", "plan, random forest", fifelse(learner == "xgboost" & n == 20000L,
    "plan, XGBoost n = 20,000", "plan, other")))),
  population_r2 = fifelse(kind == "order", tie_r2[sub("_reversed$", "", claim)], named_r2[design]))]
setorder(cells, set, design, n, learner, claim)
fwrite(cells, file.path(results, "validation/validation_cells.csv"))
# Classes of the claims that each rule could fail (the claims open by definition, at the population R^2, are left
# out): frozen rule (tie rule at .50): all but the ties with R^2 .64; tie rule at .16 that leaves a dependent comparison
# open: all but the ties with R^2 >= .16; final rule: for the random forest and XGBoost every claim (the ratio decision
# decides the ties at R^2 >= .16), for the lasso all but the ties and relies-mainly claims with R^2 >= .16 (scope
# "all").
tally = function(x, rule, column) {
  x[, .(rule = rule, claims = .N, at_or_below = sum(get(column) == "at or below"),
    above_within_mc = sum(get(column) == "above, within Monte Carlo error"), exceeds = sum(get(column) == "exceeds")),
    by = group]
}
open_final = cells$learner == "lasso" & cells$population_r2 >= 0.16 - 1e-12
counts = rbind(
  tally(cells[!(kind == "order" & population_r2 >= 0.5 - 1e-12)], "frozen (.50)", "frozen_class"),
  tally(cells[!(kind == "order" & population_r2 >= 0.16 - 1e-12)], "tie rule at .16, open", "open16_class"),
  tally(cells[!open_final], "final", "class"))
counts = rbind(counts, counts[group != "L.4", .(group = "validation, total", claims = sum(claims),
  at_or_below = sum(at_or_below), above_within_mc = sum(above_within_mc), exceeds = sum(exceeds)), by = rule])
fwrite(counts, file.path(results, "validation/validation_classes.csv"))
print(counts)

# n trend: the decisive comparison of each claim (the tie: X1 - X2 or X3 - X4; relies mainly: X1 - 2 X3).
trend_claims = data.table(design = c("D", "T", "D"), claim = c("O_r25", "O_r36", "R"),
  first = c("X1", "X1", "X1"), second = c("X2", "X2", "X3"), factor = c(1L, 1L, 2L))
trend = merge(cells[design %in% c("D", "T")], trend_claims, by = c("design", "claim"))
comp = comparisons[, .(cell, first, second, factor, comparison_factor_needed = factor_needed,
  comparison_factor_lower = factor_needed_lower, comparison_factor_upper = factor_needed_upper, variance_ratio,
  variance_ratio_lower, variance_ratio_upper)]
trend = merge(trend, comp, by = c("cell", "first", "second", "factor"), all.x = TRUE)
trend = trend[, .(design, claim, learner, n, analyses, claim_factor_needed = factor_needed,
  claim_factor_mc_se = factor_needed_mc_se, claim_factor_lower = factor_needed_lower,
  claim_factor_upper = factor_needed_upper, claim_factor_delta = factor_needed_delta,
  claim_factor_delta_mc_se = factor_needed_delta_mc_se, claim_factor_delta_lower = factor_needed_delta_lower,
  claim_factor_delta_upper = factor_needed_delta_upper, comparison = sprintf("%s - %d %s", first, factor, second),
  comparison_factor_needed, comparison_factor_lower, comparison_factor_upper, variance_ratio, variance_ratio_lower,
  variance_ratio_upper, frozen_rate, frozen_class, open16_rate, ratio_rate, final_rate, class)]
setorder(trend, design, claim, learner, n)
fwrite(trend, file.path(results, "validation/validation_n_trend.csv"))
message("Written validation_cells.csv and validation_n_trend.csv")
