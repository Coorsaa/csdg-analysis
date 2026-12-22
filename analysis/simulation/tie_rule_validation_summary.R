# Validation of the final tie rule (validation_plan_tie_rule.md): summary tables from the outputs of
# out_of_design_simulation.R for the cells TieA_*, TieB_*, and Lead_* (results/validation/tie_rule_validation/). Writes
#   * tie_rule_validation_claims.csv: per cell and claim, the truth (false: the ties of TieA and TieB and the reversed
#     claims of Lead; true: X1 over X2 and X1 as the most important predictor in Lead), the true margin, the share of
#     analyses with sample R^2 >= .16 in the pair and escalated to 500 permutations, the share met under the final rule
#     with its Wilson 95% interval (power for the true claims), the class of a false claim by the plan's criterion,
#     the share in which the ratio decision contradicts or supports the comparison within the pair (Wilson intervals),
#     and, for reference, the share met with that comparison decided by its own interval (no tie rule);
#   * tie_rule_validation_comparisons.csv: per cell, the comparisons X1 - X2, X1 - 2 X2 (ratio comparison), X2 - 2 X1
#     (mirrored), and X1 - X3: mean estimate, empirical standard deviation, mean corrected standard error, and the
#     variance ratio (mean corrected variance / empirical variance) with its bootstrap 95% interval;
#   * tie_rule_validation_truth.csv: Lead, the tuned b1, the true PFI of X1 to X6, and the true ratio PFI(X1) / PFI(X2)
#     with its Monte Carlo standard error;
#   * tie_rule_validation_verification.csv: agreement of the script with the package by cell, claim, and property (if
#     ood_verification.csv is present).
# Usage (from the repository root): Rscript analysis/simulation/tie_rule_validation_summary.R [--dir=<results folder>]
# Defaults to the corrected results in results/validation/tie_rule_validation/corrected_escalation/.
suppressPackageStartupMessages(library(data.table))
root = normalizePath(".", mustWork = TRUE)
args = commandArgs(trailingOnly = TRUE)
hit = grep("^--dir=", args, value = TRUE)
dir = if (length(hit)) normalizePath(sub("^--dir=", "", hit[[1L]]), mustWork = TRUE) else
  file.path(root, "analysis/simulation/results/validation/tie_rule_validation/corrected_escalation")
# --prefix: the names of the summary files (tie_rule_validation by default; weak_ties for the weak-tie cells).
hit = grep("^--prefix=", args, value = TRUE)
prefix = if (length(hit)) sub("^--prefix=", "", hit[[1L]]) else "tie_rule_validation"
out_file = function(x) file.path(dir, paste0(prefix, "_", x, ".csv"))
claims = fread(file.path(dir, "ood_claims.csv"))
comparisons = fread(file.path(dir, "ood_comparisons.csv"))
truth = fread(file.path(dir, "ood_truth.csv"))
n_of = function(cell) {
  n = rep(1000L, length(cell))
  hit = grepl("_n[0-9]+$", cell)
  n[hit] = as.integer(sub("^.*_n", "", cell[hit]))
  n
}
class_of = function(estimate, lower) fifelse(estimate <= 0.025, "at or below", fifelse(lower <= 0.025,
  "above, within Monte Carlo error", "exceeds"))
claim_label = c(O12 = "X1 over X2", O21 = "X2 over X1", T1 = "X1 is the most important",
  T2 = "X2 is the most important", O34 = "X3 over X4", O43 = "X4 over X3")

out = claims[, .(design = scenario, learner, n = n_of(cell), cell, claim, statement = claim_label[claim], kind,
  truth = fifelse(scenario == "Lead" & claim %in% c("O12", "T1"), "true", "false"), true_margin, analyses,
  pair_r2, dependent, escalated,
  met = all_defaults_final_met, met_rate = all_defaults_final_rate, met_lower = all_defaults_final_lower,
  met_upper = all_defaults_final_upper,
  contradicted = pair_contradicted_met, contradicted_rate = pair_contradicted_rate,
  contradicted_lower = pair_contradicted_lower, contradicted_upper = pair_contradicted_upper,
  pair_supported = pair_supported_met, pair_supported_rate = pair_supported_rate,
  met_without_tie_rule = all_defaults_met, met_without_tie_rule_rate = all_defaults_rate)]
out[, class := fifelse(truth == "false", class_of(met_rate, met_lower), "power")]
setorder(out, design, learner, n, claim)
fwrite(out, out_file("claims"))

keep = intersect(c("cell", "first", "second", "factor", "analyses", "true_difference", "mean_estimate", "empirical_sd",
  "corrected_se", "variance_ratio", "variance_ratio_lower", "variance_ratio_upper"), names(comparisons))
comp = comparisons[cell %in% claims$cell, ..keep]
comp[, comparison := sprintf("%s - %s%s", first, fifelse(factor == 1, "", paste0(factor, " ")), second)]
setcolorder(comp, c("cell", "comparison"))
fwrite(comp, out_file("comparisons"))

lead = truth[scenario == "Lead"]
if (nrow(lead)) {
  cols = intersect(c("cell", "learner", "n", "b_C", "fits", paste0("pfi_X", 1:6), paste0("mc_se_X", 1:6), "ratio",
    "ratio_mc_se", "improvement"), names(lead))
  fwrite(lead[, ..cols], out_file("truth"))
}

verification_file = file.path(dir, "ood_verification.csv")
if (file.exists(verification_file)) {
  v = fread(verification_file)
  fwrite(v[, .(statuses = .N, agree = sum(agree), dependent = sum(dependent)), by = .(cell, claim, property)],
    out_file("verification"))
  print(v[, .(statuses = .N, agree = sum(agree)), by = property])
}
print(out[, .(cell, claim, truth, dependent = round(dependent, 2), met = sprintf("%d/%d = %.3f [%.3f, %.3f]", met,
  analyses, met_rate, met_lower, met_upper), class, contradicted = round(contradicted_rate, 3))], nrows = 100)
message("Written to ", dir)
