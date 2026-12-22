# Re-analyses of the stored results of the workflow, criteria, and out-of-design simulations (no refits):
#   * Careful practice: the corrected interval without doubling, against 0, without a smallest relevant difference
#     and without the tie rule. A claim is declared when every comparison's interval at factor 1
#     lies above 0, that is, when the largest common factor c_zero exceeds 1 (the intervals of the checks of the
#     defaults, after any further permutations). Shares of the false, boundary, and true claims declared, by cell and
#     claim (workflow simulation: stated claims in the exploratory sample, as in Table S43, and fixed claims with both
#     samples as independent analyses; out-of-design cells: column interval_undoubled of ood_claims.csv).
#   * rho = corrected standard error / empirical standard deviation of the decisive difference (the square root of
#     the variance ratio), by design and n, and the planning approximation
#       power ~ Phi((excess - Delta) / SD - f * t(.975, K - 1) * rho),
#     compared with the simulated share met (criteria simulation: doubled interval, Delta = 0; workflow simulation:
#     content of the fixed order claims, Delta = 1% of the improvement; out-of-design cells: content at the ties).
# Usage (from the repository root):
#   Rscript analysis/simulation/comparator_reanalysis.R --cache-dir=<cache of workflow_simulation_round6.R>
# The cell replications are those of the reported run. Results: analysis/simulation/results/validation/reanalysis/.
suppressPackageStartupMessages(library(data.table))
args = commandArgs(trailingOnly = TRUE)
arg_value = function(name, default = NULL) {
  hit = grep(paste0("^--", name, "="), args, value = TRUE)
  if (length(hit)) sub(paste0("^--", name, "="), "", hit[[1L]]) else default
}
root = normalizePath(arg_value("root", "."), mustWork = TRUE)
cache_dir = arg_value("cache-dir")
stopifnot(!is.null(cache_dir))
out_dir = file.path(root, "analysis/simulation/results/validation/reanalysis")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
results = file.path(root, "analysis/simulation/results")

wf = new.env()
wf$commandArgs = function(trailingOnly = FALSE) c("--mode=none", paste0("--root=", root),
  paste0("--cache-dir=", cache_dir), paste0("--cell-replications=B1.0_n5000_K10:250,B1.0_n1000_R10xK10:200,",
    "S1_n1000_R10xK10:200,S3_n500_R10xK10:100,B0.9_n5000_K10:100"))
sys.source(file.path(root, "analysis/simulation/workflow_simulation_round6.R"), envir = wf)

# Claims of the reported cells with truth and the tie rule switched off (variant "none"), as in aggregate_results().
cells = wf$cells[design == "K10"]
claims = rbindlist(lapply(seq_len(nrow(cells)), function(i) {
  done = wf$read_cell(as.list(cells[i]))$done
  rbindlist(lapply(done[as.character(seq_len(cells$replications[[i]]))], `[[`, "claims"), fill = TRUE)
}), fill = TRUE)
claims = wf$check_stability(claims)
truth = wf$compute_truth()$truth
claims = wf$add_truth(claims, truth)
claims[, kind := fifelse(startsWith(claim, "R"), "R", "O")]
claims = wf$add_dependence(claims)
claims = wf$apply_dependence_rule(claims, "none")

# ---- Careful practice in the workflow simulation ----

share = function(x) {
  p = wf$proportion(x)
  list(numerator = p$numerator, denominator = p$denominator, estimate = p$estimate, lower = p$lower, upper = p$upper)
}
stated = claims[claim %in% c("R", "O")]
stated[, careful := explore_c_zero > 1]
pooled = copy(stated[scenario %in% c("S1", "S2")])[, `:=`(scenario = "S1+S2", n = 0L)]
careful_stated = rbind(stated, pooled)[, c(list(analyses = .N), share(careful)),
  by = .(claim, scenario, n, truth)]
setorder(careful_stated, claim, scenario, n, truth)
fixed = claims[claim %in% c("R_fixed", "O_fixed")]
fixed_long = rbind(fixed[, .(scenario, n, claim, truth, true_margin, careful = explore_c_zero > 1)],
  fixed[, .(scenario, n, claim, truth, true_margin, careful = confirm_c_zero > 1)])
careful_fixed = fixed_long[, c(list(analyses = .N, true_margin = mean(true_margin)), share(careful)),
  by = .(claim, scenario, n, truth)]
setorder(careful_fixed, claim, scenario, n)
fwrite(careful_stated, file.path(out_dir, "careful_practice_workflow_stated.csv"))
fwrite(careful_fixed, file.path(out_dir, "careful_practice_workflow_fixed.csv"))

# ---- Careful practice in the out-of-design cells ----

ood_files = c(file.path(results, "out_of_design/ood_claims.csv"),
  file.path(results, "out_of_design/xgboost_and_design_p/ood_claims.csv"),
  file.path(results, "validation/out_of_design/ood_claims.csv"))
ood = rbindlist(lapply(ood_files[file.exists(ood_files)], function(f) {
  d = fread(f)
  d[, source := basename(dirname(f))]
}), fill = TRUE)
careful_ood = ood[, .(source, cell, claim, analyses, true_margin, careful_met = interval_undoubled_met,
  careful_rate = interval_undoubled_rate, careful_lower = interval_undoubled_lower,
  careful_upper = interval_undoubled_upper, defaults_rate = all_defaults_rule_rate)]
fwrite(careful_ood, file.path(out_dir, "careful_practice_out_of_design.csv"))

# ---- rho by design and n, and the planning approximation ----

t_quantile = function(folds) qt(0.975, folds - 1L)
approx_power = function(excess, delta, sd, f, folds, rho) pnorm((excess - delta) / sd - f * t_quantile(folds) * rho)

criteria = fread(file.path(results, "criteria_round6/criteria_estimates.csv"))
criteria_rates = fread(file.path(results, "criteria_round6/criteria_rates.csv"))
rho_criteria = criteria[role == "main", .(source = "criteria", design_label = paste(claim, design), n, folds,
  comparison = "decisive difference", margin, true_difference = difference_population, empirical_sd, corrected_se,
  rho = sqrt(variance_ratio_corrected))]
check_criteria = merge(criteria[role == "main"], criteria_rates[role == "main" &
  criterion == "interval_two_sided_doubled", .(claim, margin, n, design, met)],
  by = c("claim", "margin", "n", "design"))
check_criteria = check_criteria[, .(source = "criteria", cell = paste(claim, design, n), margin,
  true_difference = difference_population, delta = 0, empirical_sd, rho = sqrt(variance_ratio_corrected), folds,
  f = 2, simulated = met)]

comparisons = fread(file.path(results, "workflow_round6/workflow_boundary_comparisons.csv"))
rho_workflow = comparisons[, .(source = "workflow", design_label = paste(scenario, design, variance), n,
  folds = fifelse(design == "K5", 5L, 10L), comparison = sprintf("%s - %s %s", first, factor, second),
  margin = NA_real_, true_difference, empirical_sd, corrected_se, rho = sqrt(variance_ratio))]
# Content of the fixed order claims (S1 and S3: X1 over X3; one comparison), against the comparison X1 - X3.
boundary = fread(file.path(results, "workflow_round6/workflow_boundary_claims.csv"))
check_workflow = merge(comparisons[first == "X1" & second == "X3" & factor == 1 & design == "K10"],
  boundary[claim == "O_fixed" & criterion == "content" & design == "K10", .(scenario, n, design, simulated =
    met_factor_2)], by = c("scenario", "n", "design"))
check_workflow = check_workflow[, .(source = "workflow", cell = paste(scenario, "O_fixed (X1 over X3)", n),
  margin = NA_real_, true_difference, delta = 0.01 * mean_improvement, empirical_sd, rho = sqrt(variance_ratio),
  folds = 10L, f = 2, simulated)]

ood_comparison_files = sub("ood_claims.csv", "ood_comparisons.csv", ood_files)
ood_comparisons = rbindlist(lapply(ood_comparison_files[file.exists(ood_comparison_files)], fread), fill = TRUE)
n_of = function(cell) {
  out = rep(1000L, length(cell))
  hit = grepl("_n[0-9]+$", cell)
  out[hit] = as.integer(sub("^.*_n", "", cell[hit]))
  out
}
rho_ood = ood_comparisons[, .(source = "out_of_design", design_label = paste(cell), n = n_of(cell), folds = 10L,
  comparison = sprintf("%s - %s %s", first, factor, second), margin = NA_real_, true_difference, empirical_sd,
  corrected_se, rho = sqrt(variance_ratio), rho_lower = sqrt(variance_ratio_lower),
  rho_upper = sqrt(variance_ratio_upper))]
rho_table = rbind(rho_criteria, rho_workflow, rho_ood, fill = TRUE)
fwrite(rho_table, file.path(out_dir, "rho_by_design.csv"))

# Content at the ties of the out-of-design cells (true difference 0; factor 3 when the pair's population R^2 is at
# least .16, as for nearly every analysis of these pairs; D0 and Dpair: factor 2).
truth_files = sub("ood_claims.csv", "ood_truth.csv", ood_files)
ood_truth = rbindlist(lapply(truth_files[file.exists(truth_files)], fread), fill = TRUE)
tie_r2 = c(O_r0 = 0, O_r04 = 0.04, O_r12 = 0.1225, O_r20 = 0.2025, O_r25 = 0.25, O_r36 = 0.36, O_r64 = 0.64)
ties = ood[kind == "order" & !grepl("_reversed$", claim) & claim %in% names(tie_r2)]
ties[, `:=`(first = fifelse(claim == "O_r64", "X3", "X1"), second = fifelse(claim == "O_r64", "X4", "X2"))]
check_ood = merge(ties[, .(cell, claim, first, second, simulated = content_rate)],
  ood_comparisons[factor == 1, .(cell, first, second, empirical_sd, rho = sqrt(variance_ratio))],
  by = c("cell", "first", "second"))
check_ood = merge(check_ood, unique(ood_truth[, .(cell, improvement)], by = "cell"), by = "cell")
check_ood = check_ood[, .(source = "out_of_design", cell = paste(cell, claim), margin = 1, true_difference = 0,
  delta = 0.01 * improvement, empirical_sd, rho, folds = 10L, f = fifelse(tie_r2[claim] >= 0.16, 3, 2),
  simulated)]
check = rbind(check_criteria, check_workflow, check_ood)
check[, approximation := approx_power(true_difference, delta, empirical_sd, f, folds, rho)]
check[, difference := approximation - simulated]
fwrite(check, file.path(out_dir, "planning_approximation_check.csv"))

# Pilot-estimated inputs (workflow simulation, fixed order claim X1 over X3 of S1 and S3): in each replication, the
# exploratory sample is the pilot. Its estimate of X1 - X3 stands for the excess, its 1% of the improvement for Delta,
# and its corrected standard error over rho for SD, with rho either from the design (the simulated value of the cell)
# or 1 (the corrected standard error taken as the standard deviation). The predicted power for a study of the same n
# is compared with the share of independent samples in which the content of the claim was supported at factor 2.
pilot = rbindlist(lapply(which(cells$scenario %in% c("S1", "S3")), function(i) {
  done = wf$read_cell(as.list(cells[i]))$done[as.character(seq_len(cells$replications[[i]]))]
  rbindlist(lapply(done, function(r) r$comparisons[stage == "explore" & first == "X1" & second == "X3" & factor == 1,
    .(cell, scenario, n, design, replication, estimate, se, improvement)]))
}))
pilot = merge(pilot, comparisons[first == "X1" & second == "X3" & factor == 1 & design == "K10",
  .(scenario, n, rho_design = sqrt(variance_ratio))], by = c("scenario", "n"))
pilot[, delta := 0.01 * pmax(improvement, 0)]
pilot[, `:=`(predicted_design_rho = approx_power(estimate, delta, se / rho_design, 2, 10L, rho_design),
  predicted_rho_1 = approx_power(estimate, delta, se, 2, 10L, 1))]
observed = fixed[claim == "O_fixed" & scenario %in% c("S1", "S3"), .(observed = mean(confirm_c_content >= 2)),
  by = .(scenario, n)]
pilot_check = merge(pilot[, .(analyses = .N, predicted_design_rho = mean(predicted_design_rho),
  predicted_design_rho_q10 = quantile(predicted_design_rho, 0.1), predicted_design_rho_q90 =
    quantile(predicted_design_rho, 0.9), predicted_rho_1 = mean(predicted_rho_1)), by = .(scenario, n)],
  observed, by = c("scenario", "n"))
pilot_check = merge(pilot_check, check[source == "workflow", .(scenario = sub(" .*$", "", cell),
  n = as.integer(sub("^.* ", "", cell)), true_input = approximation)], by = c("scenario", "n"))
fwrite(pilot_check, file.path(out_dir, "planning_approximation_pilot.csv"))
message("Results written to ", out_dir)
