# Base R. Check the article's aggregate evidence without installing packages or downloading survey data.
read = function(path) read.csv(path, stringsAsFactors = FALSE, check.names = FALSE)
claims = read("supplement/article_claim_records.csv")
index = read("supplement/article_evidence_index.csv")
paths = trimws(unlist(strsplit(c(claims$evidence_paths, index$script_or_plan, index$result_path), "|", fixed = TRUE)))
absent = unique(paths[nzchar(paths) & !file.exists(paths)])
if (length(absent)) stop("Missing evidence: ", paste(absent, collapse = ", "))
stopifnot(nrow(claims) == 19L, !anyDuplicated(claims[c("study", "claim")]),
  all(claims$exploratory_csdg_decision %in% c("Met", "Not met", "Unresolved")))
shild = function(file) read(file.path("analysis/shild/results/round6", paste0(file, ".csv")))
lead = shild("pfi_escalation_comparisons")
pair = shild("pfi_escalation_summary")
order = shild("pfi_stronger_claim_summary")[1L, ]
stopifnot(nrow(pair) == 1L, nrow(lead) == 50L, length(unique(lead$versus)) == 25L,
  all(table(lead$predictor, lead$versus) == 1L), setequal(lead$predictor, c("A2", "D2")),
  all(lead$factor == 2), all(lead$lower >= pair$delta), all(lead$status == "supported"),
  pair$assessment == "met", order$lower < 0, order$upper > 0, order$assessment == "unresolved")
x = read("analysis/shild/results/xplainfi/claims.csv")
x_lead = subset(x, method == "xplainfi" & claim == "relies_mainly")
x_order = subset(x, method == "xplainfi" & claim == "order")
stopifnot(nrow(x_lead) == 1L, nrow(x_order) == 1L, x_lead$supported == 50L,
  x_lead$assessment == pair$assessment, x_order$assessment == order$assessment,
  x_order$lower < 0, x_order$upper > 0)
native = subset(x, method == "mlr3autoiml" & claim == "relies_mainly")
native_order = subset(x, method == "mlr3autoiml" & claim == "order")
precision = read("analysis/shild/results/package_check/precision_rule_summary.csv")
followup = read("analysis/shild/results/package_check/precision_rule_next_step.csv")
stopifnot(nrow(native) == 1L, native$need_more == precision$comparisons_above_precision[1L],
  x_lead$need_more == 0L, native$need_more == 2L, nrow(followup) == native$need_more,
  all(followup$n_permutations == 500L), all(followup$status == "supported"),
  native$supported + nrow(followup) == 50L, precision$assessment[2L] == "met (exploratory)",
  identical(native_order$assessment, order$assessment), nrow(x) == 4L, all(x$shuffles == 20L),
  all(round(c(x_order$lead, native_order$lead), 5) == c(.01031, .01055)),
  all(round(c(order$difference, order$lower, order$upper, order$delta), 4) == c(.0097, -.0087, .0280, .0011)))
# Invariance sensitivity for SHILD. The dissatisfied group is held fixed across balanced subsamples.
construct = function(file) read(file.path("analysis/shild/results", file))
group = subset(construct("round6_construct/pfi_summary_precise.csv"), unit == "neuroticism")
sizes = construct("round6_construct_margins/group_sizes.csv")
balanced = subset(construct("round6_construct_margins/outcome_subsamples_two_baselines.csv"),
  model == "keying" & grouping == "outcome" & step == "thresholds")
holm = subset(construct("round6_construct_effects/holm_variants.csv"),
  family == "with sex and age groups (60)" & grouping == "outcome" & parameter == "intercept")
scores = subset(construct("round6_construct_effects/dmacs_ordinal.csv"), item == "D2")
stopifnot(nrow(group) == 1L, all(round(c(group$mean_pfi, group$lower, group$upper), 3) == c(.052, .039, .064)),
  identical(subset(sizes, grouping == "outcome" & group == "discontent")$n, 1022L),
  setequal(balanced$subsample, 1:100), nrow(balanced) == 100L, all(balanced$n == 2044L),
  sum(balanced$delta_cfi < -.010 & balanced$delta_rmsea > .015) == 88L,
  nrow(holm) == 2L, all(round(holm$holm_inner_limit[match(c("D2", "D16"), holm$item)], 3) == c(.388, -.206)),
  nrow(scores) == 2L, all(round(scores$expected_score_difference[order(scores$latent_shift_sd, decreasing = TRUE)], 3) ==
    c(.456, .444)))

# The finite-training correction for least squares with an intercept and unit error variance (Supplement C).
Sigma = 0.7 * diag(8L) + 0.3
slope_cov = solve(Sigma) / (900L - ncol(Sigma) - 2L)
increment = -2 * rowSums((Sigma - diag(8L)) * slope_cov)
stopifnot(all(round(increment, 5L) == 0.00065), max(abs(increment - 2 * (diag(solve(Sigma)) - 1) / 890)) < 1e-12)

# Check the order implied by the paired contrasts independently of the stored assessment.
comparisons = read("analysis/sensitivity/results/tie_rule_applications/comparisons.csv")
with(comparisons, {
  first = -(ratio_estimate + 2 * reverse_estimate) / 3
  second = -(reverse_estimate + 2 * ratio_estimate) / 3
  forward = ratio_status == "supported"
  reverse = reverse_status == "supported"
  stopifnot(length(first) == 555L, !any(forward & reverse),
    all(first[forward] > pmax(0, second[forward])), all(second[reverse] > pmax(0, first[reverse])))
})

pisa = read("analysis/pisa/results/ses_reanalysis/confirmatory_assessment.csv")
planned = subset(pisa, stage == "confirmatory")
match_id = match(planned$claim, claims$claim)
stopifnot(nrow(planned) == 5L, setequal(planned$claim, paste0("C", 1:5)),
  identical(planned$claim[!planned$met], "C2"),
  all(ifelse(planned$met, "Met", "Not met") == claims$prespecified_point_decision[match_id]))

# Figures 3 and S1. Compute the individual ranks before restricting the display to ten rows.
pisa_dir = "analysis/pisa/results/ses_reanalysis/exploratory"
pfi = subset(read(file.path(pisa_dir, "pfi_summary.csv")), design == "full")
models = c("xgboost", "random_forest", "ridge_fixed", "ridge_cv")
ses = c("socioeconomic_joint_block", "ses_family")
stopifnot(setequal(pfi$learner, models), setequal(pfi$outcome_id, paste0("PV", 1:10, "READ")),
  all(table(pfi$learner, pfi$feature_group, pfi$outcome_id) == 1L))
means = with(pfi, tapply(mean_importance, list(feature_group, learner), mean))[, models]
individual = means[!rownames(means) %in% c(ses, "homepos_family"), ]
ranks = apply(individual, 2, function(z) rank(-z))
shown = rownames(ranks)[rowSums(ranks <= 5) > 0L]
source_table = read(file.path(pisa_dir, "pisa_ses_figure_source.csv"))
selected = subset(source_table, panel == "a" | (panel == "b" & feature_group %in% ses))
idx = cbind(match(selected$feature_group, rownames(means)), match(selected$learner, models))
stopifnot(nrow(individual) == 41L, length(shown) == 10L, all(ranks["METASPAM", ] == 1L),
  all(ranks[c("ESCS", "HOMEPOS", "WEALTH"), "ridge_fixed"] == 2:4),
  sum(ranks[, "xgboost"] <= 5 & ranks[, "ridge_fixed"] <= 5) == 1L,
  all(round(means[ses, "ridge_fixed"], 1) == c(14.5, 3.2)),
  setequal(selected$feature_group, c(shown, ses)), all(table(selected$feature_group, selected$learner) == 1L),
  max(abs(means[idx] - selected$mean)) < 1e-10)

# Table 3 separates prespecified point criteria from later pooled and individual intervals.
posthoc = function(name) read(file.path("analysis/pisa/results/posthoc_intervals", name))
for (stage in c("exploratory", "confirmatory")) {
  c4 = subset(posthoc("comparisons.csv"), version == stage & claim == "C4")
  c5 = subset(posthoc("c5_ale.csv"), version == stage & claim == "C5")
  stopifnot(nrow(c4) == 1L, c4$learner == "ridge_fixed", c4$factor == 2, c4$n_pv_lower_above_srd == 10L,
    nrow(c5) == 4L, setequal(c5$learner, models), all(c5$srd == 10), all(c5$n_pv_lower_above_srd == 10L),
    all(c(c4$status_rubin, c5$status_rubin) == "supported"))
}

# Figure S2. Check all paired errors and independently recover the school-based pooled RMSE.
countries = read("baseline_evidence/STUDY_RESULTS/PISA/tables/pisa_loco_country_pv_comparison.csv")
reference = subset(read(file.path(pisa_dir, "pooled_rmse.csv")), design == "full" & learner == "xgboost")
stopifnot(nrow(countries) == 320L, nrow(reference) == 10L,
  setequal(countries$held_out_group, read("supplement/pisa_country_counts.csv")$code),
  setequal(countries$outcome_id, reference$outcome_id),
  all(table(countries$held_out_group, countries$outcome_id) == 1L),
  all(countries$n_loco_assessment == 1500L), all(countries$n_common_split_assessment == 1500L),
  max(abs(with(countries, loco_rmse - common_split_oof_rmse - country_exclusion_penalty))) < 1e-10)
pooled = with(countries, sqrt(tapply(common_split_oof_rmse^2, outcome_id, mean)))
changes = with(countries, tapply(country_exclusion_penalty, held_out_group, mean))
stopifnot(max(abs(pooled[reference$outcome_id] - reference$pooled_rmse)) < 1e-10,
  all(changes > 0), sum(changes < 1) == 20L, round(median(changes), 2) == 0.62,
  setequal(names(changes)[changes > 6], c("EST", "MEX", "GRC")),
  all(round(changes[c("EST", "MEX", "GRC")], 2) == c(6.10, 7.10, 8.72)))

fig = read("analysis/simulation/results/workflow_round6/workflow_simulation_main_data.csv")
count = function(value) {
  cell = subset(fig, rule == "csdg" & truth == value)
  stopifnot(nrow(cell) == 3L, all(abs(cell$estimate - cell$numerator / cell$denominator) < 1e-10))
  c(sum(cell$numerator), sum(cell$denominator))
}
stopifnot(all(count("true") == c(558L, 2490L)), all(count("false") == c(1L, 510L)))
# Changing only interval width for the same six scenario-by-size cells.
rates = read("analysis/simulation/results/workflow_round6/workflow_operating_characteristics.csv")
cases = subset(rates, scenario %in% c("S1", "S2") & design == "K10" & role == "main" & stage == "explore" &
  quantity %in% c("among_true", "among_false"))
for (method in c("csdg_undoubled", "csdg")) {
  rows = subset(cases, claim == "O" & rule == method)
  totals = function(field) as.numeric(tapply(field, rows$quantity, sum))
  expected = if (method == "csdg") c(1, 558) else c(26, 1119)
  stopifnot(all(table(rows$scenario, rows$n, rows$quantity) == 1L), nrow(rows) == 12L,
    all(totals(rows$numerator) == expected), all(totals(rows$denominator) == c(510, 2490)))
}
leads = subset(cases, claim == "R" & rule == "csdg")
stopifnot(sum(leads$denominator[leads$quantity == "among_true" & leads$scenario == "S1"]) == 1367L,
  sum(leads$denominator[leads$quantity == "among_false" & leads$scenario == "S2"]) == 1500L)
validation = read("analysis/simulation/results/validation/validation_cells.csv")
ties = subset(validation, cell == "D14_xgboost_n5000" & kind == "order")
ties = ties[match(c("O_r14", "O_r14_reversed"), ties$claim), ]
stopifnot(all(ties$analyses == 300L), all(round(ties$pair_r2, 2) == .14),
  all(ties$final_met == c(12L, 8L)), all(round(ties$final_lower, 3) == c(.023, .014)),
  all(round(ties$final_upper, 3) == c(.069, .052)))

intervals = read("analysis/simulation/results/validation/planned_interval_counts.csv")
stopifnot(all(intervals$count == c(60, 3, 2, 35, 28, 2)), all(tapply(intervals$count, intervals$classification, sum) == 65))
message("Verified all 19 evidence records, 555 paired comparisons, SHILD contrasts and measurement sensitivity, ",
  "the xplainfi check, PISA criteria, ranks and country comparisons, Figure 4, interval width and calibration.")
