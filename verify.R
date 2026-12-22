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
precision = read("analysis/shild/results/package_check/precision_rule_summary.csv")
followup = read("analysis/shild/results/package_check/precision_rule_next_step.csv")
stopifnot(nrow(native) == 1L, native$need_more == precision$comparisons_above_precision[1L],
  x_lead$need_more == 0L, native$need_more == 2L, nrow(followup) == native$need_more,
  all(followup$n_permutations == 500L), all(followup$status == "supported"),
  native$supported + nrow(followup) == 50L, precision$assessment[2L] == "met (exploratory)",
  identical(subset(x, method == "mlr3autoiml" & claim == "order")$assessment, order$assessment))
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
intervals = read("analysis/simulation/results/validation/planned_interval_counts.csv")
stopifnot(all(intervals$count == c(60, 3, 2, 35, 28, 2)), all(tapply(intervals$count, intervals$classification, sum) == 65))
message("Verified evidence paths, SHILD contrasts, the xplainfi check, PISA criteria, ranks and country comparisons, ",
  "Figure 4 counts and both summaries of the 65 calibration comparisons.")
