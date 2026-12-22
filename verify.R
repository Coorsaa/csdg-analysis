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
fig = read("analysis/simulation/results/workflow_round6/workflow_simulation_main_data.csv")
count = function(value) {
  cell = subset(fig, rule == "csdg" & truth == value)
  stopifnot(nrow(cell) == 3L, all(abs(cell$estimate - cell$numerator / cell$denominator) < 1e-10))
  c(sum(cell$numerator), sum(cell$denominator))
}
stopifnot(all(count("true") == c(558L, 2490L)), all(count("false") == c(1L, 510L)))
intervals = read("analysis/simulation/results/validation/planned_interval_counts.csv")
stopifnot(all(intervals$count == c(60, 3, 2, 35, 28, 2)), all(tapply(intervals$count, intervals$classification, sum) == 65))
message("Verified the evidence paths, SHILD comparisons, xplainfi check, planned PISA outcomes, Figure 3 counts, ",
  "and both summaries of the 65 calibration comparisons.")
