# Re-tabulate the initial validation without refitting any learner (Supplement C).
# Run from the analysis repository: Rscript analysis/simulation/summarize_planned_intervals.R
base = "analysis/simulation/results/validation"
cells = read.csv(file.path(base, "validation_cells.csv"), stringsAsFactors = FALSE)
in_plan = startsWith(cells$group, "plan,")
# At a pairwise population R-squared of .50 or higher the frozen tie rule
# left an order open by construction. Use the planned table's denominator.
forced_open = cells$kind == "order" & cells$population_r2 >= 0.50 - 1e-12
eligible = cells[in_plan & !forced_open, ]
stopifnot(nrow(eligible) == 65L, all(eligible$analyses == 300L))
target = 0.025
summary = data.frame(
  classification = rep(c("Prespecified classification", "Descriptive interval position"), each = 3L),
  category = c("estimate at or below target", "estimate above, lower limit at or below target",
    "lower limit above target", "interval below target", "interval includes target", "interval above target"),
  count = c(sum(eligible$frozen_rate <= target),
    sum(eligible$frozen_rate > target & eligible$frozen_lower <= target), sum(eligible$frozen_lower > target),
    sum(eligible$frozen_upper < target),
    sum(eligible$frozen_lower <= target & eligible$frozen_upper >= target), sum(eligible$frozen_lower > target))
)
stopifnot(all(tapply(summary$count, summary$classification, sum) == nrow(eligible)))
write.csv(summary, file.path(base, "planned_interval_counts.csv"), row.names = FALSE)
