# The public country summaries and repetitions should agree for every matched control.
suppressPackageStartupMessages(library(data.table))
source("analysis/pisa/prepare_data.R")
prefix = "analysis/pisa/results/pisa_matched_control_50/pisa_pv1_matched_country_exclusion_"
reps = fread(paste0(prefix, "repetitions.csv"))
countries = fread(paste0(prefix, "summary.csv"))
combine = function(rows, groups = countries) {
  .analysis_pisa_matched_summary(list(per_repetition = rows, summary = groups), 48000L, 50L)
}
joined = combine(reps)
stopifnot(nrow(joined) == 32L, all(joined$n_candidate_other_setting == 46500L),
  all(joined$n_reference_analysis == joined$n_matched_exclusion_analysis),
  identical(joined[order(held_out_group), mean_matched_exclusion_loss],
    countries[order(held_out_group), mean_matched_exclusion_loss]))
rejects = function(...) inherits(try(combine(...), silent = TRUE), "try-error")
stopifnot(rejects(reps[-1L]), rejects(rbind(reps[-1L], reps[2L])),
  rejects(copy(reps)[1L, n_reference_analysis := n_reference_analysis + 1L]),
  rejects(reps, rbind(countries[-1L], countries[2L])))
