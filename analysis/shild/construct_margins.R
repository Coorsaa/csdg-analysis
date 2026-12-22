# SHILD construct claim: follow-up checks of measurement and data (G0b) for "XGBoost relies mainly on self-rated health
# and neuroticism" (the six neuroticism items D2, D4, D6, D8, D10, D16). Complements analysis/shild/construct_claim.R,
# whose results in analysis/shild/results/round6_construct/ stay unchanged.
#
#   1. Configural fit in the 100 balanced subsamples of the outcome comparison: criterion (c2) (scaled CFI >= .95,
#      SRMR <= .08, RMSEA and the upper limit of its 90% interval <= .08; contradicted if CFI or SRMR misses its limit or
#      the lower limit of the RMSEA interval exceeds .08) applied to the configural model of every subsample, for the
#      one-factor model and for the model with a residual covariance between the reverse-keyed items D4 and D10 (the
#      prespecified fallback of (c2)).
#   2. Invariance across the outcome classes with the keying model as baseline: the same 100 balanced subsamples (same
#      seeds and redraw rule as construct_claim.R, checked against its configural fits) and the full analytic sample;
#      steps configural, thresholds, metric, scalar (Wu & Estabrook, 2016, identification; theta parameterization;
#      WLSMV); fit-index changes judged as in construct_claim.R.
#   3. A parameter-level criterion with an effect-size margin: the intercept shift of each item's latent response
#      beyond the factor among the dissatisfied, in standard deviations of that latent response among the satisfied, in
#      the full analytic sample. Partial invariance with sequentially selected anchors: starting from the scalar model,
#      the item whose freed intercept shows the largest absolute shift is freed if its 95% interval lies beyond 0.20 SD
#      in absolute value; this repeats until no constrained item does. The shift of every item is then reported with
#      the other items as anchors (each item freed in turn on top of the final model). (c3) is contradicted if an item's
#      shift exceeds 0.20 SD with its 95% interval, supported if every item's interval lies within plus or minus 0.20 SD,
#      and open otherwise. For both baselines.
#   4. Invariance across the two modes of data collection: full analytic sample and 50 balanced subsamples (all
#      respondents of the smaller mode and as many of the larger one drawn at random), keying-model baseline.
#
# Only aggregates are written, to analysis/shild/results/round6_construct_margins/ (fit indices, parameter estimates,
# statuses; no respondent-level values or row identifiers).
# Usage (from the repository root, with lavaan 0.7-3 and semTools 0.5-10):
#   Rscript analysis/shild/construct_margins.R --workers=1
# Runtime: about 8 minutes with one worker.

suppressPackageStartupMessages({
  library(data.table)
  library(lavaan)
  library(semTools)
})
args = commandArgs(trailingOnly = TRUE)
arg_value = function(name, default = NULL) {
  hit = grep(paste0("^--", name, "="), args, value = TRUE)
  if (length(hit)) sub(paste0("^--", name, "="), "", hit[[1L]]) else default
}
workers = as.integer(arg_value("workers", "1"))
stopifnot(workers %in% 1:2)
n_subsamples = as.integer(arg_value("subsamples", "100"))
n_mode_subsamples = as.integer(arg_value("mode-subsamples", "50"))
root = normalizePath(arg_value("root", "."), mustWork = TRUE)
output_dir = arg_value("output", file.path(root, "analysis/shild/results/round6_construct_margins"))
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
fwrite_out = function(table, name) fwrite(table, file.path(output_dir, name))
started = Sys.time()
source(file.path(root, "analysis/shared/study_helpers.R"), local = FALSE)
source(file.path(root, "analysis/shild/prepare_data.R"), local = FALSE)
seed = .canonical_analysis_seed
margin = 0.20

# ---- Items, scoring, and groups (as in analysis/shild/construct_claim.R) ----

neuroticism = c("D2", "D4", "D6", "D8", "D10", "D16")
reverse_keyed = c(D2 = FALSE, D4 = TRUE, D6 = FALSE, D8 = FALSE, D10 = TRUE, D16 = FALSE)
raw = fread(file.path(root, "data/SHILD/archive/Danish_SHILD_draft_data.csv"), na.strings = c("", "NA", "NaN"))
preparation = .prepare_shild_raw(raw)
dt = preparation$data
stopifnot(nrow(dt) == 16971L)
source_rows = raw[dt$respondent_id]
rm(raw)
score = function(code, reverse) {
  code = as.integer(code)
  code[!code %in% 1:5] = NA_integer_
  if (reverse) code else 6L - code
}
scored = as.data.table(lapply(stats::setNames(neuroticism, neuroticism), function(v) score(source_rows[[v]],
  reverse_keyed[[v]])))
groups_all = data.table(outcome = as.character(dt$life_satisfaction), mode = paste("code", source_rows$method))
keep = stats::complete.cases(scored)
data6 = cbind(as.data.frame(lapply(scored[keep], function(x) ordered(x, levels = 1:5))), as.data.frame(groups_all[keep]))
stopifnot(nrow(data6) == 16935L)

models = list(
  one_factor = paste("neuroticism =~", paste(neuroticism, collapse = " + ")),
  keying = paste0("neuroticism =~ ", paste(neuroticism, collapse = " + "), "\nD4 ~~ D10")
)
measures = c("chisq.scaled", "df.scaled", "cfi.scaled", "tli.scaled", "rmsea.scaled", "rmsea.ci.lower.scaled",
  "rmsea.ci.upper.scaled", "srmr")
fit_row = function(fit) {
  fm = as.list(stats::setNames(as.numeric(lavaan::fitMeasures(fit, measures)), measures))
  data.table(n = sum(lavaan::lavInspect(fit, "nobs")), converged = lavaan::lavInspect(fit, "converged"),
    chisq_scaled = fm$chisq.scaled, df = fm$df.scaled, cfi = fm$cfi.scaled, tli = fm$tli.scaled,
    rmsea = fm$rmsea.scaled, rmsea_lower = fm$rmsea.ci.lower.scaled, rmsea_upper = fm$rmsea.ci.upper.scaled,
    srmr = fm$srmr)
}
structure_status = function(cfi, srmr, rmsea, rmsea_lower, rmsea_upper) {
  fifelse(cfi >= 0.95 & srmr <= 0.08 & rmsea <= 0.08 & rmsea_upper <= 0.08, "supported",
    fifelse(cfi < 0.95 | srmr > 0.08 | rmsea_lower > 0.08, "contradicted", "open"))
}
step_status = function(delta_cfi, delta_rmsea) {
  fifelse(delta_cfi >= -0.010 & delta_rmsea <= 0.015, "supported",
    fifelse(delta_cfi < -0.010 & delta_rmsea > 0.015, "contradicted", "open"))
}
steps = list(configural = "", thresholds = "thresholds", metric = c("thresholds", "loadings"),
  scalar = c("thresholds", "loadings", "intercepts"))
fit_step = function(model, data, group, labels, equal, partial = "") {
  suppressWarnings(semTools::measEq.syntax(configural.model = models[[model]], data = data, ordered = neuroticism,
    parameterization = "theta", ID.fac = "std.lv", ID.cat = "Wu.Estabrook.2016", group = group, group.label = labels,
    group.equal = equal, group.partial = partial, return.fit = TRUE, estimator = "WLSMV"))
}
invariance_rows = function(model, data, group, labels) {
  rows = rbindlist(lapply(names(steps), function(s) {
    fit = tryCatch(fit_step(model, data, group, labels, steps[[s]]), error = function(e) NULL)
    if (is.null(fit)) return(data.table(step = s, converged = FALSE))
    cbind(step = s, fit_row(fit))
  }), fill = TRUE)
  rows[, `:=`(delta_cfi = cfi - shift(cfi), delta_rmsea = rmsea - shift(rmsea), versus = shift(step))]
  rows[, step_status := fifelse(is.na(delta_cfi), NA_character_, step_status(delta_cfi, delta_rmsea))]
  rows[step == "configural", structure_status := structure_status(cfi, srmr, rmsea, rmsea_lower, rmsea_upper)]
  cbind(model = model, grouping = group, rows)
}
summarize_subsamples = function(rows) {
  ok = rows[converged == TRUE]
  rbindlist(list(
    ok[step == "configural", .(step = "configural", n_subsamples = .N, n_per_subsample = n[[1L]], median_cfi = stats::median(cfi),
      median_srmr = stats::median(srmr), median_rmsea = stats::median(rmsea),
      median_rmsea_lower = stats::median(rmsea_lower), median_rmsea_upper = stats::median(rmsea_upper),
      min_rmsea = min(rmsea), max_rmsea = max(rmsea), share_structure_supported = mean(structure_status == "supported"),
      share_structure_contradicted = mean(structure_status == "contradicted"))],
    ok[step != "configural", .(n_subsamples = .N, n_per_subsample = n[[1L]], median_cfi = stats::median(cfi),
      median_rmsea = stats::median(rmsea), delta_cfi = stats::median(delta_cfi),
      delta_rmsea = stats::median(delta_rmsea), share_steps_meeting_criteria = mean(delta_cfi >= -0.010 &
        delta_rmsea <= 0.015), share_steps_violating_both = mean(delta_cfi < -0.010 & delta_rmsea > 0.015)),
      by = step]
  ), fill = TRUE)[, step_status := fifelse(step == "configural", NA_character_, step_status(delta_cfi, delta_rmsea))]
}

# ---- Balanced subsamples of the outcome comparison (as in construct_claim.R) ----

dissatisfied = which(data6$outcome == "discontent")
satisfied = which(data6$outcome == "content")
draw_subsample = function(r) {
  attempt = 0L
  repeat {
    attempt = attempt + 1L
    set.seed(seed + 6000000L + 1000L * r + attempt)
    rows = c(dissatisfied, sample(satisfied, length(dissatisfied)))
    d = data6[rows, ]
    complete_categories = all(vapply(neuroticism, function(v) all(table(d$outcome, d[[v]]) > 0), logical(1L)))
    if (complete_categories || attempt >= 100L) break
  }
  d
}
outcome_labels = c("content", "discontent")
subsample_rows = rbindlist(parallel::mclapply(seq_len(n_subsamples), function(r) {
  d = draw_subsample(r)
  rbindlist(lapply(names(models), function(m) cbind(subsample = r, invariance_rows(m, d, "outcome", outcome_labels))))
}, mc.cores = workers, mc.preschedule = TRUE), fill = TRUE)
# The subsamples are those of construct_claim.R: its configural fits of the one-factor model are reproduced.
stored = fread(file.path(root, "analysis/shild/results/round6_construct/outcome_subsamples.csv"))[step == "configural",
  .(subsample, stored_cfi = cfi, stored_rmsea = rmsea)]
reproduction = merge(subsample_rows[model == "one_factor" & step == "configural", .(subsample, cfi, rmsea)], stored,
  by = "subsample")
max_reproduction_difference = max(abs(c(reproduction$cfi - reproduction$stored_cfi,
  reproduction$rmsea - reproduction$stored_rmsea)))
subsample_summary = rbindlist(lapply(names(models), function(m) cbind(model = m, grouping = "outcome",
  sample = "balanced subsamples", summarize_subsamples(subsample_rows[model == m]))), fill = TRUE)
outcome_full = rbindlist(lapply(names(models), function(m) {
  cbind(invariance_rows(m, data6, "outcome", outcome_labels), sample = "full analytic sample")
}), fill = TRUE)

# ---- Parameter-level criterion: intercept shifts beyond the factor with sequentially selected anchors ----

shift_of = function(model, free) {
  fit = fit_step(model, data6, "outcome", outcome_labels, steps$scalar, partial = paste0(free, " ~ 1"))
  pe = as.data.table(lavaan::parameterEstimates(fit))
  kappa = pe[op == "~1" & lhs == "neuroticism" & group == 2L, est]
  rbindlist(lapply(free, function(v) {
    lambda = pe[op == "=~" & rhs == v & group == 1L, est]
    theta1 = pe[op == "~~" & lhs == v & rhs == v & group == 1L, est]
    sd1 = sqrt(lambda^2 + theta1)
    nu = pe[op == "~1" & lhs == v & group == 2L, est]
    nu_se = pe[op == "~1" & lhs == v & group == 2L, se]
    data.table(item = v, shift_sd = nu / sd1, se_sd = nu_se / sd1, lower = (nu - 1.96 * nu_se) / sd1,
      upper = (nu + 1.96 * nu_se) / sd1, shift_factor_sd = lambda * kappa / sd1, factor_mean_dissatisfied = kappa)
  }))
}
beyond_margin = function(lower, upper) lower > margin | upper < -margin
sequential = rbindlist(lapply(names(models), function(m) {
  freed = character()
  path = list()
  repeat {
    candidates = setdiff(neuroticism, freed)
    if (!length(candidates)) break
    tried = rbindlist(lapply(candidates, function(v) shift_of(m, c(freed, v))[item == v]))
    best = tried[which.max(abs(shift_sd))]
    path[[length(path) + 1L]] = cbind(model = m, round = length(path) + 1L, anchors_freed_before = paste(freed,
      collapse = " "), best, beyond_margin = beyond_margin(best$lower, best$upper))
    if (!beyond_margin(best$lower, best$upper)) break
    freed = c(freed, best$item)
  }
  rbindlist(path)
}))
final_shifts = rbindlist(lapply(names(models), function(m) {
  freed = sequential[model == m & beyond_margin == TRUE, item]
  rbindlist(lapply(neuroticism, function(v) {
    anchors_free = setdiff(freed, v)
    cbind(model = m, freed_items = paste(freed, collapse = " "), shift_of(m, c(anchors_free, v))[item == v])
  }))[, status := fifelse(beyond_margin(lower, upper), "beyond the margin",
    fifelse(lower >= -margin & upper <= margin, "within the margin", "open"))]
}))
one_at_a_time = rbindlist(lapply(names(models), function(m) {
  rbindlist(lapply(neuroticism, function(v) cbind(model = m, shift_of(m, v))))
}))
verdict = final_shifts[, .(margin_sd = margin, items_beyond_margin = paste(item[status == "beyond the margin"],
  collapse = " "), items_open = paste(item[status == "open"], collapse = " "),
  c3_status = if (any(status == "beyond the margin")) "contradicted" else if (all(status == "within the margin"))
    "supported" else "open"), by = model]

# ---- Modes of data collection ----

mode_labels = c("code 1", "code 2")
mode_full = rbindlist(lapply(names(models), function(m) {
  cbind(invariance_rows(m, data6, "mode", mode_labels), sample = "full analytic sample")
}), fill = TRUE)
smaller = which(data6$mode == "code 1")
larger = which(data6$mode == "code 2")
stopifnot(length(smaller) < length(larger))
mode_rows = rbindlist(parallel::mclapply(seq_len(n_mode_subsamples), function(r) {
  set.seed(seed + 9000000L + 1000L * r)
  d = data6[c(smaller, sample(larger, length(smaller))), ]
  cbind(subsample = r, invariance_rows("keying", d, "mode", mode_labels))
}, mc.cores = workers, mc.preschedule = TRUE), fill = TRUE)
mode_summary = cbind(model = "keying", grouping = "mode", sample = "balanced subsamples", summarize_subsamples(mode_rows))
group_sizes = rbindlist(list(as.data.table(data6)[, .(grouping = "outcome", n = .N), by = .(group = outcome)],
  as.data.table(data6)[, .(grouping = "mode", n = .N), by = .(group = mode)]))

# ---- Outputs ----

fwrite_out(subsample_rows, "outcome_subsamples_two_baselines.csv")
fwrite_out(subsample_summary, "outcome_subsample_summary.csv")
fwrite_out(outcome_full, "outcome_full_sample.csv")
fwrite_out(one_at_a_time, "intercept_shifts_one_at_a_time.csv")
fwrite_out(sequential, "intercept_shifts_sequential_path.csv")
fwrite_out(final_shifts, "intercept_shifts_final.csv")
fwrite_out(verdict, "margin_verdict.csv")
fwrite_out(rbindlist(list(mode_full, mode_summary), fill = TRUE), "mode_invariance.csv")
fwrite_out(mode_rows, "mode_subsamples.csv")
fwrite_out(group_sizes, "group_sizes.csv")
fwrite_out(data.table(check = "configural fits of the one-factor model in the 100 subsamples versus construct_claim.R",
  max_abs_difference = max_reproduction_difference, n_subsamples = nrow(reproduction)), "reproduction_check.csv")
options(width = 160L)
sink(file.path(output_dir, "construct_margins.txt"), split = TRUE)
cat("Construct claim, measurement and data (G0b): follow-up checks (analysis/shild/construct_margins.R)\n\n")
cat(sprintf("Reproduction of the subsamples of construct_claim.R: max abs difference %.2g over %d configural fits.\n\n",
  max_reproduction_difference, nrow(reproduction)))
cat("Outcome classes, balanced subsamples (medians):\n"); print(subsample_summary, digits = 4L)
cat("\nOutcome classes, full analytic sample:\n"); print(outcome_full[, .(model, step, n, cfi, srmr, rmsea, rmsea_lower,
  rmsea_upper, delta_cfi, delta_rmsea, step_status, structure_status)], digits = 4L)
cat(sprintf("\nIntercept shifts beyond the factor (SD of the latent response among the satisfied), margin %.2f:\n",
  margin))
print(one_at_a_time, digits = 3L); print(sequential, digits = 3L); print(final_shifts, digits = 3L); print(verdict)
cat("\nModes of data collection:\n"); print(rbindlist(list(mode_full, mode_summary), fill = TRUE)[, .(model, sample,
  step, n, cfi, srmr, rmsea, rmsea_upper, delta_cfi, delta_rmsea, step_status, structure_status,
  share_structure_supported)], digits = 4L)
print(group_sizes)
cat(sprintf("\nRuntime %.1f minutes.\n", as.numeric(difftime(Sys.time(), started, units = "mins"))))
sink()
writeLines(capture.output(sessionInfo()), file.path(output_dir, "sessionInfo.txt"))
