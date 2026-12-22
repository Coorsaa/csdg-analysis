# SHILD construct claim: effect sizes of noninvariance for the six neuroticism items (D2, D4, D6, D8, D10, D16) across
# the groups that the learner pools (sex; the age groups 16-34, 35-49, and 50-64; the two modes of data collection) and,
# for the loadings, across the outcome classes. Complements analysis/shild/construct_claim.R and
# analysis/shild/construct_margins.R, whose results stay unchanged.
#
# Rule (the default of measurement and data, G0b, for a claim that names a construct): effect sizes with their 95%
# intervals decide, fit-index steps are context. Two effect sizes per item and group, both in standard deviations of the
# item's latent response in the reference group (the largest group; for the outcome, the satisfied):
#   intercept shift beyond the factor   (nu_g - nu_ref) / sd_ref, with thresholds equal across groups;
#   loading difference                   (lambda_g - lambda_ref) / sd_ref, the difference in the expected latent response
#                                        that the loading difference implies one factor standard deviation (reference
#                                        group) from the reference mean.
# Noninvariance contradicts G0b if an effect size lies beyond 0.20 with its whole interval; G0b's invariance criterion is
# supported if every interval lies within plus or minus 0.20 and open otherwise. Anchors are selected sequentially, as for
# the outcome classes in construct_margins.R: starting from the scalar model, the item whose freed parameter shows the
# largest absolute effect (over the non-reference groups) is freed if its interval lies beyond the margin, until no
# constrained item does; each item's effect is then estimated with the other selected items free. Intercepts first;
# loadings on top of the final intercept model. Keying model (residual covariance between D4 and D10), WLSMV on the
# ordinal items, theta parameterization, identification of Wu and Estabrook (2016); full analytic sample (16,935
# respondents with all six items). Intervals: delta method (lavaan defined parameters).
#
# Only aggregates are written, to analysis/shild/results/round6_construct_margins/group_shifts*.csv.
# Usage (from the repository root, with lavaan 0.7-3 and semTools 0.5-10):
#   Rscript analysis/shild/construct_group_shifts.R
# Runtime: a few minutes with one worker.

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
root = normalizePath(arg_value("root", "."), mustWork = TRUE)
output_dir = arg_value("output", file.path(root, "analysis/shild/results/round6_construct_margins"))
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
started = Sys.time()
source(file.path(root, "analysis/shared/study_helpers.R"), local = FALSE)
source(file.path(root, "analysis/shild/prepare_data.R"), local = FALSE)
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
groups_all = data.table(sex = as.character(dt$gender),
  age_group = as.character(cut(dt$age, breaks = c(15, 34, 49, 64), labels = c("16-34", "35-49", "50-64"))),
  mode = paste("code", source_rows$method), outcome = as.character(dt$life_satisfaction))
keep = stats::complete.cases(scored)
data6 = cbind(as.data.frame(lapply(scored[keep], function(x) ordered(x, levels = 1:5))), as.data.frame(groups_all[keep]))
stopifnot(nrow(data6) == 16935L, !anyNA(data6))

configural = paste0("neuroticism =~ ", paste(neuroticism, collapse = " + "), "\nD4 ~~ D10")
# Reference group first: the largest group; for the outcome, the satisfied.
group_labels = function(group) {
  if (group == "outcome") return(c("content", "discontent"))
  sizes = sort(table(data6[[group]]), decreasing = TRUE)
  c(names(sizes)[1L], sort(names(sizes)[-1L]))
}
item_index = stats::setNames(seq_along(neuroticism), neuroticism)

# Fits the scalar model with the intercepts of `free_nu` and the loadings of `free_lambda` free in the non-reference
# groups and returns, for the items in `report` (each of whose named parameter must be free), the effect sizes with
# delta-method intervals.
effects = function(group, free_nu = character(), free_lambda = character(), report, parameter) {
  labels = group_labels(group)
  partial = c(if (length(free_nu)) paste0(free_nu, " ~ 1"), if (length(free_lambda)) paste0("neuroticism =~ ",
    free_lambda))
  syntax = semTools::measEq.syntax(configural.model = configural, data = data6, ordered = neuroticism,
    parameterization = "theta", ID.fac = "std.lv", ID.cat = "Wu.Estabrook.2016", group = group, group.label = labels,
    group.equal = c("thresholds", "loadings", "intercepts"), group.partial = if (length(partial)) partial else "",
    return.fit = FALSE)
  text = as.character(syntax)
  defined = character()
  for (v in report) {
    i = item_index[[v]]
    lambda_ref = if (v %in% free_lambda) sprintf("lambda.%d_1.g1", i) else sprintf("lambda.%d_1", i)
    sd_ref = sprintf("sqrt(%s^2 + 1)", lambda_ref)
    for (g in seq_along(labels)[-1L]) {
      if (parameter == "intercept") {
        stopifnot(v %in% free_nu)
        defined = c(defined, sprintf("es_%s_g%d := nu.%d.g%d / %s", v, g, i, g, sd_ref))
      } else {
        stopifnot(v %in% free_lambda)
        defined = c(defined, sprintf("es_%s_g%d := (lambda.%d_1.g%d - lambda.%d_1.g1) / %s", v, g, i, g, i, sd_ref))
      }
    }
  }
  fit = suppressWarnings(lavaan::cfa(paste(c(text, defined), collapse = "\n"), data = data6, ordered = neuroticism,
    parameterization = "theta", estimator = "WLSMV", std.lv = TRUE, group = group, group.label = labels))
  stopifnot(lavaan::lavInspect(fit, "converged"))
  pe = as.data.table(lavaan::parameterEstimates(fit))[op == ":="]
  pe[, `:=`(item = sub("^es_(D[0-9]+)_g[0-9]+$", "\\1", lhs), g = as.integer(sub("^.*_g", "", lhs)))]
  grouping_name = group
  parameter_name = parameter
  pe[, .(grouping = grouping_name, parameter = parameter_name, item, group = labels[g], reference = labels[1L],
    effect_sd = est, se_sd = se, lower = est - 1.96 * se, upper = est + 1.96 * se)]
}
beyond = function(lower, upper) lower > margin | upper < -margin
status_of = function(lower, upper) fifelse(beyond(lower, upper), "beyond the margin",
  fifelse(lower >= -margin & upper <= margin, "within the margin", "open"))

sequential = function(group, parameter, fixed_nu = character()) {
  freed = character()
  path = list()
  repeat {
    candidates = setdiff(neuroticism, freed)
    if (!length(candidates)) break
    tried = rbindlist(lapply(candidates, function(v) {
      if (parameter == "intercept") effects(group, free_nu = c(freed, v), report = v, parameter = parameter)
      else effects(group, free_nu = fixed_nu, free_lambda = c(freed, v), report = v, parameter = parameter)
    }))
    best_item = tried[which.max(abs(effect_sd)), item]
    best = tried[item == best_item]
    hit = any(beyond(best$lower, best$upper))
    path[[length(path) + 1L]] = cbind(round = length(path) + 1L, freed_before = paste(freed, collapse = " "), best,
      beyond_margin = hit)
    if (!hit) break
    freed = c(freed, best_item)
  }
  final = rbindlist(lapply(neuroticism, function(v) {
    if (parameter == "intercept") effects(group, free_nu = unique(c(freed, v)), report = v, parameter = parameter)
    else effects(group, free_nu = fixed_nu, free_lambda = unique(c(freed, v)), report = v, parameter = parameter)
  }))
  final[, `:=`(freed_items = paste(freed, collapse = " "), status = status_of(lower, upper))]
  list(path = rbindlist(path), final = final, freed = freed)
}

# Check: the outcome intercept shifts of construct_margins.R (keying model) are reproduced.
stored = fread(file.path(root, "analysis/shild/results/round6_construct_margins/intercept_shifts_final.csv"))[
  model == "keying"]
check = effects("outcome", free_nu = c("D2", "D16"), report = c("D2", "D16"), parameter = "intercept")
reproduction = max(abs(check$effect_sd - stored[match(check$item, item), shift_sd]))
stopifnot(reproduction < 1e-4)

outcome_nu = stored[status == "beyond the margin", item]
results = list()
paths = list()
for (group in c("sex", "age_group", "mode")) {
  nu = sequential(group, "intercept")
  lambda = sequential(group, "loading", fixed_nu = nu$freed)
  results[[group]] = rbindlist(list(nu$final, lambda$final))
  paths[[group]] = rbindlist(list(nu$path, lambda$path), fill = TRUE)
}
lambda_outcome = sequential("outcome", "loading", fixed_nu = outcome_nu)
results$outcome = lambda_outcome$final
paths$outcome = lambda_outcome$path
final = rbindlist(results, fill = TRUE)
verdict = final[, .(margin_sd = margin, n_effects = .N, largest_abs_effect = max(abs(effect_sd)),
  effects_beyond_margin = paste(paste(item[status == "beyond the margin"], group[status == "beyond the margin"]),
    collapse = "; "),
  effects_open = paste(paste(item[status == "open"], group[status == "open"]), collapse = "; "),
  status = if (any(status == "beyond the margin")) "contradicted" else if (all(status == "within the margin"))
    "supported" else "open"), by = .(grouping, parameter)]
verdict[effects_beyond_margin == "", effects_beyond_margin := NA_character_]
verdict[effects_open == "", effects_open := NA_character_]
group_sizes = rbindlist(lapply(c("sex", "age_group", "mode", "outcome"), function(g) {
  data.table(grouping = g, group = group_labels(g), n = as.integer(table(data6[[g]])[group_labels(g)]))
}))

fwrite(final, file.path(output_dir, "group_shifts_final.csv"))
fwrite(rbindlist(paths, fill = TRUE), file.path(output_dir, "group_shifts_sequential_path.csv"))
fwrite(verdict, file.path(output_dir, "group_shifts_verdict.csv"))
fwrite(group_sizes, file.path(output_dir, "group_shifts_group_sizes.csv"))
options(width = 160L)
sink(file.path(output_dir, "construct_group_shifts.txt"), split = TRUE)
cat("Construct claim, measurement and data (G0b): effect sizes of noninvariance (analysis/shild/construct_group_shifts.R)\n\n")
cat(sprintf("Reproduction of the outcome intercept shifts of construct_margins.R (keying): max abs difference %.2g.\n\n",
  reproduction))
print(group_sizes)
cat("\nSequential selection:\n"); print(rbindlist(paths, fill = TRUE), digits = 3L)
cat("\nFinal effect sizes (SD of the latent response in the reference group):\n"); print(final, digits = 3L)
cat("\nVerdict per grouping and parameter, margin 0.20:\n"); print(verdict)
cat(sprintf("\nlavaan %s, semTools %s; runtime %.1f minutes.\n", packageVersion("lavaan"), packageVersion("semTools"),
  as.numeric(difftime(Sys.time(), started, units = "mins"))))
sink()
