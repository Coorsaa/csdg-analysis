# Claim K1 of Khan et al. (2024) in Supplement K: self-rated health "has the highest importance among all other
# features," assessed for our random forest learner with the fixed settings of analysis/shild/analysis.R (400 trees,
# minimum node size 5, ranger seed 20260714) under the Brier score, and, for comparison, under log loss with the
# clipping of mlr3 (probabilities bounded to [1e-15, 1 - 1e-15]).
#
# The forest is refitted on the 10 folds of the article (checked against the stored fold assignment; the fold log losses
# are compared with those of the primary run). Held-out PFI with mlr3autoiml (csdg_fit(), csdg_importance()),
# 20 permutations per item and fold, permutation seed 20260714. The claim is a ranking claim for self-rated health
# (A2) against each of the 26 other items, judged with the rules of the article:
#   content (G2)          for each comparison A2 minus the other item, the fold mean beyond Monte Carlo error and the
#                         corrected resampled t interval with doubled standard error (two-sided 95%, df 9; tripled if
#                         the two items predict each other with a pairwise R^2 of at least .16, the R^2 of the tie rule
#                         of mlr3autoiml) above the smallest relevant difference (1% of the forest's improvement
#                         over the model without predictors under the same loss);
#   minimum importance    the mean PFI of A2 at least the smallest relevant difference beyond Monte Carlo error;
#   stability (G5)        A2 the largest in at least 9 of 10 folds; a fold fails only if another item leads beyond
#                         Monte Carlo error (t(.975, R - 1)) and by at least the smallest relevant difference;
#   Monte Carlo rule      a Monte Carlo standard error above one tenth of the doubled sampling standard error leaves the
#                         property open until 500 permutations per fold have been run; the script then permutes the
#                         units whose Monte Carlo variance dominates the failing comparison 500 times per fold on the
#                         same fold models and evaluates the properties again.
# The held-out predictions are also scanned for dissatisfied respondents with a predicted probability of exactly 0.
# Only aggregates are written, to analysis/sensitivity/results/ (files khan_k1_brier_*.csv), or to the directory given
# by --out=<dir>. khan_k1_brier_fold_pfi.csv holds the fold-level PFI of every item (with its Monte Carlo standard error
# and number of permutations), with 20 permutations and after the Monte Carlo rule, from which the tie rule's ratio
# comparisons are computed (analysis/sensitivity/tie_rule_applications.R).
# --interval-factor=uniform doubles the standard error of every comparison (the rule before the graded factor).
# --from-stored recomputes the intervals, statuses, content, and assessment from the stored comparisons and summary
# (estimate, standard error, Monte Carlo threshold, and precision ratio of each comparison), without refitting
# (seconds).
# Usage (from the repository root, with mlr3autoiml 0.4.1):
#   Rscript analysis/sensitivity/khan_k1_brier.R --workers=2 [--out=<dir>]
#   Rscript analysis/sensitivity/khan_k1_brier.R --from-stored [--out=<dir>]
# Runtime: about 55 minutes with 2 workers (one per loss; the 500-permutation step of the log-loss version dominates).

suppressPackageStartupMessages({
  library(data.table)
  library(mlr3)
  library(mlr3learners)
  library(mlr3pipelines)
  library(mlr3autoiml)
})
lgr::get_logger("mlr3")$set_threshold("warn")
stopifnot(packageVersion("mlr3autoiml") == "0.4.1")
args = commandArgs(trailingOnly = TRUE)
arg_value = function(name, default = NULL) {
  hit = grep(paste0("^--", name, "="), args, value = TRUE)
  if (length(hit)) sub(paste0("^--", name, "="), "", hit[[1L]]) else default
}
workers = as.integer(arg_value("workers", "2"))
stopifnot(workers %in% 1:2)
root = normalizePath(arg_value("root", "."), mustWork = TRUE)
# --test: 2 permutations (4 in the Monte Carlo step), output to the directory given by --out (for a test run only).
test = "--test" %in% args
output_dir = arg_value("out", if (test) NULL else file.path(root, "analysis/sensitivity/results"))
stopifnot(!is.null(output_dir))
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
started = Sys.time()
source(file.path(root, "analysis/shared/study_helpers.R"), local = FALSE)
source(file.path(root, "analysis/shild/prepare_data.R"), local = FALSE)
source(file.path(root, "analysis/shared/interval_rule.R"), local = FALSE)
interval_rule = .interval_rule(args)
settings = .analysis_settings("SHILD")
stopifnot(!settings$quick, settings$folds == 10L, settings$forest_trees == 400L)
seed = settings$seed
n_permutations = if (test) 2L else 20L
n_escalated = if (test) 4L else 500L
level = 0.95

# ---- Rules ----

corrected = function(values, ratio, factor = 2) {
  se = sqrt((1 / length(values) + ratio) * stats::var(values))
  q = stats::qt(1 - (1 - level) / 2, length(values) - 1L)
  m = mean(values)
  list(estimate = m, se = se, lower = m - q * factor * se, upper = m + q * factor * se, lower_single_se = m - q * se,
    upper_single_se = m + q * se)
}
margin_status = function(estimate, lower, upper, mc_threshold, delta) {
  if (lower >= -delta && upper <= delta) return("open (negligible difference)")
  beyond = abs(estimate) > mc_threshold
  if (estimate > 0 && beyond && lower >= delta) return("supported")
  if (estimate <= 0 && beyond && upper <= -delta) return("contradicted")
  "open"
}
worst = function(x) if (any(x == "contradicted")) "contradicted" else if (any(startsWith(x, "open"))) "open" else
  "supported"
# values: fold x unit table with pfi, mc_var (Monte Carlo variance of the fold mean), n_permutations.
assess = function(values, ratio, delta) {
  P = dcast(values, fold ~ unit, value.var = "pfi")
  V = dcast(values, fold ~ unit, value.var = "mc_var")
  R = values[, .(R = min(n_permutations)), by = unit][, stats::setNames(R, unit)]
  K = nrow(P)
  others = setdiff(items, "A2")
  comparisons = rbindlist(lapply(others, function(l) {
    r2 = pair_r2("A2", l)
    factor = .interval_factor(r2, interval_rule)
    ci = corrected(P$A2 - P[[l]], ratio, factor = factor)
    a_term = sum(V$A2)
    l_term = sum(V[[l]])
    mc_se = sqrt(a_term + l_term) / K
    mc_threshold = stats::qt(0.975, min(R[["A2"]], R[[l]]) - 1L) * mc_se
    data.table(other = l, estimate = ci$estimate, se = ci$se, se_doubled = 2 * ci$se, lower = ci$lower,
      upper = ci$upper, lower_single_se = ci$lower_single_se, upper_single_se = ci$upper_single_se, mc_se = mc_se,
      mc_threshold = mc_threshold, precision_ratio = mc_se / (0.1 * 2 * ci$se), mc_share_A2 = a_term / (a_term + l_term),
      n_permutations_A2 = R[["A2"]], n_permutations_other = R[[l]],
      status = margin_status(ci$estimate, ci$lower, ci$upper, mc_threshold, delta), pair_r2 = r2, se_factor = factor)
  }))
  a2 = corrected(P$A2, ratio)
  a2_mc = sqrt(sum(V$A2)) / K
  a2_threshold = stats::qt(0.975, R[["A2"]] - 1L) * a2_mc
  minimum = if (abs(a2$estimate - delta) <= a2_threshold) "open" else if (a2$estimate >= delta) "supported" else
    if (a2$upper < delta) "contradicted" else "open"
  folds = rbindlist(lapply(seq_len(K), function(k) {
    row = unlist(P[k, ..items])
    rival = others[which.max(row[others])]
    d = row[["A2"]] - row[[rival]]
    se = sqrt(V$A2[[k]] + V[[rival]][[k]])
    threshold = stats::qt(0.975, min(R[["A2"]], R[[rival]]) - 1L) * se
    data.table(fold = P$fold[[k]], largest = names(row)[which.max(row)], rival = rival, pfi_A2 = row[["A2"]],
      pfi_D2 = row[["D2"]], pfi_rival = row[[rival]], difference = d, mc_se = se, mc_threshold = threshold,
      class = if (d > 0) "holds" else if (abs(d) > threshold && abs(d) >= delta) "fails" else "undecided")
  }))
  need = as.integer(ceiling(0.9 * K - 1e-8))
  n_holds = sum(folds$class == "holds")
  stability = if (n_holds >= need) "supported" else if (n_holds + sum(folds$class == "undecided") < need)
    "contradicted" else "open"
  precision_met = all(comparisons$precision_ratio <= 1)
  content = if (precision_met) worst(comparisons$status) else "open"
  statuses = c(content, minimum, stability)
  list(comparisons = comparisons, folds = folds, content = content, precision_met = precision_met, minimum = minimum,
    stability = stability, a2 = a2, assessment = if (any(statuses == "contradicted")) "not met" else
      if (any(startsWith(statuses, "open"))) "unresolved" else "met")
}

# ---- From the stored comparisons (no refitting) ----

if ("--from-stored" %in% args) {
  comparisons = fread(file.path(output_dir, "khan_k1_brier_comparisons.csv"))
  summary = fread(file.path(output_dir, "khan_k1_brier_summary.csv"), colClasses = list(character = c(
    "units_with_500_permutations", "folds_fail", "folds_undecided", "folds_dissatisfied_probability_0")))
  folds = fread(file.path(output_dir, "khan_k1_brier_folds.csv"))
  q = stats::qt(1 - (1 - level) / 2, uniqueN(folds$fold) - 1L)
  # Limits are recomputed where the factor changes; elsewhere the stored limits (from the full-precision fold values)
  # are kept, because the stored estimates and standard errors carry 15 significant digits.
  stopifnot(nrow(comparisons) == 52L, all(c("pair_r2", "se_factor") %in% names(comparisons)))
  stored_factor = copy(comparisons$se_factor)
  comparisons[, se_factor := .interval_factor(pair_r2, interval_rule)]
  changed = comparisons$se_factor != stored_factor
  comparisons[changed, `:=`(lower = estimate - q * se_factor * se, upper = estimate + q * se_factor * se)]
  comparisons[, status := mapply(margin_status, estimate, lower, upper, mc_threshold,
    summary$smallest_relevant_difference[match(loss, summary$loss)])]
  for (i in seq_len(nrow(summary))) {
    rows = comparisons[loss == summary$loss[[i]]]
    content = if (all(rows$precision_ratio <= 1)) worst(rows$status) else "open"
    statuses = c(content, summary$minimum_importance[[i]], summary$stability[[i]])
    set(summary, i, "lower", rows[other == "D2", lower])
    set(summary, i, "upper", rows[other == "D2", upper])
    set(summary, i, "content", content)
    set(summary, i, "assessment", if (any(statuses == "contradicted")) "not met" else
      if (any(startsWith(statuses, "open"))) "unresolved" else "met")
  }
  fwrite(summary, file.path(output_dir, "khan_k1_brier_summary.csv"))
  fwrite(comparisons, file.path(output_dir, "khan_k1_brier_comparisons.csv"))
  print(summary)
  print(comparisons[se_factor > 2])
  quit(save = "no")
}

# ---- Data, task, folds, and the fixed-settings random forest (as in analysis/shild/analysis.R) ----

raw = fread(file.path(root, "data/SHILD/archive/Danish_SHILD_draft_data.csv"), na.strings = c("", "NA", "NaN"))
preparation = .prepare_shild_raw(raw)
rm(raw)
dt = preparation$data
items = preparation$predictors
for (column in items[vapply(dt[, ..items], is.character, logical(1L))]) set(dt, j = column, value = factor(dt[[column]]))
task = TaskClassif$new("shild_life_satisfaction", backend = dt[, c(items, "life_satisfaction"), with = FALSE],
  target = "life_satisfaction", positive = "discontent")
stopifnot(task$nrow == 16971L, length(items) == 27L)
split = .stratified_resampling(task, dt$life_satisfaction, settings$folds, seed)
stored_folds = fread(file.path(root, "paper_artifacts/current/shild/private/tables/shild_fold_assignment.csv"))
stopifnot(identical(as.integer(stored_folds$fold), as.integer(split$assignment$fold)))
# Pairwise R^2 of two items (tie rule of mlr3autoiml), which sets the factor of the interval of their comparison.
pair_r2 = .pair_r2_from_data(dt[, ..items])
forest = function() {
  .make_pipeline_learner(lrn("classif.ranger", predict_type = "prob", num.trees = settings$forest_trees,
    min.node.size = 5L, num.threads = 1L, seed = seed), "shild_ranger")
}

# ---- One loss: fits, PFI, the Monte Carlo rule, the assessment ----

run_loss = function(measure) {
  fits = csdg_fit(task, list(random_forest = forest()), resampling = split$resampling, measure = measure,
    labels = c(random_forest = "random forest"), seed = seed)
  imp = csdg_importance(fits, repetitions = n_permutations, seed = seed)
  ratio = mean(fits$n_test) / mean(fits$n_train)
  improvement = imp$improvement[learner == "random_forest"]
  delta = 0.01 * improvement$improvement
  raw = as.data.table(imp$pfi$random_forest$raw)
  to_values = function(r) {
    r[, .(pfi = mean(importance), mc_var = stats::var(importance) / .N, n_permutations = .N), by = .(fold = iteration,
      unit = feature_group)]
  }
  values20 = to_values(raw)
  result20 = assess(values20, ratio, delta)
  values = copy(values20)
  result = result20
  escalated = character()
  for (round in 1:3) {
    failing = result$comparisons[precision_ratio > 1]
    units = setdiff(unique(c(failing[mc_share_A2 >= 0.5, rep("A2", .N)], failing[mc_share_A2 < 0.5, other])),
      escalated)
    if (!length(units)) break
    raw500 = as.data.table(csdg_fold_pfi(fits$resamples$random_forest,
      feature_groups = stats::setNames(as.list(units), units), loss = fits$loss, repetitions = n_escalated,
      batch_size = 20L, seed = as.integer(seed + 1e7 * (60L + round)))$raw)
    values = rbindlist(list(values[!unit %in% units], to_values(raw500)))
    escalated = c(escalated, units)
    result = assess(values, ratio, delta)
  }
  predictions = as.data.table(fits$resamples$random_forest$predictions)
  probability_column = grep("discontent", names(predictions), value = TRUE)[[1L]]
  predictions[, p := get(probability_column)]
  zeros = predictions[, .(n_test = .N, n_probability_0 = sum(p == 0), n_dissatisfied_probability_0 =
    sum(p == 0 & truth == "discontent"), n_probability_1 = sum(p == 1)), by = .(fold = iteration)][order(fold)]
  performance = imp$performance[learner == "random_forest", .(fold, loss, loss_baseline)]
  fold_pfi = rbind(cbind(stage = "20 permutations", values20), cbind(stage = "after the Monte Carlo rule", values))[,
    .(stage, fold, unit, pfi, mc_se = sqrt(mc_var), n_permutations)][order(stage, unit, fold)]
  list(measure = measure, ratio = ratio, improvement = improvement, delta = delta, result20 = result20,
    result = result, escalated = escalated, zeros = zeros, performance = performance, fold_pfi = fold_pfi,
    unit_means = values[, .(mean_pfi = mean(pfi), n_permutations = min(n_permutations)), by = unit][order(-mean_pfi)])
}
runs = parallel::mclapply(c(brier = "classif.bbrier", log_loss = "classif.logloss"), function(m) {
  tryCatch(run_loss(m), error = function(e) e)
}, mc.cores = workers, mc.preschedule = FALSE)
failed = vapply(runs, function(r) inherits(r, "error") || inherits(r, "try-error"), logical(1L))
if (any(failed)) stop("Runs failed: ", paste(vapply(runs[failed], as.character, ""), collapse = " | "), call. = FALSE)

# ---- Checks and outputs ----

stored = fread(file.path(root, "analysis/sensitivity/inputs/shild_gate_g6a__model_generalization__pfi__random_forest__per_iteration.csv"))
stored_loss = unique(stored[, .(fold, stored_log_loss = baseline_loss)])
fold_check = merge(runs$log_loss$performance[, .(fold, log_loss = loss)], stored_loss, by = "fold")
max_fold_difference = max(abs(fold_check$log_loss - fold_check$stored_log_loss))

summary = rbindlist(lapply(names(runs), function(name) {
  r = runs[[name]]
  d2 = r$result$comparisons[other == "D2"]
  d2_20 = r$result20$comparisons[other == "D2"]
  top = r$unit_means[unit != "A2"][1L]
  data.table(loss = name, loss_random_forest = r$improvement$loss, loss_featureless = r$improvement$loss_baseline,
    smallest_relevant_difference = r$delta, mean_pfi_A2 = r$result$a2$estimate,
    largest_other_item = top$unit, largest_other_mean_pfi = top$mean_pfi,
    third_item = r$unit_means[!unit %in% c("A2", top$unit)][1L, unit],
    third_mean_pfi = r$unit_means[!unit %in% c("A2", top$unit)][1L, mean_pfi],
    difference_A2_minus_D2 = d2$estimate, lower = d2$lower, upper = d2$upper, lower_single_se = d2$lower_single_se,
    upper_single_se = d2$upper_single_se, max_precision_ratio_20 = max(r$result20$comparisons$precision_ratio),
    units_with_500_permutations = paste(r$escalated, collapse = " "),
    max_precision_ratio = max(r$result$comparisons$precision_ratio), content = r$result$content,
    minimum_importance = r$result$minimum, folds_A2_largest = sum(r$result$folds$largest == "A2"),
    folds_fail = paste(r$result$folds[class == "fails", fold], collapse = " "),
    folds_undecided = paste(r$result$folds[class == "undecided", fold], collapse = " "),
    stability = r$result$stability, assessment = r$result$assessment,
    folds_dissatisfied_probability_0 = paste(r$zeros[n_dissatisfied_probability_0 > 0, fold], collapse = " "),
    n_dissatisfied_probability_0 = sum(r$zeros$n_dissatisfied_probability_0),
    max_abs_fold_log_loss_difference_primary_run = max_fold_difference)
}))
comparisons = rbindlist(lapply(names(runs), function(name) cbind(loss = name, runs[[name]]$result$comparisons)))
folds = rbindlist(lapply(names(runs), function(name) cbind(loss = name, runs[[name]]$result$folds)))
zeros = runs$brier$zeros
fold_pfi = rbindlist(lapply(names(runs), function(name) cbind(loss = name, ratio_test_train = runs[[name]]$ratio,
  runs[[name]]$fold_pfi)))
fwrite(fold_pfi, file.path(output_dir, "khan_k1_brier_fold_pfi.csv"))
fwrite(summary, file.path(output_dir, "khan_k1_brier_summary.csv"))
fwrite(comparisons, file.path(output_dir, "khan_k1_brier_comparisons.csv"))
fwrite(folds, file.path(output_dir, "khan_k1_brier_folds.csv"))
fwrite(zeros, file.path(output_dir, "khan_k1_brier_probability_0.csv"))
writeLines(capture.output(sessionInfo()), file.path(output_dir, "khan_k1_brier_sessionInfo.txt"))
options(width = 150L)
print(summary)
print(folds)
print(zeros)
message(sprintf("Runtime: %.1f minutes", as.numeric(difftime(Sys.time(), started, units = "mins"))))
