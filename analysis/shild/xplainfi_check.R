# Recompute the SHILD claims with independent shuffles on exactly the same held-out predictions.
# The comparison is a software check. All decisions use the criteria specified for the article.
# From the compendium root, run Rscript analysis/shild/xplainfi_check.R after preparing SHILD.
suppressPackageStartupMessages({
  library(xplainfi)
  library(mlr3)
  library(mlr3learners)
  library(mlr3pipelines)
  library(mlr3autoiml)
  library(data.table)
})
stopifnot(packageVersion("mlr3autoiml") == "0.4.1", packageVersion("xplainfi") == "1.2.0")
lgr::get_logger("mlr3")$set_threshold("warn")
setDTthreads(1L)
root = "."
source("analysis/shild/importance_design.R")
set.seed(seed)
pfi = PFI$new(task, xgboost_learner, measure = msr("classif.logloss"), resampling = resampling,
  n_repeats = 20L, batch_size = 8500L)
pfi$compute()
imported = as_csdg_importance(pfi)
reference = csdg_importance(imported$fits, repetitions = 20L, seed = seed)

# Verify every score and keep only aggregate results. The two RNG streams generate different permutations.
direct = pfi$scores()[, .(item = feature, fold = iter_rsmp, shuffle = iter_repeat, score = importance)]
raw = imported$pfi[[1L]]$raw[, .(item = feature_group, fold, shuffle = permutation_repetition, importance)]
paired = merge(direct, raw, by = c("item", "fold", "shuffle"))
stopifnot(nrow(paired) == 27L * 10L * 20L, identical(paired$importance, paired$score),
  max(abs(reference$performance$loss - imported$performance$loss)) < 1e-10)
by_fold = function(imp) {
  imp$fold_pfi[, .(item = feature_group, fold, pfi = importance, mc_se = monte_carlo_se)]
}
folds = merge(by_fold(imported), by_fold(reference), by = c("item", "fold"), suffixes = c("_x", "_native"))
stopifnot(nrow(folds) == 270L)
items = folds[, .(xplainfi = mean(pfi_x), native = mean(pfi_native),
  difference = mean(pfi_x - pfi_native), combined_mc_se = sqrt(sum(mc_se_x^2 + mc_se_native^2)) / .N),
  by = item][order(-xplainfi)]
measure = csdg_judge("G0b", supported(), note = "The items follow the SHILD survey dictionary and coding rules.")
evaluate = function(imp, method) {
  pair = claim_relies_mainly(imp, k = 2L)
  stopifnot(setequal(pair$predictors, c("A2", "D2")))
  claims = list(pair, claim_order(imp, "A2", "D2"))
  rbindlist(lapply(claims, function(claim) {
    checked = csdg_check(claim, imp, judgments = measure)
    contrast = checked$details$content[[1L]]$comparisons
    data.table(method = method, claim = claim$kind, shuffles = imp$repetitions, comparisons = nrow(contrast),
      supported = sum(contrast$status == "supported"), need_more = sum(contrast$reason == "mc_precision", na.rm = TRUE),
      assessment = csdg_assess(checked)$assessment,
      lead = if (claim$kind == "order") contrast$estimate else NA_real_,
      lower = if (claim$kind == "order") contrast$lower else NA_real_,
      upper = if (claim$kind == "order") contrast$upper else NA_real_)
  }))
}
decisions = rbind(evaluate(imported, "xplainfi"), evaluate(reference, "mlr3autoiml"))
output = "analysis/shild/results/xplainfi"
dir.create(output, recursive = TRUE, showWarnings = FALSE)
fwrite(items, file.path(output, "importance.csv"))
fwrite(decisions, file.path(output, "claims.csv"))
print(decisions)
