# PISA: nested tuning of XGBoost and random forest with a larger search (first plausible value, exploratory sample).
#
# Repeats analysis/pisa/tuning_check.R with a larger budget and wider ranges, so that the chosen configurations do not
# lie at a bound of the search space: random search with 100 evaluations per learner inside each of the five outer
# training folds of the primary analysis (nested resampling), school-grouped threefold inner cross-validation, and RMSE
# as the criterion.
#   * XGBoost with histogram-based split finding (tree_method "hist"; about ten times faster than the exact method of
#     the tuning check at the same validation RMSE): boosting rounds by early stopping on the inner validation fold
#     (patience 50 rounds, at most 5,000; the final fit uses the mean of the three inner stopping rounds, rounded up);
#     learning rate 0.01 to 0.3 and minimum child weight 0.1 to 100, both on the log scale; maximum depth 2 to 10; row
#     subsampling 0.5 to 1; column subsampling 0.3 to 1.
#   * Random forest (300 trees): candidate predictors per split 3 to 100 (of about 170 one-hot encoded columns);
#     minimum node size 1 to 50 on the log scale; sampling fraction 0.5 to 1 (with replacement).
# The tuned learner of each outer fold is evaluated on that outer test fold. The chosen configurations are written with
# full precision in the format of tuning_check_folds.csv, so that analysis/pisa/tuned_learners.R can refit them
# (--tuning-file). Only aggregates are written: per job the chosen configuration and the outer RMSE, and per evaluation
# the configuration and the inner RMSE.
#
# Usage (from the repository root):
#   Rscript analysis/pisa/tuning_budget100.R --workers=1 --threads=5 --learners=xgboost --folds=1,2,3 \
#     --checkpoint-dir=<directory outside the repository>
#   (in a second R process at the same time: --learners=xgboost --folds=4,5, then --learners=random_forest
#   --folds=3,4,5; in the first, then --learners=random_forest --folds=1,2), and finally
#   Rscript analysis/pisa/tuning_budget100.R --checkpoint-dir=<same directory>   # writes the tables
#   Rscript analysis/pisa/tuning_budget100.R --quick --output-dir=<directory> --checkpoint-dir=<directory>
# Inside forked workers (--workers above 1), the tuned learners ran single-threaded, so the jobs are run as independent
# R processes, each with one job at a time.
# --folds and --learners (comma-separated) restrict the jobs (a restricted run writes checkpoints only); --evals-xgboost
# and --evals-forest set the number of evaluations (default 100); --tree-method sets XGBoost's tree method (default
# hist). analysis/pisa/tuned_learners.R refits the XGBoost configurations with --xgboost-tree-method=hist.
#
# Runtime: about 12 process-hours with 5 threads each (XGBoost 44 to 52 minutes and random forest 86 to 105 minutes per
# outer fold), 6.2 hours with two processes on a 14-core machine shared with other jobs.

suppressPackageStartupMessages({
  library(data.table)
  library(mlr3)
  library(mlr3learners)
  library(mlr3pipelines)
  library(mlr3tuning)
  library(paradox)
  library(mlr3autoiml)
  stopifnot(packageVersion("mlr3autoiml") == "0.4.1")
})
lgr::get_logger("mlr3")$set_threshold("warn")
lgr::get_logger("bbotk")$set_threshold("warn")

# Workaround for xgboost 1.7: the finalizer of its early-stopping callback compares the best score with the copy
# stored as a booster attribute, which went through a string with 15 significant digits, at an absolute tolerance of
# 1e-14; for RMSE values near 70 the check fails at random. The tolerance is made relative (1e-8); training and
# stopping are unchanged.
local({
  callback = xgboost:::cb.early.stop
  text = deparse(callback)
  pattern = "abs(best_score - attr_best_score) >= 1e-14"
  stopifnot(sum(grepl(pattern, text, fixed = TRUE)) == 1L)
  text = sub(pattern, "abs(best_score - attr_best_score) >= 1e-08 * max(1, abs(best_score))", text, fixed = TRUE)
  patched = eval(parse(text = text))
  environment(patched) = environment(callback)
  utils::assignInNamespace("cb.early.stop", patched, ns = "xgboost")
})

args = commandArgs(trailingOnly = TRUE)
arg_value = function(name, default = NULL) {
  hit = grep(paste0("^--", name, "="), args, value = TRUE)
  if (length(hit)) sub(paste0("^--", name, "="), "", hit[[1L]]) else default
}
arg_list = function(name) {
  value = arg_value(name, NULL)
  if (is.null(value)) NULL else strsplit(value, ",")[[1L]]
}
quick = "--quick" %in% args
workers = as.integer(arg_value("workers", "1"))
threads = as.integer(arg_value("threads", "2"))
root = normalizePath(arg_value("root", "."), mustWork = TRUE)
output_dir = arg_value("output-dir", file.path(root, "analysis/pisa/results/tuned_learners_budget100/tuning"))
checkpoint_dir = arg_value("checkpoint-dir", file.path(tempdir(), "pisa_tuning_budget100"))
dir.create(checkpoint_dir, recursive = TRUE, showWarnings = FALSE)
checkpoint_dir = normalizePath(checkpoint_dir, mustWork = TRUE)
if (startsWith(checkpoint_dir, paste0(root, "/"))) {
  stop("--checkpoint-dir must lie outside the repository; checkpoints are working files.", call. = FALSE)
}
seed = 20260714L
n_evals = c(xgboost = as.integer(arg_value("evals-xgboost", if (quick) "2" else "100")),
  random_forest = as.integer(arg_value("evals-forest", if (quick) "2" else "100")))
max_rounds = if (quick) 60L else 5000L
patience = if (quick) 5L else 50L
forest_trees = if (quick) 50L else 300L
tree_method = arg_value("tree-method", "hist")
run_label = if (quick) "quick" else "full"

# ---- Sample, task, and outer splits as in analysis/pisa/tuning_check.R ----

id_columns = c("CNT", "CNTSCHID", "CNTSTUID")
all_pv = paste0("PV", 1:10, "READ")
categorical = c("ST004D01T", "ST001D01T", "IMMIG", "LANGN", "ISCEDD", "ISCEDL", "ISCEDO")
source_data = fread(file.path(root, "data/PISA/pisa2018_reading_compactv2.csv"), na.strings = c("", "NA", "NaN"))
source_data[LANGN == 999, LANGN := NA_integer_]
set.seed(seed)
dt = source_data[source_data[, .I[sample.int(.N, if (quick) 100L else 1500L)], by = CNT]$V1]
rm(source_data)
setorder(dt, CNT, CNTSTUID)
predictors = setdiff(names(dt), c(id_columns, all_pv))
stopifnot(length(predictors) == 41L)
for (column in intersect(categorical, predictors)) set(dt, j = column, value = factor(dt[[column]]))
dt[, audit_country := factor(CNT)]
dt[, audit_school := paste(CNT, CNTSCHID, sep = "::")]
backend = dt[, c(predictors, "audit_country", "audit_school"), with = FALSE]
backend[, reading := dt$PV1READ]
task = TaskRegr$new("pisa_PV1READ", backend = backend, target = "reading")
task$set_col_roles("audit_country", remove_from = "feature")
task$set_col_roles("audit_school", roles = "group")
grouped = csdg_grouped_resampling(task, group = dt$audit_school, folds = if (quick) 3L else 5L, repeats = 1L,
  strata = dt$audit_country, seed = seed)
outer_train = lapply(seq_len(grouped$resampling$iters), grouped$resampling$train_set)
outer_test = lapply(seq_len(grouped$resampling$iters), grouped$resampling$test_set)

pipeline_learner = function(base_learner, id) {
  numeric_selector = selector_type(c("integer", "numeric"))
  factor_selector = selector_type(c("factor", "ordered", "character"))
  graph = po("imputemedian", affect_columns = numeric_selector) %>>%
    po("imputemode", affect_columns = factor_selector) %>>%
    po("encode", method = "one-hot", affect_columns = factor_selector) %>>%
    po("removeconstants") %>>% po("learner", learner = base_learner)
  learner = as_learner(graph)
  learner$id = id
  learner
}
search_space = data.table(
  learner = c(rep("xgboost", 6L), rep("random_forest", 3L)),
  name = c("nrounds", "eta", "max_depth", "min_child_weight", "subsample", "colsample_bytree", "mtry", "size",
    "fraction"),
  lower = c(1, 0.01, 2, 0.1, 0.5, 0.3, 3, 1, 0.5),
  upper = c(max_rounds, 0.3, 10, 100, 1, 1, 100, 50, 1),
  scale = c("early stopping", "log", "linear", "log", "linear", "linear", "linear", "log", "linear"))
make_tunable = function(learner_name) {
  if (learner_name == "xgboost") {
    learner = pipeline_learner(lrn("regr.xgboost", base_score = 500, nthread = threads, booster = "gbtree",
      tree_method = tree_method, eval_metric = "rmse",
      early_stopping_rounds = patience, nrounds = to_tune(upper = max_rounds, internal = TRUE),
      eta = to_tune(0.01, 0.3, logscale = TRUE), max_depth = to_tune(2L, 10L),
      min_child_weight = to_tune(0.1, 100, logscale = TRUE), subsample = to_tune(0.5, 1),
      colsample_bytree = to_tune(0.3, 1)), "xgboost_tuned")
    set_validate(learner, validate = "test", ids = "regr.xgboost")
    learner
  } else {
    pipeline_learner(lrn("regr.ranger", num.trees = forest_trees, num.threads = threads, seed = seed,
      mtry = to_tune(3L, 100L), min.node.size = to_tune(1L, 50L, logscale = TRUE),
      sample.fraction = to_tune(0.5, 1)), "random_forest_tuned")
  }
}

# ---- Nested evaluation: one job per learner and outer fold ----

jobs = CJ(learner = c("xgboost", "random_forest"), fold = seq_along(outer_train), sorted = FALSE)
jobs[, job_index := .I]
jobs[, checkpoint := file.path(checkpoint_dir, sprintf("%s__%s__fold%d.rds", run_label, learner, fold))]
selected = copy(jobs)
if (!is.null(arg_list("learners"))) selected = selected[learner %in% arg_list("learners")]
if (!is.null(arg_list("folds"))) selected = selected[as.character(fold) %in% arg_list("folds")]
restricted = nrow(selected) < nrow(jobs)
pending = selected[!file.exists(checkpoint)]
progress_log = file.path(checkpoint_dir, paste0(run_label, "_progress.log"))
format_value = function(x) if (is.numeric(x)) format(x, digits = 15) else as.character(x)

run_job = function(job) {
  set.seed(seed + job$job_index)
  started = Sys.time()
  tuner = AutoTuner$new(tuner = tnr("random_search"), learner = make_tunable(job$learner),
    resampling = rsmp("cv", folds = 3L), measure = msr("regr.rmse"),
    terminator = trm("evals", n_evals = n_evals[[job$learner]]))
  tuner$train(task, row_ids = outer_train[[job$fold]])
  prediction = tuner$predict(task, row_ids = outer_test[[job$fold]])
  values = tuner$tuning_result$learner_param_vals[[1L]]
  keep = grepl("nrounds|eta|max_depth|min_child_weight|subsample|colsample|mtry|min.node.size|sample.fraction",
    names(values))
  chosen_values = values[keep]
  # Hyperparameter values on their own scale (x_domain), inner RMSE, and the rounds chosen by early stopping.
  archive = tuner$archive$data
  evaluations = rbindlist(lapply(archive$x_domain, as.data.table), fill = TRUE)
  setnames(evaluations, sub("^regr\\.(xgboost|ranger)\\.", "", names(evaluations)))
  evaluations[, regr.rmse := archive$regr.rmse]
  if ("internal_tuned_values" %in% names(archive)) {
    evaluations[, nrounds := vapply(archive$internal_tuned_values, function(x) {
      if (is.null(x) || !length(x)) NA_real_ else as.numeric(x[[1L]])
    }, numeric(1L))]
  }
  evaluations = cbind(data.table(learner = job$learner, fold = job$fold, evaluation = seq_len(nrow(evaluations))),
    evaluations)
  list(result = data.table(learner = job$learner, fold = job$fold, version = "tuned",
    rmse = prediction$score(msr("regr.rmse")), n_test = length(outer_test[[job$fold]]),
    chosen = paste(sprintf("%s=%s", sub("^.*\\.", "", names(chosen_values)), vapply(chosen_values, format_value, "")),
      collapse = "; "), inner_rmse = tuner$tuning_result$regr.rmse, n_evaluations = nrow(archive)),
    evaluations = evaluations,
    seconds = as.numeric(difftime(Sys.time(), started, units = "secs")))
}
message(sprintf("PISA tuning with %d/%d evaluations (XGBoost tree method %s): %d jobs selected, %d pending, %d workers x %d threads",
  n_evals[["xgboost"]], n_evals[["random_forest"]], tree_method, nrow(selected), nrow(pending), workers, threads))
# Longest jobs first (XGBoost).
pending[, order_key := fifelse(learner == "xgboost", 0L, 1L)]
setorder(pending, order_key, fold)
status = parallel::mclapply(seq_len(nrow(pending)), function(index) {
  job = pending[index]
  value = tryCatch(run_job(job), error = function(error) error)
  label = sprintf("%s fold %d", job$learner, job$fold)
  if (inherits(value, "error")) {
    cat(sprintf("%s FAILED %s: %s\n", format(Sys.time()), label, conditionMessage(value)), file = progress_log,
      append = TRUE)
    return(FALSE)
  }
  saveRDS(value, paste0(job$checkpoint, ".partial"))
  file.rename(paste0(job$checkpoint, ".partial"), job$checkpoint)
  cat(sprintf("%s done %s (%.0f s; %d evaluations)\n", format(Sys.time()), label, value$seconds,
    value$result$n_evaluations), file = progress_log, append = TRUE)
  TRUE
}, mc.cores = workers, mc.preschedule = FALSE)
missing = jobs[!file.exists(checkpoint)]
if (restricted) {
  message(sprintf("Restricted run: %d of %d jobs have checkpoints; no tables written.", nrow(jobs) - nrow(missing),
    nrow(jobs)))
  quit(save = "no", status = 0L)
}
if (nrow(missing)) stop(nrow(missing), " jobs failed or are missing; see ", progress_log, call. = FALSE)

# ---- Aggregate tables ----

dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
checkpoints = lapply(jobs$checkpoint, readRDS)
results = rbindlist(lapply(checkpoints, `[[`, "result"))
evaluations = rbindlist(lapply(checkpoints, `[[`, "evaluations"), fill = TRUE)
fwrite(results[, .(learner, fold, version, rmse, n_test, chosen)], file.path(output_dir, "tuning_folds.csv"))
fwrite(results[, .(learner, fold, inner_rmse, n_evaluations)], file.path(output_dir, "tuning_inner.csv"))
fwrite(evaluations, file.path(output_dir, "tuning_evaluations.csv"))
# Position of each chosen value in its range (0 = lower bound, 1 = upper bound; log scale where searched on it).
chosen = rbindlist(lapply(seq_len(nrow(results)), function(i) {
  parts = strsplit(strsplit(results$chosen[[i]], "; ", fixed = TRUE)[[1L]], "=", fixed = TRUE)
  data.table(learner = results$learner[[i]], fold = results$fold[[i]], name = vapply(parts, `[[`, "", 1L),
    value = as.numeric(vapply(parts, `[[`, "", 2L)))
}))
bounds = merge(chosen, search_space, by = c("learner", "name"))
bounds[, position := fifelse(scale == "log", (log(value) - log(lower)) / (log(upper) - log(lower)),
  (value - lower) / (upper - lower))]
# For the rounds, the position is the chosen number over the largest number allowed by early stopping.
bounds[learner == "xgboost" & name == "nrounds", position := value / max_rounds]
bounds[, at_bound := position <= 0.02 | position >= 0.98]
fwrite(bounds, file.path(output_dir, "chosen_bounds.csv"))
fwrite(search_space[, .(learner, name, lower, upper, scale,
  evaluations = n_evals[learner], inner_resampling = "school-grouped threefold cross-validation")],
  file.path(output_dir, "search_space.csv"))
fwrite(data.table(job_seconds = sum(vapply(checkpoints, function(x) x$seconds, numeric(1L))), workers = workers,
  threads = threads), file.path(checkpoint_dir, paste0(run_label, "_job_seconds.csv")))
writeLines(capture.output(sessionInfo()), file.path(output_dir, "sessionInfo.txt"))
print(results)
print(bounds[order(learner, name, fold)])
message("Aggregate tables written to ", output_dir)
