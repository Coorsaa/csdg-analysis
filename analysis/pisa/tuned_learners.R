# PISA: tuned learners on the exploratory sample.
#
# Repeats the exploratory stage of analysis/pisa/ses_reanalysis.R (equal-country sample, seed 20260714; the same
# school-grouped, country-stratified five-fold splits; held-out PFI with 10 within-country permutations per fold and
# school-level predictors permuted between schools of the same country; grouped PFI of the block of ESCS, parental
# occupation, and home possessions, of the complete family of eight socioeconomic indices, and of the home-possession
# family; the refit designs with ESCS as the only socioeconomic index and with the six indices other than ESCS and home
# possessions, permuted jointly; ALE of assessing credibility and ESCS on the held-out folds) with tuned learners:
#   * XGBoost and random forest (300 trees) with the configuration that nested tuning chose inside each outer training
#     fold (analysis/pisa/tuning_check.R, first plausible value; column `chosen` of tuning_check_folds.csv, as printed
#     there to three significant digits; with --tuning-file, the configurations of another tuning run in the same
#     format, such as analysis/pisa/tuning_budget100.R). Fold k uses the configuration chosen within training fold k
#     for every plausible value, so no outer test fold informed the configuration that is evaluated on it;
#   * ridge regression with the penalty chosen by inner cross-validation within each training fold, and linear
#     regression (ridge regression with the fixed penalty 0.10), as in the exploratory stage;
#   * the model without predictors, for the improvement over it.
# Every learner keeps the resampling and permutation seeds of its counterpart in the exploratory stage (the tuned
# learners those of XGBoost and random forest with fixed settings), so all learners are evaluated with the permutations
# of the initial analysis, and ridge regression, linear regression, and the model without predictors reproduce the
# exploratory stage (recomputed, they agreed with it to 4e-13 in fold RMSE and fold PFI). A job is one learner,
# plausible value, design, and fold. The script also checks the agreement with the tuning check (first plausible
# value) and with the exploratory stage, and writes claim-level summaries. Only aggregate tables are written to the
# result folder.
#
# Usage (from the repository root):
#   Rscript analysis/pisa/tuned_learners.R --reuse-exploratory --interval-factor=uniform --workers=3 --threads=2 \
#     --checkpoint-dir=<directory outside the repository>
#   Rscript analysis/pisa/tuned_learners.R --quick --output-dir=<directory>   # smoke test: 100 students per country,
#                                                                              # 3 folds, 2 plausible values
# --reuse-exploratory fits only the tuned XGBoost and the tuned random forest and takes ridge regression, linear
# regression, and the model without predictors (fold RMSE, fold PFI, coefficients, ALE) from the stored tables of the
# exploratory stage (analysis/pisa/results/ses_reanalysis/exploratory/), which these learners reproduce exactly;
# without it, all five learners are fitted. With --quick, the option only tests the code path (the stored rows belong to
# the full sample). --checkpoint-dir saves every finished job (aggregates only) and reuses it when the run is
# restarted; without it, the jobs are kept in a temporary directory. --learners, --pvs, --designs, and --folds
# (comma-separated) restrict the jobs; a restricted run writes checkpoints only. --threads sets the threads of each
# XGBoost and random forest fit. --tuning-file reads the configurations from another file with the columns of
# tuning_check_folds.csv, and --xgboost-tree-method sets the tree method of the tuned XGBoost (default: XGBoost's
# default, the exact method for these data); the run with 100 evaluations per learner is
#   Rscript analysis/pisa/tuned_learners.R --reuse-exploratory --workers=1 --threads=5 --xgboost-tree-method=hist \
#     --tuning-file=analysis/pisa/results/tuned_learners_budget100/tuning/tuning_folds.csv \
#     --output-dir=analysis/pisa/results/tuned_learners_budget100 --checkpoint-dir=<directory outside the repository>
# (with --plan-designs=full, the run comprises the design with all 41 predictors only, and the columns of the refit
# designs are empty).
# Intervals of comparisons in the summary tables follow the interval rule of analysis/shared/interval_rule.R: the
# standard error is multiplied by 3 for two predictors or groups with a pairwise R^2 of at least .16 (for groups, the
# largest R^2 between members, 1 if a predictor is on both sides), otherwise by 2; learner comparisons keep 2.
# --interval-factor=uniform gives every comparison the factor 2, the rule of the run with 30 evaluations
# (analysis/pisa/results/ses_reanalysis/tuned_learners/), whose values it reproduces; in both modes,
# fold_level_intervals.csv has the columns r2 and factor.
#
# Runtime: with --reuse-exploratory, 300 jobs and about 11.5 worker-hours (two threads each; random forest jobs on the
# complete design about 6 minutes, XGBoost about 2 minutes), 3.5 hours with three to four workers on a 14-core machine
# shared with other jobs; refitting the unchanged learners adds about 3 worker-hours; --quick about 1 minute. With the
# configurations of the run with 100 evaluations, hist, and five threads per process, the complete design took about
# 3.0 minutes per XGBoost job and 2.4 minutes per random forest job, and the refit designs about 30 seconds per job.

suppressPackageStartupMessages({
  library(data.table)
  library(mlr3)
  library(mlr3learners)
  library(mlr3pipelines)
  library(mlr3autoiml)
  stopifnot(packageVersion("mlr3autoiml") == "0.4.0")
})
lgr::get_logger("mlr3")$set_threshold("warn")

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
reuse_exploratory = "--reuse-exploratory" %in% args
workers = as.integer(arg_value("workers", "1"))
threads = as.integer(arg_value("threads", "2"))
xgboost_tree_method = arg_value("xgboost-tree-method", NULL)
root = normalizePath(arg_value("root", "."), mustWork = TRUE)
output_dir = arg_value("output-dir", file.path(root, "analysis/pisa/results/ses_reanalysis/tuned_learners"))
if (quick && is.null(arg_value("output-dir", NULL))) output_dir = paste0(output_dir, "_quick")
checkpoint_dir = arg_value("checkpoint-dir", file.path(tempdir(), "pisa_tuned_learners"))
dir.create(checkpoint_dir, recursive = TRUE, showWarnings = FALSE)
checkpoint_dir = normalizePath(checkpoint_dir, mustWork = TRUE)
if (startsWith(checkpoint_dir, paste0(root, "/"))) {
  stop("--checkpoint-dir must lie outside the repository; checkpoints are working files.", call. = FALSE)
}

settings = list(
  exploratory_seed = 20260714L,
  n_per_country = if (quick) 100L else 1500L,
  folds = if (quick) 3L else 5L,
  pvs = if (quick) paste0("PV", 1:2, "READ") else paste0("PV", 1:10, "READ"),
  xgb_max_rounds = if (quick) 20L else .Machine$integer.max,
  forest_trees = if (quick) 50L else 300L,
  pfi_repetitions = if (quick) 2L else 10L,
  ale_intervals = 20L,
  tolerance = 5
)
seed = settings$exploratory_seed
stage = "exploratory"
run_label = if (quick) "quick" else "full"

# ---- Data: the exploratory sample of analysis/pisa/ses_reanalysis.R ----

id_columns = c("CNT", "CNTSCHID", "CNTSTUID")
all_pv = paste0("PV", 1:10, "READ")
categorical = c("ST004D01T", "ST001D01T", "IMMIG", "LANGN", "ISCEDD", "ISCEDL", "ISCEDO")
source_data = fread(file.path(root, "data/PISA/pisa2018_reading_compactv2.csv"), na.strings = c("", "NA", "NaN"))
stopifnot(uniqueN(source_data$CNT) == 32L, !anyNA(source_data[, ..all_pv]))
source_data[LANGN == 999, LANGN := NA_integer_]
manifest = fread(file.path(root, "data/PISA/pisa2018_reading_compactv2_manifest.csv"))

set.seed(settings$exploratory_seed)
dt = source_data[source_data[, .I[sample.int(.N, settings$n_per_country, replace = FALSE)], by = CNT]$V1]
rm(source_data)
setorder(dt, CNT, CNTSTUID)
predictors = setdiff(names(dt), c(id_columns, all_pv))
stopifnot(length(predictors) == 41L)
for (column in intersect(categorical, predictors)) set(dt, j = column, value = factor(dt[[column]]))
dt[, audit_country := factor(CNT)]
dt[, audit_school := paste(CNT, CNTSCHID, sep = "::")]
school_level = intersect(predictors, manifest[level == "School", variable_out])
stopifnot(identical(sort(school_level), sort(grep("^SCH_", predictors, value = TRUE))))

# ---- Predictor blocks and designs (as in analysis/pisa/ses_reanalysis.R) ----

ses_family = c("ESCS", "HISEI", "PARED", "HOMEPOS", "WEALTH", "HEDRES", "CULTPOSS", "ICTRES")
homepos_family = c("HOMEPOS", "WEALTH", "HEDRES", "CULTPOSS", "ICTRES")
partial_block = c("ESCS", "HISEI", "HOMEPOS")
components = c("HISEI", "PARED", "WEALTH", "HEDRES", "CULTPOSS", "ICTRES")
stopifnot(all(ses_family %in% predictors))
designs = list(
  full = predictors,
  composite_only = setdiff(predictors, setdiff(ses_family, "ESCS")),
  components_only = setdiff(predictors, c("ESCS", "HOMEPOS"))
)
# --plan-designs=full plans the run without the two refit designs (their columns are then empty).
plan_designs = arg_list("plan-designs")
if (!is.null(plan_designs)) {
  stopifnot("full" %in% plan_designs, all(plan_designs %in% names(designs)))
  designs = designs[names(designs) %in% plan_designs]
}
# Individual groups first and in the order of the primary analysis, so that their permutation seeds, which depend on
# the group index, are the same as there; the added blocks come last.
full_groups = c(setNames(lapply(predictors, identity), predictors),
  list(socioeconomic_joint_block = partial_block, ses_family = ses_family, homepos_family = homepos_family))
design_groups = list(
  composite_only = list(ESCS = "ESCS", METASPAM = "METASPAM"),
  components_only = list(ses_components = components, METASPAM = "METASPAM")
)
blocks = c("socioeconomic_joint_block", "ses_family", "homepos_family")

# ---- Configurations chosen by nested tuning in each outer training fold (PV1) ----

tuning_file = arg_value("tuning-file",
  file.path(root, "analysis/pisa/results/ses_reanalysis/tuning_check/tuning_check_folds.csv"))
tuning_folds = fread(tuning_file)
parse_chosen = function(text) {
  parts = strsplit(strsplit(text, "; ", fixed = TRUE)[[1L]], "=", fixed = TRUE)
  setNames(as.numeric(vapply(parts, `[[`, "", 2L)), vapply(parts, `[[`, "", 1L))
}
chosen_configuration = function(learner_name, fold_index) {
  row = tuning_folds[learner == learner_name & version == "tuned" & fold == fold_index]
  stopifnot(nrow(row) == 1L)
  parse_chosen(row$chosen)
}
configurations = list(
  xgboost = lapply(seq_len(settings$folds), function(fold) chosen_configuration("xgboost", fold)),
  random_forest = lapply(seq_len(settings$folds), function(fold) chosen_configuration("random_forest", fold))
)
stopifnot(all(vapply(configurations$xgboost, function(x) setequal(names(x), c("colsample_bytree", "eta", "max_depth",
  "min_child_weight", "nrounds", "subsample")), logical(1L))),
  all(vapply(configurations$random_forest, function(x) setequal(names(x), c("size", "mtry", "fraction")), logical(1L))))

# ---- Learners ----

pipeline_learner = function(base_learner, id, scale_numeric = FALSE) {
  numeric_selector = selector_type(c("integer", "numeric"))
  factor_selector = selector_type(c("factor", "ordered", "character"))
  operators = list(
    po("imputemedian", id = paste0(id, "_impute_numeric"), affect_columns = numeric_selector),
    po("imputemode", id = paste0(id, "_impute_factor"), affect_columns = factor_selector),
    po("encode", id = paste0(id, "_encode"), method = "one-hot", affect_columns = factor_selector),
    po("removeconstants", id = paste0(id, "_removeconstants"))
  )
  if (scale_numeric) operators[[length(operators) + 1L]] =
    po("scale", id = paste0(id, "_scale"), affect_columns = numeric_selector)
  operators[[length(operators) + 1L]] = po("learner", id = paste0(id, "_learner"), learner = base_learner)
  learner = as_learner(Reduce(function(left, right) mlr3pipelines::`%>>%`(left, right), operators))
  learner$id = id
  learner
}
xgboost_parameters = function(fold) {
  configuration = configurations$xgboost[[fold]]
  list(nrounds = min(as.integer(configuration[["nrounds"]]), settings$xgb_max_rounds), eta = configuration[["eta"]],
    max_depth = as.integer(configuration[["max_depth"]]), min_child_weight = configuration[["min_child_weight"]],
    subsample = configuration[["subsample"]], colsample_bytree = configuration[["colsample_bytree"]])
}
forest_parameters = function(fold) {
  configuration = configurations$random_forest[[fold]]
  list(num.trees = settings$forest_trees, mtry = as.integer(configuration[["mtry"]]),
    min.node.size = as.integer(configuration[["size"]]), sample.fraction = configuration[["fraction"]])
}
make_learner = function(learner_id, fold) {
  switch(learner_id,
    xgboost_tuned = pipeline_learner(do.call(lrn, c(list("regr.xgboost"), xgboost_parameters(fold),
      list(base_score = 500, nthread = threads), if (!is.null(xgboost_tree_method))
        list(booster = "gbtree", tree_method = xgboost_tree_method))), "pisa_xgboost_tuned"),
    random_forest_tuned = pipeline_learner(do.call(lrn, c(list("regr.ranger"), forest_parameters(fold),
      list(num.threads = threads, seed = settings$exploratory_seed))), "pisa_ranger_tuned"),
    ridge_fixed = pipeline_learner(lrn("regr.glmnet", alpha = 0, lambda = 0.10), "pisa_ridge", scale_numeric = TRUE),
    ridge_cv = pipeline_learner(lrn("regr.cv_glmnet", alpha = 0, nfolds = 5L, s = "lambda.1se"),
      "pisa_ridge_cv", scale_numeric = TRUE),
    featureless = { learner = lrn("regr.featureless"); learner$id = "pisa_featureless"; learner }
  )
}
learner_ids = c("xgboost_tuned", "random_forest_tuned", "ridge_fixed", "ridge_cv", "featureless")
# Seeds of the exploratory stage: the tuned learners use those of XGBoost and random forest with fixed settings.
resample_seed = function(learner_id) seed + switch(learner_id, xgboost_tuned = 0L, ridge_fixed = 200000L,
  random_forest_tuned = 300000L, featureless = 500000L, ridge_cv = 600000L)
pfi_seed = function(learner_id, pv_index) seed + switch(learner_id,
  xgboost_tuned = 1000000L, random_forest_tuned = 2400000L, ridge_fixed = 2500000L, ridge_cv = 2600000L) +
  pv_index * 10000L

make_task = function(pv, features) {
  backend = dt[, c(features, "audit_country", "audit_school"), with = FALSE]
  backend[, reading := dt[[pv]]]
  task = TaskRegr$new(paste0("pisa_", pv), backend = backend, target = "reading")
  task$set_col_roles("audit_country", remove_from = "feature")
  task$set_col_roles("audit_school", remove_from = "feature")
  stopifnot(setequal(task$feature_names, features))
  task
}
reference_task = make_task(settings$pvs[[1L]], predictors)
grouped = csdg_grouped_resampling(reference_task, group = dt$audit_school, folds = settings$folds, repeats = 1L,
  strata = dt$audit_country, seed = seed)
train_sets = lapply(seq_len(grouped$resampling$iters), grouped$resampling$train_set)
test_sets = lapply(seq_len(grouped$resampling$iters), grouped$resampling$test_set)

# ---- Helpers (as in analysis/pisa/ses_reanalysis.R) ----

glmnet_coefficients = function(model, learner_id) {
  fitted = model$graph_model$pipeops[[paste0(if (learner_id == "ridge_cv") "pisa_ridge_cv" else "pisa_ridge",
    "_learner")]]$learner_model$model
  if (inherits(fitted, "cv.glmnet")) {
    coefficients = stats::coef(fitted, s = "lambda.1se")
    lambda = fitted$lambda.1se
  } else {
    coefficients = stats::coef(fitted)
    lambda = fitted$lambda[[1L]]
  }
  data.table(term = rownames(coefficients), coefficient = as.numeric(coefficients[, 1L]), lambda = lambda)
}
# First-order ALE of one numeric predictor on held-out data (quantile intervals; observations with a missing value of
# the predictor are left out; curve centered at its mean over these observations).
ale_curve = function(model, data, feature, intervals) {
  values = data[[feature]]
  keep = !is.na(values)
  data = data[keep]
  values = values[keep]
  breaks = unique(stats::quantile(values, probs = seq(0, 1, length.out = intervals + 1L), names = FALSE, type = 1))
  interval = pmax(1L, findInterval(values, breaks, rightmost.closed = TRUE, left.open = TRUE))
  lower = copy(data); set(lower, j = feature, value = breaks[interval])
  upper = copy(data); set(upper, j = feature, value = breaks[interval + 1L])
  difference = model$predict_newdata(upper)$response - model$predict_newdata(lower)$response
  local = data.table(interval, difference)[, .(effect = mean(difference), n = .N), keyby = interval]
  local = local[data.table(interval = seq_len(length(breaks) - 1L)), on = "interval"]
  local[is.na(effect), `:=`(effect = 0, n = 0L)]
  accumulated = c(0, cumsum(local$effect))
  centered = accumulated - sum(((accumulated[-1L] + accumulated[-length(accumulated)]) / 2) * local$n) / sum(local$n)
  quantile_value = function(probability) stats::approx(breaks, centered, xout = stats::quantile(values, probability,
    names = FALSE, type = 7), rule = 2)$y
  list(curve = data.table(grid = breaks, ale = centered),
    q10_to_q90 = quantile_value(0.90) - quantile_value(0.10),
    nondecreasing_share = mean(diff(centered) >= 0))
}

# ---- One job: one learner, plausible value, design, and fold ----
# csdg_resample() seeds fold i with seed + i - 1 and csdg_fold_pfi() permutation b of group g in fold i with
# seed + i * 100000 + g * 1000 + b; a single-fold call with the seeds shifted by fold - 1 reproduces both exactly.

run_job = function(learner_id, pv, design_id, fold_index) {
  pv_index = match(pv, all_pv)
  task = make_task(pv, designs[[design_id]])
  resampling = rsmp("custom")
  resampling$instantiate(task, train_sets = train_sets[fold_index], test_sets = test_sets[fold_index])
  result = csdg_resample(task, make_learner(learner_id, fold_index), resampling, measures = msrs("regr.rmse"),
    store_models = TRUE, seed = resample_seed(learner_id) + fold_index - 1L)
  predictions = as.data.table(result$predictions)
  truth_column = intersect(c("truth", "target"), names(predictions))[[1L]]
  stopifnot(setequal(predictions$row_id, test_sets[[fold_index]]))
  key = data.table(stage = stage, learner = learner_id, outcome_id = pv, design = design_id)
  out = list(fold_rmse = cbind(key, fold = fold_index,
    rmse = sqrt(mean((predictions[[truth_column]] - predictions$response)^2)), n = nrow(predictions)))
  if (learner_id == "featureless") return(out)
  groups = if (design_id == "full") full_groups else design_groups[[design_id]]
  pfi = csdg_fold_pfi(result, task = task, feature_groups = groups, loss = "rmse",
    repetitions = settings$pfi_repetitions, strata = dt$audit_country, cluster = dt$audit_school,
    cluster_level_groups = intersect(school_level, names(groups)), batch_size = 8L,
    seed = pfi_seed(learner_id, pv_index) + (if (design_id == "full") 0L else 50000L) + (fold_index - 1L) * 100000L)
  per_fold = copy(pfi$per_iteration)
  per_fold[, `:=`(iteration = fold_index, repetition = 1L, fold = fold_index)]
  stopifnot(all(per_fold$fold == fold_index), all(per_fold$n_assessment == length(test_sets[[fold_index]])))
  out$pfi_fold = cbind(key[rep(1L, nrow(per_fold))], per_fold)
  if (design_id == "full") {
    model = result$models[[1L]]
    if (grepl("^ridge", learner_id)) {
      out$coefficients = cbind(key, fold = fold_index, glmnet_coefficients(model, learner_id))
    }
    newdata = task$data(rows = test_sets[[fold_index]], cols = task$feature_names)
    out$ale = rbindlist(lapply(c("METASPAM", "ESCS"), function(feature) {
      ale = ale_curve(model, newdata, feature, settings$ale_intervals)
      cbind(key, fold = fold_index, feature = feature, ale$curve, q10_to_q90 = ale$q10_to_q90,
        nondecreasing_share = ale$nondecreasing_share)
    }))
  }
  out
}

unchanged = c("ridge_fixed", "ridge_cv", "featureless")
exploratory_dir = file.path(root, "analysis/pisa/results/ses_reanalysis/exploratory")
if (reuse_exploratory && !dir.exists(exploratory_dir)) stop("--reuse-exploratory needs ", exploratory_dir, call. = FALSE)
jobs = rbindlist(list(
  CJ(learner = setdiff(learner_ids, "featureless"), outcome_id = settings$pvs, design = names(designs),
    fold = seq_len(settings$folds), sorted = FALSE),
  CJ(learner = "featureless", outcome_id = settings$pvs, design = "full", fold = seq_len(settings$folds),
    sorted = FALSE)
))
if (reuse_exploratory) jobs = jobs[!learner %in% unchanged]
jobs[, checkpoint := file.path(checkpoint_dir, sprintf("%s__%s__%s__%s__fold%d.rds", run_label, learner, outcome_id,
  design, fold))]
selected = copy(jobs)
for (name in c("learners", "pvs", "designs", "folds")) {
  values = arg_list(name)
  column = c(learners = "learner", pvs = "outcome_id", designs = "design", folds = "fold")[[name]]
  if (!is.null(values)) selected = selected[as.character(get(column)) %in% values]
}
restricted = nrow(selected) < nrow(jobs)
# Longest jobs first: full-design PFI of the tuned learners, then their refits.
selected[, cost := fifelse(learner == "random_forest_tuned", 4, fifelse(learner == "xgboost_tuned", 3,
  fifelse(learner == "featureless", 0.1, 1))) * fifelse(design == "full", 3, 1)]
setorder(selected, -cost, outcome_id, fold)
pending = selected[!file.exists(checkpoint)]
progress_log = file.path(checkpoint_dir, paste0(run_label, "_progress.log"))
message(sprintf("PISA tuned learners (%s): %d students, %d jobs selected, %d pending, %d workers x %d threads",
  run_label, nrow(dt), nrow(selected), nrow(pending), workers, threads))
started = Sys.time()
invisible(gc())
status = parallel::mclapply(seq_len(nrow(pending)), function(index) {
  job = pending[index]
  job_started = Sys.time()
  value = tryCatch(run_job(job$learner, job$outcome_id, job$design, job$fold), error = function(error) error)
  label = sprintf("%s %s %s fold %d", job$learner, job$outcome_id, job$design, job$fold)
  if (inherits(value, "error")) {
    cat(sprintf("%s FAILED %s: %s\n", format(Sys.time()), label, conditionMessage(value)), file = progress_log,
      append = TRUE)
    return(FALSE)
  }
  value$seconds = as.numeric(difftime(Sys.time(), job_started, units = "secs"))
  saveRDS(value, paste0(job$checkpoint, ".partial"))
  file.rename(paste0(job$checkpoint, ".partial"), job$checkpoint)
  cat(sprintf("%s done %s (%.0f s)\n", format(Sys.time()), label, value$seconds), file = progress_log, append = TRUE)
  TRUE
}, mc.cores = workers, mc.preschedule = FALSE)
message(sprintf("Jobs finished in %.1f minutes", as.numeric(difftime(Sys.time(), started, units = "mins"))))
missing = jobs[!file.exists(checkpoint)]
if (restricted) {
  message(sprintf("Restricted run: %d of %d jobs of the complete run have checkpoints; no tables written.",
    nrow(jobs) - nrow(missing), nrow(jobs)))
  quit(save = "no", status = 0L)
}
if (nrow(missing)) stop(nrow(missing), " jobs failed or are missing; see ", progress_log, call. = FALSE)

# ---- Aggregate tables in the formats of the exploratory stage ----

dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
checkpoints = lapply(jobs$checkpoint, readRDS)
# With --reuse-exploratory, the rows of the unchanged learners come from the stored exploratory tables.
reused = list()
if (reuse_exploratory) {
  if (quick) message("--reuse-exploratory with --quick: stored rows of the full sample, code-path test only")
  reuse_rows = function(name) {
    table = fread(file.path(exploratory_dir, paste0(name, ".csv")))
    table[learner %in% unchanged & design %in% names(designs) & outcome_id %in% settings$pvs &
      fold %in% seq_len(settings$folds)]
  }
  reused = sapply(c("fold_rmse", "pfi_fold", "coefficients", "ale"), reuse_rows, simplify = FALSE)
  expected_rmse = length(settings$pvs) * settings$folds * (2L * length(designs) + 1L)
  expected_pfi = 2L * length(settings$pvs) * settings$folds * (length(full_groups) + 2L * (length(designs) - 1L))
  if (nrow(reused$fold_rmse) != expected_rmse || nrow(reused$pfi_fold) != expected_pfi) {
    stop(sprintf("Stored exploratory rows incomplete: %d of %d fold RMSE rows, %d of %d fold PFI rows.",
      nrow(reused$fold_rmse), expected_rmse, nrow(reused$pfi_fold), expected_pfi), call. = FALSE)
  }
}
collect = function(name) rbindlist(c(lapply(checkpoints, `[[`, name), list(reused[[name]])), use.names = TRUE,
  fill = TRUE)
learner_order = function(table) {
  table[, `:=`(learner_position = match(learner, learner_ids), pv_position = match(outcome_id, all_pv),
    design_position = match(design, names(designs)))]
  table
}
fold_rmse = learner_order(collect("fold_rmse"))
setorder(fold_rmse, learner_position, pv_position, design_position, fold)
pooled_rmse = fold_rmse[, .(pooled_rmse = sqrt(sum(rmse^2 * n) / sum(n))),
  by = .(stage, learner, outcome_id, design, learner_position, pv_position, design_position)]
group_position = function(table) {
  table[, group_position := ifelse(design == "full", match(feature_group, names(full_groups)),
    match(feature_group, c("ESCS", "ses_components", "METASPAM")))]
  table
}
pfi_fold = group_position(learner_order(collect("pfi_fold")))
setorder(pfi_fold, learner_position, pv_position, design_position, fold, group_position)
# Summary over folds, computed as in csdg_fold_pfi().
pfi_summary = pfi_fold[, .(n_iterations = sum(is.finite(importance)), mean_importance = mean(importance),
  sd_importance = stats::sd(importance), median_importance = stats::median(importance),
  q10_importance = stats::quantile(importance, 0.1, names = FALSE),
  q90_importance = stats::quantile(importance, 0.9, names = FALSE), positive_fraction = mean(importance > 0),
  mean_monte_carlo_se = mean(monte_carlo_se[is.finite(monte_carlo_se)]),
  maximum_monte_carlo_se = max(monte_carlo_se[is.finite(monte_carlo_se)])),
  by = .(stage, learner, outcome_id, design, feature_group, features, loss, learner_position, pv_position,
    design_position)]
pfi_summary[, rank := frank(-mean_importance, ties.method = "average"), by = .(learner, outcome_id, design)]
setorder(pfi_summary, learner_position, pv_position, design_position, rank, feature_group)
pfi_summary[, uncertainty_label := "descriptive variation across held-out folds; not a confidence interval"]
coefficients = learner_order(collect("coefficients"))
setorder(coefficients, learner_position, pv_position, fold)
ale = learner_order(collect("ale"))
ale[, feature_position := match(feature, c("METASPAM", "ESCS"))]
setorder(ale, learner_position, pv_position, fold, feature_position, grid)
helper_columns = c("learner_position", "pv_position", "design_position", "group_position", "feature_position")
drop_helpers = function(table) table[, setdiff(names(table), helper_columns), with = FALSE]
tables = list(fold_rmse = fold_rmse, pooled_rmse = pooled_rmse, pfi_fold = pfi_fold, pfi_summary = pfi_summary,
  coefficients = coefficients, ale = ale)
tables = lapply(tables, drop_helpers)
fwrite(data.table(stage = stage, n_students = nrow(dt), n_countries = uniqueN(dt$CNT),
  n_schools = uniqueN(dt$audit_school), n_schools_shared_with_exploratory = NA_integer_, seed = seed),
  file.path(output_dir, "sample_description.csv"))
for (name in names(tables)) fwrite(tables[[name]], file.path(output_dir, paste0(name, ".csv")))
fwrite(rbind(
  rbindlist(lapply(seq_len(settings$folds), function(fold) cbind(data.table(learner = "xgboost_tuned", fold = fold),
    as.data.table(xgboost_parameters(fold)))), fill = TRUE),
  rbindlist(lapply(seq_len(settings$folds), function(fold) cbind(data.table(learner = "random_forest_tuned",
    fold = fold), as.data.table(forest_parameters(fold)))), fill = TRUE), fill = TRUE),
  file.path(output_dir, "configurations.csv"))

# ---- Checks: agreement with the tuning check (PV1) and with the exploratory stage ----

checks = list()
if (!quick) {
  reference = tuning_folds[version == "tuned", .(learner = paste0(learner, "_tuned"), fold, reference = rmse)]
  observed = tables$fold_rmse[design == "full" & outcome_id == "PV1READ" & learner %in% reference$learner,
    .(learner, fold, value = rmse)]
  checks$tuning = merge(reference, observed, by = c("learner", "fold"))[, .(check = "PV1 fold RMSE vs tuning check",
    learner, outcome_id = "PV1READ", design = "full", fold, quantity = "rmse", reference, value,
    difference = value - reference)]
  if (reuse_exploratory) {
    checks$exploratory = data.table(check = "unchanged learners taken from the exploratory stage", learner = unchanged,
      quantity = "fold rmse, fold pfi, coefficients, ale",
      n_compared = vapply(unchanged, function(id) nrow(tables$fold_rmse[learner == id]), integer(1L)))
  } else if (dir.exists(exploratory_dir)) {
    keys = c("learner", "outcome_id", "design", "fold")
    old_rmse = fread(file.path(exploratory_dir, "fold_rmse.csv"))[learner %in% unchanged &
      design %in% names(designs), c(keys, "rmse"), with = FALSE]
    rmse_check = merge(old_rmse, tables$fold_rmse[learner %in% unchanged, c(keys, "rmse"), with = FALSE], by = keys,
      suffixes = c("_reference", "_value"))
    old_pfi = fread(file.path(exploratory_dir, "pfi_fold.csv"))[learner %in% unchanged & design %in% names(designs),
      c(keys, "feature_group", "importance"), with = FALSE]
    pfi_check = merge(old_pfi, tables$pfi_fold[learner %in% unchanged, c(keys, "feature_group", "importance"),
      with = FALSE], by = c(keys, "feature_group"), suffixes = c("_reference", "_value"))
    checks$exploratory = rbind(
      rmse_check[, .(check = "unchanged learners vs exploratory stage", quantity = "fold rmse", n_compared = .N,
        n_expected = nrow(tables$fold_rmse[learner == .BY$learner]),
        max_abs_difference = max(abs(rmse_value - rmse_reference))), by = learner],
      pfi_check[, .(check = "unchanged learners vs exploratory stage", quantity = "fold pfi", n_compared = .N,
        n_expected = nrow(tables$pfi_fold[learner == .BY$learner]),
        max_abs_difference = max(abs(importance_value - importance_reference))), by = learner])
  }
}
if (length(checks)) fwrite(rbindlist(checks, fill = TRUE), file.path(output_dir, "checks.csv"))

# ---- Claim-level summaries ----

explained = "xgboost_tuned"
comparison = c("random_forest_tuned", "ridge_fixed", "ridge_cv")
pv_count = length(settings$pvs)
K = settings$folds
# Corrected resampled t interval of fold-level values (Nadeau & Bengio, 2003), standard error multiplied by `factor`.
corrected_interval = function(values, factor = 2) {
  half = stats::qt(0.975, K - 1L) * factor * sqrt((1 / K + 1 / (K - 1)) * stats::var(values))
  c(estimate = mean(values), lower = mean(values) - half, upper = mean(values) + half)
}
# Graded factor of the interval rule (analysis/shared/interval_rule.R): 3 for a comparison of predictors or groups
# whose sides predict each other with a pairwise R^2 of at least .16 in the analysis data (for groups, the largest R^2
# between members, 1 if a predictor is on both sides), otherwise 2; comparisons of learners keep 2.
# --interval-factor=uniform gives every comparison the factor 2 (as in the results with 30 evaluations).
source(file.path(root, "analysis/shared/interval_rule.R"))
interval_rule = .interval_rule()
pair_r2_data = .pair_r2_from_data(as.data.frame(dt[, ..predictors]),
  groups = list(socioeconomic_joint_block = partial_block, ses_family = ses_family, homepos_family = homepos_family))
pooled = tables$pooled_rmse[design == "full"]
learner_rmse = pooled[, .(mean_rmse = mean(pooled_rmse), min_rmse = min(pooled_rmse), max_rmse = max(pooled_rmse)),
  by = learner]
learner_rmse = merge(learner_rmse, tables$fold_rmse[design == "full", .(mean_fold_rmse = mean(rmse)), by = learner],
  by = "learner", sort = FALSE)
reference_rmse = learner_rmse[learner == explained, mean_rmse]
baseline_rmse = learner_rmse[learner == "featureless", mean_rmse]
learner_rmse[, difference_to_xgboost_tuned := mean_rmse - reference_rmse]
learner_rmse[, similarly_accurate := learner != "featureless" & difference_to_xgboost_tuned <= settings$tolerance]
learner_rmse[, retained_share := (baseline_rmse - mean_rmse) / (baseline_rmse - reference_rmse)]
admitted = learner_rmse[similarly_accurate == TRUE, learner]
improvement = function(learner_id) baseline_rmse - learner_rmse[learner == learner_id, mean_rmse]

individual = tables$pfi_summary[design == "full" & !feature_group %in% blocks]
individual[, rank_pv := frank(-mean_importance, ties.method = "min"), by = .(learner, outcome_id)]
fold_individual = tables$pfi_fold[design == "full" & !feature_group %in% blocks]
monte_carlo = fold_individual[, .(monte_carlo_se = sqrt(sum(monte_carlo_se^2)) / .N), by = .(learner, feature_group)]
averaged = individual[, .(mean_pfi = mean(mean_importance), min_pfi = min(mean_importance),
  max_pfi = max(mean_importance), n_pv_top5 = sum(rank_pv <= 5L)), by = .(learner, feature_group)]
averaged = merge(averaged, monte_carlo, by = c("learner", "feature_group"))
averaged[, rank := frank(-mean_pfi, ties.method = "first"), by = learner]
averaged[, share_of_improvement := mean_pfi / improvement(learner), by = learner]
averaged[, share_of_xgboost_tuned_improvement := mean_pfi / improvement(explained)]
setorder(averaged, learner, rank)
top_predictors = averaged[rank <= 8L]
top_predictors[, learner_position := match(learner, learner_ids)]
setorder(top_predictors, learner_position, rank)
top_predictors[, learner_position := NULL]
top5_set = function(learner_id) sort(averaged[learner == learner_id & rank <= 5L, feature_group])
top5_by_pv = individual[rank_pv <= 5L][order(rank_pv), .(top5 = paste(feature_group, collapse = "|"),
  top5_set = paste(sort(feature_group), collapse = "|")), by = .(learner, outcome_id)]
top5_by_pv[, equals_averaged_top5 := top5_set == paste(top5_set(learner), collapse = "|"), by = learner]

wide_pfi = function(design_id, group) {
  tables$pfi_summary[design == design_id & feature_group == group, .(learner, outcome_id, value = mean_importance)]
}
pooled_wide = dcast(tables$pooled_rmse[learner != "featureless"], learner + outcome_id ~ design,
  value.var = "pooled_rmse")
for (design_id in c("composite_only", "components_only")) {
  if (!design_id %in% names(pooled_wide)) set(pooled_wide, j = design_id, value = NA_real_)
}
per_pv = Reduce(function(x, y) merge(x, y, by = c("learner", "outcome_id"), all = TRUE), list(
  pooled[learner != "featureless", .(learner, outcome_id, pooled_rmse)],
  wide_pfi("full", "socioeconomic_joint_block")[, .(learner, outcome_id, block = value)],
  wide_pfi("full", "ses_family")[, .(learner, outcome_id, ses_family = value)],
  wide_pfi("full", "homepos_family")[, .(learner, outcome_id, homepos_family = value)],
  wide_pfi("composite_only", "ESCS")[, .(learner, outcome_id, escs_composite_only = value)],
  wide_pfi("components_only", "ses_components")[, .(learner, outcome_id, components_jointly = value)],
  pooled_wide[, .(learner, outcome_id, rmse_increase_composite_only = composite_only - full,
    rmse_increase_components_only = components_only - full)],
  top5_by_pv[, .(learner, outcome_id, top5, equals_averaged_top5)]
))
per_pv[, block_to_family := block / ses_family]
per_pv[, `:=`(learner_position = match(learner, learner_ids), pv_position = match(outcome_id, all_pv))]
setorder(per_pv, learner_position, pv_position)
per_pv[, c("learner_position", "pv_position") := NULL]

summary_columns = c("pooled_rmse", "block", "ses_family", "homepos_family", "escs_composite_only",
  "components_jointly", "rmse_increase_composite_only", "rmse_increase_components_only", "block_to_family")
learner_summary = rbindlist(lapply(setdiff(learner_ids, "featureless"), function(learner_id) {
  rows = per_pv[learner == learner_id]
  rbindlist(lapply(summary_columns, function(column) data.table(learner = learner_id, quantity = column,
    mean = mean(rows[[column]]), min = min(rows[[column]]), max = max(rows[[column]]))))
}))
learner_summary[quantity == "block_to_family", mean := vapply(learner, function(learner_id) {
  per_pv[learner == learner_id, mean(block) / mean(ses_family)]
}, numeric(1L))]
learner_summary[quantity == "block_to_family", quantity := "block_to_family (mean: ratio of means)"]

# Initial socioeconomic claim with tuned comparators: block PFI of linear regression at least twice that of the
# tuned XGBoost and of the tuned random forest in every plausible value.
initial_claim = merge(per_pv[learner == "ridge_fixed", .(outcome_id, linear = block)],
  dcast(per_pv[learner %in% c("xgboost_tuned", "random_forest_tuned")], outcome_id ~ learner, value.var = "block"),
  by = "outcome_id")
initial_claim[, `:=`(ratio_to_xgboost_tuned = linear / xgboost_tuned,
  ratio_to_random_forest_tuned = linear / random_forest_tuned)]
initial_claim[, holds := ratio_to_xgboost_tuned >= 2 & ratio_to_random_forest_tuned >= 2]

# Analogs of C2, C3, and C5 for the similarly accurate tuned set.
c2 = rbindlist(lapply(admitted, function(learner_id) {
  rows = averaged[learner == learner_id][order(rank)]
  data.table(learner = learner_id, largest_on_average = rows$feature_group[[1L]],
    lead_on_average = rows$mean_pfi[[1L]] - rows$mean_pfi[[2L]],
    n_pv_metaspam_largest = individual[learner == learner_id & rank_pv == 1L, sum(feature_group == "METASPAM")])
}))
family_admitted = per_pv[learner %in% admitted]
c3_average = family_admitted[, .(value = mean(ses_family)), by = learner][, max(value) / min(value)]
c3_pv = family_admitted[, .(ratio = max(ses_family) / min(ses_family)), by = outcome_id]
ale_table = unique(tables$ale[feature == "METASPAM", .(learner, outcome_id, fold, q10_to_q90)])
c5 = ale_table[, .(difference = mean(q10_to_q90)), by = .(learner, outcome_id)]
ale_curves = tables$ale[feature == "METASPAM"]
fold_decrease = ale_curves[order(grid), .(largest_decrease = max(c(0, -diff(ale)))), by = .(learner, outcome_id, fold)]
# Fold-averaged curves are defined when all folds share the quantile grid (as in the exploratory stage).
averaged_curves = ale_curves[, .(ale = mean(ale), n_folds = .N), by = .(learner, outcome_id, grid)]
averaged_decrease = averaged_curves[order(grid), .(largest_decrease = if (all(n_folds == K))
  max(c(0, -diff(ale))) else NA_real_), by = .(learner, outcome_id)]

# Fold-level differences (averaged over plausible values) with corrected intervals (standard error doubled).
fold_pfi = function(learner_id, group, design_id = "full") {
  tables$pfi_fold[learner == learner_id & feature_group == group & design == design_id,
    .(value = mean(importance), monte_carlo_se = sqrt(sum(monte_carlo_se^2)) / .N), keyby = fold]
}
# `r2`: pairwise R^2 of the two sides (NA for comparisons of learners, which keep the factor 2).
interval_row = function(quantity, values, monte_carlo_se = NA_real_, r2 = NA_real_) {
  factor = .interval_factor(r2, interval_rule)
  bounds = corrected_interval(values, factor)
  data.table(quantity = quantity, estimate = bounds[["estimate"]], lower = bounds[["lower"]],
    upper = bounds[["upper"]], fold_values = paste(sprintf("%.3f", values), collapse = "; "),
    monte_carlo_se = monte_carlo_se, r2 = r2, factor = factor)
}
fold_level_rmse = tables$fold_rmse[design == "full", .(rmse = mean(rmse)), keyby = .(learner, fold)]
intervals = list()
for (learner_id in comparison) {
  difference = fold_level_rmse[learner == learner_id, rmse] - fold_level_rmse[learner == explained, rmse]
  intervals[[length(intervals) + 1L]] = interval_row(sprintf("RMSE %s minus xgboost_tuned", learner_id), difference)
}
ranked = averaged[learner == explained][order(rank)]
fifth = fold_pfi(explained, ranked$feature_group[[5L]])
sixth = fold_pfi(explained, ranked$feature_group[[6L]])
intervals[[length(intervals) + 1L]] = interval_row(sprintf("xgboost_tuned PFI %s (rank 5) minus %s (rank 6)",
  ranked$feature_group[[5L]], ranked$feature_group[[6L]]), fifth$value - sixth$value,
  sqrt(sum(fifth$monte_carlo_se^2) + sum(sixth$monte_carlo_se^2)) / K,
  pair_r2_data(ranked$feature_group[[5L]], ranked$feature_group[[6L]]))
for (learner_id in c(explained, comparison)) {
  block = fold_pfi(learner_id, "socioeconomic_joint_block")
  family = fold_pfi(learner_id, "ses_family")
  intervals[[length(intervals) + 1L]] = interval_row(sprintf("%s PFI block minus complete family", learner_id),
    block$value - family$value, sqrt(sum(block$monte_carlo_se^2) + sum(family$monte_carlo_se^2)) / K,
    pair_r2_data("socioeconomic_joint_block", "ses_family"))
}
linear_block = fold_pfi("ridge_fixed", "socioeconomic_joint_block")
for (learner_id in c(explained, "random_forest_tuned")) {
  block = fold_pfi(learner_id, "socioeconomic_joint_block")
  intervals[[length(intervals) + 1L]] = interval_row(sprintf("linear regression block minus twice %s block",
    learner_id), linear_block$value - 2 * block$value,
    sqrt(sum(linear_block$monte_carlo_se^2) + 4 * sum(block$monte_carlo_se^2)) / K)
}
for (learner_id in admitted) {
  rows = averaged[learner == learner_id][order(rank)]
  first = fold_pfi(learner_id, rows$feature_group[[1L]])
  second = fold_pfi(learner_id, rows$feature_group[[2L]])
  intervals[[length(intervals) + 1L]] = interval_row(sprintf("%s PFI %s (rank 1) minus %s (rank 2)", learner_id,
    rows$feature_group[[1L]], rows$feature_group[[2L]]), first$value - second$value,
    sqrt(sum(first$monte_carlo_se^2) + sum(second$monte_carlo_se^2)) / K,
    pair_r2_data(rows$feature_group[[1L]], rows$feature_group[[2L]]))
}
intervals = rbindlist(intervals)
intervals[, note := sprintf("mean of %d fold values (each averaged over %d plausible values); corrected resampled t interval, standard error multiplied by the factor (rule: %s)",
  K, pv_count, interval_rule$mode)]

# Rubin's total variance across plausible values, as in Table S27 of the exploratory stage (descriptive):
# T = W + (1 + 1/M) B, W the mean over plausible values of the corrected resampled variance across the folds.
rubin = rbindlist(lapply(setdiff(learner_ids, "featureless"), function(learner_id) {
  rbindlist(lapply(c("METASPAM", blocks), function(group) {
    per_value = tables$pfi_fold[design == "full" & learner == learner_id & feature_group == group,
      .(q = mean(importance), u = (1 / .N + 1 / (.N - 1)) * stats::var(importance)), by = outcome_id]
    m = nrow(per_value)
    within = mean(per_value$u)
    between = stats::var(per_value$q)
    total = within + (1 + 1 / m) * between
    df = (m - 1) * (1 + within / ((1 + 1 / m) * between))^2
    half = stats::qt(0.975, df) * sqrt(total)
    data.table(learner = learner_id, feature_group = group, mean = mean(per_value$q), W = within, B = between,
      T = total, df = df, lower = mean(per_value$q) - half, upper = mean(per_value$q) + half)
  }))
}))

# Comparison with the learners with fixed settings of the exploratory stage (same sample, splits, and permutations).
comparison_fixed = NULL
if (!quick && dir.exists(exploratory_dir)) {
  old_pooled = fread(file.path(exploratory_dir, "pooled_rmse.csv"))
  old_pfi = fread(file.path(exploratory_dir, "pfi_summary.csv"))
  describe = function(pooled_table, pfi_table, learner_id) {
    rmse_value = pooled_table[learner == learner_id & design == "full", mean(pooled_rmse)]
    single = pfi_table[learner == learner_id & design == "full" & !feature_group %in% blocks,
      .(value = mean(mean_importance)), by = feature_group][order(-value)]
    group_value = function(design_id, group) pfi_table[learner == learner_id & design == design_id &
      feature_group == group, mean(mean_importance)]
    data.table(mean_rmse = rmse_value, top5 = paste(single$feature_group[1:5], collapse = ","),
      metaspam = single[feature_group == "METASPAM", value], block = group_value("full", "socioeconomic_joint_block"),
      ses_family = group_value("full", "ses_family"), homepos_family = group_value("full", "homepos_family"),
      escs_composite_only = group_value("composite_only", "ESCS"),
      components_jointly = group_value("components_only", "ses_components"))
  }
  pairs = list(c("xgboost", "xgboost_tuned"), c("random_forest", "random_forest_tuned"))
  comparison_fixed = rbindlist(lapply(pairs, function(pair) rbind(
    cbind(version = "fixed settings (exploratory stage)", learner = pair[[1L]],
      describe(old_pooled, old_pfi, pair[[1L]])),
    cbind(version = "tuned", learner = pair[[2L]], describe(tables$pooled_rmse, tables$pfi_summary, pair[[2L]])))))
  comparison_fixed[, block_to_family := block / ses_family]
}
shared_with_explained = vapply(setdiff(learner_ids, "featureless"), function(learner_id) {
  length(intersect(top5_set(learner_id), top5_set(explained)))
}, integer(1L))

format_number = function(x, digits = 2L) formatC(x, format = "f", digits = digits)
xgb_top5 = averaged[learner == explained & rank <= 5L][order(rank)]
claim_rows = list(
  list("Tuned XGBoost: top five (averaged over plausible values)", explained,
    paste(sprintf("%s %s", xgb_top5$feature_group, format_number(xgb_top5$mean_pfi)), collapse = "; ")),
  list("Tuned XGBoost: recurrence of this top five (same set, selected anew in each plausible value)", explained,
    sprintf("%d of %d plausible values", top5_by_pv[learner == explained, sum(equals_averaged_top5)], pv_count)),
  list("Tuned XGBoost: plausible values in which each of the five is in the top five", explained,
    paste(sprintf("%s %d", xgb_top5$feature_group, xgb_top5$n_pv_top5), collapse = "; ")),
  list("Tuned XGBoost: share of its improvement over the model without predictors", explained,
    sprintf("%s (improvement %s points)", paste(sprintf("%s %.1f%%", xgb_top5$feature_group,
      100 * xgb_top5$share_of_improvement), collapse = "; "), format_number(improvement(explained), 1L))),
  list("Mean held-out RMSE (pooled over folds, averaged over plausible values)", "all",
    paste(sprintf("%s %s", learner_rmse$learner, format_number(learner_rmse$mean_rmse)), collapse = "; ")),
  list(sprintf("Similarly accurate set (at most %g points above the tuned XGBoost)", settings$tolerance), "all",
    paste(sprintf("%s %s%s", learner_rmse[learner != "featureless"]$learner,
      ifelse(learner_rmse[learner != "featureless"]$similarly_accurate, "admitted", "not admitted"),
      sprintf(" (%+.2f)", learner_rmse[learner != "featureless"]$difference_to_xgboost_tuned)), collapse = "; ")),
  list("Second exploratory claim, analog: do the similarly accurate learners share the top five?",
    paste(admitted, collapse = ","),
    if (length(admitted) < 2L) "fewer than two similarly accurate learners" else {
      sets = lapply(admitted, top5_set)
      sprintf("%s; %s", if (all(vapply(sets, identical, logical(1L), sets[[1L]]))) "yes" else "no",
        paste(sprintf("%s: %s", admitted, vapply(sets, paste, "", collapse = ",")), collapse = "; "))
    }),
  list("Top five of every learner (averaged over plausible values; number shared with the tuned XGBoost; margin of place 5 over place 6)",
    "all", paste(vapply(setdiff(learner_ids, "featureless"), function(learner_id) {
      rows = averaged[learner == learner_id][order(rank)]
      sprintf("%s: %s (shared %d; margin %s; same set in %d of %d plausible values)", learner_id,
        paste(rows$feature_group[1:5], collapse = ","), shared_with_explained[[learner_id]],
        format_number(rows$mean_pfi[[5L]] - rows$mean_pfi[[6L]], 3L),
        top5_by_pv[learner == learner_id, sum(equals_averaged_top5)], pv_count)
    }, ""), collapse = "; ")),
  list("Block versus complete family: ratio of the averaged grouped PFI (range of per-PV ratios)", "all",
    paste(vapply(setdiff(learner_ids, "featureless"), function(learner_id) {
      rows = per_pv[learner == learner_id]
      sprintf("%s %s (%s-%s)", learner_id, format_number(mean(rows$block) / mean(rows$ses_family)),
        format_number(min(rows$block_to_family)), format_number(max(rows$block_to_family)))
    }, ""), collapse = "; ")),
  list("Initial socioeconomic claim with tuned comparators: linear-regression block >= 2 x tuned XGBoost and tuned random forest",
    "ridge_fixed", sprintf("holds in %d of %d plausible values; ratio to tuned XGBoost %s-%s, to tuned random forest %s-%s",
      sum(initial_claim$holds), pv_count, format_number(min(initial_claim$ratio_to_xgboost_tuned)),
      format_number(max(initial_claim$ratio_to_xgboost_tuned)),
      format_number(min(initial_claim$ratio_to_random_forest_tuned)),
      format_number(max(initial_claim$ratio_to_random_forest_tuned)))),
  list("C2 analog: largest predictor of every similarly accurate learner", paste(admitted, collapse = ","),
    paste(sprintf("%s: %s on average (lead %s), METASPAM largest in %d of %d", c2$learner, c2$largest_on_average,
      format_number(c2$lead_on_average), c2$n_pv_metaspam_largest, pv_count), collapse = "; ")),
  list("C3 analog: complete family, largest over smallest across the similarly accurate learners",
    paste(admitted, collapse = ","), if (length(admitted) < 2L) "fewer than two similarly accurate learners" else
      sprintf("%s on average; at most 2 in %d of %d plausible values (%s-%s)", format_number(c3_average),
        sum(c3_pv$ratio <= 2), pv_count, format_number(min(c3_pv$ratio)), format_number(max(c3_pv$ratio)))),
  list("C5 analog: ALE of METASPAM, 90th minus 10th percentile, fold average", "all",
    paste(vapply(setdiff(learner_ids, "featureless"), function(learner_id) sprintf("%s minimum %s, maximum %s; largest decrease between adjacent quantiles %s (fold average), %s (single folds)",
      learner_id, format_number(min(c5[learner == learner_id, difference]), 1L),
      format_number(max(c5[learner == learner_id, difference]), 1L),
      format_number(max(averaged_decrease[learner == learner_id, largest_decrease]), 3L),
      format_number(max(fold_decrease[learner == learner_id, largest_decrease]), 3L)), ""), collapse = "; "))
)
claim_summary = rbindlist(lapply(claim_rows, function(row) data.table(item = row[[1L]], learners = row[[2L]],
  result = row[[3L]])))

# Plotted values in the format of pisa_ses_figure_source.csv of the exploratory stage (means over plausible values;
# low and high are the minimum and maximum across plausible values): (a) predictors in the top five of any learner,
# (b) the socioeconomic groups and refit designs.
variable_labels = c(METASPAM = "Assessing credibility", METASUM = "Summarizing strategies",
  SCREADCOMP = "Perceived reading competence", SCREADDIFF = "Perceived reading difficulty",
  JOYREAD = "Enjoyment of reading", UNDREM = "Understanding and remembering",
  ESCS = "Index of economic, social, and cultural status", HOMEPOS = "Home possessions", WEALTH = "Family wealth",
  ST001D01T = "Grade", LANGN = "Language at home", HISEI = "Parental occupation", PARED = "Parental education",
  HEDRES = "Home educational resources", CULTPOSS = "Cultural possessions", ICTRES = "ICT resources")
shown = unique(averaged[learner != "featureless" & rank <= 5L, feature_group])
shown = averaged[learner == explained & feature_group %in% shown][order(rank), feature_group]
figure_a = averaged[feature_group %in% shown & learner != "featureless", .(panel = "a", learner, feature_group,
  label = paste0(ifelse(feature_group %in% names(variable_labels), variable_labels[feature_group], feature_group),
    " (", feature_group, ")"), mean = mean_pfi, low = min_pfi, high = max_pfi)]
figure_b_rows = list(
  list("full", "socioeconomic_joint_block", "Block: ESCS, parental occupation, home possessions"),
  list("full", "ses_family", "All eight socioeconomic indices"),
  list("composite_only", "ESCS", "ESCS only (refit)"),
  list("components_only", "ses_components", "Six component indices only (refit)"))
figure_b = rbindlist(lapply(figure_b_rows, function(row) {
  tables$pfi_summary[design == row[[1L]] & feature_group == row[[2L]] & learner != "featureless",
    .(panel = "b", feature_group = row[[2L]], label = row[[3L]], mean = mean(mean_importance),
      low = min(mean_importance), high = max(mean_importance)), by = learner]
}))
figure_source = rbind(figure_a, figure_b[, names(figure_a), with = FALSE])
figure_source[, `:=`(learner_position = match(learner, learner_ids), group_position = ifelse(panel == "a",
  match(feature_group, shown), match(feature_group, vapply(figure_b_rows, `[[`, "", 2L))))]
setorder(figure_source, panel, group_position, learner_position)
figure_source[, c("learner_position", "group_position") := NULL]
fwrite(figure_source, file.path(output_dir, "figure_source.csv"))

fwrite(claim_summary, file.path(output_dir, "claim_summary.csv"))
fwrite(learner_rmse, file.path(output_dir, "learner_rmse.csv"))
fwrite(top_predictors, file.path(output_dir, "top_predictors.csv"))
fwrite(per_pv, file.path(output_dir, "per_pv_summary.csv"))
fwrite(learner_summary, file.path(output_dir, "learner_summary.csv"))
fwrite(initial_claim, file.path(output_dir, "initial_claim_tuned_comparators.csv"))
fwrite(intervals, file.path(output_dir, "fold_level_intervals.csv"))
fwrite(rubin, file.path(output_dir, "rubin_intervals.csv"))
if (!is.null(comparison_fixed)) fwrite(comparison_fixed, file.path(output_dir, "comparison_with_fixed_settings.csv"))
fwrite(data.table(job_seconds = sum(vapply(checkpoints, function(x) x$seconds, numeric(1L))), workers = workers,
  threads = threads), file.path(checkpoint_dir, paste0(run_label, "_job_seconds.csv")))
writeLines(capture.output(sessionInfo()), file.path(output_dir, "sessionInfo.txt"))
print(claim_summary)
message("Aggregate tables written to ", output_dir)
