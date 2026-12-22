# SHILD: Statement (a), the stronger claim, and revised Statement (b) under the interval rule (corrected resampled t
# interval with the standard error doubled, tripled for a comparison of two items that predict each other with a
# pairwise R^2 of at least .16), the Monte Carlo precision rule, and the near-optimality checks of procedure (G2).
#
#   --part=pfi      Statement (a) ("XGBoost relies mainly on self-rated health and depressiveness") and the stronger
#                   claim ("Self-rated health is the most important item") for XGBoost with the fixed settings of the
#                   article; held-out PFI (increase in log loss) with 20 permutations per item and fold. (i) The 10 folds
#                   of the article: the stored PFI of the primary run (two runs of 10 permutations, pooled), PFI from
#                   csdg_importance() with the seeds of analysis/shild/package_check.R, and, for the stronger claim, the
#                   stored run with 500 permutations per fold. (ii) 10 x 10 repeated cross-validation with new fold
#                   seeds. Corrected resampled t intervals (Nadeau & Bengio, 2003) with the standard error doubled
#                   (tripled for two items with pairwise R^2 >= .16, see analysis/shared/interval_rule.R); for
#                   repeated cross-validation the mean of all r x K fold values with variance (1/K + n_test/n_train) s^2
#                   and t with K - 1 degrees of freedom; the variance (1/(rK) + n_test/n_train) s^2 of Bouckaert and Frank
#                   (2004) is reported for comparison. The Monte Carlo standard error of each decisive estimate is
#                   compared with one tenth of its doubled sampling standard error; the units whose Statement (a)
#                   comparisons exceed this bound in the primary design (D2, D8, E17) are permuted 500 times per fold
#                   on the same fold models, and all 50 comparisons are recomputed (pfi_escalation_*.csv).
#   --part=library  near-optimality checks for fixed XGBoost: (i) XGBoost refitted with the per-fold configurations
#                   chosen by nested tuning in analysis/shild/tuning_check.R; (ii) a library of fixed XGBoost, tuned
#                   XGBoost, ridge logistic regression (penalty chosen within each fit), and tuned random forest, and
#                   their stacked ensemble (nonnegative weights summing to one that minimize the log loss of fivefold
#                   inner cross-validated predictions within each outer training fold); (iii) a learning curve of fixed
#                   XGBoost trained on 50%, 75%, and 100% of each training fold (five stratified subsamples each).
#                   Each check gets a status (supported, open, contradicted) from the observation-level 95% intervals
#                   of the loss differences against the smallest relevant difference (near_optimality_status.csv).
#   --part=loco     leave-one-covariate-out (LOCO) importance of every item for fixed XGBoost, tuned XGBoost, ridge
#                   logistic regression, and the tuned random forest (refit without the item in each fold; the tuned
#                   learners keep the configuration chosen for their fold), unweighted and with the survey weight in the
#                   evaluation only; cross-fitted observation-level (influence-function) standard errors of each LOCO
#                   value and of the paired differences between self-rated health or depressiveness and every other
#                   item (weighted: linearization variance of a weighted mean), corrected resampled intervals under the
#                   interval rule for comparison, and the number of held-out probabilities of exactly 0 or 1. The tuned
#                   random forest with all items is refitted with five further ranger seeds, to show how often a held-out
#                   dissatisfied respondent receives a probability of exactly 0. The same LOCO analysis with the Brier
#                   score, which is defined for every prediction, is reported as context. --forest-loco=full (default)
#                   fits the tuned random forest only with all items (it is not admitted under log loss, because it
#                   predicts a probability of exactly 0 for some held-out dissatisfied respondents); --forest-loco=all
#                   adds its 27 reduced designs, so that its LOCO and their probabilities of 0 are also reported.
#   --part=summary  aggregate tables and the printed report, from the checkpoints of the three parts.
#   --part=all      the three parts, then the summary (default).
#
# The 10 folds of the article are checked against the stored fold assignment in paper_artifacts/current/. Each job
# writes a checkpoint with held-out predictions to the private directory given by --cache (default: CSDG_PRIVATE_DIR,
# otherwise a temporary directory), so an interrupted run resumes; only aggregates are written to
# analysis/shild/results/round6/. --quick runs a small test configuration whose output stays in the private directory.
# --interval-factor=uniform doubles the standard error of every comparison (the rule before the graded factor); the
# default, graded, triples it for two items with pairwise R^2 >= .16 (the R^2 of the tie rule of mlr3autoiml,
# stored with the factor in each comparison).
# Usage (from the repository root, with mlr3autoiml 0.4.0):
#   Rscript analysis/shild/round6_checks.R --part=all --workers=3 --forest-loco=full --cache=/path/to/private/directory
# Runtime: about 1.7 hours with 3 workers (one thread each) on a shared 14-core machine, about 5 core-hours; the summary
# alone (--part=summary, from the checkpoints) takes a few minutes.

suppressPackageStartupMessages({
  library(data.table)
  library(mlr3)
  library(mlr3learners)
  library(mlr3pipelines)
  library(mlr3autoiml)
})
lgr::get_logger("mlr3")$set_threshold("warn")
stopifnot(packageVersion("mlr3autoiml") == "0.4.0")

args = commandArgs(trailingOnly = TRUE)
arg_value = function(name, default = NULL) {
  hit = grep(paste0("^--", name, "="), args, value = TRUE)
  if (length(hit)) sub(paste0("^--", name, "="), "", hit[[1L]]) else default
}
part = arg_value("part", "all")
stopifnot(part %in% c("pfi", "library", "loco", "summary", "all"))
quick = "--quick" %in% args
forest_loco = arg_value("forest-loco", "full")
stopifnot(forest_loco %in% c("full", "all"))
workers = as.integer(arg_value("workers", "1"))
root = normalizePath(arg_value("root", "."), mustWork = TRUE)
private_root = arg_value("cache", Sys.getenv("CSDG_PRIVATE_DIR", unset = ""))
if (!nzchar(private_root)) private_root = file.path(tempdir(), "shild_round6")
cache = file.path(private_root, if (quick) "shild_round6_quick" else "shild_round6")
dir.create(cache, recursive = TRUE, showWarnings = FALSE)
output_dir = if (quick) file.path(cache, "results") else file.path(root, "analysis/shild/results/round6")
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
started = Sys.time()

source(file.path(root, "analysis/shared/study_helpers.R"), local = FALSE)
source(file.path(root, "analysis/shild/prepare_data.R"), local = FALSE)
source(file.path(root, "analysis/shared/interval_rule.R"), local = FALSE)
interval_rule = .interval_rule(args)

# ---- Settings ----

seed = 20260714L
folds = 10L
level = 0.95
se_factor = 2                       # interval rule: corrected resampled standard errors doubled (tripled for two
                                    # items with pairwise R^2 >= .16 under the graded factor); Monte Carlo reference
min_importance = 0.01               # minimum importance and smallest relevant difference: 1% of the improvement
stability_share = 0.9               # fits that must reproduce a claim
tolerance_relative = 0.10           # similarly accurate learners: log loss at most 10% above that of fixed XGBoost
mc_precision = 0.1                  # Monte Carlo standard error at most one tenth of the doubled sampling standard error
n_repetitions = if (quick) 2L else 10L
n_permutations = if (quick) 2L else 20L
xgb_rounds = if (quick) 20L else 200L
forest_trees = if (quick) 50L else 400L
inner_folds = if (quick) 2L else 5L
curve_fractions = c(0.5, 0.75)
curve_draws = if (quick) 1L else 5L
focal = c("A2", "D2")

# ---- Analytic sample, task, and the folds of the article (as in analysis/shild/claim_extensions.R) ----

raw = fread(file.path(root, "data/SHILD/archive/Danish_SHILD_draft_data.csv"), na.strings = c("", "NA", "NaN"))
preparation = .prepare_shild_raw(raw)
dt = preparation$data
items = preparation$predictors
for (column in items[vapply(dt[, ..items], is.character, logical(1L))]) set(dt, j = column, value = factor(dt[[column]]))
dt[, survey_weight := raw$pervgt[respondent_id]]
rm(raw)
stopifnot(nrow(dt) == 16971L, length(items) == 27L, all(focal %in% items), !anyNA(dt$survey_weight),
  all(dt$survey_weight > 0))
n = nrow(dt)
positive = as.integer(dt$life_satisfaction == "discontent")
# Pairwise R^2 of two items (tie rule of mlr3autoiml), which sets the factor of the interval of their comparison.
pair_r2 = .pair_r2_from_data(dt[, ..items])
survey_weight = dt$survey_weight
make_task = function(features, id = "shild") {
  TaskClassif$new(id, backend = dt[, c(features, "life_satisfaction"), with = FALSE], target = "life_satisfaction",
    positive = "discontent")
}
full_task = make_task(items)
original = .stratified_resampling(full_task, dt$life_satisfaction, folds, seed)
fold_of_row = original$assignment$fold
stored_folds = fread(file.path(root, "paper_artifacts/current/shild/private/tables/shild_fold_assignment.csv"))
stopifnot(identical(as.integer(stored_folds$row_id), seq_len(n)),
  identical(as.integer(stored_folds$fold), as.integer(fold_of_row)))
train_rows = lapply(seq_len(folds), function(k) which(fold_of_row != k))
test_rows = lapply(seq_len(folds), function(k) which(fold_of_row == k))
log_loss = function(truth_positive, probability) {
  probability = pmin(pmax(probability, 1e-15), 1 - 1e-15)
  -(truth_positive * log(probability) + (1 - truth_positive) * log(1 - probability))
}

# ---- Learners: fixed settings of the article and the per-fold configurations of the tuning check ----

tuning = fread(file.path(root, "analysis/shild/results/tuning_check/tuning_check_folds.csv"))
# A resumed job must use the same code, packages, data, folds and interval rule as the earlier jobs.
sources = file.path(root, c("analysis/shild/round6_checks.R", "analysis/shild/prepare_data.R",
  "analysis/shared/study_helpers.R", "analysis/shared/interval_rule.R"))
cache_signature = digest::digest(list(sources = unname(tools::md5sum(sources)),
  versions = vapply(c("mlr3autoiml", "mlr3", "mlr3pipelines", "mlr3learners", "xgboost", "glmnet", "ranger"),
    function(pkg) as.character(packageVersion(pkg)), character(1L)),
  responses = as.data.frame(dt), folds = fold_of_row, configurations = as.data.frame(tuning),
  rule = interval_rule, quick = quick), algo = "sha256")
cache = file.path(cache, cache_signature)
dir.create(cache, recursive = TRUE, showWarnings = FALSE)
parse_configuration = function(text) {
  pairs = strsplit(strsplit(text, "; ", fixed = TRUE)[[1L]], "=", fixed = TRUE)
  stats::setNames(as.numeric(vapply(pairs, `[[`, "", 2L)), vapply(pairs, `[[`, "", 1L))
}
configuration = function(learner_id) {
  rows = tuning[learner == learner_id & version == "tuned"][order(fold)]
  stopifnot(identical(rows$fold, seq_len(folds)))
  lapply(rows$chosen, parse_configuration)
}
xgb_configuration = configuration("xgboost")
rf_configuration = configuration("random_forest")
stopifnot(all(vapply(xgb_configuration, function(x) setequal(names(x), c("colsample_bytree", "eta", "max_depth",
  "min_child_weight", "nrounds", "subsample")), logical(1L))),
  all(vapply(rf_configuration, function(x) setequal(names(x), c("size", "mtry", "fraction")), logical(1L))))

make_learner = function(learner_id, fold = NULL, forest_seed = seed) {
  switch(learner_id,
    xgboost = .make_pipeline_learner(lrn("classif.xgboost", predict_type = "prob", nrounds = xgb_rounds,
      max_depth = 3L, eta = 0.05, nthread = 1L, subsample = 1, colsample_bytree = 1), "shild_xgboost"),
    xgboost_tuned = {
      cfg = xgb_configuration[[fold]]
      .make_pipeline_learner(lrn("classif.xgboost", predict_type = "prob", nthread = 1L,
        nrounds = as.integer(if (quick) min(cfg[["nrounds"]], 30) else cfg[["nrounds"]]), eta = cfg[["eta"]],
        max_depth = as.integer(cfg[["max_depth"]]), min_child_weight = cfg[["min_child_weight"]],
        subsample = cfg[["subsample"]], colsample_bytree = cfg[["colsample_bytree"]]), "shild_xgboost_tuned")
    },
    ridge_logistic = .make_pipeline_learner(lrn("classif.cv_glmnet", predict_type = "prob", alpha = 0, nfolds = 5L,
      s = "lambda.1se"), "shild_ridge_logistic"),
    random_forest_tuned = {
      cfg = rf_configuration[[fold]]
      .make_pipeline_learner(lrn("classif.ranger", predict_type = "prob", num.trees = forest_trees, num.threads = 1L,
        seed = forest_seed, mtry = as.integer(cfg[["mtry"]]), min.node.size = as.integer(cfg[["size"]]),
        sample.fraction = cfg[["fraction"]]), "shild_ranger_tuned")
    },
    stop("Unknown learner ", learner_id, call. = FALSE)
  )
}
fit_predict = function(learner_id, features, fold, train, test, fit_seed, forest_seed = seed) {
  task = make_task(features)
  learner = make_learner(learner_id, fold, forest_seed)
  set.seed(fit_seed)
  learner$train(task, row_ids = train)
  prediction = learner$predict(task, row_ids = test)
  prediction$prob[match(test, prediction$row_ids), "discontent"]
}

# ---- Jobs and checkpoints ----

checkpoint_path = function(id) file.path(cache, paste0(id, ".rds"))
log_path = file.path(cache, "jobs.log")
jobs = list()
add_job = function(id, run) jobs[[id]] <<- list(id = id, run = run)
run_jobs = function(selected) {
  pending = Filter(function(job) !file.exists(checkpoint_path(job$id)), selected)
  message(sprintf("%d of %d jobs pending; %d workers", length(pending), length(selected), workers))
  if (!length(pending)) return(invisible(TRUE))
  status = parallel::mclapply(pending, function(job) {
    job_started = Sys.time()
    value = tryCatch(job$run(), error = function(e) e)
    seconds = as.numeric(difftime(Sys.time(), job_started, units = "secs"))
    if (inherits(value, "error")) {
      cat(sprintf("%s\t%s\tfailed\t%.0f\t%s\n", format(Sys.time(), "%H:%M:%S"), job$id, seconds,
        conditionMessage(value)), file = log_path, append = TRUE)
      return(paste(job$id, conditionMessage(value)))
    }
    .atomic_save_rds(value, checkpoint_path(job$id))
    cat(sprintf("%s\t%s\tdone\t%.0f\n", format(Sys.time(), "%H:%M:%S"), job$id, seconds), file = log_path,
      append = TRUE)
    "done"
  }, mc.cores = workers, mc.preschedule = FALSE)
  failed = !vapply(status, identical, logical(1L), "done")
  if (any(failed)) stop("Jobs failed: ", paste(unlist(status[failed]), collapse = " | "), call. = FALSE)
  invisible(TRUE)
}

# PFI of fixed XGBoost with mlr3autoiml: repetition 0 uses the folds and seeds of analysis/shild/package_check.R,
# repetitions 1 to 10 new stratified folds (split seed seed + r) and permutation seeds 1e7 apart (csdg_fold_pfi() adds
# less than 1e7 within a run, so no permutation seed is shared between repetitions or with package_check.R).
pfi_task = TaskClassif$new("shild_life_satisfaction", backend = dt[, c(items, "life_satisfaction"), with = FALSE],
  target = "life_satisfaction", positive = "discontent")
pfi_split = function(r) {
  if (r == 0L) original else .stratified_resampling(pfi_task, dt$life_satisfaction, folds, seed + r)
}
run_pfi = function(r) {
  split = pfi_split(r)
  fits = csdg_fit(pfi_task, list(xgboost = make_learner("xgboost")), resampling = split$resampling,
    labels = c(xgboost = "XGBoost"), seed = if (r == 0L) seed else seed + r)
  imp = csdg_importance(fits, repetitions = n_permutations,
    seed = if (r == 0L) seed else as.integer(seed + 1e7 * (50L + r)))
  fold_pfi = imp$fold_pfi[learner == "xgboost" & type == "marginal",
    .(repetition = r, fold, item = feature_group, pfi = importance, mc_se = monte_carlo_se, n_permutations)]
  performance = imp$performance[learner == "xgboost", .(repetition = r, fold, n_test, loss, loss_baseline)]
  performance[, n_train := fits$n_train[match(fold, seq_along(fits$n_train))]]
  package_comparisons = NULL
  if (r == 0L) {
    g0b = csdg_judge("G0b", supported(), note = "Single survey items coded as in the codebook.")
    claim_a = claim_relies_mainly(imp, k = 2, learners = "xgboost")
    package_comparisons = csdg_check(claim_a, imp, judgments = g0b,
      se_factor_dependent = interval_rule$factor_dependent)$details$content$xgboost$comparisons
  }
  list(fold_pfi = fold_pfi, performance = performance, assignment = split$assignment$fold,
    package_comparisons = package_comparisons)
}
for (r in 0:n_repetitions) local({
  r_value = r
  add_job(sprintf("pfi_rep%02d", r_value), function() run_pfi(r_value))
})

# Monte Carlo escalation (D2) for the primary design: the units whose Statement (a) comparisons exceed the precision
# bound with 20 permutations are permuted 500 times per fold on the same fold models (folds and fits of the article;
# permutation seed 1e7 apart from all other runs).
escalate_units = c("D2", "D8", "E17")
n_escalated = if (quick) 4L else 500L
run_escalation = function() {
  fits = csdg_fit(pfi_task, list(xgboost = make_learner("xgboost")), resampling = original$resampling,
    labels = c(xgboost = "XGBoost"), seed = seed)
  raw = as.data.table(csdg_fold_pfi(fits$resamples$xgboost,
    feature_groups = stats::setNames(as.list(escalate_units), escalate_units), loss = fits$loss,
    repetitions = n_escalated, batch_size = 20L, seed = as.integer(seed + 1e7 * 40L))$raw)
  stopifnot(nrow(raw) == folds * length(escalate_units) * n_escalated)
  list(fold_pfi = raw[, .(pfi = mean(importance), mc_se = stats::sd(importance) / sqrt(.N), n_permutations = .N),
    by = .(fold = iteration, item = feature_group)])
}
add_job("pfi_escalation", run_escalation)

# LOCO refits on the folds of the article: all items and each reduced design, for each learner (seed + fold before each
# fit, as in analysis/shild/claim_extensions.R). The tuned learners keep the configuration chosen for their fold in every
# design.
loco_items = if (quick) c("A2", "D2", "M8", "M2") else items
designs = c("all_items", loco_items)
loco_learners = c("xgboost_tuned", "random_forest_tuned", "ridge_logistic", "xgboost")
loco_id = function(learner_id, design) sprintf("loco_%s_%s", learner_id, design)
# Designs fitted for each learner: the tuned random forest only with all items unless --forest-loco=all.
designs_of = function(learner_id) {
  if (identical(learner_id, "random_forest_tuned") && identical(forest_loco, "full")) "all_items" else designs
}
run_loco = function(learner_id, design) {
  features = if (identical(design, "all_items")) items else setdiff(items, design)
  probability = rep(NA_real_, n)
  for (k in seq_len(folds)) {
    probability[test_rows[[k]]] = fit_predict(learner_id, features, k, train_rows[[k]], test_rows[[k]], seed + k)
  }
  stopifnot(!anyNA(probability))
  list(learner = learner_id, design = design, probability = probability)
}
loco_jobs = rbindlist(lapply(loco_learners, function(learner_id) {
  data.table(learner = learner_id, design = designs_of(learner_id))
}))
for (index in seq_len(nrow(loco_jobs))) local({
  learner_id = loco_jobs$learner[[index]]
  design = loco_jobs$design[[index]]
  add_job(loco_id(learner_id, design), function() run_loco(learner_id, design))
})

# Further ranger seeds for the tuned random forest with all items (same configurations, folds, and fit seeds).
n_forest_seeds = if (quick) 1L else 5L
forest_seeds = seed + 1000L * seq_len(n_forest_seeds)
run_forest_seed = function(s) {
  probability = rep(NA_real_, n)
  for (k in seq_len(folds)) {
    probability[test_rows[[k]]] = fit_predict("random_forest_tuned", items, k, train_rows[[k]], test_rows[[k]],
      seed + k, forest_seed = forest_seeds[[s]])
  }
  stopifnot(!anyNA(probability))
  list(forest_seed = forest_seeds[[s]], probability = probability)
}
for (s in seq_len(n_forest_seeds)) local({
  s_value = s
  add_job(sprintf("forestseed_%02d", s_value), function() run_forest_seed(s_value))
})

# Stacking: inner cross-validated predictions of the four library members within each outer training fold (inner folds
# stratified by outcome; the tuned members keep the configuration chosen for the outer fold).
members = c("xgboost", "xgboost_tuned", "ridge_logistic", "random_forest_tuned")
inner_assignment = function(k) {
  rows = train_rows[[k]]
  set.seed(seed + 300000L + k)
  assignment = integer(length(rows))
  for (value in c(0L, 1L)) {
    index = which(positive[rows] == value)
    index = index[sample.int(length(index))]
    assignment[index] = rep(seq_len(inner_folds), length.out = length(index))
  }
  assignment
}
run_inner = function(member, k) {
  rows = train_rows[[k]]
  inner = inner_assignment(k)
  probability = rep(NA_real_, length(rows))
  for (v in seq_len(inner_folds)) {
    probability[inner == v] = fit_predict(member, items, k, rows[inner != v], rows[inner == v],
      seed + 400000L + 100L * k + v)
  }
  stopifnot(!anyNA(probability))
  list(member = member, fold = k, rows = rows, probability = probability)
}
for (member in members) for (k in seq_len(folds)) local({
  member_value = member
  k_value = k
  add_job(sprintf("inner_%s_fold%02d", member_value, k_value), function() run_inner(member_value, k_value))
})

# Learning curve: fixed XGBoost on nested stratified subsamples (50% within 75%) of each training fold.
run_curve = function(k) {
  rows = train_rows[[k]]
  grid = CJ(draw = seq_len(curve_draws), fraction = curve_fractions)
  probability = matrix(NA_real_, length(test_rows[[k]]), nrow(grid))
  grid[, n_train := NA_integer_]
  for (d in seq_len(curve_draws)) {
    set.seed(seed + 500000L + 100L * k + d)
    orders = lapply(c(0L, 1L), function(value) {
      index = rows[positive[rows] == value]
      index[sample.int(length(index))]
    })
    for (fraction in curve_fractions) {
      subset = sort(unlist(lapply(orders, function(index) index[seq_len(round(fraction * length(index)))])))
      g = which(grid$draw == d & grid$fraction == fraction)
      grid$n_train[[g]] = length(subset)
      probability[, g] = fit_predict("xgboost", items, k, subset, test_rows[[k]], seed + k)
    }
  }
  list(fold = k, grid = grid, probability = probability)
}
for (k in seq_len(folds)) local({
  k_value = k
  add_job(sprintf("curve_fold%02d", k_value), function() run_curve(k_value))
})

job_part = function(id) {
  if (startsWith(id, "pfi_")) "pfi" else if (identical(id, "loco_xgboost_tuned_all_items") ||
    startsWith(id, "inner_") || startsWith(id, "curve_")) "library" else "loco"
}
selected_parts = if (part %in% c("all", "summary")) c("pfi", "loco", "library") else part
if (!identical(part, "summary")) {
  # Longest jobs first.
  order_key = function(id) {
    if (startsWith(id, "pfi_")) 1L else if (startsWith(id, "loco_xgboost_tuned")) 2L else
      if (startsWith(id, "loco_random_forest")) 3L else if (startsWith(id, "inner_xgboost_tuned")) 4L else
        if (startsWith(id, "loco_")) 5L else if (startsWith(id, "inner_")) 6L else 7L
  }
  chosen = Filter(function(job) job_part(job$id) %in% selected_parts, jobs)
  chosen = chosen[order(vapply(names(chosen), order_key, integer(1L)))]
  run_jobs(chosen)
}
if (!part %in% c("summary", "all")) {
  message(sprintf("Part %s finished in %.1f minutes", part, as.numeric(difftime(Sys.time(), started, units = "mins"))))
  quit(save = "no")
}
missing = names(jobs)[!file.exists(vapply(names(jobs), checkpoint_path, ""))]
if (length(missing)) stop("Checkpoints missing for ", length(missing), " jobs, for example ", missing[[1L]], call. = FALSE)
read_job = function(id) readRDS(checkpoint_path(id))

# ---- Summary helpers ----

q_t = function(df) stats::qt(1 - (1 - level) / 2, df)
q_z = stats::qnorm(1 - (1 - level) / 2)
# Corrected resampled t interval of the mean of m = rK fold values from r repetitions of K folds: variance
# (first_term + n_test/n_train) s^2 with first_term = 1/(rK) (variance A, Bouckaert & Frank, 2004) or 1/K (variance B),
# t with K - 1 degrees of freedom, standard error multiplied by `factor`. With one cross-validation (r = 1) the two
# variances coincide.
corrected = function(values, ratio, k_folds = folds, factor = se_factor, first_term = 1 / length(values)) {
  se = sqrt((first_term + ratio) * stats::var(values))
  estimate = mean(values)
  q = q_t(k_folds - 1L)
  data.table(estimate = estimate, se = se, lower = estimate - q * factor * se, upper = estimate + q * factor * se,
    lower_single_se = estimate - q * se, upper_single_se = estimate + q * se)
}
# Status of a margin (as .csdg_margin_status() of mlr3autoiml), with "negligible difference" when the whole
# interval lies within the smallest relevant difference of zero.
margin_status = function(estimate, lower, upper, mc_threshold, delta, strict) {
  point = if (strict) estimate > 0 else estimate >= 0
  beyond = abs(estimate) > mc_threshold
  if (!point && beyond && upper <= -delta) return("contradicted")
  if (point && beyond && lower >= delta) return("supported")
  if (lower >= -delta && upper <= delta) return("open (negligible difference)")
  "open"
}
worst = function(statuses) {
  if (any(statuses == "contradicted")) "contradicted" else if (any(startsWith(statuses, "open"))) "open" else
    "supported"
}
assessment_of = function(statuses) {
  if (any(statuses == "contradicted")) "not met" else if (any(startsWith(statuses, "open"))) "unresolved" else "met"
}
# A margin on fold values `values` with per-fit Monte Carlo standard errors `mc_se_fit` (R permutations), comparing two
# items with pairwise R^2 `r2`, which sets the factor of the interval (`se_factor`); the Monte Carlo limit is one tenth
# of the doubled standard error whatever the factor.
margin_row = function(values, mc_se_fit, R, ratio, delta, strict, first_term = 1 / length(values), r2 = NA_real_) {
  factor = .interval_factor(r2, interval_rule)
  ci = corrected(values, ratio, factor = factor, first_term = first_term)
  mc_se = sqrt(sum(mc_se_fit^2)) / length(values)
  mc_threshold = q_t(R - 1L) * mc_se
  cbind(ci, se_doubled = se_factor * ci$se, mc_se = mc_se, mc_threshold = mc_threshold,
    mc_limit = mc_precision * se_factor * ci$se, mc_precision_met = mc_se <= mc_precision * se_factor * ci$se,
    status_single_se = margin_status(ci$estimate, ci$lower_single_se, ci$upper_single_se, mc_threshold, delta, strict),
    status = margin_status(ci$estimate, ci$lower, ci$upper, mc_threshold, delta, strict), pair_r2 = r2,
    se_factor = factor)
}
# Fit classes for stability: a fit that does not reproduce the claim fails only beyond Monte Carlo error and by at
# least the smallest relevant difference; otherwise it is undecided (unadjusted threshold, fewer fits required than
# available).
fit_class = function(holds, d, se, R, delta) {
  threshold = q_t(R - 1L) * se
  fifelse(holds, "holds", fifelse(abs(d) > threshold & abs(d) >= delta, "fails", "undecided"))
}
stability_status = function(classes, need) {
  n_holds = sum(classes == "holds")
  n_undecided = sum(classes == "undecided")
  if (n_holds >= need) "supported" else if (n_holds + n_undecided < need) "contradicted" else "open"
}
floor_status = function(estimate, tau, mc_threshold, upper) {
  if (abs(estimate - tau) <= mc_threshold) "open" else if (estimate >= tau) "supported" else
    if (upper < tau) "contradicted" else "open"
}
fmt = function(x, digits = 4L) formatC(x, digits = digits, format = "f")
interval_text = function(estimate, lower, upper, digits = 4L) {
  sprintf("%s [%s, %s]", fmt(estimate, digits), fmt(lower, digits), fmt(upper, digits))
}

# ---- Summary: Statement (a) and the stronger claim ----

# P and M: fits x items matrices of PFI and its Monte Carlo standard error; R permutations per item and fit.
assess_pfi = function(P, M, R, ratio, delta, design, source, fit_labels = rownames(P), first_term = 1 / nrow(P)) {
  m = nrow(P)
  need = as.integer(ceiling(stability_share * m - 1e-8))
  others = setdiff(colnames(P), focal)
  comparisons_a = rbindlist(lapply(focal, function(j) rbindlist(lapply(others, function(l) {
    cbind(design = design, source = source, claim = "statement_a", predictor = j, versus = l, factor = 2,
      margin_row(P[, j] - 2 * P[, l], sqrt(M[, j]^2 + 4 * M[, l]^2), R, ratio, delta, strict = FALSE, first_term,
        r2 = pair_r2(j, l)))
  }))))
  others_b = setdiff(colnames(P), "A2")
  comparisons_b = rbindlist(lapply(others_b, function(l) {
    cbind(design = design, source = source, claim = "stronger_claim", predictor = "A2", versus = l, factor = 1,
      margin_row(P[, "A2"] - P[, l], sqrt(M[, "A2"]^2 + M[, l]^2), R, ratio, delta, strict = TRUE, first_term,
        r2 = pair_r2("A2", l)))
  }))
  fits = rbindlist(lapply(seq_len(m), function(f) {
    p = P[f, ]
    largest_other = others[which.max(p[others])]
    weaker = focal[which.min(p[focal])]
    ordered = names(p)[order(-p, seq_along(p))]
    holds_a = setequal(ordered[1:2], focal) && min(p[focal]) > max(p[others]) &&
      min(p[focal]) >= 2 * max(p[others])
    f_eff = if (p[[largest_other]] >= 0) 2 else 1
    rival = others_b[which.max(p[others_b])]
    data.table(fit = fit_labels[[f]], ratio_A2 = p[["A2"]] / p[[largest_other]],
      ratio_D2 = p[["D2"]] / p[[largest_other]],
      largest_other = largest_other, margin_holds = holds_a, d_a = p[[weaker]] - f_eff * p[[largest_other]],
      se_a = sqrt(M[f, weaker]^2 + f_eff^2 * M[f, largest_other]^2), A2_leads = p[["A2"]] > p[[rival]],
      rival = rival, difference_A2_D2 = p[["A2"]] - p[["D2"]], d_b = p[["A2"]] - p[[rival]],
      se_b = sqrt(M[f, "A2"]^2 + M[f, rival]^2))
  }))
  fits[, class_a := fit_class(margin_holds, d_a, se_a, R, delta)]
  fits[, class_b := fit_class(A2_leads, d_b, se_b, R, delta)]
  floor_row = function(j) {
    estimate = mean(P[, j])
    mc_se = sqrt(sum(M[, j]^2)) / m
    ci = corrected(P[, j], ratio, first_term = first_term)
    data.table(item = j, mean_pfi = estimate, tau = delta, mc_se = mc_se,
      status = floor_status(estimate, delta, q_t(R - 1L) * mc_se, ci$upper))
  }
  floors = rbindlist(lapply(focal, floor_row))
  averages = colMeans(P)
  largest = others[which.max(averages[others])]
  weakest = function(tab, j) {
    rows = tab[predictor == j]
    rows[order(match(status, c("contradicted", "open (negligible difference)", "open", "supported")), lower)][1L]
  }
  wa = rbindlist(lapply(focal, function(j) weakest(comparisons_a, j)))
  wb = comparisons_b[versus == "D2"]
  content_a = worst(comparisons_a$status)
  content_b = worst(comparisons_b$status)
  precision_a = all(comparisons_a$mc_precision_met)
  precision_b = all(comparisons_b$mc_precision_met)
  if (!precision_a) content_a = "open"
  if (!precision_b) content_b = "open"
  stability_a = stability_status(fits$class_a, need)
  stability_b = stability_status(fits$class_b, need)
  summary_a = data.table(design = design, source = source, n_fits = m, n_permutations = R, delta = delta,
    mean_pfi_A2 = averages[["A2"]], mean_pfi_D2 = averages[["D2"]], largest_other_item = largest,
    largest_other_mean_pfi = averages[[largest]], min_ratio_A2 = min(fits$ratio_A2), min_ratio_D2 = min(fits$ratio_D2),
    weakest_A2_versus = wa$versus[[1L]], weakest_A2_estimate = wa$estimate[[1L]], weakest_A2_lower = wa$lower[[1L]],
    weakest_A2_upper = wa$upper[[1L]], weakest_A2_lower_single_se = wa$lower_single_se[[1L]],
    weakest_D2_versus = wa$versus[[2L]], weakest_D2_estimate = wa$estimate[[2L]], weakest_D2_lower = wa$lower[[2L]],
    weakest_D2_upper = wa$upper[[2L]], weakest_D2_lower_single_se = wa$lower_single_se[[2L]],
    weakest_A2_mc_ratio = wa$mc_se[[1L]] / wa$mc_limit[[1L]], weakest_D2_mc_ratio = wa$mc_se[[2L]] / wa$mc_limit[[2L]],
    n_comparisons = nrow(comparisons_a), n_comparisons_supported = sum(comparisons_a$status == "supported"),
    max_mc_ratio = max(comparisons_a$mc_se / comparisons_a$mc_limit), mc_precision_met = precision_a,
    fits_margin_holds = sum(fits$margin_holds), share_margin_holds = mean(fits$margin_holds),
    fits_fail = sum(fits$class_a == "fails"), fits_undecided = sum(fits$class_a == "undecided"), need = need,
    content = content_a, minimum_importance = worst(floors$status), stability = stability_a,
    assessment = assessment_of(c(content_a, worst(floors$status), stability_a)))
  summary_b = data.table(design = design, source = source, n_fits = m, n_permutations = R, delta = delta,
    mean_pfi_A2 = averages[["A2"]], mean_pfi_D2 = averages[["D2"]], difference = wb$estimate, se = wb$se,
    se_doubled = wb$se_doubled, lower = wb$lower, upper = wb$upper, lower_single_se = wb$lower_single_se,
    upper_single_se = wb$upper_single_se, mc_se = wb$mc_se, mc_limit = wb$mc_limit, mc_ratio = wb$mc_se / wb$mc_limit,
    max_mc_ratio_all_comparisons = max(comparisons_b$mc_se / comparisons_b$mc_limit),
    mc_precision_met = precision_b, sd_fit_differences = stats::sd(P[, "A2"] - P[, "D2"]),
    fits_A2_leads = sum(fits$A2_leads), share_A2_leads = mean(fits$A2_leads), fits_fail = sum(fits$class_b == "fails"),
    fits_undecided = sum(fits$class_b == "undecided"), need = need,
    content_versus_D2 = wb$status, content_versus_D2_single_se = wb$status_single_se, content = content_b,
    minimum_importance = floors[item == "A2", status], stability = stability_b,
    assessment = assessment_of(c(content_b, floors[item == "A2", status], stability_b)), pair_r2 = wb$pair_r2,
    se_factor = wb$se_factor)
  list(comparisons = rbindlist(list(comparisons_a, comparisons_b)), fits = cbind(design = design, source = source, fits),
    summary_a = summary_a, summary_b = summary_b)
}
# Fits x items matrices; rows labeled "repetition r, fold k" in the order of repetitions and folds.
as_matrices = function(fold_pfi) {
  fold_pfi = copy(fold_pfi)
  setorder(fold_pfi, repetition, fold)
  fold_pfi[, fit := sprintf("repetition %d, fold %d", repetition, fold)]
  fit_order = unique(fold_pfi$fit)
  wide = function(column) {
    table = dcast(fold_pfi, fit ~ item, value.var = column)
    table = table[match(fit_order, table$fit)]
    matrix(as.matrix(table[, items, with = FALSE]), nrow = length(fit_order), dimnames = list(fit_order, items))
  }
  list(P = wide("pfi"), M = wide("mc_se"))
}

pfi_runs = lapply(0:n_repetitions, function(r) read_job(sprintf("pfi_rep%02d", r)))
pfi_performance = rbindlist(lapply(pfi_runs, `[[`, "performance"))
pfi_fold_items = rbindlist(lapply(pfi_runs, `[[`, "fold_pfi"))
stopifnot(all(pfi_fold_items$n_permutations == n_permutations))
original_performance = pfi_performance[repetition == 0L]
ratio_original = mean(original_performance$n_test) / mean(original_performance$n_train)
improvement_original = mean(original_performance$loss_baseline - original_performance$loss)
delta_original = min_importance * improvement_original
repeated_performance = pfi_performance[repetition > 0L]
ratio_repeated = mean(repeated_performance$n_test) / mean(repeated_performance$n_train)
improvement_repeated = mean(repeated_performance$loss_baseline - repeated_performance$loss)
delta_repeated = min_importance * improvement_repeated
# No new fold assignment equals that of the article.
stopifnot(all(vapply(pfi_runs[-1L], function(run) !identical(run$assignment, as.integer(fold_of_row)), logical(1L))))

results_pfi = list()
# (i) The article's primary run: two stored runs of 10 permutations, pooled (public aggregate of claim_extensions.R).
if (!quick) {
  stored_primary = fread(file.path(root, "analysis/shild/results/claim_extensions/importance_fold_pfi.csv"))
  stopifnot(nrow(stored_primary) == 270L, all(stored_primary$n_permutations == 20L))
  mats = as_matrices(stored_primary[, .(repetition = 0L, fold, item, pfi, mc_se)])
  results_pfi$article = assess_pfi(mats$P, mats$M, 20L, ratio_original, delta_original,
    "(i) 10 folds of the article", "primary run, 2 x 10 permutations pooled")
}
# (i) Monte Carlo escalation (D2) of the primary design: the 20-permutation fold values of the escalated units are
# replaced by their 500-permutation values on the same fold models; all 50 comparisons are recomputed (the Monte Carlo
# threshold keeps t with 19 degrees of freedom, the smaller number of permutations).
escalation = read_job("pfi_escalation")$fold_pfi
base_primary = if (quick) pfi_fold_items[repetition == 0L, .(fold, item, pfi, mc_se)] else
  stored_primary[, .(fold, item, pfi, mc_se)]
escalated_primary = rbindlist(list(base_primary[!item %in% escalate_units],
  escalation[, .(fold, item, pfi, mc_se)]))
mats = as_matrices(escalated_primary[, .(repetition = 0L, fold, item, pfi, mc_se)])
escalated_source = sprintf("primary run, 20 permutations; %s with %d permutations", paste(escalate_units,
  collapse = ", "), n_escalated)
results_escalated = assess_pfi(mats$P, mats$M, if (quick) n_permutations else 20L, ratio_original, delta_original,
  "(i) 10 folds of the article", escalated_source)
escalation_units = merge(escalation[, .(fold, item, pfi_escalated = pfi, mc_se_escalated = mc_se, n_permutations)],
  base_primary[item %in% escalate_units, .(fold, item, pfi_20 = pfi, mc_se_20 = mc_se)], by = c("fold", "item"))
# (i) The same fits with the permutations of csdg_importance() (seed of package_check.R).
mats = as_matrices(pfi_fold_items[repetition == 0L])
results_pfi$package = assess_pfi(mats$P, mats$M, n_permutations, ratio_original, delta_original,
  "(i) 10 folds of the article", sprintf("csdg_importance(), %d permutations, seed %d", n_permutations, seed))
# (ii) 10 x 10 repeated cross-validation: mean and s^2 over all rK fold values, variance (1/K + n_test/n_train) s^2,
# standard error doubled, t with K - 1 df; for comparison, the variance (1/(rK) + n_test/n_train) s^2 of Bouckaert and
# Frank (2004).
mats = as_matrices(pfi_fold_items[repetition > 0L])
design_repeated = sprintf("(ii) %d x %d repeated cross-validation", n_repetitions, folds)
results_pfi$repeated = assess_pfi(mats$P, mats$M, n_permutations, ratio_repeated, delta_repeated, design_repeated,
  sprintf("csdg_importance(), %d permutations; variance 1/K + n_test/n_train", n_permutations), first_term = 1 / folds)
results_pfi$repeated_bf = assess_pfi(mats$P, mats$M, n_permutations, ratio_repeated, delta_repeated, design_repeated,
  sprintf("csdg_importance(), %d permutations; variance 1/(rK) + n_test/n_train (comparison)", n_permutations))
# Each repetition of (ii) on its own (10 folds).
per_repetition = rbindlist(lapply(seq_len(n_repetitions), function(r) {
  perf = pfi_performance[repetition == r]
  mats = as_matrices(pfi_fold_items[repetition == r])
  res = assess_pfi(mats$P, mats$M, n_permutations, mean(perf$n_test) / mean(perf$n_train),
    min_importance * mean(perf$loss_baseline - perf$loss), sprintf("repetition %d", r), "csdg_importance()")
  cbind(repetition = r,
    res$summary_a[, .(delta, a_weakest_A2_lower = weakest_A2_lower, a_weakest_D2_lower = weakest_D2_lower,
      a_fits_margin_holds = fits_margin_holds, a_content = content, a_stability = stability, a_assessment = assessment)],
    res$summary_b[, .(b_difference = difference, b_lower = lower, b_upper = upper, b_lower_single_se = lower_single_se,
      b_fits_A2_leads = fits_A2_leads, b_content = content, b_stability = stability, b_assessment = assessment)])
}))
# (i) The stronger claim from the stored run with 500 permutations per fold (public aggregate of package_check.R).
if (!quick) {
  stored_precise = fread(file.path(root, "analysis/shild/results/package_check/stronger_claim_precise_folds.csv"))[
    n_permutations == 500L][order(fold)]
  stopifnot(nrow(stored_precise) == folds)
  wb = margin_row(stored_precise$difference, stored_precise$mc_se, 500L, ratio_original, delta_original, strict = TRUE,
    r2 = pair_r2("A2", "D2"))
  holds = stored_precise$difference > 0
  classes = fit_class(holds, stored_precise$difference, stored_precise$mc_se, 500L, delta_original)
  need = as.integer(ceiling(stability_share * folds - 1e-8))
  minimum = floor_status(mean(stored_precise$pfi_A2), delta_original, 0, Inf)
  stab = stability_status(classes, need)
  content = if (wb$mc_precision_met) worst(wb$status) else "open"
  results_pfi$precise_b = data.table(design = "(i) 10 folds of the article",
    source = "package_check.R, 500 permutations (stored)", n_fits = folds, n_permutations = 500L,
    delta = delta_original, mean_pfi_A2 = mean(stored_precise$pfi_A2), mean_pfi_D2 = mean(stored_precise$pfi_D2),
    difference = wb$estimate, se = wb$se, se_doubled = wb$se_doubled, lower = wb$lower, upper = wb$upper,
    lower_single_se = wb$lower_single_se, upper_single_se = wb$upper_single_se, mc_se = wb$mc_se,
    mc_limit = wb$mc_limit, mc_ratio = wb$mc_se / wb$mc_limit, max_mc_ratio_all_comparisons = wb$mc_se / wb$mc_limit,
    mc_precision_met = wb$mc_precision_met,
    sd_fit_differences = stats::sd(stored_precise$difference), fits_A2_leads = sum(holds), share_A2_leads = mean(holds),
    fits_fail = sum(classes == "fails"), fits_undecided = sum(classes == "undecided"), need = need,
    content_versus_D2 = wb$status, content_versus_D2_single_se = wb$status_single_se, content = content,
    minimum_importance = minimum, stability = stab, assessment = assessment_of(c(content, minimum, stab)),
    pair_r2 = wb$pair_r2, se_factor = wb$se_factor)
}
pfi_sources = intersect(names(results_pfi), c("article", "package", "repeated", "repeated_bf"))
summary_a = rbindlist(lapply(results_pfi[pfi_sources], `[[`, "summary_a"))
summary_b = rbindlist(c(lapply(results_pfi[pfi_sources], `[[`, "summary_b"), list(results_pfi$precise_b)), fill = TRUE)
pfi_comparisons = rbindlist(lapply(results_pfi[pfi_sources], `[[`, "comparisons"))
# The fits are the same under both variances of (ii).
pfi_fits = rbindlist(lapply(results_pfi[setdiff(pfi_sources, "repeated_bf")], `[[`, "fits"))

# ---- Summary: library, stacking, learning curve (near-optimality checks D4 i-iii) ----

fold_index = lapply(seq_len(folds), function(k) test_rows[[k]])
# Cross-fitted mean of per-respondent values x with weights w: the mean over folds of the fold-wise weighted means,
# with the observation-level (influence-function) standard error sqrt(sum_k V_k) / K, where V_k is the linearization
# variance sum_i w_i^2 (x_i - mean_k)^2 / (sum_i w_i)^2 of the fold's weighted mean.
crossfit = function(x, w = NULL) {
  if (is.null(w)) w = rep(1, length(x))
  values = numeric(folds)
  variance = numeric(folds)
  for (k in seq_len(folds)) {
    rows = fold_index[[k]]
    wk = w[rows]
    xk = x[rows]
    values[[k]] = sum(wk * xk) / sum(wk)
    variance[[k]] = sum(wk^2 * (xk - values[[k]])^2) / sum(wk)^2
  }
  list(estimate = mean(values), se_if = sqrt(sum(variance)) / folds, fold_values = values)
}
ratio_loco = mean(lengths(test_rows)) / mean(lengths(train_rows))
# `factor`: factor of the corrected standard error (2; for a LOCO comparison of two items, the factor of the interval
# rule for their pairwise R^2).
difference_row = function(x, w, factor = se_factor) {
  cf = crossfit(x, w)
  ci = corrected(cf$fold_values, ratio_loco, factor = factor)
  data.table(estimate = cf$estimate, se_if = cf$se_if, lower_if = cf$estimate - q_z * cf$se_if,
    upper_if = cf$estimate + q_z * cf$se_if, se_corrected = ci$se, lower_doubled = ci$lower, upper_doubled = ci$upper,
    lower_single_se = ci$lower_single_se, upper_single_se = ci$upper_single_se)
}
weightings = list(unweighted = NULL, weighted = survey_weight)

probability_of = function(learner_id, design = "all_items") read_job(loco_id(learner_id, design))$probability
outer = sapply(members, probability_of)
# Model without predictors: the training-fold prevalence.
featureless = rep(NA_real_, n)
for (k in seq_len(folds)) featureless[test_rows[[k]]] = mean(positive[train_rows[[k]]])
# Stacking weights per outer fold: nonnegative, summing to one, minimizing the mean log loss of the linear pool of the
# inner cross-validated probabilities (a convex problem); EM for mixture weights, polished by BFGS on the softmax scale.
pool_loss = function(w, likelihood) -mean(log(pmax(drop(likelihood %*% w), 1e-300)))
stack_weights = function(probability, y) {
  probability = pmin(pmax(probability, 1e-15), 1 - 1e-15)
  likelihood = probability
  likelihood[y == 0L, ] = 1 - probability[y == 0L, , drop = FALSE]
  w = rep(1 / ncol(likelihood), ncol(likelihood))
  for (iteration in seq_len(20000L)) {
    mixture = drop(likelihood %*% w)
    updated = colMeans(likelihood * rep(w, each = nrow(likelihood)) / mixture)
    if (max(abs(updated - w)) < 1e-12) {
      w = updated
      break
    }
    w = updated
  }
  softmax = function(a) exp(a - max(a)) / sum(exp(a - max(a)))
  polished = stats::optim(log(pmax(w, 1e-12)), function(a) pool_loss(softmax(a), likelihood), method = "BFGS",
    control = list(reltol = 1e-14, maxit = 1000L))
  if (polished$value < pool_loss(w, likelihood)) w = softmax(polished$par)
  stats::setNames(w, colnames(probability))
}
stacking = rbindlist(lapply(seq_len(folds), function(k) {
  inner = sapply(members, function(member) {
    job = read_job(sprintf("inner_%s_fold%02d", member, k))
    stopifnot(identical(job$rows, train_rows[[k]]))
    job$probability
  })
  y = positive[train_rows[[k]]]
  w = stack_weights(inner, y)
  inner_losses = c(apply(inner, 2L, function(p) mean(log_loss(y, p))), stack = mean(log_loss(y, drop(inner %*% w))))
  cbind(data.table(fold = k), as.data.table(as.list(stats::setNames(w, paste0("weight_", members)))),
    as.data.table(as.list(stats::setNames(inner_losses, paste0("inner_log_loss_", names(inner_losses))))))
}))
stack = rep(NA_real_, n)
for (k in seq_len(folds)) {
  w = unlist(stacking[fold == k, paste0("weight_", members), with = FALSE])
  stack[test_rows[[k]]] = drop(outer[test_rows[[k]], members, drop = FALSE] %*% w)
}
library_probability = cbind(outer, stack = stack, featureless = featureless)
library_loss = apply(library_probability, 2L, function(p) log_loss(positive, p))
learner_labels = c(xgboost = "XGBoost, fixed settings", xgboost_tuned = "XGBoost, tuned (per-fold configuration)",
  ridge_logistic = "Ridge logistic regression (penalty chosen in each fit)",
  random_forest_tuned = "Random forest, tuned (per-fold configuration)", stack = "Stacked ensemble of the four",
  featureless = "Model without predictors")
library_folds = rbindlist(lapply(colnames(library_loss), function(learner_id) {
  rbindlist(lapply(names(weightings), function(weighting) {
    cf = crossfit(library_loss[, learner_id], weightings[[weighting]])
    data.table(learner = learner_id, weighting = weighting, fold = seq_len(folds), log_loss = cf$fold_values)
  }))
}))
library_summary = rbindlist(lapply(names(weightings), function(weighting) {
  w = weightings[[weighting]]
  reference = crossfit(library_loss[, "xgboost"], w)$estimate
  baseline = crossfit(library_loss[, "featureless"], w)$estimate
  rbindlist(lapply(colnames(library_loss), function(learner_id) {
    loss = crossfit(library_loss[, learner_id], w)$estimate
    difference = difference_row(library_loss[, learner_id] - library_loss[, "xgboost"], w)
    p = library_probability[, learner_id]
    cbind(data.table(learner = learner_id, label = learner_labels[[learner_id]], weighting = weighting,
      log_loss = loss, improvement_over_featureless = baseline - loss,
      retained_share = (baseline - loss) / (baseline - reference),
      within_tolerance = loss <= (1 + tolerance_relative) * reference,
      n_probability_0 = sum(p == 0), n_probability_1 = sum(p == 1),
      n_outcome_at_bound = sum((positive == 1L & p <= 1e-15) | (positive == 0L & p >= 1 - 1e-15))),
      setnames(difference, paste0("difference_", names(difference))))
  }))
}))
# Admission (Step 3): within the tolerance and with a log loss that is defined for every held-out prediction (no observed
# outcome with a predicted probability of exactly 0); `log_loss` is clipped at 1e-15 for reference only.
library_summary[, log_loss_defined := n_outcome_at_bound == 0L]
library_summary[, admitted := within_tolerance & log_loss_defined]
delta_library = min_importance *
  (library_summary[weighting == "unweighted" & learner == "featureless", log_loss] -
    library_summary[weighting == "unweighted" & learner == "xgboost", log_loss])
delta_library_weighted = min_importance *
  (library_summary[weighting == "weighted" & learner == "featureless", log_loss] -
    library_summary[weighting == "weighted" & learner == "xgboost", log_loss])
tuned_configurations = rbindlist(lapply(seq_len(folds), function(k) {
  xc = xgb_configuration[[k]]
  rc = rf_configuration[[k]]
  rows = test_rows[[k]]
  data.table(fold = k, xgb_nrounds = xc[["nrounds"]], xgb_eta = xc[["eta"]], xgb_max_depth = xc[["max_depth"]],
    xgb_min_child_weight = xc[["min_child_weight"]], xgb_subsample = xc[["subsample"]],
    xgb_colsample_bytree = xc[["colsample_bytree"]], rf_mtry = rc[["mtry"]], rf_min_node_size = rc[["size"]],
    rf_sample_fraction = rc[["fraction"]],
    xgb_fixed_log_loss = mean(library_loss[rows, "xgboost"]), xgb_tuned_log_loss = mean(library_loss[rows, "xgboost_tuned"]),
    xgb_tuned_log_loss_tuning_check = tuning[learner == "xgboost" & version == "tuned" & fold == k, log_loss],
    xgb_fixed_log_loss_tuning_check = tuning[learner == "xgboost" & version == "fixed" & fold == k, log_loss],
    rf_tuned_log_loss = mean(library_loss[rows, "random_forest_tuned"]),
    rf_tuned_log_loss_tuning_check = tuning[learner == "random_forest" & version == "tuned" & fold == k, log_loss])
}))
tuning_check_difference = tuning[learner == "xgboost"][, .(d = log_loss[version == "tuned"] -
  log_loss[version == "fixed"]), by = fold]$d
tuning_check_difference = cbind(data.table(source = "tuning check (AutoTuner fits)"),
  corrected(tuning_check_difference, ratio_loco))

# Learning curve.
curve_rows = rbindlist(lapply(seq_len(folds), function(k) {
  job = read_job(sprintf("curve_fold%02d", k))
  rows = test_rows[[k]]
  rbindlist(lapply(curve_fractions, function(fraction) {
    columns = which(job$grid$fraction == fraction)
    loss = rowMeans(sapply(columns, function(g) log_loss(positive[rows], job$probability[, g])))
    data.table(fold = k, fraction = fraction, row = rows, loss = loss, n_train = mean(job$grid$n_train[columns]))
  }))
}))
learning_curve = rbindlist(lapply(names(weightings), function(weighting) {
  w = weightings[[weighting]]
  rbindlist(lapply(c(curve_fractions, 1), function(share) {
    loss = if (share == 1) library_loss[, "xgboost"] else {
      x = rep(NA_real_, n)
      sub = curve_rows[fraction == share]
      x[sub$row] = sub$loss
      x
    }
    stopifnot(!anyNA(loss))
    change = difference_row(loss - library_loss[, "xgboost"], w)
    n_train = if (share == 1) mean(lengths(train_rows)) else
      curve_rows[fraction == share, .(n_train = n_train[[1L]]), by = fold][, mean(n_train)]
    cbind(data.table(weighting = weighting, fraction = share, mean_n_train = n_train,
      log_loss = crossfit(loss, w)$estimate), setnames(change, paste0("minus_full_", names(change))))
  }))
}))

# ---- Summary: LOCO (D4 iv, D5) ----

loco_learners_all = c("xgboost", "xgboost_tuned", "ridge_logistic", "random_forest_tuned")
loco_label = c(xgboost = "XGBoost, fixed settings", xgboost_tuned = "XGBoost, tuned",
  ridge_logistic = "Ridge logistic regression", random_forest_tuned = "Random forest, tuned")
# Learners with reduced designs (all four with --forest-loco=all; without the tuned random forest otherwise).
loco_learners_reduced = Filter(function(learner_id) length(designs_of(learner_id)) > 1L, loco_learners_all)
loco_losses = lapply(stats::setNames(loco_learners_all, loco_learners_all), function(learner_id) {
  fitted = designs_of(learner_id)
  P = matrix(vapply(fitted, function(design) probability_of(learner_id, design), numeric(n)), nrow = n,
    dimnames = list(NULL, fitted))
  list(probability = P, log_loss = apply(P, 2L, function(p) log_loss(positive, p)), brier = (P - positive)^2)
})
loco_probabilities = rbindlist(lapply(loco_learners_all, function(learner_id) {
  P = loco_losses[[learner_id]]$probability
  at_bound = (positive == 1L & P <= 1e-15) | (positive == 0L & P >= 1 - 1e-15)
  affected = sum(vapply(colnames(P), function(design) vapply(seq_len(folds), function(k) {
    any(at_bound[test_rows[[k]], design])
  }, logical(1L)), logical(folds)))
  data.table(learner = learner_id, label = loco_label[[learner_id]], designs_fitted = ncol(P),
    n_fits = ncol(P) * folds,
    full_fits_probability_0 = sum(P[, "all_items"] == 0), full_fits_probability_1 = sum(P[, "all_items"] == 1),
    full_fits_outcome_at_bound = sum(at_bound[, "all_items"]),
    all_fits_probability_0 = sum(P == 0), all_fits_probability_1 = sum(P == 1),
    all_fits_outcome_at_bound = sum(at_bound), fits_with_outcome_at_bound = affected,
    min_probability_dissatisfied = min(P[positive == 1L, ]), max_probability_satisfied = max(P[positive == 0L, ]))
}))
# Fits (design and fold) in which an observed outcome received a predicted probability of exactly 0 (log loss undefined;
# clipped at 1e-15).
loco_bound_fits = rbindlist(lapply(loco_learners_all, function(learner_id) {
  P = loco_losses[[learner_id]]$probability
  rbindlist(lapply(colnames(P), function(design) rbindlist(lapply(seq_len(folds), function(k) {
    rows = test_rows[[k]]
    count = sum((positive[rows] == 1L & P[rows, design] <= 1e-15) | (positive[rows] == 0L & P[rows, design] >= 1 - 1e-15))
    if (count > 0L) data.table(learner = learner_id, design = design, fold = k, n_outcome_at_bound = count)
  }))))
}))
if (!nrow(loco_bound_fits)) {
  loco_bound_fits = data.table(learner = character(), design = character(), fold = integer(),
    n_outcome_at_bound = integer())
}
# The tuned random forest with all items under further ranger seeds (seed 20260714 is the forest of the LOCO analysis).
forest_seed_check = rbindlist(lapply(0:n_forest_seeds, function(s) {
  p = if (s == 0L) loco_losses$random_forest_tuned$probability[, "all_items"] else
    read_job(sprintf("forestseed_%02d", s))$probability
  at_bound = positive == 1L & p <= 1e-15
  data.table(forest_seed = if (s == 0L) seed else forest_seeds[[s]], log_loss = crossfit(log_loss(positive, p))$estimate,
    brier = crossfit((p - positive)^2)$estimate, n_probability_0 = sum(p == 0), n_probability_1 = sum(p == 1),
    n_dissatisfied_probability_0 = sum(at_bound),
    folds_with_dissatisfied_probability_0 = sum(vapply(test_rows, function(rows) any(at_bound[rows]), logical(1L))))
}))
# LOCO tables for one loss ("log_loss" or "brier") with smallest relevant difference `delta`.
loco_analysis = function(loss_name, delta) {
  summary = rbindlist(lapply(loco_learners_reduced, function(learner_id) {
    L = loco_losses[[learner_id]][[loss_name]]
    rbindlist(lapply(names(weightings), function(weighting) {
      rbindlist(lapply(loco_items, function(item) {
        cbind(data.table(loss = loss_name, learner = learner_id, weighting = weighting, item = item),
          difference_row(L[, item] - L[, "all_items"], weightings[[weighting]]))
      }))[, rank := frank(-estimate, ties.method = "first")]
    }))
  }))
  comparisons = rbindlist(lapply(loco_learners_reduced, function(learner_id) {
    L = loco_losses[[learner_id]][[loss_name]]
    rbindlist(lapply(names(weightings), function(weighting) {
      w = weightings[[weighting]]
      rbindlist(lapply(focal, function(j) rbindlist(lapply(setdiff(loco_items, focal), function(l) {
        r2 = pair_r2(j, l)
        factor = .interval_factor(r2, interval_rule)
        cbind(data.table(loss = loss_name, learner = learner_id, weighting = weighting, focal = j, other = l),
          difference_row(L[, j] - L[, l], w, factor = factor), pair_r2 = r2, se_factor = factor)
      }))))
    }))
  }))
  fold_values = rbindlist(lapply(loco_learners_reduced, function(learner_id) {
    L = loco_losses[[learner_id]][[loss_name]]
    rbindlist(lapply(names(weightings), function(weighting) {
      rbindlist(lapply(loco_items, function(item) {
        data.table(loss = loss_name, learner = learner_id, weighting = weighting, item = item, fold = seq_len(folds),
          loco = crossfit(L[, item] - L[, "all_items"], weightings[[weighting]])$fold_values)
      }))
    }))
  }))
  # Stability (G5) of the LOCO ordering: a fold holds if both items exceed every other item; without Monte Carlo error,
  # a fold that does not hold fails if the weaker item falls short of the largest other item by at least the smallest
  # relevant difference, and is undecided otherwise.
  stability = fold_values[, {
    wide = dcast(.SD, fold ~ item, value.var = "loco")
    others = setdiff(loco_items, focal)
    d = wide[, pmin(A2, D2)] - wide[, do.call(pmax, .SD), .SDcols = others]
    classes = fifelse(d > 0, "holds", fifelse(abs(d) >= delta, "fails", "undecided"))
    list(folds_both_exceed_every_other = sum(d > 0), folds_fail = sum(classes == "fails"),
      stability = stability_status(classes, as.integer(ceiling(stability_share * folds - 1e-8))))
  }, by = .(loss, learner, weighting)]
  claim = comparisons[, {
    status_if = vapply(seq_len(.N), function(i) {
      margin_status(estimate[[i]], lower_if[[i]], upper_if[[i]], 0, delta, TRUE)
    }, character(1L))
    status_doubled = vapply(seq_len(.N), function(i) {
      margin_status(estimate[[i]], lower_doubled[[i]], upper_doubled[[i]], 0, delta, TRUE)
    }, character(1L))
    closest = which.min(lower_if)
    closest_doubled = which.min(lower_doubled)
    list(delta = delta, n_comparisons = .N, min_estimate = min(estimate), min_lower_if = lower_if[[closest]],
      closest_focal_if = focal[[closest]], closest_other_if = other[[closest]],
      n_supported_if = sum(status_if == "supported"), content_if = worst(status_if),
      min_lower_doubled = lower_doubled[[closest_doubled]], closest_focal_doubled = focal[[closest_doubled]],
      closest_other_doubled = other[[closest_doubled]], n_supported_doubled = sum(status_doubled == "supported"),
      content_doubled = worst(status_doubled), max_se_ratio_doubled_to_if = max(2 * se_corrected / se_if))
  }, by = .(loss, learner, weighting)]
  claim = merge(claim, stability, by = c("loss", "learner", "weighting"), sort = FALSE)
  table = summary[, {
    others = .SD[!item %in% focal][order(-estimate)][1L]
    a2 = .SD[item == "A2"]
    d2 = .SD[item == "D2"]
    digits = if (identical(loss_name, "brier")) 5L else 4L
    list(A2 = interval_text(a2$estimate, a2$lower_if, a2$upper_if, digits),
      D2 = interval_text(d2$estimate, d2$lower_if, d2$upper_if, digits), largest_other_item = others$item,
      largest_other = interval_text(others$estimate, others$lower_if, others$upper_if, digits),
      A2_doubled = interval_text(a2$estimate, a2$lower_doubled, a2$upper_doubled, digits),
      D2_doubled = interval_text(d2$estimate, d2$lower_doubled, d2$upper_doubled, digits),
      largest_other_doubled = interval_text(others$estimate, others$lower_doubled, others$upper_doubled, digits))
  }, by = .(loss, learner, weighting)]
  list(summary = summary, comparisons = comparisons, fold_values = fold_values, claim = claim, table = table)
}
loco_main = loco_analysis("log_loss", delta_library)
delta_brier = min_importance * (crossfit((featureless - positive)^2)$estimate -
  crossfit(loco_losses$xgboost$brier[, "all_items"])$estimate)
loco_brier = loco_analysis("brier", delta_brier)
loco_summary = loco_main$summary
loco_comparisons = loco_main$comparisons
loco_fold_values = loco_main$fold_values
loco_claim = loco_main$claim
loco_table = loco_main$table

# ---- Validation against earlier outputs ----

validation = list()
add_check = function(check, value, tolerance = NA_real_, note = "") {
  validation[[length(validation) + 1L]] <<- data.table(check = check, value = value, tolerance = tolerance,
    passed = if (is.na(tolerance)) NA else value <= tolerance, note = note)
}
add_check("fold assignment of the article reproduced (rows differing)", 0, 0)
if (!quick) {
  stored_importance = fread(file.path(root, "analysis/shild/results/package_check/importance_xgboost.csv"))
  package_means = pfi_fold_items[repetition == 0L, .(mean_pfi = mean(pfi)), by = item]
  both = merge(package_means, stored_importance[, .(item = feature_group, stored = mean_importance)], by = "item")
  stopifnot(nrow(both) == length(items), !anyDuplicated(both$item))
  add_check("mean PFI per item, repetition 0 versus package_check.R (max abs difference)",
    max(abs(both$mean_pfi - both$stored)), 1e-12, "same fits and permutation seeds")
  stored_comparisons = fread(file.path(root, "analysis/shild/results/package_check/statement_a_comparisons.csv"))
  # Compare the same margins under the same rule. For the optional uniform sensitivity analysis the
  # reference run can have different multipliers, so translate its intervals to the selected scale.
  package_comparisons = pfi_runs[[1L]]$package_comparisons
  stopifnot(nrow(stored_comparisons) == 50L, !anyDuplicated(stored_comparisons, by = c("predictor", "versus")),
    all(stored_comparisons$se_factor %in% c(2, 3)))
  reference = stored_comparisons[, .(predictor, versus, s_estimate = estimate, s_se = se,
    s_lower = estimate + (lower - estimate) * .interval_factor(pair_r2, interval_rule) / se_factor,
    s_upper = estimate + (upper - estimate) * .interval_factor(pair_r2, interval_rule) / se_factor)]
  compare_margins = function(current) {
    stopifnot(nrow(current) == 50L, !anyDuplicated(current, by = c("predictor", "versus")))
    both = merge(current, reference, by = c("predictor", "versus"), all = TRUE)
    stopifnot(nrow(both) == 50L)
    max(abs(c(both$estimate - both$s_estimate, both$se - both$s_se,
      both$lower - both$s_lower, both$upper - both$s_upper)))
  }
  add_check("Statement (a), csdg_check() versus package_check.R (max abs difference)",
    compare_margins(package_comparisons), 1e-12, "50 paired comparisons")
  own = results_pfi$package$comparisons[claim == "statement_a"]
  add_check("Statement (a), independent intervals versus package_check.R (max abs difference)",
    compare_margins(own), 1e-12, "50 paired comparisons, same standard-error multipliers")
  primary_intervals = fread(file.path(root, "analysis/shild/results/claim_extensions/importance_learner_intervals.csv"))
  add_check("stronger claim, primary run: mean difference A2 - D2 versus claim_extensions.R (abs difference)",
    abs(results_pfi$article$summary_b$difference - primary_intervals[comparison == "A2 - D2", estimate]), 1e-12)
  add_check("stronger claim, primary run: undoubled lower limit versus claim_extensions.R (abs difference)",
    abs(results_pfi$article$summary_b$lower_single_se - primary_intervals[comparison == "A2 - D2", lower]), 1e-12)
  precise_reference = fread(file.path(root, "analysis/shild/results/package_check/stronger_claim_precise_summary.csv"))[
    n_permutations == 500L & startsWith(criterion, "defaults")]
  stopifnot(nrow(precise_reference) == 1L)
  add_check("order claim, 500 permutations: estimate and both limits versus package_check.R (max abs difference)",
    max(abs(unlist(results_pfi$precise_b[, .(difference, lower, upper)]) -
      unlist(precise_reference[, .(difference, lower, upper)]))), 1e-12)
  stored_loco = fread(file.path(root, "analysis/shild/results/claim_extensions/loco_fold_losses.csv"))
  for (learner_id in c("xgboost", "ridge_logistic")) {
    own = rbindlist(lapply(designs, function(design) {
      L = loco_losses[[learner_id]]$log_loss[, design]
      data.table(design = design, fold = seq_len(folds), log_loss = crossfit(L)$fold_values,
        weighted_log_loss = crossfit(L, survey_weight)$fold_values)
    }))
    both = merge(own, stored_loco[learner == learner_id, .(design, fold, s_log_loss = log_loss,
      s_weighted = weighted_log_loss)], by = c("design", "fold"))
    add_check(sprintf("LOCO fold losses of %s versus claim_extensions.R (max abs difference)", learner_id),
      max(abs(c(both$log_loss - both$s_log_loss, both$weighted_log_loss - both$s_weighted))), 1e-10,
      sprintf("%d design-fold pairs", nrow(both)))
  }
  add_check("fixed XGBoost fold losses versus tuning_check.R (max abs difference)",
    max(abs(tuned_configurations$xgb_fixed_log_loss - tuned_configurations$xgb_fixed_log_loss_tuning_check)), 1e-12)
  add_check("fixed XGBoost fold losses, repetition 0 versus the LOCO fits (max abs difference)",
    max(abs(original_performance[order(fold), loss] - tuned_configurations$xgb_fixed_log_loss)), 1e-12)
  add_check("tuned XGBoost refit with the recorded configuration versus tuning_check.R (max abs fold difference)",
    max(abs(tuned_configurations$xgb_tuned_log_loss - tuned_configurations$xgb_tuned_log_loss_tuning_check)), NA,
    "configurations recorded to 3 significant digits; random row and column subsampling")
  add_check("tuned random forest refit with the recorded configuration versus tuning_check.R (max abs fold difference)",
    max(abs(tuned_configurations$rf_tuned_log_loss - tuned_configurations$rf_tuned_log_loss_tuning_check)), NA,
    "sampling fraction recorded to 3 significant digits")
}
add_check("stacking weights nonnegative and summing to one (max deviation)",
  max(abs(rowSums(stacking[, paste0("weight_", members), with = FALSE]) - 1)), 1e-8)
validation = rbindlist(validation)
if (any(!validation$passed[!is.na(validation$tolerance)])) {
  print(validation[!is.na(tolerance) & !passed])
  stop("SHILD checks disagree. Verify that all earlier steps used the same installation and inputs.", call. = FALSE)
}

# ---- Judgments ----

lib = library_summary[weighting == "unweighted"]
lib_w = library_summary[weighting == "weighted"]
d_tuned = lib[learner == "xgboost_tuned", difference_estimate]
check_i = -d_tuned <= delta_library
library_members = c("xgboost_tuned", "ridge_logistic", "random_forest_tuned", "stack")
# A member whose log loss is undefined cannot have a lower loss than fixed XGBoost; its clipped loss is shown.
check_ii = all(lib[learner %in% library_members & log_loss_defined, difference_estimate] >= -delta_library)
curve50 = learning_curve[weighting == "unweighted" & fraction == 0.5]
curve75 = learning_curve[weighting == "unweighted" & fraction == 0.75]
check_iii = abs(curve50$minus_full_estimate) < delta_library
judgments = data.table(
  check = c("(i) fixed XGBoost within the smallest relevant difference of tuned XGBoost",
    "(ii) no library member or stacked ensemble lower by more than the smallest relevant difference",
    "(iii) learning curve: loss changes by less than the smallest relevant difference from 50% to 100%"),
  observation = c(
    sprintf("tuned minus fixed %s (refit); %s (tuning check)", fmt(d_tuned), fmt(tuning_check_difference$estimate)),
    paste(sprintf("%s %s%s", lib[learner %in% library_members, learner], fmt(lib[learner %in% library_members,
      difference_estimate]), ifelse(lib[learner %in% library_members, log_loss_defined], "",
      " (log loss undefined; clipped value)")), collapse = "; "),
    sprintf("50%% minus 100%%: %s; 75%% minus 100%%: %s", fmt(curve50$minus_full_estimate),
      fmt(curve75$minus_full_estimate))),
  smallest_relevant_difference = delta_library,
  met = c(check_i, check_ii, check_iii))
g2_supported = all(judgments$met)
# Statuses of the three checks from the observation-level 95% intervals of the loss differences (delta = smallest
# relevant difference). (i) and (ii), difference d of a learner minus fixed XGBoost: supported if the lower limit is at
# least -delta, contradicted if the upper limit lies below -delta, open otherwise; a member whose log loss is undefined
# cannot be lower and is not rated. (iii), change c from 50% to 100% of a training fold: supported if the interval lies
# within [-delta, delta], contradicted if it lies wholly outside, open otherwise. Procedure (G2) is supported only if all
# three are supported.
lower_status = function(lower, upper, delta) {
  if (lower >= -delta) "supported" else if (upper < -delta) "contradicted" else "open"
}
within_status = function(lower, upper, delta) {
  if (lower >= -delta && upper <= delta) "supported" else if (lower > delta || upper < -delta) "contradicted" else
    "open"
}
near_optimality_status = rbindlist(lapply(c("unweighted", "weighted"), function(w) {
  rows = library_summary[weighting == w & learner %in% library_members]
  members_rows = rows[, .(weighting = w, check = fifelse(learner == "xgboost_tuned", "(i)", "(ii)"), unit = learner,
    estimate = difference_estimate, lower_if = difference_lower_if, upper_if = difference_upper_if,
    lower_doubled = difference_lower_doubled, upper_doubled = difference_upper_doubled,
    status = fifelse(log_loss_defined, mapply(lower_status, difference_lower_if, difference_upper_if,
      MoreArgs = list(delta = delta_library)), "not rated (log loss undefined)"))]
  curve = learning_curve[weighting == w & fraction == 0.5]
  curve_row = data.table(weighting = w, check = "(iii)", unit = "50% minus 100% of a training fold",
    estimate = curve$minus_full_estimate, lower_if = curve$minus_full_lower_if, upper_if = curve$minus_full_upper_if,
    lower_doubled = curve$minus_full_lower_doubled, upper_doubled = curve$minus_full_upper_doubled,
    status = within_status(curve$minus_full_lower_if, curve$minus_full_upper_if, delta_library))
  # (ii) also covers tuned XGBoost as a member of the library.
  tuned_in_ii = copy(members_rows[unit == "xgboost_tuned"])[, check := "(ii)"]
  rbindlist(list(members_rows, tuned_in_ii, curve_row))
}))
near_optimality_status[, smallest_relevant_difference := delta_library]
check_statuses = near_optimality_status[weighting == "unweighted" & !startsWith(status, "not rated"),
  .(status = worst(status)), by = check]
g2_status = if (all(check_statuses$status == "supported")) "supported" else "open"
# Models (G6a) for revised Statement (b): the explained learner and every comparison learner admitted under log loss
# (within the tolerance, log loss defined in the fits with all items); their LOCO must also be defined in every refit.
admitted_learners = lib[learner %in% c("xgboost_tuned", "ridge_logistic", "random_forest_tuned") & admitted == TRUE,
  learner]
g6a_learners = c("xgboost", admitted_learners)
g6a_loco_defined = loco_probabilities[learner %in% g6a_learners, all(all_fits_outcome_at_bound == 0L)]
g6a = loco_claim[learner %in% g6a_learners]
g6a_status = if (g6a_loco_defined) worst(g6a[weighting == "weighted", content_if]) else "open"
g6a_status_unweighted = if (g6a_loco_defined) worst(g6a[weighting == "unweighted", content_if]) else "open"
g6a_brier_status = worst(loco_brier$claim[weighting == "weighted", content_if])
best = lib[learner != "featureless" & log_loss_defined][which.min(log_loss)]
g1_supported = lib[learner == "xgboost", log_loss] - best$log_loss <= delta_library

# ---- Aggregate outputs ----

fwrite(summary_a, file.path(output_dir, "pfi_statement_a_summary.csv"))
fwrite(summary_b, file.path(output_dir, "pfi_stronger_claim_summary.csv"))
fwrite(pfi_comparisons, file.path(output_dir, "pfi_comparisons.csv"))
fwrite(pfi_fits, file.path(output_dir, "pfi_fits.csv"))
fwrite(per_repetition, file.path(output_dir, "pfi_repetitions.csv"))
fwrite(pfi_performance, file.path(output_dir, "pfi_fold_losses.csv"))
fwrite(pfi_fold_items[repetition > 0L], file.path(output_dir, "pfi_fold_item_repeated_cv.csv"))
fwrite(library_summary, file.path(output_dir, "library_summary.csv"))
fwrite(library_folds, file.path(output_dir, "library_fold_losses.csv"))
fwrite(stacking, file.path(output_dir, "library_stacking_weights.csv"))
fwrite(tuned_configurations, file.path(output_dir, "library_tuned_configurations.csv"))
fwrite(learning_curve, file.path(output_dir, "learning_curve.csv"))
fwrite(judgments, file.path(output_dir, "near_optimality_checks.csv"))
fwrite(near_optimality_status, file.path(output_dir, "near_optimality_status.csv"))
fwrite(results_escalated$summary_a, file.path(output_dir, "pfi_escalation_summary.csv"))
fwrite(results_escalated$comparisons[claim == "statement_a"], file.path(output_dir, "pfi_escalation_comparisons.csv"))
fwrite(escalation_units, file.path(output_dir, "pfi_escalation_units.csv"))
fwrite(loco_summary, file.path(output_dir, "loco_summary.csv"))
fwrite(loco_comparisons, file.path(output_dir, "loco_comparisons.csv"))
fwrite(loco_claim, file.path(output_dir, "loco_claim.csv"))
fwrite(loco_table, file.path(output_dir, "loco_table.csv"))
fwrite(loco_fold_values, file.path(output_dir, "loco_fold_values.csv"))
fwrite(loco_probabilities, file.path(output_dir, "loco_probabilities.csv"))
fwrite(loco_bound_fits, file.path(output_dir, "loco_probability_0_fits.csv"))
fwrite(forest_seed_check, file.path(output_dir, "forest_seed_check.csv"))
fwrite(loco_brier$summary, file.path(output_dir, "loco_brier_summary.csv"))
fwrite(loco_brier$claim, file.path(output_dir, "loco_brier_claim.csv"))
fwrite(loco_brier$table, file.path(output_dir, "loco_brier_table.csv"))
fwrite(validation, file.path(output_dir, "validation.csv"))

options(width = 160L)
sink(file.path(output_dir, "round6_checks.txt"), split = TRUE)
cat(sprintf("SHILD round-6 checks (analysis/shild/round6_checks.R, mlr3autoiml %s)%s\n\n",
  packageVersion("mlr3autoiml"), if (quick) " -- QUICK TEST RUN, NOT FOR THE MANUSCRIPT" else ""))
cat(sprintf(paste("Interval rule: corrected resampled t interval with the standard error doubled%s; the Monte Carlo",
  "limit is one tenth of the doubled standard error.\n"), if (identical(interval_rule$mode, "graded"))
  ", tripled for a comparison of two items with pairwise R^2 >= .16 (graded factor)" else
  " for every comparison (--interval-factor=uniform)"))
cat(sprintf(paste("Smallest relevant difference (1%% of fixed XGBoost's improvement over the model without",
  "predictors): %s on the folds of the article (improvement %s), %s in %d x %d repeated cross-validation.\n"),
  fmt(delta_original, 5L), fmt(improvement_original, 5L), fmt(delta_repeated, 5L), n_repetitions, folds))
cat("\n== Statement (a): XGBoost relies mainly on self-rated health (A2) and depressiveness (D2) ==\n")
print(summary_a[, .(design, source, n_fits, mean_pfi_A2, mean_pfi_D2, largest_other_item, largest_other_mean_pfi,
  min_ratio_A2, min_ratio_D2)], digits = 4L)
print(summary_a[, .(source, weakest_A2 = sprintf("%s: %s", weakest_A2_versus, interval_text(weakest_A2_estimate,
  weakest_A2_lower, weakest_A2_upper)), weakest_D2 = sprintf("%s: %s", weakest_D2_versus,
  interval_text(weakest_D2_estimate, weakest_D2_lower, weakest_D2_upper)), n_comparisons_supported, max_mc_ratio,
  fits_margin_holds, n_fits, content, minimum_importance, stability, assessment)])
cat("\n== Stronger claim: self-rated health is the most important item (decisive comparison: A2 - D2) ==\n")
print(summary_b[, .(source, n_fits, difference = interval_text(difference, lower, upper),
  single_se = interval_text(difference, lower_single_se, upper_single_se), mc_se, mc_limit, mc_precision_met,
  fits_A2_leads, fits_fail, content, stability, assessment)])
esc = results_escalated$summary_a
esc_cmp = results_escalated$comparisons[claim == "statement_a"]
cat(sprintf(paste("\nMonte Carlo escalation of the primary design (%s): largest Monte Carlo ratio over the 50",
  "Statement (a) comparisons %s (before: %s); weakest %s; content %s; assessment %s.\n"), esc$source,
  formatC(esc$max_mc_ratio, digits = 3L, format = "f"), formatC(if (is.null(results_pfi$article)) NA_real_ else
  results_pfi$article$summary_a$max_mc_ratio, digits = 3L, format = "f"), paste(sprintf("%s - 2 x %s %s", esc_cmp[order(lower)][1:2, predictor],
  esc_cmp[order(lower)][1:2, versus], interval_text(esc_cmp[order(lower)][1:2, estimate], esc_cmp[order(lower)][1:2, lower],
  esc_cmp[order(lower)][1:2, upper])), collapse = "; "), esc$content, esc$assessment))
print(esc_cmp[order(-mc_se / mc_limit)][1:5, .(predictor, versus, estimate, lower, upper, mc_se, mc_limit,
  ratio = mc_se / mc_limit, status)], digits = 4L)
cat("\nPFI comparisons whose interval uses the factor 3 (pairwise R^2 >= .16):\n")
print(rbind(pfi_comparisons, results_escalated$comparisons)[se_factor == 3, .(source, claim, predictor, versus,
  pair_r2, estimate, lower, upper, status)], digits = 4L)
cat("\nEach repetition of the repeated cross-validation on its own (10 folds, interval rule):\n")
print(per_repetition[, .(repetition, a_weakest_A2_lower, a_weakest_D2_lower, a_fits_margin_holds, a_assessment,
  b = interval_text(b_difference, b_lower, b_upper), b_lower_single_se, b_fits_A2_leads, b_assessment)], digits = 4L)
cat("\n== Near-optimality checks for fixed XGBoost (D4 i-iii) ==\n")
print(library_summary[, .(learner, weighting, log_loss, difference = interval_text(difference_estimate,
  difference_lower_if, difference_upper_if), difference_doubled = interval_text(difference_estimate,
  difference_lower_doubled, difference_upper_doubled), retained_share, within_tolerance, log_loss_defined, admitted,
  n_probability_0, n_probability_1, n_outcome_at_bound)], digits = 5L)
cat(sprintf("Tuning check (AutoTuner fits): tuned minus fixed XGBoost %s.\n", interval_text(
  tuning_check_difference$estimate, tuning_check_difference$lower, tuning_check_difference$upper)))
cat("Stacking weights per outer fold:\n")
print(stacking, digits = 4L)
cat("Learning curve of fixed XGBoost:\n")
print(learning_curve[, .(weighting, fraction, mean_n_train, log_loss, change = interval_text(minus_full_estimate,
  minus_full_lower_if, minus_full_upper_if), change_doubled = interval_text(minus_full_estimate,
  minus_full_lower_doubled, minus_full_upper_doubled))], digits = 5L)
print(judgments)
cat(sprintf("Procedure (G2) assumption supported by checks (i)-(iii), point estimates: %s.\n", g2_supported))
cat("Statuses from the observation-level 95% intervals (smallest relevant difference",
  formatC(delta_library, digits = 5L, format = "f"), "):\n")
print(near_optimality_status[, .(weighting, check, unit, estimate = formatC(estimate, digits = 5L, format = "f"),
  interval = sprintf("[%s, %s]", formatC(lower_if, digits = 5L, format = "f"), formatC(upper_if, digits = 5L,
  format = "f")), status)])
cat(sprintf("Unweighted: (i) %s, (ii) %s, (iii) %s; procedure (G2) %s.\n", check_statuses[check == "(i)", status],
  check_statuses[check == "(ii)", status], check_statuses[check == "(iii)", status], g2_status))
cat(sprintf("Predictive performance (G1): best learner %s (%s); fixed XGBoost within %s: %s.\n", best$learner,
  fmt(best$log_loss), fmt(delta_library, 5L), g1_supported))
cat(sprintf("Weighted smallest relevant difference (1%% of the weighted improvement) for reference: %s.\n",
  fmt(delta_library_weighted, 5L)))
cat("\n== LOCO (D4 iv, D5) ==\n")
print(loco_probabilities)
print(loco_table)
print(loco_claim[, .(learner, weighting, delta, min_lower_if, closest = paste(closest_focal_if, "-", closest_other_if),
  content_if, min_lower_doubled, content_doubled, folds_both_exceed_every_other, stability)], digits = 4L)
cat("LOCO comparisons whose interval under the interval rule uses the factor 3 (pairwise R^2 >= .16):\n")
print(loco_comparisons[se_factor == 3, .(learner, weighting, focal, other, pair_r2, estimate, lower_doubled,
  upper_doubled)], digits = 4L)
cat(sprintf("Models (G6a), learners %s (LOCO defined in every refit: %s): weighted %s, unweighted %s.\n",
  paste(g6a_learners, collapse = ", "), g6a_loco_defined, g6a_status, g6a_status_unweighted))
cat("Fits in which an observed outcome received a predicted probability of exactly 0 (log loss undefined):\n")
print(loco_bound_fits)
cat("Tuned random forest with all items under further ranger seeds:\n")
print(forest_seed_check, digits = 5L)
cat(sprintf("\nBrier score as context (smallest relevant difference %s, 1%% of fixed XGBoost's improvement):\n",
  fmt(delta_brier, 6L)))
print(loco_brier$table)
print(loco_brier$claim[, .(learner, weighting, delta, min_lower_if, closest = paste(closest_focal_if, "-",
  closest_other_if), content_if, min_lower_doubled, content_doubled, folds_both_exceed_every_other, stability)],
  digits = 4L)
cat(sprintf("Brier score, weighted, learners with reduced designs: %s.\n", g6a_brier_status))
cat("\n== Validation ==\n")
print(validation)
runtime = as.numeric(difftime(Sys.time(), started, units = "mins"))
cat(sprintf("\nSummary written in %.1f minutes.\n", runtime))
sink()
writeLines(capture.output(sessionInfo()), file.path(output_dir, "sessionInfo.txt"))
