# Simulation: an out-of-design check of the interval rule and of the rule for dependent predictors, with a random
# forest, the lasso, and XGBoost, a continuous outcome, and 20 correlated predictors.
#
# The factor 2 of the doubled standard error and the rule for dependent predictors were set on the criteria simulation
# (ordinary least squares) and on the XGBoost designs of workflow_simulation_round6.R. The designs D, T, P, and D0 of
# this script check them with other learners and correlated predictors, and they also set the factor 3 and the cutoff
# .16 of the interval rule, so the rates of the interval rule there are in-sample. The cells D35, D45, Dpair and D and
# T at n = 300, 5,000, and 20,000 form the validation simulation of the frozen defaults (validation_plan.md), in
# designs that set no rule. Common to all: a continuous outcome with squared-error loss and held-out PFI, 20 standard
# normal predictors (pairwise correlation .5 unless stated), n = 1,000 unless stated, 10-fold cross-validation, and
# learners with fixed settings: a random forest (ranger: 500 trees, mtry 4, minimum node size 5), the lasso (glmnet,
# lambda.min from an inner 10-fold cross-validation), and XGBoost. Every claim is fixed (stated without selection) and
# sits at the boundary of its property:
#   * D (distinct predictors): y = X1 + X2 + bC X3 + e. "The learner relies mainly on X1 and X2" (factor 2) is at its
#     boundary when PFI(X1) = PFI(X2) = 2 PFI(X3); bC is tuned for each learner (--mode=tune). "The learner relies more
#     on X1 than on X2" is a tie between distinct predictors (pairwise R^2 .25).
#   * T (ties of correlated pairs): y = X1 + X2 + X3 + X4 + e, with X1 and X2 correlated .6 (R^2 .36, below the .50 of
#     the rule for dependent predictors) and X3 and X4 correlated .8 (R^2 .64, above it); all other pairs .5. The order
#     claims "X1 over X2" and "X3 over X4" are ties.
#   * D0 (control for the correlation): D with uncorrelated predictors (pairwise correlation 0); the tie "X1 over X2"
#     has R^2 0.
#   * D35 and D45: D with pairwise correlation .35 (R^2 .12, below the cutoff .16 of the factor 3) and .45 (R^2 .20).
#   * Dpair: D with pairwise correlation .5 except X1 and X2 (correlation .2, R^2 .04): the tie "X1 over X2" is judged
#     with the factor 2 among correlated predictors.
#   * P (one member of a dependent pair named): y = X1 + bB X2 + 1.5 X3 + e, with X1 and X2 correlated .8 (R^2 .64)
#     and all other pairs .5. "The learner relies mainly on X1 and X3" is at its boundary when PFI(X1) = 2 PFI(X2);
#     bB is tuned for each learner. The binding comparison is X1 against X2, a comparison between a named predictor and
#     an unnamed dependent predictor, which the narrow rule for dependent predictors exempts.
# By symmetry, X1 and X2 (and X3 and X4 in T) have the same learner-level PFI in D and T, so the ties are exact. The
# error variance gives a population R^2 of .5 (in D and P at the effect 1 / sqrt(2) of the tuned predictor).
# Learners: a random forest (ranger: 500 trees, mtry 4, minimum node size 5), the lasso (glmnet, lambda.min from an
# inner 10-fold cross-validation), and XGBoost with the settings of workflow_simulation_round6.R (100 rounds, maximum
# depth 3, learning rate 0.1, squared-error objective, one thread). Cells: D_ranger, D_lasso, T_ranger, T_lasso (the
# default cells; results/out_of_design/), and D_xgboost, T_xgboost, D0_xgboost, D0_lasso, P_xgboost, P_lasso, P_ranger
# (results/out_of_design/xgboost_and_design_p/); the validation cells D0_ranger, D35_*, D45_*, Dpair_*, and
# D_*_n<size>, T_*_n<size> (results/validation/out_of_design/; D_ranger_n5000 is defined but not run); and the cells
# of the validation of the final tie rule (validation_plan_tie_rule.md): TieA_*, TieB_*, and Lead_* with the random
# forest at n = 1,000 and XGBoost at n = 1,000 and 5,000 (20 independent predictors except the pair X1, X2; order claims
# within the pair and top-1 claims; results/validation/tie_rule_validation/); and the weak ties
# (validation_plan_weak_ties_comparator.md): WeakA_* and WeakB_* with XGBoost at n = 1,000 and 5,000 (the tied pair X3,
# X4 at ranks 3 and 4; results/validation/weak_ties_comparator/).
# The decision functions come from workflow_simulation_round6.R. The current rule evaluates a related pair
# by mirrored twofold comparisons for an order or top-k claim. The lasso leaves each affected comparison open.
# The frozen validation rule (threshold .50) is tabulated separately. Verification compares the fixed-permutation
# statuses with csdg_check() in mlr3autoiml 0.4.1. See escalation_sensitivity.R for the separate escalation check.
# Held-out PFI uses the exact loss matrix of each test fold: for a test fold of m cases and predictor j, the learner
# predicts the m x m cases (i, l) with x_ij replaced by x_lj; the loss of any permutation is an average over this
# matrix, and the 20 and 500 permutations are drawn from it (the script checks this against direct prediction). At
# n = 20,000 (test folds of 2,000), the same permutations are evaluated directly.
# Truth: for the random forest and XGBoost, the PFI of fits on 0.9 n independent cases, each evaluated on 20,000
# independent test cases (one permutation per predictor), averaged over 600 (random forest) and 1,000 (XGBoost) fits;
# for the lasso, the population PFI of each fitted model, 2 beta_j^2 + 2 beta_j (Sigma (b - beta))_j, averaged over
# 4,000 fits (1,000 at n = 20,000).
# Reported per claim: the share of analyses in which the claim was met with the corrected interval undoubled and
# doubled (interval beyond 0), with the content property (doubled interval, smallest relevant difference, precision
# rule), and under all defaults, without and with the rule for dependent predictors (narrow variant; in P also the
# broad variant, which makes every comparison between dependent predictors open); the standard-error factor needed
# for a share of .025 at the boundary; and for every comparison the ratio of the corrected to the empirical variance.
#
# Only aggregate tables and the session information are written. Usage (from the repository root; the second group
# adds --cells=D_xgboost,T_xgboost,D0_xgboost,D0_lasso,P_xgboost,P_lasso,P_ranger and
# --output-dir=analysis/simulation/results/out_of_design/xgboost_and_design_p to each line):
#   Rscript analysis/simulation/out_of_design_simulation.R --mode=tune --workers=4     # tunes bC or bB (ood_tuning.csv)
#   Rscript analysis/simulation/out_of_design_simulation.R --mode=timing --workers=4    # times 4 replications per cell
#   Rscript analysis/simulation/out_of_design_simulation.R --workers=4 --cache-dir=<folder outside the repository>
#   Rscript analysis/simulation/out_of_design_simulation.R --mode=verify
#   Rscript analysis/simulation/out_of_design_simulation.R --quick                     # smoke test
# Options: --replications (default 300), --cells=<cell ids, comma-separated; default D_ranger,D_lasso,T_ranger,
# T_lasso>, --store-comparisons (keeps every comparison of every claim in the cache), --root, --output-dir. --mode=tune
# tunes the D and P cells among --cells.

Sys.setenv(OMP_NUM_THREADS = "1")
suppressPackageStartupMessages({
  library(data.table)
  library(parallel)
  library(ranger)
  library(glmnet)
  library(xgboost)
})

args = commandArgs(trailingOnly = TRUE)
arg_value = function(name, default = NULL) {
  hit = grep(paste0("^--", name, "="), args, value = TRUE)
  if (length(hit)) sub(paste0("^--", name, "="), "", hit[[1L]]) else default
}
quick = "--quick" %in% args
# --store-comparisons keeps all comparisons of the first and the final check of every claim, with the pairwise R^2 of
# the compared predictors in the analysis data, so that variants of the rules can be evaluated from the cache. It does
# not change a decision. Separate caches preserve both output formats.
store_comparisons = "--store-comparisons" %in% args
mode = arg_value("mode", "run")
workers = as.integer(arg_value("workers", "1"))
root = normalizePath(arg_value("root", "."), mustWork = TRUE)
output_dir = arg_value("output-dir", file.path(root, "analysis/simulation/results/out_of_design"))
if (quick) output_dir = paste0(output_dir, "_quick")
cache_dir = arg_value("cache-dir", file.path(tempdir(), "out_of_design_cache"))
if (quick) cache_dir = paste0(cache_dir, "_quick")
cell_filter = arg_value("cells")
stopifnot(mode %in% c("run", "tune", "truth", "timing", "verify", "none"), workers >= 1L)
# The threshold also affects the Monte Carlo precision check and enters each cache key.
dependence_r2 = as.numeric(arg_value("dependence-r2", "0.16"))
stopifnot(dependence_r2 > 0, dependence_r2 <= 1)

# ---- Rules of mlr3autoiml 0.4.1 (functions of workflow_simulation_round6.R) ----

rules = new.env()
rules$commandArgs = function(trailingOnly = FALSE) c("--mode=none", paste0("--root=", root),
  paste0("--dependence-r2=", dependence_r2))
sys.source(file.path(root, "analysis/simulation/workflow_simulation_round6.R"), envir = rules)
check_claim = rules$check_claim
proportion = rules$proportion
factor_summary = rules$factor_summary
q_level = rules$q_level
rule_settings = rules$settings
if (quick) rule_settings$bootstrap = 200L
rules$settings = rule_settings

settings = list(
  seed = 20261118L,
  n = 1000L,
  folds = 10L,
  p = 20L,
  rho = 0.5,
  replications = as.integer(arg_value("replications", if (quick) "4" else "300")),
  permutations = rule_settings$permutations, # 20
  permutations_next = rule_settings$permutations_next, # 500
  num_trees = if (quick) 100L else 500L,
  mtry = 4L,
  min_node_size = 5L,
  inner_folds = 10L,
  truth_fits_ranger = if (quick) 20L else 600L,
  truth_fits_lasso = if (quick) 100L else 4000L,
  truth_fits_xgboost = if (quick) 20L else 1000L,
  tune_fits_ranger = if (quick) 20L else 300L,
  tune_fits_lasso = if (quick) 100L else 2000L,
  tune_fits_xgboost = if (quick) 20L else 500L,
  xgb_params = list(objective = "reg:squarederror", max_depth = 3L, eta = 0.1, subsample = 1, colsample_bytree = 1,
    nthread = 1L),
  nrounds = 100L,
  tune_steps = if (quick) 2L else 4L,
  truth_test_n = if (quick) 5000L else 20000L,
  population_r2 = 0.5,
  bootstrap_seed = 20261119L
)
predictors = paste0("X", seq_len(settings$p))
p = settings$p

# ---- Scenarios ----

# Designs of the validation of the final tie rule (validation_plan_tie_rule.md, after the validation simulation):
# independent predictors except the pair X1, X2 (correlation .55 in TieA and Lead, .71 in TieB); y = Xb + e with
# b = (1, 1, 0.5, 0.25, 0.25, 0, ...) in TieA and TieB and b1 tuned in Lead (PFI(X1) = 3 PFI(X2)).
tie_designs = c("TieA", "TieB", "Lead")
# Weak ties (validation_plan_weak_ties_comparator.md): the tied pair X3, X4 at ranks 3 and 4, b = (1, 0.6, 0.3, 0.3,
# 0.25, 0, ...), independent predictors except the pair (correlation .55 in WeakA, .71 in WeakB).
weak_designs = c("WeakA", "WeakB")
# Correlation matrix: pairwise .5, with the pairs of T raised to .6 and .8 and the pair X1, X2 of P to .8 (positive
# definite: the smallest eigenvalue of the equicorrelation matrix is .5).
correlation_of = function(scenario) {
  S = matrix(settings$rho, p, p, dimnames = list(predictors, predictors))
  diag(S) = 1
  if (scenario == "T") {
    S["X1", "X2"] = S["X2", "X1"] = 0.6
    S["X3", "X4"] = S["X4", "X3"] = 0.8
  }
  if (scenario == "P") S["X1", "X2"] = S["X2", "X1"] = 0.8
  if (scenario == "D0") S = diag(p) + 0 * S
  # Validation designs (validation_plan.md): D with pairwise correlation .35 or .45, and D with pairwise correlation .5
  # except X1 and X2 (correlation .2).
  if (scenario %in% c("D35", "D45")) {
    S = matrix(if (scenario == "D35") 0.35 else 0.45, p, p)
    diag(S) = 1
  }
  if (scenario == "Dpair") S[1L, 2L] = S[2L, 1L] = 0.2
  # Added after the validation (addendum of validation_plan.md): D with pairwise correlation .374 (R^2 .14).
  if (scenario == "D14") {
    S = matrix(0.374, p, p)
    diag(S) = 1
  }
  if (scenario %in% tie_designs) {
    S = diag(p)
    S[1L, 2L] = S[2L, 1L] = if (scenario == "TieB") 0.71 else 0.55
  }
  if (scenario %in% weak_designs) {
    S = diag(p)
    S[3L, 4L] = S[4L, 3L] = if (scenario == "WeakB") 0.71 else 0.55
  }
  dimnames(S) = list(predictors, predictors)
  S
}
# Designs of the type D: y = X1 + X2 + bC X3 + e, with the claims of D.
d_type = c("D", "D0", "D35", "D45", "Dpair", "D14")
# Effects; b_C is the tuned effect (bC of X3 in D, bB of X2 in P).
effects_of = function(scenario, b_C = NA_real_) {
  b = setNames(numeric(p), predictors)
  if (scenario %in% d_type) b[c("X1", "X2", "X3")] = c(1, 1, b_C)
  if (scenario == "T") b[c("X1", "X2", "X3", "X4")] = 1
  if (scenario == "P") b[c("X1", "X2", "X3")] = c(1, b_C, 1.5)
  if (scenario %in% tie_designs) b[c("X1", "X2", "X3", "X4", "X5")] = c(if (scenario == "Lead") b_C else 1, 1, 0.5,
    0.25, 0.25)
  if (scenario %in% weak_designs) b[c("X1", "X2", "X3", "X4", "X5")] = c(1, 0.6, 0.3, 0.3, 0.25)
  b
}
# Error standard deviation: population R^2 of .5 (for D and P at the tuned effect 1 / sqrt(2), the boundary value of
# least squares for uncorrelated predictors; for Lead at b1 = sqrt(3), the least-squares value of the ratio 3).
error_sd_of = function(scenario) {
  S = correlation_of(scenario)
  b = effects_of(scenario, if (scenario == "Lead") sqrt(3) else 1 / sqrt(2))
  sqrt(drop(t(b) %*% S %*% b) * (1 - settings$population_r2) / settings$population_r2)
}
scenarios = data.table(scenario = c("D", "T", "P", "D0", "D35", "D45", "Dpair", "D14", tie_designs, weak_designs),
  index = c(1:7, 17L, 31:33, 41:42))
scenarios[, error_sd := vapply(scenario, error_sd_of, numeric(1L))]
chol_of = setNames(lapply(scenarios$scenario, function(s) chol(correlation_of(s))), scenarios$scenario)
stopifnot(all(vapply(scenarios$scenario, function(s) min(eigen(correlation_of(s), only.values = TRUE)$values),
  numeric(1L)) > 0))
index_of = function(scenario_id) scenarios$index[match(scenario_id, scenarios$scenario)]
error_sd_for = function(scenario_id) scenarios$error_sd[match(scenario_id, scenarios$scenario)]

# xgboost_tuned (added after the validation): XGBoost tuned by random search inside each training fold (tuned_search).
learners_all = c("ranger", "lasso", "xgboost", "xgboost_tuned")
tuned_search = list(configurations = 10L, inner_folds = 3L, nrounds = c(50L, 500L), eta = c(0.01, 0.3),
  max_depth = c(2L, 8L), min_child_weight = c(1, 50), subsample = c(0.5, 1), colsample_bytree = c(0.5, 1))
learner_index = function(learner) match(learner, learners_all)

# Tuned effects from --mode=tune: bC of D (PFI(X1) = PFI(X2) = 2 PFI(X3)) and bB of P (PFI(X1) = 2 PFI(X2)), for the
# learner fitted on 900 cases. Read from results/out_of_design/ood_tuning.csv (D_ranger, D_lasso; columns learner,
# step, b_C, ..., b_C_next), results/out_of_design/xgboost_and_design_p/ood_tuning.csv (columns scenario, learner,
# step, b_tuned, ..., b_tuned_next), and the tuning file of --output-dir, which takes precedence.
tuning_file = file.path(output_dir, "ood_tuning.csv")
# Tuning files without a column n are for n = 1,000.
read_tuning = function(file) {
  if (!file.exists(file)) return(NULL)
  tuning = fread(file)
  if (!"scenario" %in% names(tuning)) tuning[, `:=`(scenario = "D", b_tuned_next = b_C_next)]
  if (!"n" %in% names(tuning)) tuning[, n := 1000L]
  tuning[, .SD[which.max(step)], by = .(scenario, learner, n)][, .(scenario, learner, n, value = b_tuned_next)]
}
tuned = rbindlist(lapply(unique(c(tuning_file, file.path(root, "analysis/simulation/results/out_of_design",
  c("ood_tuning.csv", "xgboost_and_design_p/ood_tuning.csv")))), read_tuning))
tuned = unique(tuned, by = c("scenario", "learner", "n"))
tuned_value = function(scenario, learner, n = 1000L) {
  if (scenario %in% c("T", "TieA", "TieB", weak_designs)) return(NA_real_)
  # The tuned XGBoost cells are about ties, which are exact for any bC; they use bC of the fixed XGBoost.
  if (identical(learner, "xgboost_tuned")) learner = "xgboost"
  hit = tuned$value[tuned$scenario == scenario & tuned$learner == learner & tuned$n == n]
  if (length(hit)) hit[[1L]] else NA_real_
}

claims_of = function(scenario, learner = NULL) {
  if (identical(learner, "xgboost_tuned")) {
    out = claims_of(scenario)
    return(out[vapply(out, function(cl) identical(cl$kind, "order"), logical(1L))])
  }
  # Weak ties: the order claims X3 over X4 and X4 over X3.
  if (scenario %in% weak_designs) {
    return(list(O34 = list(kind = "order", first = "X3", second = "X4"),
      O43 = list(kind = "order", first = "X4", second = "X3")))
  }
  # Tie-rule validation: the order claims X1 over X2 and X2 over X1, and the top-1 claims for X1 and for X2.
  if (scenario %in% tie_designs) {
    return(list(O12 = list(kind = "order", first = "X1", second = "X2"),
      O21 = list(kind = "order", first = "X2", second = "X1"),
      T1 = list(kind = "top_k", predictors = "X1"),
      T2 = list(kind = "top_k", predictors = "X2")))
  }
  if (scenario == "P") {
    return(list(R_pair = list(kind = "relies_mainly", predictors = c("X1", "X3"), factor = rule_settings$factor)))
  }
  if (scenario == "D0") {
    return(list(R = list(kind = "relies_mainly", predictors = c("X1", "X2"), factor = rule_settings$factor),
      O_r0 = list(kind = "order", first = "X1", second = "X2"),
      O_r0_reversed = list(kind = "order", first = "X2", second = "X1")))
  }
  if (scenario %in% d_type) {
    # The tie X1 over X2, named by its population R^2.
    tie = c(D = "O_r25", D35 = "O_r12", D45 = "O_r20", Dpair = "O_r04", D14 = "O_r14")[[scenario]]
    setNames(list(list(kind = "relies_mainly", predictors = c("X1", "X2"), factor = rule_settings$factor),
      list(kind = "order", first = "X1", second = "X2"), list(kind = "order", first = "X2", second = "X1")),
      c("R", tie, paste0(tie, "_reversed")))
  } else {
    list(O_r36 = list(kind = "order", first = "X1", second = "X2"),
      O_r36_reversed = list(kind = "order", first = "X2", second = "X1"),
      O_r64 = list(kind = "order", first = "X3", second = "X4"),
      O_r64_reversed = list(kind = "order", first = "X4", second = "X3"))
  }
}
needed_predictors = function(scenario, learner = NULL) {
  if (identical(learner, "xgboost_tuned")) return(c("X1", "X2"))
  if (scenario %in% weak_designs) return(c("X3", "X4"))
  if (scenario %in% c(d_type, "P", tie_designs)) predictors else c("X1", "X2", "X3", "X4")
}
# Comparisons for the calibration of the interval: first - factor * second, with its true difference.
comparisons_of = function(scenario, learner = NULL) {
  if (identical(learner, "xgboost_tuned")) return(list(c("X1", "X2", 1)))
  if (scenario == "P") return(list(c("X1", "X2", 2), c("X3", "X2", 2), c("X1", "X4", 2)))
  if (scenario %in% weak_designs) return(list(c("X3", "X4", 1), c("X3", "X4", 2), c("X4", "X3", 2)))
  # Tie-rule validation: the order comparison, the two ratio comparisons of the pair, and X1 against X3.
  if (scenario %in% tie_designs) return(list(c("X1", "X2", 1), c("X1", "X2", 2), c("X2", "X1", 2), c("X1", "X3", 1)))
  if (scenario %in% d_type) {
    list(c("X1", "X2", 1), c("X1", "X3", 2), c("X2", "X3", 2), c("X1", "X4", 2))
  } else {
    list(c("X1", "X2", 1), c("X3", "X4", 1))
  }
}
# Cells with a fixed index (it enters the seeds of the true values).
cells = data.table(scenario = c("D", "D", "T", "T", "D", "T", "P", "P", "P", "D0", "D0", "D0"),
  learner = c("ranger", "lasso", "ranger", "lasso", "xgboost", "xgboost", "ranger", "lasso", "xgboost", "ranger",
    "lasso", "xgboost"), index = 1:12)
cells[, cell := paste0(scenario, "_", learner)]
# Cells of the validation simulation (validation_plan.md), indices 13 to 37: the designs D35, D45, and Dpair at
# n = 1,000, and D and T at n = 300, 5,000, and 20,000 (cell suffix _n<size>).
# The learners of the plan (fixed list: the cell index enters the cache keys and the seeds of the true values).
plan_learners = c("ranger", "lasso", "xgboost")
validation_cells = rbind(
  CJ(scenario = c("D35", "D45", "Dpair"), learner = plan_learners, sorted = FALSE),
  CJ(scenario = c("D", "T"), learner = plan_learners, n = 300L, sorted = FALSE),
  data.table(scenario = c("D", "D", "T", "T", "T", "D"), learner = c("lasso", "xgboost", "lasso", "xgboost", "ranger",
    "ranger"), n = 5000L),
  CJ(scenario = c("D", "T"), learner = c("lasso", "xgboost"), n = 20000L, sorted = FALSE),
  fill = TRUE)
validation_cells[is.na(n), n := 1000L]
validation_cells[, `:=`(index = 12L + seq_len(.N), cell = fifelse(n == 1000L, paste0(scenario, "_", learner),
  sprintf("%s_%s_n%d", scenario, learner, n)))]
stopifnot(nrow(validation_cells) == 25L)
# Cells added after the validation simulation (addendum of validation_plan.md), indices 38 to 43: P, D35, and Dpair
# with XGBoost and the lasso at n = 5,000.
added_cells = data.table(scenario = rep(c("P", "D35", "Dpair"), each = 2L), learner = c("xgboost", "lasso"),
  n = 5000L, index = 38:43)
added_cells[, cell := sprintf("%s_%s_n%d", scenario, learner, n)]
# Second extension of the addendum, indices 44 to 52: D14 with XGBoost and the lasso at n = 1,000 and 5,000; the lasso
# at n = 20,000 for D35, Dpair, and D14; the tuned XGBoost for the ties of D0 and Dpair at n = 1,000.
added_cells_2 = data.table(scenario = c("D14", "D14", "D14", "D14", "D35", "Dpair", "D14", "D0", "Dpair"),
  learner = c("xgboost", "lasso", "xgboost", "lasso", "lasso", "lasso", "lasso", "xgboost_tuned", "xgboost_tuned"),
  n = c(1000L, 1000L, 5000L, 5000L, 20000L, 20000L, 20000L, 1000L, 1000L), index = 44:52)
added_cells_2[, cell := fifelse(n == 1000L, paste0(scenario, "_", learner), sprintf("%s_%s_n%d", scenario, learner,
  n))]
added_cells = rbind(added_cells, added_cells_2)
# Cells of the tie-rule validation (validation_plan_tie_rule.md), indices 61 to 69: TieA, TieB, and Lead with the
# random forest at n = 1,000 and XGBoost at n = 1,000 and 5,000.
tie_cells = data.table(scenario = rep(tie_designs, each = 3L), learner = rep(c("ranger", "xgboost", "xgboost"), 3L),
  n = rep(c(1000L, 1000L, 5000L), 3L), index = 61:69)
tie_cells[, cell := fifelse(n == 1000L, paste0(scenario, "_", learner), sprintf("%s_%s_n%d", scenario, learner, n))]
# Cells of the weak ties (validation_plan_weak_ties_comparator.md), indices 71 to 74: WeakA and WeakB with XGBoost at
# n = 1,000 and 5,000.
weak_cells = data.table(scenario = rep(weak_designs, each = 2L), learner = "xgboost", n = rep(c(1000L, 5000L), 2L),
  index = 71:74)
weak_cells[, cell := fifelse(n == 1000L, paste0(scenario, "_", learner), sprintf("%s_%s_n%d", scenario, learner, n))]
cells = rbind(cells, validation_cells[, .(scenario, learner, index, cell)], added_cells[, .(scenario, learner, index,
  cell)], tie_cells[, .(scenario, learner, index, cell)], weak_cells[, .(scenario, learner, index, cell)])
n_of_cell = setNames(c(rep(settings$n, 12L), validation_cells$n, added_cells$n, tie_cells$n, weak_cells$n), cells$cell)
cell_filter = cell_filter %||% "D_ranger,D_lasso,T_ranger,T_lasso"
cells = cells[match(strsplit(cell_filter, ",")[[1L]], cell)]
stopifnot(!anyNA(cells$cell))

# ---- Data, learners, and held-out PFI ----

simulate_x = function(n, scenario) {
  x = matrix(rnorm(n * p), n) %*% chol_of[[scenario]]
  colnames(x) = predictors
  x
}
# Index of the samples of a design and sample size in the seeds: the scenario index at n = 1,000, 8 to 13 for D and T
# at n = 300, 5,000, and 20,000, and 14 to 16 for P, D35, and Dpair at n = 5,000 (added after the validation).
sample_index = function(scenario, n) {
  if (n == settings$n) return(index_of(scenario))
  7L + match(paste(scenario, n), c("D 300", "T 300", "D 5000", "T 5000", "D 20000", "T 20000", "P 5000", "D35 5000",
    "Dpair 5000", "D14 1000", "D14 5000", "D35 20000", "Dpair 20000", "D14 20000"))
}
# Seeds of the tie-rule validation (validation_plan_tie_rule.md), all between 9.2e8 and 1.01e9: samples
# s0 + 9e8 + 1e6 d + 1e5 m (+ replication), fits and permutations s0 + 9.1e8 + 1e7 L + 1e6 d + 1e5 m (+ 100
# replication), truth s0 + 9.7e8 + 1e6 L + 1e5 m (+ fit), tuning s0 + 9.8e8 + 1e6 L + 1e5 m (+ fit), with design d,
# sample-size index m (1 for n = 1,000, 2 for 5,000), and learner index L.
tie_seed = function(kind, scenario, n, learner = NULL) {
  d = match(scenario, tie_designs)
  m = match(n, c(1000L, 5000L))
  stopifnot(!is.na(d), !is.na(m))
  if (kind == "sample") return(settings$seed + 900000000L + 1000000L * d + 100000L * m)
  L = learner_index(learner)
  if (kind == "fit") return(settings$seed + 910000000L + 10000000L * L + 1000000L * d + 100000L * m)
  settings$seed + c(truth = 970000000L, tune = 980000000L)[[kind]] + 1000000L * L + 100000L * m
}
# Seeds of the weak ties (validation_plan_weak_ties_comparator.md): samples s0 + 1.02e9 + 1e6 d + 1e5 m (+ replication),
# fits and permutations s0 + 1.03e9 + 1e7 L + 1e6 d + 1e5 m (+ 100 replication).
weak_seed = function(kind, scenario, n, learner = NULL) {
  d = match(scenario, weak_designs)
  m = match(n, c(1000L, 5000L))
  stopifnot(!is.na(d), !is.na(m))
  if (kind == "sample") return(settings$seed + 1020000000L + 1000000L * d + 100000L * m)
  settings$seed + 1030000000L + 10000000L * learner_index(learner) + 1000000L * d + 100000L * m
}
# Samples of a replication: the predictors and errors are common to the learners (and, for D, to every bC).
draw_sample = function(scenario, replication, n = settings$n) {
  set.seed(if (scenario %in% tie_designs) tie_seed("sample", scenario, n) + replication else
    if (scenario %in% weak_designs) weak_seed("sample", scenario, n) + replication else
    settings$seed + 100000L * sample_index(scenario, n) + replication)
  x = simulate_x(n, scenario)
  e = rnorm(n)
  fold = sample(rep_len(seq_len(settings$folds), n))
  list(x = x, e = e, fold = fold)
}
outcome_of = function(x, e, scenario, b_C) drop(x %*% effects_of(scenario, b_C)) + error_sd_for(scenario) * e

fit_learner = function(learner, x, y, seed) {
  if (learner == "xgboost_tuned") {
    # Random search (tuned_search): configurations drawn uniformly (eta and min_child_weight on the log scale),
    # chosen by the mean squared error of an inner cross-validation, and refitted on the whole training fold.
    ts = tuned_search
    set.seed(seed)
    k = ts$configurations
    configs = data.frame(nrounds = sample(ts$nrounds[[1L]]:ts$nrounds[[2L]], k, replace = TRUE),
      eta = exp(runif(k, log(ts$eta[[1L]]), log(ts$eta[[2L]]))),
      max_depth = sample(ts$max_depth[[1L]]:ts$max_depth[[2L]], k, replace = TRUE),
      min_child_weight = exp(runif(k, log(ts$min_child_weight[[1L]]), log(ts$min_child_weight[[2L]]))),
      subsample = runif(k, ts$subsample[[1L]], ts$subsample[[2L]]),
      colsample_bytree = runif(k, ts$colsample_bytree[[1L]], ts$colsample_bytree[[2L]]))
    inner = sample(rep_len(seq_len(ts$inner_folds), nrow(x)))
    params_of = function(i) list(objective = "reg:squarederror", eta = configs$eta[[i]],
      max_depth = configs$max_depth[[i]], min_child_weight = configs$min_child_weight[[i]],
      subsample = configs$subsample[[i]], colsample_bytree = configs$colsample_bytree[[i]], nthread = 1L)
    inner_loss = vapply(seq_len(k), function(i) mean(vapply(seq_len(ts$inner_folds), function(f) {
      model = xgb.train(params = params_of(i), data = xgb.DMatrix(x[inner != f, , drop = FALSE],
        label = y[inner != f], nthread = 1L), nrounds = configs$nrounds[[i]], verbose = 0)
      mean((y[inner == f] - predict(model, xgb.DMatrix(x[inner == f, , drop = FALSE], nthread = 1L)))^2)
    }, numeric(1L))), numeric(1L))
    best = which.min(inner_loss)
    return(xgb.train(params = params_of(best), data = xgb.DMatrix(x, label = y, nthread = 1L),
      nrounds = configs$nrounds[[best]], verbose = 0))
  }
  if (learner == "xgboost") {
    return(xgb.train(params = settings$xgb_params, data = xgb.DMatrix(x, label = y, nthread = 1L),
      nrounds = settings$nrounds, verbose = 0))
  }
  if (learner == "ranger") {
    ranger(x = x, y = y, num.trees = settings$num_trees, mtry = settings$mtry, min.node.size = settings$min_node_size,
      num.threads = 1L, seed = seed)
  } else {
    set.seed(seed)
    foldid = sample(rep_len(seq_len(settings$inner_folds), nrow(x)))
    fit = cv.glmnet(x, y, alpha = 1, foldid = foldid)
    beta = as.numeric(coef(fit, s = "lambda.min"))
    list(intercept = beta[[1L]], beta = setNames(beta[-1L], colnames(x)))
  }
}
predict_learner = function(learner, model, x) {
  if (learner %in% c("xgboost", "xgboost_tuned")) return(predict(model, xgb.DMatrix(x, nthread = 1L)))
  if (learner == "ranger") predict(model, x, num.threads = 1L)$predictions else
    drop(model$intercept + x %*% model$beta)
}
# Loss matrix of a test fold for predictor j: pair_loss[i, l] is the squared error of case i with x_ij replaced by x_lj.
pair_loss_matrix = function(learner, model, x_test, y_test, prediction, j) {
  m = nrow(x_test)
  if (learner == "lasso") {
    residual = y_test - prediction
    change = model$beta[[j]] * outer(rep(1, m), x_test[, j]) - model$beta[[j]] * x_test[, j]
    return((residual - change)^2)
  }
  copies = x_test[rep.int(seq_len(m), m), , drop = FALSE]
  copies[, j] = rep(x_test[, j], each = m)
  matrix((rep.int(y_test, m) - predict_learner(learner, model, copies))^2, m)
}

# Held-out PFI of the 10 fits with `total` permutations per fold and predictor, drawn from the loss matrices; the
# first `settings$permutations` give the initial result. For test folds larger than `total` cases (n = 20,000), the
# same permutations are evaluated directly (the same estimator: the loss matrix only precomputes the m^2 values that
# the permutations sample); the lasso uses its exact linear form, and the random forest and XGBoost predict the
# permuted copies, the further permutations only when a claim calls for them (`extended` is then computed on first
# use, with the same values as if computed at once).
cross_validated_pfi = function(learner, x, y, fold, which, seed) {
  K = settings$folds
  total = settings$permutations_next
  first = settings$permutations
  raw = array(NA_real_, c(K, length(which), total), dimnames = list(NULL, which, NULL))
  loss = loss_baseline = numeric(K)
  n_test = integer(K)
  pending = list()
  for (k in seq_len(K)) {
    test = which(fold == k)
    m = length(test)
    model = fit_learner(learner, x[-test, , drop = FALSE], y[-test], seed + k)
    x_test = x[test, , drop = FALSE]
    y_test = y[test]
    prediction = predict_learner(learner, model, x_test)
    loss[[k]] = mean((y_test - prediction)^2)
    loss_baseline[[k]] = mean((y_test - mean(y[-test]))^2)
    set.seed(seed + 1000L * k)
    for (i in seq_along(which)) {
      j = which[[i]]
      if (m <= total) {
        pair_loss = pair_loss_matrix(learner, model, x_test, y_test, prediction, j)
        perms = replicate(total, sample.int(m))
        raw[k, i, ] = colMeans(matrix(pair_loss[cbind(rep.int(seq_len(m), total), as.vector(perms))], m)) - loss[[k]]
      } else if (learner == "lasso") {
        perms = replicate(total, sample.int(m))
        residual = y_test - prediction
        change = model$beta[[j]] * matrix(x_test[as.vector(perms), j], m) - model$beta[[j]] * x_test[, j]
        raw[k, i, ] = colMeans((residual - change)^2) - loss[[k]]
      } else {
        perms = replicate(total, sample.int(m))
        raw[k, i, seq_len(first)] = permuted_losses(learner, model, x_test, y_test, j, perms[, seq_len(first),
          drop = FALSE]) - loss[[k]]
        pending[[length(pending) + 1L]] = list(k = k, i = i, j = j, perms = perms[, -seq_len(first), drop = FALSE],
          model = model, x_test = x_test, y_test = y_test, loss = loss[[k]])
      }
    }
    n_test[[k]] = m
  }
  cv = function(repetitions) {
    r = raw[, , seq_len(repetitions), drop = FALSE]
    list(P = apply(r, c(1L, 2L), mean), raw = r, loss = loss, loss_baseline = loss_baseline, n_test = n_test,
      n_train = length(y) - n_test, cor = cor(x), folds = K)
  }
  out = new.env()
  out$initial = cv(first)
  if (!length(pending)) {
    out$extended = cv(total)
  } else {
    delayedAssign("extended", {
      for (task in pending) raw[task$k, task$i, -seq_len(first)] = permuted_losses(learner, task$model, task$x_test,
        task$y_test, task$j, task$perms) - task$loss
      cv(total)
    }, assign.env = out)
  }
  out
}
# Mean squared error of the test cases after permuting predictor j, for each column of `perms` (in blocks of 50).
permuted_losses = function(learner, model, x_test, y_test, j, perms) {
  m = nrow(x_test)
  unlist(lapply(split(seq_len(ncol(perms)), ceiling(seq_len(ncol(perms)) / 50)), function(block) {
    copies = x_test[rep.int(seq_len(m), length(block)), , drop = FALSE]
    copies[, j] = x_test[as.vector(perms[, block, drop = FALSE]), j]
    colMeans(matrix((rep.int(y_test, length(block)) - predict_learner(learner, model, copies))^2, m))
  }), use.names = FALSE)
}

# Check of the loss-matrix shortcut against direct prediction of permuted test folds (one fold, three permutations).
check_shortcut = function(learner, scenario) {
  smp = draw_sample(scenario, 1L)
  b_C = if (scenario %in% c(d_type, "P")) 0.7 else if (scenario == "Lead") sqrt(3) else NA_real_
  y = outcome_of(smp$x, smp$e, scenario, b_C)
  test = which(smp$fold == 1L)
  model = fit_learner(learner, smp$x[-test, ], y[-test], 1L)
  x_test = smp$x[test, ]
  prediction = predict_learner(learner, model, x_test)
  set.seed(5L)
  max(vapply(seq_len(3L), function(r) {
    j = sample(predictors, 1L)
    perm = sample.int(length(test))
    pair_loss = pair_loss_matrix(learner, model, x_test, y[test], prediction, j)
    copy = x_test
    copy[, j] = x_test[perm, j]
    direct = mean((y[test] - predict_learner(learner, model, copy))^2)
    abs(mean(pair_loss[cbind(seq_along(test), perm)]) - direct)
  }, numeric(1L)))
}

# ---- Truth ----

# Learner-level PFI of the predictors in `which` for training samples of 900 cases (fits seeded by `seed`): the random
# forest and XGBoost evaluated on 20,000 independent test cases with one permutation per predictor; the lasso by the
# population PFI of the fitted linear model.
truth_values = function(learner, scenario, b_C, fits, seed, which, n = settings$n) {
  b = effects_of(scenario, b_C)
  S = correlation_of(scenario)
  sd_e = error_sd_for(scenario)
  n_train = n - n / settings$folds
  one = function(f) {
    set.seed(seed + f)
    x = simulate_x(n_train, scenario)
    y = drop(x %*% b) + sd_e * rnorm(n_train)
    x_test = simulate_x(settings$truth_test_n, scenario)
    e_test = rnorm(settings$truth_test_n)
    perms = lapply(which, function(j) sample.int(settings$truth_test_n))
    model = fit_learner(learner, x, y, seed + f)
    if (learner == "lasso") {
      beta = model$beta
      pfi = 2 * beta^2 + 2 * beta * drop(S %*% (b - beta))
      loss = sd_e^2 + drop(t(b - beta) %*% S %*% (b - beta)) + model$intercept^2
      return(c(pfi[which], loss = loss, loss_featureless = drop(t(b) %*% S %*% b) + sd_e^2 + mean(y)^2))
    }
    y_test = drop(x_test %*% b) + sd_e * e_test
    copies = x_test[rep.int(seq_len(settings$truth_test_n), length(which) + 1L), , drop = FALSE]
    for (i in seq_along(which)) {
      rows = i * settings$truth_test_n + seq_len(settings$truth_test_n)
      copies[rows, which[[i]]] = x_test[perms[[i]], which[[i]]]
    }
    losses = colMeans(matrix((rep.int(y_test, length(which) + 1L) - predict_learner(learner, model, copies))^2,
      settings$truth_test_n))
    c(setNames(losses[-1L] - losses[[1L]], which), loss = losses[[1L]],
      loss_featureless = mean((y_test - mean(y))^2))
  }
  values = do.call(rbind, mclapply(seq_len(fits), one, mc.cores = workers, mc.preschedule = TRUE))
  values
}
# Summary of truth values: the PFI of the symmetric pairs is set to their average (exact ties); the tuning ratio of D,
# PFI(X1, X2) / (2 PFI(X3)), and of P, PFI(X1) / (2 PFI(X2)), with its Monte Carlo standard error.
summarize_truth = function(values, scenario) {
  fits = nrow(values)
  mean_of = colMeans(values)
  se_of = apply(values, 2L, sd) / sqrt(fits)
  out = list(fits = fits)
  pair_mean = function(a, b) (values[, a] + values[, b]) / 2
  if (scenario == "P") {
    for (j in intersect(predictors, colnames(values))) {
      out[[paste0("pfi_", j)]] = mean_of[[j]]
      out[[paste0("mc_se_", j)]] = se_of[[j]]
    }
    ratio = mean_of[["X1"]] / (2 * mean_of[["X2"]])
    d = values[, "X1"] / (2 * mean_of[["X2"]]) - ratio * values[, "X2"] / mean_of[["X2"]]
    out$ratio = ratio
    out$ratio_mc_se = sd(d) / sqrt(fits)
  } else if (scenario %in% d_type) {
    a = pair_mean("X1", "X2")
    out$pfi_X1 = out$pfi_X2 = mean(a)
    out$mc_se_X1 = out$mc_se_X2 = sd(a) / sqrt(fits)
    out$pfi_X3 = mean_of[["X3"]]
    out$mc_se_X3 = se_of[["X3"]]
    if ("X4" %in% colnames(values)) {
      out$pfi_X4 = mean_of[["X4"]]
      out$mc_se_X4 = se_of[["X4"]]
    }
    ratio = mean(a) / (2 * mean_of[["X3"]])
    # Delta method for the ratio of means.
    d = a / (2 * mean_of[["X3"]]) - ratio * values[, "X3"] / mean_of[["X3"]]
    out$ratio = ratio
    out$ratio_mc_se = sd(d) / sqrt(fits)
  } else if (scenario %in% tie_designs) {
    # Tie-rule validation (Lead): the PFI of each predictor and the ratio PFI(X1) / PFI(X2).
    for (j in intersect(predictors, colnames(values))) {
      out[[paste0("pfi_", j)]] = mean_of[[j]]
      out[[paste0("mc_se_", j)]] = se_of[[j]]
    }
    ratio = mean_of[["X1"]] / mean_of[["X2"]]
    d = values[, "X1"] / mean_of[["X2"]] - ratio * values[, "X2"] / mean_of[["X2"]]
    out$ratio = ratio
    out$ratio_mc_se = sd(d) / sqrt(fits)
  } else {
    a = pair_mean("X1", "X2")
    b = pair_mean("X3", "X4")
    out$pfi_X1 = out$pfi_X2 = mean(a)
    out$mc_se_X1 = out$mc_se_X2 = sd(a) / sqrt(fits)
    out$pfi_X3 = out$pfi_X4 = mean(b)
    out$mc_se_X3 = out$mc_se_X4 = sd(b) / sqrt(fits)
  }
  out$improvement = mean(values[, "loss_featureless"] - values[, "loss"])
  out$improvement_mc_se = sd(values[, "loss_featureless"] - values[, "loss"]) / sqrt(fits)
  out$loss = mean_of[["loss"]]
  out$loss_featureless = mean_of[["loss_featureless"]]
  out
}

# Fits for the tuning and the truth; at n = 20,000, the lasso, whose PFI varies little between fits there, uses 500
# and 1,000.
fits_of = function(learner, kind, n = settings$n) {
  if (n >= 20000L && learner == "lasso" && !quick) return(c(tune = 500L, truth = 1000L)[[kind]])
  settings[[paste0(kind, "_fits_", learner)]]
}

# Tuning of bC in D and bB in P: secant steps on log(ratio) against log(effect) with common random numbers, from the
# least-squares value 1 / sqrt(2), for the D and P cells among --cells. The ratio is PFI(X1, X2) / (2 PFI(X3)) in D and
# PFI(X1) / (2 PFI(X2)) in P; in both, the ratio falls with the square of the tuned effect, so the first step multiplies
# the effect by sqrt(ratio). The seeds of D_ranger and D_lasso are those of the first version of this script.
# For the validation cells, the tuning seeds use offsets 2.6e8 + 1e7 * (sample index - 4), and the tuning file of
# --output-dir keeps the rows of cells tuned in earlier calls.
tune_boundary = function() {
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  rows = list()
  for (i in which(cells$scenario %in% c(d_type, "P", "Lead") & cells$learner != "xgboost_tuned")) {
    cell = as.list(cells[i])
    learner = cell$learner
    n = n_of_cell[[cell$cell]]
    fits = fits_of(learner, "tune", n)
    # Lead (tie-rule validation): b1 such that PFI(X1) / PFI(X2) = 3, from the least-squares value sqrt(3); the ratio
    # rises with the square of b1.
    lead = cell$scenario == "Lead"
    target = if (lead) 3 else 1
    seed = if (lead) tie_seed("tune", cell$scenario, n, learner) else {
      si = sample_index(cell$scenario, n)
      offset = if (cell$index <= 12L) c(D = 50000000L, P = 150000000L, D0 = 250000000L)[[cell$scenario]] else
        if (si <= 16L) 260000000L + 10000000L * (si - 4L) else 500000000L + 10000000L * (si - 17L)
      settings$seed + offset + 1000000L * learner_index(learner)
    }
    history = data.table()
    b = if (lead) sqrt(3) else 1 / sqrt(2)
    for (step in seq_len(settings$tune_steps)) {
      started = Sys.time()
      values = truth_values(learner, cell$scenario, b, fits, seed, c("X1", "X2", "X3", "X4"), n)
      tv = summarize_truth(values, cell$scenario)
      history = rbind(history, data.table(scenario = cell$scenario, learner = learner, n = n, step = step, b_tuned = b,
        fits = fits, ratio = tv$ratio, ratio_mc_se = tv$ratio_mc_se, pfi_X1 = tv$pfi_X1, pfi_X2 = tv$pfi_X2,
        pfi_X3 = tv$pfi_X3, pfi_X4 = tv$pfi_X4, improvement = tv$improvement,
        minutes = as.numeric(difftime(Sys.time(), started, units = "mins")), b_tuned_next = NA_real_))
      next_value = if (nrow(history) == 1L) {
        if (lead) b * sqrt(target / tv$ratio) else b * sqrt(tv$ratio)
      } else {
        h = tail(history, 2L)
        slope = diff(log(h$ratio)) / diff(log(h$b_tuned))
        exp(log(b) - (log(tv$ratio) - log(target)) / slope)
      }
      set(history, nrow(history), "b_tuned_next", next_value)
      message(sprintf("%s step %d: effect = %.4f, ratio = %.4f (%.4f); next effect = %.4f.", cell$cell, step, b,
        tv$ratio, tv$ratio_mc_se, next_value))
      b = next_value
    }
    rows[[cell$cell]] = history
  }
  if (!length(rows)) return(invisible(NULL))
  out = rbindlist(rows)
  if (file.exists(tuning_file)) {
    earlier = fread(tuning_file)
    if (!"n" %in% names(earlier)) earlier[, n := settings$n]
    if (!"scenario" %in% names(earlier)) setnames(earlier[, scenario := "D"],
      c("b_C", "b_C_next"), c("b_tuned", "b_tuned_next"))
    earlier = earlier[!paste(scenario, learner, n) %in% paste(out$scenario, out$learner, out$n)]
    out = rbind(earlier, out, fill = TRUE)
  }
  fwrite(out, tuning_file)
}

# Cache each reference estimate with the tuned effect at the actual training size.
compute_truth = function() {
  dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
  truth = rbindlist(lapply(seq_len(nrow(cells)), function(i) {
    cell = as.list(cells[i])
    n = n_of_cell[[cell$cell]]
    b_C = tuned_value(cell$scenario, cell$learner, n)
    cell_key = list(settings = settings, cell = cell, n = n, tuned = b_C, fits = fits_of(cell$learner, "truth", n))
    cell_file = file.path(cache_dir, paste0("truth_", cell$cell, ".rds"))
    # These claims involve exact ties by symmetry.
    if (identical(cell$learner, "xgboost_tuned") || cell$scenario %in% c("TieA", "TieB", weak_designs)) {
      return(data.table(cell = cell$cell, scenario = cell$scenario, learner = cell$learner, n = n, b_C = b_C,
        error_sd = error_sd_for(cell$scenario), fits = 0L, minutes = 0))
    }
    if (file.exists(cell_file)) {
      cached = readRDS(cell_file)
      if (identical(cached$key, cell_key)) return(cached$truth)
    }
    started = Sys.time()
    fits = fits_of(cell$learner, "truth", n)
    seed = if (cell$scenario %in% tie_designs) tie_seed("truth", cell$scenario, n, cell$learner) else
      settings$seed + 70000000L + 1000000L * cell$index
    # Lead: X1 to X6 (X6 stands for the predictors without effect).
    which = if (cell$scenario %in% tie_designs) paste0("X", 1:6) else c("X1", "X2", "X3", "X4", "X5")
    values = truth_values(cell$learner, cell$scenario, b_C, fits, seed, which, n)
    tv = summarize_truth(values, cell$scenario)
    tv$pfi_X5 = mean(values[, "X5"])
    tv$mc_se_X5 = sd(values[, "X5"]) / sqrt(nrow(values))
    message(sprintf("Truth of %s done.", cell$cell))
    out = as.data.table(c(list(cell = cell$cell, scenario = cell$scenario, learner = cell$learner, n = n, b_C = b_C,
      error_sd = error_sd_for(cell$scenario)), tv))
    out[, minutes := as.numeric(difftime(Sys.time(), started, units = "mins"))]
    saveRDS(list(key = cell_key, truth = out), cell_file)
    out
  }), fill = TRUE)
  truth
}

# ---- Replications ----

# The sparse-learner rule leaves every comparison with a close pair open.
sparse_learners = c("lasso")
dependence_open = rules$tie_open
assessment_from = function(status) fifelse(status == "contradicted", "not_met", fifelse(status == "open",
  "unresolved", "met"))
worst2 = function(a, b) fifelse(a == "contradicted" | b == "contradicted", "contradicted",
  fifelse(a == "open" | b == "open", "open", "supported"))

# Seeds of the fits and permutations: as in the L.4 cells for cells 1 to 12, and from 4e8 + 1e7 * learner + 1e5 *
# sample index for the validation cells and the cells added after it.
run_replication = function(cell, replication) {
  n = n_of_cell[[cell$cell]]
  smp = draw_sample(cell$scenario, replication, n)
  b_C = tuned_value(cell$scenario, cell$learner, n)
  y = outcome_of(smp$x, smp$e, cell$scenario, b_C)
  seed = if (cell$scenario %in% tie_designs) {
    tie_seed("fit", cell$scenario, n, cell$learner) + 100L * replication
  } else if (cell$scenario %in% weak_designs) {
    weak_seed("fit", cell$scenario, n, cell$learner) + 100L * replication
  } else if (cell$index <= 12L) {
    settings$seed + 10000000L * learner_index(cell$learner) + 1000000L * index_of(cell$scenario) + 100L * replication
  } else {
    settings$seed + 400000000L + 10000000L * learner_index(cell$learner) + 100000L * sample_index(cell$scenario, n) +
      100L * replication
  }
  cv = cross_validated_pfi(cell$learner, smp$x, y, smp$fold, needed_predictors(cell$scenario, cell$learner), seed)
  r2 = cor(smp$x)^2
  q = q_level(settings$folds - 1L)
  claims = claims_of(cell$scenario, cell$learner)
  claim_rows = rbindlist(lapply(names(claims), function(name) {
    claim = claims[[name]]
    first = check_claim(cv$initial, claim, "nadeau_bengio")
    final = if (isTRUE(first$escalate)) check_claim(cv$extended, claim, "nadeau_bengio") else first
    content = if (isTRUE(first$escalate)) final$content_2 else first$content_2_precision
    content_ratio = if (isTRUE(first$escalate)) final$content_ratio_2 else first$content_ratio_2_precision
    assessment = if (isTRUE(first$escalate)) final$assessment_2 else first$assessment_2_precision
    # Broad variant: also a comparison of a relies-mainly claim between a named and another predictor.
    named = if (identical(claim$kind, "order")) c(claim$first, claim$second) else claim$predictors
    # A top-k claim is dependent if a named predictor forms a pair with R^2 >= .16 with another predictor; its
    # content_ratio is the content under the tie rule (check_claim()), and pair_decision the ratio decision within
    # the pair (for an order claim, the same as content_ratio).
    compare_set = rules$uses_mirrored_set(claim)
    dependent = if (identical(claim$kind, "order")) r2[claim$first, claim$second] >= dependence_r2 - 1e-12 else
      compare_set && any(r2[named, setdiff(predictors, named)] >= dependence_r2 - 1e-12)
    pair_decision = if (compare_set) {
      if (isTRUE(first$escalate)) final$pair_ratio_2 else first$pair_ratio_2_precision
    } else content_ratio
    dependent_broad = if (identical(claim$kind, "order")) dependent else {
      any(r2[named, setdiff(predictors, named)] >= dependence_r2 - 1e-12)
    }
    content_rule = dependence_open(content, dependent, content_ratio)
    g2_rule = worst2(content_rule, final$minimum)
    assessment_rule = assessment_from(worst2(g2_rule, final$stability))
    content_broad = if (isTRUE(first$escalate)) final$content_broad_2 else first$content_broad_2_precision
    assessment_broad = assessment_from(worst2(worst2(content_broad, final$minimum), final$stability))
    # Squared correlations of the compared predictors in the analysis data, and the interval beyond 0 at the factors
    # of the interval rule (largest multiple of the rule's factors).
    v = if (identical(claim$kind, "order")) r2[claim$first, claim$second] else r2[named, setdiff(predictors, named)]
    fc = final$comparisons
    c_zero_rule = min(fifelse(fc$se > 0, fc$estimate / (q * fc$se), fifelse(fc$estimate > 0, Inf, -Inf)) /
      fc$rule_factor)
    list(cell = cell$cell, scenario = cell$scenario, learner = cell$learner, replication = replication, claim = name,
      kind = claim$kind, pair_r2 = if (identical(claim$kind, "order")) r2[claim$first, claim$second] else if (compare_set)
        max(r2[named, setdiff(predictors, named)]) else NA_real_,
      dependent = dependent, escalated = isTRUE(first$escalate), content_undoubled = first$content_1,
      content = content, content_ratio = content_ratio, pair_decision = pair_decision,
      ratio_estimate = final$ratio_estimate,
      ratio_se = final$ratio_se, ratio_mirrored_estimate = final$ratio_mirrored_estimate,
      ratio_mirrored_se = final$ratio_mirrored_se, minimum = final$minimum, stability = final$stability,
      assessment = assessment,
      content_rule = content_rule, assessment_rule = assessment_rule, dependent_broad = dependent_broad,
      content_broad = content_broad, assessment_broad = assessment_broad, c_zero = first$c_zero,
      c_zero_final = final$c_zero, c_content = final$c_content, c_met = final$c_met,
      c_zero_rule = c_zero_rule, c_content_rule = final$c_content_rule, c_met_rule = final$c_met_rule,
      r2_min = min(v), r2_max = max(v), improvement = first$improvement, folds_holding = final$folds_holding)
  }))
  claim_comparisons = if (store_comparisons) rbindlist(lapply(names(claims), function(name) {
    first = check_claim(cv$initial, claims[[name]], "nadeau_bengio")
    final = if (isTRUE(first$escalate)) check_claim(cv$extended, claims[[name]], "nadeau_bengio") else first
    rbindlist(lapply(c("initial", "final"), function(which_check) {
      ch = if (which_check == "initial") first else final
      comp = copy(ch$comparisons)
      comp[, pair_r2 := r2[cbind(predictor, versus)]]
      data.table(cell = cell$cell, replication = replication, claim = name, check = which_check,
        permutations = ch$permutations, improvement = ch$improvement, escalated = isTRUE(first$escalate),
        minimum = final$minimum, folds_holding = final$folds_holding, comp)
    }))
  }))
  P = cv$initial$P
  test_ratio = mean(cv$initial$n_test) / mean(cv$initial$n_train)
  comparison_rows = rbindlist(lapply(comparisons_of(cell$scenario, cell$learner), function(cmp) {
    f = as.numeric(cmp[[3L]])
    values = P[, cmp[[1L]]] - f * P[, cmp[[2L]]]
    list(cell = cell$cell, replication = replication, first = cmp[[1L]], second = cmp[[2L]], factor = f,
      estimate = mean(values), se = sqrt((1 / nrow(P) + test_ratio) * var(values)),
      mc_se = rules$mc_average(cv$initial$raw[, cmp[[1L]], ], cv$initial$raw[, cmp[[2L]], ], f)[["se"]])
  }))
  list(claims = claim_rows, comparisons = comparison_rows,
    mean_pfi = data.table(cell = cell$cell, replication = replication, predictor = colnames(P), pfi = colMeans(P)),
    claim_comparisons = claim_comparisons)
}

cell_file = function(cell_id) file.path(cache_dir, paste0(cell_id, ".rds"))
run_cell = function(cell, replications) {
  file = cell_file(cell$cell)
  key = list(settings = settings[setdiff(names(settings), "replications")],
    tuned = tuned_value(cell$scenario, cell$learner, n_of_cell[[cell$cell]]), index = cell$index)
  key$n = n_of_cell[[cell$cell]]
  key$factor = rules$factor_settings
  key$dependence_r2 = dependence_r2
  key$store_comparisons = store_comparisons
  key$version = "0.4.1"
  key$pairwise_scope = TRUE
  if (identical(cell$learner, "xgboost_tuned")) key$search = tuned_search
  cached = if (file.exists(file)) readRDS(file) else list(key = key, done = list(), minutes = 0)
  if (!identical(cached$key, key)) stop("Use a separate cache directory for the new settings of ", cell$cell, ".")
  done = cached$done
  todo = setdiff(seq_len(replications), as.integer(names(done)))
  started = Sys.time()
  minutes_so_far = function() cached$minutes + as.numeric(difftime(Sys.time(), started, units = "mins"))
  batch_size = 4L * workers
  for (start in seq.int(1L, max(1L, length(todo)), by = batch_size)) {
    if (!length(todo)) break
    batch = todo[start:min(length(todo), start + batch_size - 1L)]
    out = mclapply(batch, function(r) {
      tryCatch(run_replication(cell, r),
        error = function(e) structure(conditionMessage(e), class = "replication_error"))
    }, mc.cores = workers, mc.preschedule = TRUE)
    failed = vapply(out, function(o) inherits(o, c("replication_error", "try-error")) || is.null(o), logical(1L))
    if (any(failed)) stop(sprintf("Cell %s: replication failed: %s", cell$cell, paste(unique(unlist(out[failed])),
      collapse = "; ")))
    done[as.character(batch)] = out
    temporary = paste0(file, ".partial")
    saveRDS(list(key = key, done = done, minutes = minutes_so_far()), temporary)
    file.rename(temporary, file)
    message(sprintf("%s %s: %d of %d replications (%.1f minutes).", format(Sys.time(), "%H:%M:%S"), cell$cell,
      length(done), replications, minutes_so_far()))
  }
  list(done = done[as.character(seq_len(replications))], minutes = minutes_so_far())
}

# ---- Aggregation ----

aggregate_results = function(results, truth) {
  claims = rbindlist(lapply(results, function(r) rbindlist(lapply(r$done, `[[`, "claims"), fill = TRUE)), fill = TRUE)
  need = as.integer(ceiling(rule_settings$stability * settings$folds - 1e-8))
  stopifnot(all((claims$stability == "supported") == (claims$folds_holding >= need)))
  comparisons = rbindlist(lapply(results, function(r) rbindlist(lapply(r$done, `[[`, "comparisons"))))
  mean_pfi = rbindlist(lapply(results, function(r) rbindlist(lapply(r$done, `[[`, "mean_pfi"))))
  # True margin and difference of each claim and comparison.
  true_pfi = function(cell_id, j) truth[[paste0("pfi_", j)]][match(cell_id, truth$cell)]
  scenario_of_cell = setNames(cells$scenario, cells$cell)
  truth = copy(truth)
  for (j in paste0("pfi_X", 1:6)) if (!j %in% names(truth)) set(truth, j = j, value = NA_real_)
  margin_of = truth[, .(cell, margin = fifelse(scenario == "P",
    pmin(pfi_X1, pfi_X3) / (2 * pmax(pfi_X2, pfi_X4, pfi_X5)), pfi_X1 / (2 * pmax(pfi_X3, pfi_X4, pfi_X5))))]
  claims[, true_margin := fifelse(kind == "order", 1, margin_of$margin[match(cell, margin_of$cell)])]
  # Tie-rule validation: ties in TieA and TieB (true margin 1); in Lead, the true ratio of each claim (order: PFI(first)
  # / PFI(second); top-1: PFI(named) / the largest PFI of X1 to X6 other than the named predictor).
  claims[scenario %in% c("TieA", "TieB"), true_margin := 1]
  if (any(claims$scenario == "Lead")) {
    lead_truth = truth[scenario == "Lead", .(cell, O12 = pfi_X1 / pfi_X2, O21 = pfi_X2 / pfi_X1,
      T1 = pfi_X1 / pmax(pfi_X2, pfi_X3, pfi_X4, pfi_X5, pfi_X6), T2 = pfi_X2 / pmax(pfi_X1, pfi_X3, pfi_X4, pfi_X5,
        pfi_X6))]
    for (cl in c("O12", "O21", "T1", "T2")) {
      claims[scenario == "Lead" & claim == cl, true_margin := lead_truth[[cl]][match(cell, lead_truth$cell)]]
    }
  }
  # The plan used the .50 threshold. Current decisions use each comparison's own multiplier, including
  # claims whose comparisons lie on opposite sides of the .16 threshold.
  claims[, dependent_tie50 := kind %in% c("order", "top_k") & !is.na(pair_r2) & pair_r2 >= 0.5 - 1e-12]
  claims[, `:=`(rule_zero = c_zero_rule > 1, rule_content = c_content_rule >= 1, rule_met = c_met_rule >= 1)]
  stopifnot(all(claims$rule_met == (claims$assessment == "met")))
  claims[, `:=`(ratio_met = dependent & content_ratio %in% "supported" & minimum == "supported" &
    stability == "supported", ratio_contradicted = dependent & content_ratio %in% "contradicted")]
  # Shares met: interval beyond 0 undoubled, doubled, and at the factor of the interval rule (largest factor at least 1,
  # 2, or the rule's factor), the content property of the defaults (interval rule, smallest relevant difference,
  # precision rule), and all defaults, without and with the rule for dependent predictors.
  claim_summary = claims[, {
    row = list(analyses = .N, true_margin = true_margin[[1L]], pair_r2 = mean(pair_r2), dependent = mean(dependent),
      dependent_broad = mean(dependent_broad), dependent_tie50 = mean(dependent_tie50), escalated = mean(escalated),
      ratio_available = mean(!dependent | !is.na(content_ratio)))
    # Also: the defaults without doubling (assessment at factor 1 on the checks of the defaults, met exactly when
    # c_met >= 1, as in the workflow simulation; with the rule for dependent predictors); the rule for dependent
    # predictors for every comparison at R^2 >= .16 (dependence_scope = "all", dependence_r2 = .16) and for order
    # claims at R^2 >= .16 (dependence_scope = "order", dependence_r2 = .16).
    r2_16 = rules$factor_settings$se_factor_r2 - 1e-12
    rates = list(interval_undoubled = c_zero_final > 1, interval_doubled = c_zero_final > rule_settings$se_factor,
      interval_rule = rule_zero, content = rule_content,
      content_rule = (rule_content & !dependent) | (dependent & content_ratio %in% "supported"),
      all_defaults = rule_met, all_defaults_rule = (rule_met & !dependent) | ratio_met,
      all_defaults_final = if (learner %in% sparse_learners) rule_met & !dependent_broad else
        (rule_met & !dependent) | ratio_met,
      all_defaults_open = rule_met & !dependent, ratio_contradicted = ratio_contradicted,
      pair_supported = dependent & pair_decision %in% "supported",
      pair_contradicted = dependent & pair_decision %in% "contradicted",
      all_defaults_broad = rule_met &
        !dependent_broad, all_defaults_undoubled = c_met >= 1 & !dependent,
      dependence_all_16 = rule_met & !dependent & r2_max < r2_16,
      dependence_order_16 = rule_met & !dependent & !(kind == "order" & r2_max >= r2_16),
      content_rule_tie50 = rule_content & !dependent_tie50, all_defaults_tie50 = rule_met & !dependent_tie50,
      all_defaults_undoubled_tie50 = c_met >= 1 & !dependent_tie50)
    for (name in names(rates)) {
      pr = proportion(rates[[name]])
      row[[paste0(name, "_met")]] = pr$numerator
      row[[paste0(name, "_rate")]] = pr$estimate
      row[[paste0(name, "_mc_se")]] = pr$mc_se
      row[[paste0(name, "_lower")]] = pr$lower
      row[[paste0(name, "_upper")]] = pr$upper
    }
    # Two independent samples, each assessed without selection: the share met in both is the square of the share met
    # in one (Monte Carlo standard error by the delta method; upper limit the square of the Wilson upper limit).
    for (name in c("all_defaults_rule", "all_defaults_final", "all_defaults_undoubled", "all_defaults_tie50",
      "all_defaults_undoubled_tie50")) {
      est = row[[paste0(name, "_rate")]]
      row[[paste0(name, "_both_rate")]] = est^2
      row[[paste0(name, "_both_mc_se")]] = 2 * est * row[[paste0(name, "_mc_se")]]
      row[[paste0(name, "_both_upper")]] = row[[paste0(name, "_upper")]]^2
    }
    row$r2_min = min(r2_min)
    row$r2_max = max(r2_max)
    row$share_factor_3 = mean(r2_max >= r2_16)
    row$share_mixed_factors = mean(r2_min < r2_16 & r2_max >= r2_16)
    fs = factor_summary(c_zero_final, TRUE, settings$bootstrap_seed + .GRP)
    row$factor_needed = fs$factor_needed
    row$factor_needed_mc_se = fs$factor_needed_mc_se
    row$factor_needed_lower = fs$factor_needed_lower
    row$factor_needed_upper = fs$factor_needed_upper
    # The same against the smallest relevant difference: the 97.5% quantile of c_content, the largest common factor at
    # which the lower limit of every comparison still clears 1% of the improvement (with the point estimate beyond its
    # Monte Carlo threshold), so that at most .025 of the analyses at the boundary would have the content supported.
    fs_delta = factor_summary(c_content, FALSE, settings$bootstrap_seed + 5000L + .GRP)
    row$factor_needed_delta = fs_delta$factor_needed
    row$factor_needed_delta_mc_se = fs_delta$factor_needed_mc_se
    row$factor_needed_delta_lower = fs_delta$factor_needed_lower
    row$factor_needed_delta_upper = fs_delta$factor_needed_upper
    row
  }, by = .(cell, scenario, learner, claim, kind)]
  # Order claims at a tie: the claim stated in the direction of the estimate is met if either direction is met.
  ties = claims[kind == "order"]
  ties[, base := sub("_reversed$", "", claim)]
  either = ties[, .(interval_undoubled = any(c_zero_final > 1),
    interval_doubled = any(c_zero_final > rule_settings$se_factor), interval_rule = any(rule_zero),
    content = any(rule_content), content_rule = any(rule_content & !dependent),
    all_defaults = any(rule_met), all_defaults_rule = any(rule_met & !dependent)),
    by = .(cell, scenario, learner, base, replication)]
  either_summary = either[, {
    row = list(analyses = .N)
    for (name in c("interval_undoubled", "interval_doubled", "interval_rule", "content", "content_rule",
      "all_defaults", "all_defaults_rule")) {
      pr = proportion(get(name))
      row[[paste0(name, "_met")]] = pr$numerator
      row[[paste0(name, "_rate")]] = pr$estimate
      row[[paste0(name, "_upper")]] = pr$upper
    }
    row
  }, by = .(cell, scenario, learner, claim = paste0(base, "_either_direction"))]
  # Calibration of the comparisons: variance ratio and the factor needed for a one-sided 97.5% bound of the truth.
  comparisons[, true_difference := vapply(seq_len(.N), function(i) {
    if (!scenario_of_cell[[cell[[i]]]] %in% c("P", "Lead") && factor[[i]] == 1 && first[[i]] %in% c("X1", "X3") &&
      second[[i]] %in% c("X2", "X4")) return(0)
    true_pfi(cell[[i]], first[[i]]) - factor[[i]] * true_pfi(cell[[i]], second[[i]])
  }, numeric(1L))]
  q = q_level(settings$folds - 1L)
  comparison_summary = comparisons[, {
    pivot = (estimate - true_difference) / (q * se)
    set.seed(settings$bootstrap_seed + 1000L + .GRP)
    level = 1 - (1 - rule_settings$level) / 2
    # A comparison without a true value (the ratio comparisons of TieA and TieB, which have no truth runs) has no
    # pivot and no factor needed.
    has_truth = !anyNA(pivot)
    boot = if (has_truth) {
      replicate(rule_settings$bootstrap, quantile(sample(pivot, .N, replace = TRUE), level, names = FALSE))
    } else NA_real_
    # Bootstrap over replications of the variance ratio (percentile 95% interval).
    set.seed(settings$bootstrap_seed + 2000L + .GRP)
    boot_ratio = replicate(rule_settings$bootstrap, {
      b = sample.int(.N, .N, replace = TRUE)
      mean(se[b]^2) / var(estimate[b])
    })
    list(analyses = .N, true_difference = true_difference[[1L]], mean_estimate = mean(estimate),
      empirical_sd = sd(estimate), corrected_se = sqrt(mean(se^2)), variance_ratio = mean(se^2) / var(estimate),
      variance_ratio_lower = quantile(boot_ratio, 0.025, names = FALSE),
      variance_ratio_upper = quantile(boot_ratio, 0.975, names = FALSE),
      factor_from_variance_ratio = sqrt(var(estimate) / mean(se^2)),
      lower_above_truth_1 = mean(estimate - q * se > true_difference),
      lower_above_truth_2 = mean(estimate - rule_settings$se_factor * q * se > true_difference),
      coverage_1 = mean(abs(estimate - true_difference) <= q * se),
      coverage_2 = mean(abs(estimate - true_difference) <= rule_settings$se_factor * q * se),
      factor_needed = if (has_truth) quantile(pivot, level, names = FALSE) else NA_real_,
      factor_needed_mc_se = sd(boot),
      factor_needed_lower = if (has_truth) quantile(boot, 0.025, names = FALSE) else NA_real_,
      factor_needed_upper = if (has_truth) quantile(boot, 0.975, names = FALSE) else NA_real_,
      mc_se_ratio = mean(mc_se / (rule_settings$se_factor * se)))
  }, by = .(cell, first, second, factor)]
  comparison_summary = merge(cells[, .(cell, scenario, learner)], comparison_summary, by = "cell")
  pfi_summary = mean_pfi[, .(mean_estimate = mean(pfi), empirical_sd = sd(pfi)), by = .(cell, predictor)]
  list(claims = claim_summary, either = either_summary, comparisons = comparison_summary, pfi = pfi_summary)
}

missing_tuning = function() {
  tuned_cells = cells[scenario %in% c(d_type, "P", "Lead")]
  tuned_cells$cell[is.na(mapply(tuned_value, tuned_cells$scenario, tuned_cells$learner,
    n_of_cell[tuned_cells$cell]))]
}

run_simulation = function() {
  if (length(missing_tuning())) stop("Run --mode=tune first for ", paste(missing_tuning(), collapse = ", "), ".")
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
  shortcut = rbindlist(lapply(unique(cells$learner), function(learner) {
    data.table(learner = learner, check = "loss matrix against direct prediction",
      max_abs_difference = max(vapply(unique(cells$scenario), function(s) check_shortcut(learner, s), numeric(1L))))
  }))
  stopifnot(all(shortcut$max_abs_difference < 1e-8))
  truth = compute_truth()
  results = list()
  runtime = list()
  for (i in seq_len(nrow(cells))) {
    cell = as.list(cells[i])
    results[[cell$cell]] = run_cell(cell, settings$replications)
    runtime[[cell$cell]] = data.table(cell = cell$cell, minutes = results[[cell$cell]]$minutes, workers = workers,
      replications = settings$replications)
  }
  out = aggregate_results(results, truth)
  truth_out = copy(truth)
  fwrite(truth_out, file.path(output_dir, "ood_truth.csv"))
  fwrite(out$claims, file.path(output_dir, "ood_claims.csv"))
  fwrite(out$either, file.path(output_dir, "ood_claims_either_direction.csv"))
  fwrite(out$comparisons, file.path(output_dir, "ood_comparisons.csv"))
  fwrite(out$pfi, file.path(output_dir, "ood_pfi.csv"))
  fwrite(shortcut, file.path(output_dir, "ood_shortcut_check.csv"))
  fwrite(rbind(rbindlist(runtime), data.table(cell = "truth", minutes = sum(unique(truth$minutes)), workers = workers,
    replications = NA_integer_)), file.path(output_dir, "ood_runtime.csv"))
  writeLines(capture.output(sessionInfo()), file.path(output_dir, "sessionInfo.txt"))
  message("Results written to ", output_dir)
}

# Timing: a few replications per cell (not cached), extrapolated to the full run.
time_replications = function() {
  if (length(missing_tuning())) {
    fill = cells[scenario %in% c(d_type, "P", "Lead") & cell %in% missing_tuning(),
      .(scenario, learner, n = n_of_cell[cell], value = fifelse(scenario == "Lead", sqrt(3), 1 / sqrt(2)))]
    tuned <<- rbind(tuned, fill)
  }
  rows = rbindlist(lapply(seq_len(nrow(cells)), function(i) {
    cell = as.list(cells[i])
    reps = max(workers, 4L)
    started = Sys.time()
    invisible(mclapply(seq_len(reps), function(r) run_replication(cell, 100000L + r), mc.cores = workers))
    seconds = as.numeric(difftime(Sys.time(), started, units = "secs"))
    data.table(cell = cell$cell, replications_timed = reps, workers = workers, seconds = seconds,
      minutes_full = seconds / reps * settings$replications / 60)
  }))
  print(rows)
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  fwrite(rows, file.path(output_dir, "ood_timing.csv"))
}

# ---- Verification against mlr3autoiml 0.4.1 ----

# For replications 1 and 2 of every cell, the same samples and folds are analyzed with csdg_fit() (the learners
# regr.ranger, regr.cv_glmnet, and regr.xgboost of mlr3learners with the settings above, s = "lambda.min"),
# csdg_importance() (20 permutations), claim_relies_mainly(), claim_order(), and claim_top_k() on the fixed claims and
# on the order claim "X1 over X5" (far from its boundary), and csdg_check() with and without mc_precision = 0.1 and with
# dependence_scope "no_ratio" (the narrow variant) and, in P, also "all" (the broad variant), with dependence_r2 of
# --dependence-r2. The script's rules (check_claim() and the rule for dependent predictors) are applied to the
# package's fold PFI and losses, and the statuses are compared (with 20 permutations).
verify_against_package = function() {
  suppressPackageStartupMessages({
    library(mlr3)
    library(mlr3learners)
    library(mlr3autoiml)
  })
  version = as.character(packageVersion("mlr3autoiml"))
  if (version != "0.4.1") stop("The verification needs mlr3autoiml 0.4.1 on the library path; found ", version, ".")
  if (length(missing_tuning())) stop("Run --mode=tune first for ", paste(missing_tuning(), collapse = ", "), ".")
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  pkg = asNamespace("mlr3autoiml")
  learners = list(
    ranger = lrn("regr.ranger", num.trees = settings$num_trees, mtry = settings$mtry,
      min.node.size = settings$min_node_size, num.threads = 1L),
    lasso = lrn("regr.cv_glmnet", alpha = 1, nfolds = settings$inner_folds, s = "lambda.min"),
    xgboost = lrn("regr.xgboost", nrounds = settings$nrounds, max_depth = settings$xgb_params$max_depth,
      eta = settings$xgb_params$eta, subsample = 1, colsample_bytree = 1, objective = "reg:squarederror",
      nthread = 1L))
  g0b = csdg_judge("G0b", supported(), note = "Predictors and outcome recorded as simulated.")
  tie_decision = "ratio"
  status_of = function(check, name) {
    table = check$table
    hit = table$status[table$check == name & table$role != "context"]
    if (length(hit)) hit[[1L]] else NA_character_
  }
  rows = list()
  if (any(cells$learner == "xgboost_tuned")) stop("Verification uses fixed learners only.")
  for (i in seq_len(nrow(cells))) {
    cell = as.list(cells[i])
    n = n_of_cell[[cell$cell]]
    b_C = tuned_value(cell$scenario, cell$learner, n)
    for (replication in 1:2) {
      smp = draw_sample(cell$scenario, replication, n)
      y = outcome_of(smp$x, smp$e, cell$scenario, b_C)
      dat = as.data.frame(smp$x)
      dat$y = y
      task = as_task_regr(dat, target = "y", id = sprintf("%s_%d", cell$cell, replication))
      resampling = rsmp("custom")
      tests = lapply(seq_len(settings$folds), function(k) which(smp$fold == k))
      resampling$instantiate(task, train_sets = lapply(tests, function(test) setdiff(seq_len(n), test)),
        test_sets = tests)
      fits = csdg_fit(task, setNames(list(learners[[cell$learner]]), cell$learner), resampling = resampling,
        measure = msr("regr.mse"), seed = replication)
      imp = csdg_importance(fits, repetitions = settings$permutations, seed = 100L + replication)
      P = pkg$.csdg_fold_matrix(imp, cell$learner, "marginal")[, predictors]
      raw_list = pkg$.csdg_raw_all(imp$pfi[[cell$learner]])
      raw = aperm(simplify2array(lapply(predictors, function(j) raw_list[[j]])), c(1L, 3L, 2L))
      dimnames(raw) = list(NULL, predictors, NULL)
      perf = imp$performance[imp$performance$learner == cell$learner][order(iteration)]
      cv = list(P = P, raw = raw, loss = perf$loss, loss_baseline = perf$loss_baseline, n_test = perf$n_test,
        n_train = perf$n_train, cor = cor(smp$x), folds = settings$folds)
      r2 = cor(smp$x)^2
      # The fixed claims, and an order claim far from its boundary (X1 over the noise predictor X5).
      claims = c(claims_of(cell$scenario), list(O_far = list(kind = "order", first = "X1", second = "X5")))
      # "no_ratio" is the default scope of mlr3autoiml: for the claims here, the order claims (the narrow
      # variant); also "all" in P (the broad variant) and for the lasso (the default for a sparse learner).
      scopes = if (cell$scenario == "P" || cell$learner %in% sparse_learners) c("no_ratio", "all") else "no_ratio"
      for (name in names(claims)) for (precision in c(TRUE, FALSE)) for (scope in scopes) {
        claim = claims[[name]]
        pkg_claim = if (identical(claim$kind, "relies_mainly")) {
          suppressWarnings(claim_relies_mainly(imp, k = 2L, factor = rule_settings$factor,
            predictors = claim$predictors, marginal_only = TRUE))
        } else if (identical(claim$kind, "top_k")) {
          suppressWarnings(claim_top_k(imp, k = length(claim$predictors), predictors = claim$predictors,
            marginal_only = TRUE))
        } else {
          suppressWarnings(claim_order(imp, claim$first, claim$second, marginal_only = TRUE))
        }
        chk = suppressWarnings(csdg_check(pkg_claim, imp, judgments = g0b,
          mc_precision = if (precision) rule_settings$precision_ratio else NULL, dependence_scope = scope,
          dependence_r2 = dependence_r2, tie_decision = tie_decision))
        assessment = suppressWarnings(csdg_assess(chk))$assessment
        mine = check_claim(cv, claim, "nadeau_bengio")
        named = if (identical(claim$kind, "order")) c(claim$first, claim$second) else claim$predictors
        dependent = if (identical(claim$kind, "order")) {
          r2[claim$first, claim$second] >= dependence_r2 - 1e-12
        } else {
          (scope == "all" || rules$uses_mirrored_set(claim)) &&
            any(r2[named, setdiff(predictors, named)] >= dependence_r2 - 1e-12)
        }
        content = if (scope == "all") {
          if (precision) mine$content_broad_2_precision else mine$content_broad_2
        } else dependence_open(if (precision) mine$content_2_precision else mine$content_2, dependent,
          if (identical(claim$kind, "order") || rules$uses_mirrored_set(claim)) {
            if (precision) mine$content_ratio_2_precision else mine$content_ratio_2
          })
        mine_assessment = assessment_from(worst2(worst2(content, mine$minimum), mine$stability))
        rows[[length(rows) + 1L]] = data.table(cell = cell$cell, replication = replication, claim = name,
          precision_rule = precision, dependence_scope = scope, dependent = dependent,
          property = c("content", "minimum", "stability", "assessment"),
          package = c(status_of(chk, "content"), status_of(chk, "minimum_importance"), status_of(chk, "stability"),
            assessment),
          script = c(content, mine$minimum, mine$stability, mine_assessment))
      }
      message(sprintf("Verified %s, replication %d.", cell$cell, replication))
    }
  }
  verification = rbindlist(rows)
  verification[, agree := package == script]
  fwrite(verification, file.path(output_dir, "ood_verification.csv"))
  writeLines(capture.output(sessionInfo()), file.path(output_dir, "sessionInfo_verify.txt"))
  print(verification[, .(statuses = .N, agree = sum(agree)), by = property])
  stopifnot(nrow(verification) > 0L, all(verification$agree))
}

if (mode == "tune") tune_boundary()
if (mode == "truth") {
  if (length(missing_tuning())) stop("Run --mode=tune first for ", paste(missing_tuning(), collapse = ", "), ".")
  print(compute_truth())
}
if (mode == "timing") time_replications()
if (mode == "run") run_simulation()
if (mode == "verify") verify_against_package()
