# Simulation: the CSDG workflow for claims about permutation feature importance under the one uncertainty rule, with
# comparators of a careful analyst, a scenario with a learnable signal in small samples, near-boundary scenarios for
# XGBoost, and K-fold and repeated cross-validation.
#
# The simulations implement the article's decisions directly. Verification compares them with mlr3autoiml 0.4.1.
# Each interval uses the Nadeau and Bengio (2003) correction. The standard error multiplier is two for a
# minimum-importance check and two or three for a comparison, depending on the squared correlation.
# A shortfall in fold recurrence leaves the property open. The simulation's rule for requesting additional
# permutations is documented in check_claim() and compared with the package in escalation_sensitivity.R.
# With r repetitions of K folds, the estimate is the mean of the r K fold values, s^2 is their variance, and the t
# quantile has K - 1 degrees of freedom. The 10 x 10 cells are evaluated under two variances: "rcv_k",
# (1/K + n_test/n_train) s^2, which does not credit the repetitions and is the rule of the article for repeated
# cross-validation (design label "R10xK10_rcv_k" in the outputs, role "main"), and the variance of Bouckaert and Frank
# (2004), (1/(rK) + n_test/n_train) s^2 (design label "R10xK10", role "sensitivity"); every output table records the
# variance and the role in its columns `variance` and `role`. The cache keeps the fold-level values of the decisive
# quantities of the 10 x 10 cells.
# The researcher inspects held-out PFI, names the two predictors with the largest fold-averaged PFI
# (top1, top2), and states R, "the learner relies mainly on top1 and top2" (factor 2), and O, "the learner relies more
# on top1 than on top2", both worded "under marginal permutation". The rules are applied in the exploratory sample and,
# with the same fixed criteria, in an independent confirmation sample of the same size (csdg_confirm()).
# Procedures compared on the same analyses: the point-estimate rule (R reported if PFI(top2) >= 2 PFI(third); O always
# reported), also required to hold by the point estimates of the confirmation sample; the widened interval rule alone
# (the content property); select-then-test (claims selected by the point-estimate rule in the exploratory sample, then
# the widened interval rule in the confirmation sample); the components content and minimum importance, and stability;
# the full rule and its unwidened comparator.
# Scenarios (binary outcome, prevalence .20, 10 predictors; XGBoost, 100 rounds, depth 3, eta 0.1; log loss):
#   S1 (clear) and S2 (ambiguous), n = 300, 1,000, 5,000;
#   S3 (learnable): S1 with effects bA = 2.4 and bB = 2.0, n = 300 and 500;
#   B1.0, B0.9, B0.8 (near the boundary), n = 1,000 and 5,000: X1, X2, X3 are items (reliability .8) of independent
#     latent variables with effects bA, bB = 1, bC; X4 = Z4 (effect 0.3); X5 quadratic (0.3); X6 = .6 X3 + .8 e; X7 to
#     X10 noise. The effects bA and bC are tuned (--mode=tune) so that PFI(X2) = 2 PFI(X3) and PFI(X1) = m PFI(X2) for
#     the learner at the training size of a 10-fold split, with m = 1 (bA = bB), .9, and .8. The fixed claims "relies
#     mainly on X1 and X2" and "relies more on X1 than on X2" then have true margin m (1 is the boundary).
# Designs: stratified 10-fold cross-validation in every condition; 5-fold and 10 x 10 repeated cross-validation for S1
# at n = 1,000, S3 at n = 500, and B1.0 at n = 1,000. Truth: the learner's PFI and improvement at the training size of
# a fit, averaged over 100 fits (400 for the near-boundary scenarios), each evaluated on 20,000 independent test cases
# with 5 permutations; exchangeable predictors (X1 and X2 in S2 and B1.0) get their average. Each scenario also has fixed claims and fixed comparisons (named in `fixed_claims`), which are
# assessed without selection in both samples and give the calibration of the interval at the boundary: the largest
# standard-error factor at which a claim is still met, whose 97.5% quantile is the factor needed for the nominal
# one-sided 2.5% at the boundary.
#
# Only aggregate tables and the session information are written. The full run (default replications) takes
# about 4 hours with 4 workers (n = 5,000 cells about 70 minutes each). Usage (from the repository root):
#   Rscript analysis/simulation/workflow_simulation_round6.R --workers=4 --cache-dir=<folder outside the repository>
#   Rscript analysis/simulation/workflow_simulation_round6.R --quick        # smoke test, results/workflow_round6_quick
#   Rscript analysis/simulation/workflow_simulation_round6.R --mode=tune    # tunes the near-boundary effects
#   Rscript analysis/simulation/workflow_simulation_round6.R --mode=timing  # times 3 replications per cell
#   Rscript analysis/simulation/workflow_simulation_round6.R --mode=verify
#   Rscript analysis/simulation/workflow_simulation_round6.R \
#     --mode=verify_dependence   # the rule for dependent predictors against csdg_check(dependence_scope = ...)
# Run render_workflow_simulation.R on the resulting table for Figure 4.
# Options: --cells=<cell ids, comma-separated> runs only these cells, in this order (results are written once all
# cells are in the cache); --replications (default 500); --replications-expensive (replications of the three 10 x 10
# cells and of B0.9 at n = 5,000; default 250; the reported run used --cell-replications=B1.0_n5000_K10:250,
# B1.0_n1000_R10xK10:200,S1_n1000_R10xK10:200,S3_n500_R10xK10:100,B0.9_n5000_K10:100);
# --cell-replications=<cell>:<count>,... (single cells);
# --dependence-r2 (threshold of the rule for dependent predictors; default 0.16, 0.5 for the earlier results);
# --dependence-rule=none|narrow|broad (variant of the rule for dependent predictors used by the main outputs and
# summaries. All variants are in workflow_dependence_variants.csv); --store-comparisons (keeps every comparison of
# every claim in the cache); --root, --output-dir.

Sys.setenv(OMP_NUM_THREADS = "1")
suppressPackageStartupMessages({
  library(data.table)
  library(parallel)
  library(xgboost)
})

args = commandArgs(trailingOnly = TRUE)
arg_value = function(name, default = NULL) {
  hit = grep(paste0("^--", name, "="), args, value = TRUE)
  if (length(hit)) sub(paste0("^--", name, "="), "", hit[[1L]]) else default
}
quick = "--quick" %in% args
# --store-comparisons keeps, for every claim and stage, all comparisons of the first check and of the final check (after
# further permutations) with the pairwise R^2 of the compared predictors in the analysis data, so that variants of the
# rules can be evaluated from the cache. Separate keys protect the more detailed files.
store_comparisons = "--store-comparisons" %in% args
# The Monte Carlo precision threshold uses twice the corrected SE even for comparisons with a multiplier of 3.
factor_settings = list(rule = "graded", se_factor_dependent = 3, se_factor_r2 = 0.16)
# For closely related predictors the default order decision uses the two mirrored ratio comparisons.
# The frozen validation rule instead leaves these comparisons open at a threshold of .50.
dependence_settings = list(r2 = as.numeric(arg_value("dependence-r2", "0.16")),
  precedence = arg_value("tie-precedence", "ratio"))
stopifnot(dependence_settings$precedence %in% c("ratio", "open"))
tie_open = function(content, dependent, ratio = NULL) {
  if (identical(dependence_settings$precedence, "ratio") && !is.null(ratio)) {
    return(fifelse(dependent, fifelse(is.na(ratio), "open", ratio), content))
  }
  fifelse(dependent, "open", content)
}
uses_mirrored_set = function(claim) {
  identical(claim$kind, "top_k") || (identical(claim$kind, "relies_mainly") && claim$factor < 2 - 1e-12)
}
# Content, minimum importance, and assessment of a check_claim() result for the comparison with csdg_check(): the
# wording ("marginal_only" or "default", with the extrapolation screen), the Monte Carlo rule, and the tie rule for a
# claim whose comparison is between dependent predictors.
script_property_statuses = function(mine, precision, wording, dependent = FALSE, use_ratio = TRUE) {
  key = if (precision) "2_precision" else "2"
  default = identical(wording, "default")
  content = mine[[paste0(if (default) "content_default_" else "content_", key)]]
  minimum = if (default) mine$minimum_default else mine$minimum
  if (dependent && !use_ratio) {
    content = mine[[paste0(if (default) "content_broad_default_" else "content_broad_", key)]]
  } else if (dependent) {
    ratio = mine[[paste0(if (default) "content_ratio_default_" else "content_ratio_", key)]]
    content = tie_open(content, TRUE, ratio)
  }
  g2 = worst_status(c(content, minimum, "supported"))
  if (default && isTRUE(mine$flagged) && g2 != "contradicted") g2 = "open"
  list(content = content, minimum = minimum, assessment = assessment_of(c(g2, mine$stability)))
}
stopifnot(dependence_settings$r2 > 0, dependence_settings$r2 <= 1)
mode = arg_value("mode", "run")
workers = as.integer(arg_value("workers", "1"))
root = normalizePath(arg_value("root", "."), mustWork = TRUE)
sys.source(file.path(root, "analysis/shared/interval_rule.R"), envir = environment())
# --design-set=validation runs the cells of the validation simulation (validation_plan.md, Part B) instead of the
# reported cells: S1 and S2 at n = 500 and 2,500, and S3 at n = 1,000, 2,500, and 5,000 (10-fold).
design_set = arg_value("design-set", "reported")
stopifnot(design_set %in% c("reported", "validation"))
output_dir = arg_value("output-dir", file.path(root, if (design_set == "validation")
  "analysis/simulation/results/validation/workflow" else "analysis/simulation/results/workflow_round6"))
if (quick) output_dir = paste0(output_dir, "_quick")
cache_dir = arg_value("cache-dir", file.path(tempdir(), "workflow_round6_cache"))
if (quick) cache_dir = paste0(cache_dir, "_quick")
cell_filter = arg_value("cells")
# Variant of the tie rule for dependent predictors in the main outputs and their figures: "none", "narrow", or "broad".
dependence_variants = c("none", "narrow", "broad")
dependence_rule_main = arg_value("dependence-rule", "narrow")
stopifnot(mode %in% c("run", "verify", "verify_dependence", "timing", "tune",
  "none"), workers >= 1L,
  dependence_rule_main %in% dependence_variants)

settings = list(
  seed = 20261024L, # samples, folds, and true values of S1 and S2
  seed_new = 300000000L, # samples and true values of S3 and the near-boundary scenarios
  seed_permutations = 600000000L,
  seed_tune = 1000000000L,
  seed_folds = 1500000000L,
  replications = as.integer(arg_value("replications", if (quick) "6" else "500")),
  n_index = c(300L, 1000L, 5000L, 500L), # position in this vector enters the seeds
  permutations = 20L,
  permutations_next = 500L,
  precision_ratio = 0.1,
  prevalence = 0.20,
  truth_fits = if (quick) 10L else 100L,
  truth_fits_boundary = if (quick) 20L else 400L,
  tune_fits = if (quick) 20L else 400L,
  truth_test_n = if (quick) 5000L else 20000L,
  truth_permutations = 5L,
  nrounds = 100L,
  xgb_params = list(objective = "binary:logistic", max_depth = 3L, eta = 0.1, subsample = 1, colsample_bytree = 1,
    nthread = 1L),
  clip = 1e-15,
  # Defaults of csdg_check() in mlr3autoiml 0.4.1 and the factor of claim_relies_mainly().
  min_importance = 0.01,
  stability = 0.9,
  factor = 2,
  level = 0.95,
  max_r2 = 0.5,
  se_factor = 2,
  floor_se_factor = 2, # the shortfall of the minimum importance uses the doubled interval
  bootstrap = if (quick) 200L else 2000L,
  bootstrap_seed = 20261117L
)
predictors = paste0("X", 1:10)
p = length(predictors)

# ---- Conditions, designs, and cells ----

# Effects of the near-boundary scenarios from --mode=tune (results/workflow_round6/workflow_tuning.csv): for each
# margin m and n, PFI(X2) = 2 PFI(X3) and PFI(X1) = m PFI(X2) for the learner fitted on 0.9 n cases.
boundary_effects = data.table(
  scenario = c("B1.0", "B1.0", "B0.9", "B0.9", "B0.8", "B0.8"),
  n = c(1000L, 5000L, 1000L, 5000L, 1000L, 5000L),
  m = c(1, 1, 0.9, 0.9, 0.8, 0.8),
  b_A = c(1, 1, 0.9498, 0.9478, 0.9008, 0.8985),
  b_C = c(0.7541, 0.7450, 0.7500, 0.7386, 0.7593, 0.7449)
)
conditions = rbindlist(list(
  data.table(scenario = "S1", s = 1L, family = "items", label = "clear", n = c(300L, 1000L, 5000L), r1 = 0.9,
    r2 = 0.6, b_A = 1.2, b_B = 1.0, b_C = NA_real_, m = NA_real_),
  data.table(scenario = "S2", s = 2L, family = "items", label = "ambiguous", n = c(300L, 1000L, 5000L), r1 = 0.8,
    r2 = 0.8, b_A = 0.9, b_B = 0.9, b_C = NA_real_, m = NA_real_),
  data.table(scenario = "S3", s = 3L, family = "items", label = "learnable", n = c(300L, 500L), r1 = 0.9, r2 = 0.6,
    b_A = 2.4, b_B = 2.0, b_C = NA_real_, m = NA_real_),
  boundary_effects[, .(scenario, s = 3L + match(scenario, c("B1.0", "B0.9", "B0.8")), family = "boundary",
    label = sprintf("near the boundary (m = %s)", format(m, nsmall = 1L)), n, r1 = 0.8, r2 = 0.8, b_A, b_B = 1,
    b_C, m)]
), use.names = TRUE)
intercept_for_prevalence = function(linear_sd, prevalence = settings$prevalence) {
  grid = seq(-8, 8, by = 0.02)
  weight = dnorm(grid) / sum(dnorm(grid))
  linear = linear_sd * grid
  quadratic = 0.3 * (grid^2 - 1)
  share = function(b0) sum(outer(weight, weight) * plogis(b0 + outer(linear, quadratic, "+")))
  uniroot(function(b0) share(b0) - prevalence, c(-10, 5), tol = 1e-12)$root
}
# The linear part is normal and independent of X5, so the prevalence is a two-dimensional normal integral.
linear_sd = function(family, b_A, b_B, b_C) {
  if (family == "items") sqrt(b_A^2 + b_B^2 + 0.3^2) else sqrt(b_A^2 + b_B^2 + b_C^2 + 0.3^2)
}
set_intercepts = function(conditions) {
  conditions[, b0 := mapply(function(f, a, b, c) intercept_for_prevalence(linear_sd(f, a, b, c)), family, b_A, b_B,
    b_C)]
  conditions[]
}
if (design_set == "validation") {
  added = rbind(
    conditions[scenario %in% c("S1", "S2") & n == 1000L][rep(1:2, each = 2L)][, n := rep(c(500L, 2500L), 2L)],
    conditions[scenario == "S3" & n == 500L][rep(1L, 3L)][, n := c(1000L, 2500L, 5000L)])
  conditions = rbind(conditions, added)
}
conditions = set_intercepts(conditions)
condition_of = function(scenario_id, n_value) as.list(conditions[scenario == scenario_id & n == n_value])

# Fixed claims (assessed in both samples without selection) and fixed comparisons (first - factor * second) of each
# scenario, for the calibration of the interval.
fixed_claims = list(
  S1 = list(R = c("X1", "X3"), O = c("X1", "X3"), comparisons = list(c("X1", "X3", 1), c("X3", "X2", 2),
    c("X3", "X5", 2))),
  S2 = list(R = c("X3", "X1"), O = c("X1", "X2"), comparisons = list(c("X1", "X2", 1), c("X3", "X1", 1))),
  S3 = list(R = c("X1", "X3"), O = c("X1", "X3"), comparisons = list(c("X1", "X3", 1), c("X3", "X2", 2),
    c("X3", "X5", 2))),
  B = list(R = c("X1", "X2"), O = c("X1", "X2"), comparisons = list(c("X1", "X2", 1), c("X1", "X3", 2),
    c("X2", "X3", 2)))
)
fixed_of = function(scenario_id) fixed_claims[[if (startsWith(scenario_id, "B")) "B" else scenario_id]]

designs = data.table(design = c("K10", "K5", "R10xK10"), folds = c(10L, 5L, 10L), repetitions = c(1L, 1L, 10L),
  code = 1:3, train_share = c(0.9, 0.8, 0.9), label = c("K = 10", "K = 5", "10 x 10"),
  variance = c("nadeau_bengio", "nadeau_bengio", "bouckaert_frank"), role = c("main", "main", "sensitivity"))
design_of = function(design_id) as.list(designs[design == design_id])
# Designs of the outputs: the 10 x 10 cells are also reported under the variance "rcv_k" (design "R10xK10_rcv_k"),
# the rule of the article for repeated cross-validation; the variance of Bouckaert and Frank (design "R10xK10") is a
# sensitivity analysis.
output_designs = rbind(designs, data.table(design = "R10xK10_rcv_k", folds = 10L, repetitions = 10L, code = 4L,
  train_share = 0.9, label = "10 x 10", variance = "rcv_k", role = "main"))
cells = rbind(
  conditions[!(scenario == "B0.8" & n == 5000L), .(scenario, n, design = "K10")],
  CJ(scenario_n = c("S1_1000", "S3_500", "B1.0_1000"), design = c("K5", "R10xK10"))[,
    .(scenario = sub("_.*$", "", scenario_n), n = as.integer(sub("^.*_", "", scenario_n)), design)]
)
if (design_set == "validation") {
  cells = data.table(scenario = c("S1", "S1", "S2", "S2", "S3", "S3", "S3"),
    n = c(500L, 2500L, 500L, 2500L, 1000L, 2500L, 5000L), design = "K10")
}
cells[, cell := sprintf("%s_n%d_%s", scenario, n, design)]
if (quick && mode != "verify_dependence") cells = cells[n <= 1000L]
# Replications per cell (settings$replications unless listed here; the cache of a cell can be extended later).
# --cell-replications=<cell>:<count>,... sets them for single cells.
cell_replications = as.integer(arg_value("replications-expensive", "250")) |>
  rep(4L) |>
  setNames(c("S1_n1000_R10xK10", "S3_n500_R10xK10", "B1.0_n1000_R10xK10", "B0.9_n5000_K10"))
if (!is.null(arg_value("cell-replications"))) {
  pairs = strsplit(strsplit(arg_value("cell-replications"), ",", fixed = TRUE)[[1L]], ":", fixed = TRUE)
  cell_replications[vapply(pairs, `[[`, character(1L), 1L)] = as.integer(vapply(pairs, `[[`, character(1L), 2L))
}
cells[, replications := settings$replications]
cells[cell %in% names(cell_replications), replications := pmin(settings$replications,
  cell_replications[cell])]
if (!is.null(cell_filter)) {
  wanted = strsplit(cell_filter, ",", fixed = TRUE)[[1L]]
  stopifnot(all(wanted %in% cells$cell))
}

# ---- Data-generating processes ----

# S1, S2, S3: X1 and X2 items of Z1 with reliabilities r1 and r2, X3 an item of Z2
# (reliability .8), X4 = Z3, X5 with a quadratic effect, X6 = .6 X3 + .8 e (no effect), X7 to X10 noise.
# B scenarios: X1, X2, X3 items (reliability .8) of the independent Z1, Z2, Z3, X4 = Z4, X5 quadratic, X6 = .6 X3 + .8 e,
# X7 to X10 noise.
simulate_data = function(n, sc) {
  if (identical(sc$family, "boundary")) return(simulate_boundary(n, sc))
  z = matrix(rnorm(3L * n), n)
  e = matrix(rnorm(9L * n), n)
  x = cbind(
    X1 = sqrt(sc$r1) * z[, 1L] + sqrt(1 - sc$r1) * e[, 1L],
    X2 = sqrt(sc$r2) * z[, 1L] + sqrt(1 - sc$r2) * e[, 2L],
    X3 = sqrt(0.8) * z[, 2L] + sqrt(0.2) * e[, 3L],
    X4 = z[, 3L],
    X5 = e[, 4L],
    X6 = 0,
    X7 = e[, 6L], X8 = e[, 7L], X9 = e[, 8L], X10 = e[, 9L]
  )
  x[, "X6"] = 0.6 * x[, "X3"] + 0.8 * e[, 5L]
  eta = sc$b0 + sc$b_A * z[, 1L] + sc$b_B * z[, 2L] + 0.3 * z[, 3L] + 0.3 * (x[, "X5"]^2 - 1)
  list(x = x, y = as.integer(runif(n) < plogis(eta)))
}
simulate_boundary = function(n, sc) {
  z = matrix(rnorm(4L * n), n)
  e = matrix(rnorm(9L * n), n)
  x = cbind(
    X1 = sqrt(0.8) * z[, 1L] + sqrt(0.2) * e[, 1L],
    X2 = sqrt(0.8) * z[, 2L] + sqrt(0.2) * e[, 2L],
    X3 = sqrt(0.8) * z[, 3L] + sqrt(0.2) * e[, 3L],
    X4 = z[, 4L],
    X5 = e[, 4L],
    X6 = 0,
    X7 = e[, 6L], X8 = e[, 7L], X9 = e[, 8L], X10 = e[, 9L]
  )
  x[, "X6"] = 0.6 * x[, "X3"] + 0.8 * e[, 5L]
  eta = sc$b0 + sc$b_A * z[, 1L] + sc$b_B * z[, 2L] + sc$b_C * z[, 3L] + 0.3 * z[, 4L] + 0.3 * (x[, "X5"]^2 - 1)
  list(x = x, y = as.integer(runif(n) < plogis(eta)))
}

# Stratified K-fold assignment.
stratified_folds = function(y, k) {
  events = which(y == 1L)
  non_events = which(y == 0L)
  dealt = c(events[sample.int(length(events))], non_events[sample.int(length(non_events))])
  fold = integer(length(y))
  fold[dealt] = rep_len(seq_len(k), length(y))
  fold
}
test_sets = function(fold) lapply(seq_len(max(fold)), function(k) which(fold == k))

# ---- Seeds ----

# The sample size 2,500 of the validation cells takes position 5 (outside `settings`, so that the cache keys of the
# reported cells stay as they are).
i_n_of = function(n) match(n, c(settings$n_index, 2500L))
replication_seed = function(sc, replication) {
  base = if (sc$s <= 2L) settings$seed else settings$seed_new
  base + 1000000L * sc$s + 100000L * i_n_of(sc$n) + replication
}
# Truth fit m at the training share of a design: S1 and S2 with 0.9 n retain their original seeds.
truth_seed = function(sc, train_share, m) {
  if (sc$s <= 2L && train_share == 0.9) return(settings$seed + 5000000L + 1000000L * sc$s + 100000L * i_n_of(sc$n) + m)
  settings$seed_new + 50000000L + 1000000L * sc$s + 100000L * i_n_of(sc$n) + m + if (train_share == 0.8) 50000L else 0L
}
cell_offset = function(sc, replication) {
  i = i_n_of(sc$n)
  if (i <= 4L) return(400000L * (sc$s - 1L) + 100000L * (i - 1L) + replication)
  5000000L + 400000L * (sc$s - 1L) + 100000L * (i - 5L) + replication
}
permutation_seed = function(sc, design, replication, stage, extension = FALSE) {
  settings$seed_permutations + 100000000L * (design$code - 1L) + 50000000L * extension + 10000000L * (stage - 1L) +
    cell_offset(sc, replication)
}
fold_seed = function(sc, design, replication, stage) {
  settings$seed_folds + 100000000L * (design$code - 1L) + 10000000L * (stage - 1L) + cell_offset(sc, replication)
}

# ---- Learner, loss, and held-out PFI ----

fit_learner = function(x, y) {
  xgb.train(params = settings$xgb_params, data = xgb.DMatrix(x, label = y, nthread = 1L),
    nrounds = settings$nrounds, verbose = 0)
}
predict_learner = function(model, x) predict(model, xgb.DMatrix(x, nthread = 1L))
row_log_loss = function(y, prob) {
  prob = pmin(pmax(prob, settings$clip), 1 - settings$clip)
  -(y * log(prob) + (1 - y) * log(1 - prob))
}
log_loss = function(y, prob) mean(row_log_loss(y, prob))

# Held-out PFI of every fit (one per test set; r K fits for repeated cross-validation): raw values fits x p x R. The
# fitted models are kept so that further permutations can be added. `permutation(k, j, r, m)` can supply the
# permutations (used to reproduce the seeds of mlr3autoiml in --mode=verify).
cross_validated_pfi = function(x, y, tests, folds, repetitions = settings$permutations, permutation = NULL) {
  fits = length(tests)
  raw = array(NA_real_, c(fits, p, repetitions), dimnames = list(NULL, colnames(x), NULL))
  loss = loss_baseline = numeric(fits)
  n_test = integer(fits)
  models = vector("list", fits)
  for (k in seq_len(fits)) {
    test = tests[[k]]
    m = length(test)
    model = fit_learner(x[-test, , drop = FALSE], y[-test])
    x_test = x[test, , drop = FALSE]
    y_test = y[test]
    loss[[k]] = log_loss(y_test, predict_learner(model, x_test))
    loss_baseline[[k]] = log_loss(y_test, rep(mean(y[-test]), m))
    copies = x_test[rep.int(seq_len(m), p * repetitions), , drop = FALSE]
    for (j in seq_len(p)) {
      for (r in seq_len(repetitions)) {
        perm = if (is.null(permutation)) sample.int(m) else permutation(k, j, r, m)
        copies[((j - 1L) * repetitions + r - 1L) * m + seq_len(m), j] = x_test[perm, j]
      }
    }
    block_loss = colMeans(matrix(row_log_loss(rep.int(y_test, p * repetitions), predict_learner(model, copies)), m))
    raw[k, , ] = t(matrix(block_loss, repetitions, p)) - loss[[k]]
    n_test[[k]] = m
    models[[k]] = model
  }
  list(P = apply(raw, c(1L, 2L), mean), raw = raw, loss = loss, loss_baseline = loss_baseline, n_test = n_test,
    n_train = length(y) - n_test, cor = cor(x), folds = folds, models = models, tests = tests)
}

# The next number of permutations of the precision rule: further permutations of the predictors in `which` in every
# fit, added to the first ones; the result holds only these predictors (a claim about other predictors is not checked
# with it). If the test set has fewer rows m than further permutations, the loss of row i with the permuted value of
# row v is computed once for every pair (an m x m matrix), and each permutation's loss is read from it; this gives the
# same values as predicting every permuted copy.
extend_permutations = function(cv, x, y, which = predictors, total = settings$permutations_next) {
  have = dim(cv$raw)[[3L]]
  extra = total - have
  columns = match(which, colnames(cv$P))
  raw = array(NA_real_, c(nrow(cv$P), length(columns), total), dimnames = list(NULL, which, NULL))
  raw[, , seq_len(have)] = cv$raw[, columns, , drop = FALSE]
  for (k in seq_along(cv$tests)) {
    test = cv$tests[[k]]
    m = length(test)
    x_test = x[test, , drop = FALSE]
    y_test = y[test]
    for (i in seq_along(columns)) {
      j = columns[[i]]
      perms = replicate(extra, sample.int(m))
      if (m < extra) {
        copies = x_test[rep.int(seq_len(m), m), , drop = FALSE]
        copies[, j] = rep(x_test[, j], each = m)
        pair_loss = matrix(row_log_loss(rep.int(y_test, m), predict_learner(cv$models[[k]], copies)), m)
        block = colMeans(matrix(pair_loss[cbind(rep.int(seq_len(m), extra), as.vector(perms))], m))
      } else {
        copies = x_test[rep.int(seq_len(m), extra), , drop = FALSE]
        copies[, j] = x_test[as.vector(perms), j]
        block = colMeans(matrix(row_log_loss(rep.int(y_test, extra), predict_learner(cv$models[[k]], copies)), m))
      }
      raw[k, i, have + seq_len(extra)] = block - cv$loss[[k]]
    }
  }
  cv$raw = raw
  cv$P = apply(raw, c(1L, 2L), mean)
  cv
}

# ---- Default criteria of mlr3autoiml 0.4.1 ----

q_level = function(df) qt(1 - (1 - settings$level) / 2, df)

# .csdg_mc_average(): Monte Carlo standard error and threshold of a learner average of a margin raw_a - factor * raw_b
# (or of raw_a alone) from the permutation values (fits x R matrices).
mc_average = function(raw_a, raw_b = NULL, factor = 1) {
  repetitions = ncol(raw_a)
  v = apply(raw_a, 1L, var) / repetitions
  if (!is.null(raw_b)) v = v + apply(factor * raw_b, 1L, var) / repetitions
  se = sqrt(sum(v)) / nrow(raw_a)
  c(se = se, threshold = q_level(repetitions - 1L) * se)
}

# .csdg_margin_status() with interval_rule = "open_if_inconclusive" and the standard error multiplied by se_factor.
margin_statuses = function(estimate, se, threshold, q, delta, strict, se_factor) {
  lower = estimate - se_factor * q * se
  upper = estimate + se_factor * q * se
  point = if (strict) estimate > 0 else estimate >= 0
  beyond = abs(estimate) > threshold
  fifelse(!point & beyond & upper <= -delta, "contradicted", fifelse(point & beyond & lower >= delta, "supported",
    "open"))
}

# .csdg_floor_status(): minimum importance.
floor_status = function(estimate, tau, threshold, upper, has_scale) {
  if (!has_scale) return("open")
  if (abs(estimate - tau) <= threshold) return("open")
  if (estimate >= tau) return("supported")
  if (upper < tau) "contradicted" else "open"
}

worst_status = function(statuses) {
  if (any(statuses == "contradicted")) "contradicted" else if (any(statuses == "open")) "open" else "supported"
}
assessment_of = function(statuses) {
  switch(worst_status(statuses), contradicted = "not_met", open = "unresolved", supported = "met")
}

# .csdg_classify_failing(): a failing fit fails beyond Monte Carlo error (with the Holm step-down when every fit is
# required) and by at least the smallest relevant difference; otherwise it is undecided.
classify_failing = function(folds, need, repetitions, delta) {
  fits = nrow(folds)
  folds[, beyond := NA]
  failing = which(!folds$holds & !is.na(folds$se))
  if (length(failing)) {
    d = abs(folds$d[failing])
    se = folds$se[failing]
    if (need >= fits) {
      ratio = ifelse(se > 0, d / se, ifelse(d > 0, Inf, 0))
      ordering = order(-ratio)
      beyond_new = logical(length(failing))
      still = TRUE
      for (i in seq_along(ordering)) {
        idx = ordering[[i]]
        q_i = qt(1 - (1 - settings$level) / (2 * (fits - i + 1L)), repetitions - 1L)
        if (still && d[[idx]] > q_i * se[[idx]]) beyond_new[[idx]] = TRUE else still = FALSE
      }
    } else {
      beyond_new = d > q_level(repetitions - 1L) * se
    }
    folds[failing, beyond := beyond_new]
  }
  folds[, class := fifelse(holds, "holds", fifelse(beyond %in% TRUE & abs(d) >= delta, "fails", "undecided"))]
  folds
}

# csdg_check() for a claim of claim_relies_mainly() (kind "relies_mainly"), claim_order() (kind "order"), or
# claim_top_k() (kind "top_k", used by the validation of the final tie rule in out_of_design_simulation.R) on one
# learner, with the content decided at standard-error factor 1 (the unwidened comparator) and under the interval rule
# (suffix "_2": factor 2, or 3 for a comparison of predictors with squared correlation >= .16 in the analysis data).
# G0a, G0b, and the procedure property are supported. Also returned: whether every comparison meets the precision rule (one tenth of the doubled
# standard error under both rules), the largest common standard-error factors at which the content (c_content: interval
# beyond the smallest relevant difference and the Monte Carlo rule; c_zero: interval beyond 0 only, as in the criteria
# simulation) and the claim (c_met) are still supported or met, and the largest multiple of the rule's factors at which
# they are (c_content_rule, c_met_rule; the claim is met under the rule exactly when c_met_rule >= 1).
check_claim = function(cv, claim, variance = "bouckaert_frank") {
  P = cv$P
  avg = colMeans(P)
  raw = cv$raw
  fits = nrow(P)
  repetitions = dim(raw)[[3L]]
  # Variance of the learner average: (1/(rK) + n_test/n_train) s^2 (Bouckaert and Frank, 2004; for r = 1 the
  # correction of Nadeau and Bengio, 2003) or, with variance = "rcv_k", (1/K + n_test/n_train) s^2, which does not
  # credit the repetitions.
  correction = (if (identical(variance, "rcv_k")) 1 / cv$folds else 1 / fits) + mean(cv$n_test) / mean(cv$n_train)
  q = q_level(cv$folds - 1L)
  improvement = mean(cv$loss_baseline - cv$loss)
  tau = settings$min_importance * improvement
  delta = settings$min_importance * max(improvement, 0)
  need = as.integer(ceiling(settings$stability * fits - 1e-8))
  relies = identical(claim$kind, "relies_mainly")
  # A top-k claim compares each named predictor with every other predictor at factor 1 (strict, as claim_top_k()); its
  # minimum importance and stability are those of a relies-mainly claim with factor 1.
  topk = identical(claim$kind, "top_k")
  if (relies || topk) {
    S = claim$predictors
    f = if (topk) 1 else claim$factor
    others = setdiff(colnames(P), S)
    pairs = CJ(j = S, l = others, sorted = FALSE)
    strict = topk
  } else {
    a = claim$first
    b = claim$second
    pairs = data.table(j = a, l = b)
    f = 1
    strict = TRUE
  }
  comp = rbindlist(lapply(seq_len(nrow(pairs)), function(i) {
    j = pairs$j[[i]]
    l = pairs$l[[i]]
    values = P[, j] - f * P[, l]
    mc = mc_average(raw[, j, ], raw[, l, ], f)
    list(predictor = j, versus = l, estimate = mean(values), se = sqrt(correction * var(values)), mc_se = mc[["se"]],
      threshold = mc[["threshold"]])
  }))
  # Factor of the interval rule for each comparison.
  comp[, rule_factor := settings$se_factor]
  if (!is.null(cv$cor)) {
    comp[, pair_r2 := cv$cor[cbind(predictor, versus)]^2]
    comp[pair_r2 >= factor_settings$se_factor_r2 - 1e-12, rule_factor := factor_settings$se_factor_dependent]
    comp[, pair_r2 := NULL]
  }
  comp[, `:=`(status_1 = margin_statuses(estimate, se, threshold, q, delta, strict, 1),
    status_2 = margin_statuses(estimate, se, threshold, q, delta, strict, rule_factor),
    point = if (strict) estimate > 0 else estimate >= 0, beyond = abs(estimate) > threshold,
    mc_ratio = fifelse(mc_se <= 0, 0, fifelse(se <= 0, Inf, mc_se / (settings$se_factor * se))))]
  # Precision rule (.csdg_mc_precise() with mc_precision = 0.1 and mc_repetitions = 500): with fewer than 500
  # permutations, a comparison whose Monte Carlo standard error exceeds one tenth of its doubled standard error is open
  # whatever its estimate. Further permutations are needed unless a precise comparison already contradicts the content.
  comp[, imprecise := repetitions < settings$permutations_next & mc_ratio > settings$precision_ratio]
  comp[, status_2_precision := fifelse(imprecise, "open", status_2)]
  precise = !any(comp$imprecise)
  # Ratio comparisons of an order claim (ratio decision of the tie rule): first - 2 second and second - 2 first, judged
  # as the comparisons of a relies-mainly claim (factor of the interval rule, smallest relevant difference, Monte Carlo
  # rule on the same permutations as the claim).
  ratio_table = function(prs) {
    tab = rbindlist(lapply(prs, function(pr) {
      values = P[, pr[[1L]]] - 2 * P[, pr[[2L]]]
      mc = mc_average(raw[, pr[[1L]], ], raw[, pr[[2L]], ], 2)
      list(predictor = pr[[1L]], versus = pr[[2L]], estimate = mean(values), se = sqrt(correction * var(values)),
        mc_se = mc[["se"]], threshold = mc[["threshold"]])
    }))
    tab[, rule_factor := settings$se_factor]
    if (!is.null(cv$cor)) {
      tab[cv$cor[cbind(predictor, versus)]^2 >= factor_settings$se_factor_r2 - 1e-12,
        rule_factor := factor_settings$se_factor_dependent]
    }
    tab[, `:=`(status_1 = margin_statuses(estimate, se, threshold, q, delta, FALSE, 1),
      status_2 = margin_statuses(estimate, se, threshold, q, delta, FALSE, rule_factor),
      mc_ratio = fifelse(mc_se <= 0, 0, fifelse(se <= 0, Inf, mc_se / (settings$se_factor * se))))]
    tab[, status_2_precision := fifelse(repetitions < settings$permutations_next &
      mc_ratio > settings$precision_ratio, "open", status_2)]
    tab
  }
  ratio = NULL
  if (!relies && !topk) ratio = ratio_table(list(c(a, b), c(b, a)))
  # Within a top set or a claim with a stated factor below two, the mirrored decision applies
  # separately to each dependent pair. Larger stated factors keep their direct contrasts.
  compare_set = uses_mirrored_set(claim)
  tie_rows = integer(0L)
  if (compare_set && !is.null(cv$cor)) {
    tie_rows = which(cv$cor[cbind(comp$predictor, comp$versus)]^2 >= dependence_settings$r2 - 1e-12)
    if (length(tie_rows)) {
      ratio = ratio_table(unlist(lapply(tie_rows, function(i) list(c(comp$predictor[[i]], comp$versus[[i]]),
        c(comp$versus[[i]], comp$predictor[[i]]))), recursive = FALSE))
    }
  }
  # The forward and reverse rows for a pair are adjacent. Use the means from the original fold scores.
  ratio_decision = function(k) {
    if (is.null(ratio)) return(NA_character_)
    j = seq.int(1L, nrow(ratio), by = 2L)
    pass = ratio[[paste0("status_", k)]] == "supported"
    .mirrored_order(pass[j], pass[j + 1L], unname(avg[ratio$predictor[j]]), unname(avg[ratio$versus[j]]))
  }
  decisions = lapply(c("1", "2", "2_precision"), ratio_decision)
  names(decisions) = c("1", "2", "2_precision")
  # Only a uniquely supported direction with a positive, larger mean can trigger extra
  # permutations when precision alone prevents the order from being decided.
  ratio_blocked = FALSE
  if (!is.null(ratio)) {
    deciding = compare_set || (!is.null(cv$cor) && cv$cor[a, b]^2 >= dependence_settings$r2 - 1e-12)
    ratio_blocked = deciding && any(decisions[["2"]] != "open" & decisions[["2_precision"]] == "open")
  }
  escalate = (!precise || ratio_blocked) && worst_status(comp$status_2_precision) != "contradicted"
  # The weakest comparison (.csdg_weakest_order with the interval of the rule).
  weakest = comp[order(match(status_2_precision, c("contradicted", "open", "supported")),
    estimate - rule_factor * q * se, estimate)][1L]
  critical = with(comp, fifelse(point & beyond, fifelse(se > 0, (estimate - delta) / (q * se),
    fifelse(estimate >= delta, Inf, -Inf)), -Inf))
  critical_zero = with(comp, fifelse(se > 0, estimate / (q * se), fifelse(estimate > 0, Inf, -Inf)))
  has_scale = improvement > 0
  floor_named = if (relies || topk) S else a
  floor_statuses = vapply(floor_named, function(j) {
    upper = avg[[j]] + settings$floor_se_factor * q * sqrt(correction * var(P[, j]))
    floor_status(avg[[j]], tau, mc_average(raw[, j, ])[["threshold"]], upper, has_scale)
  }, character(1L))
  minimum = if (has_scale) worst_status(floor_statuses) else "open"
  fold_rows = lapply(seq_len(fits), function(k) {
    Pk = P[k, ]
    if (relies || topk) {
      top = names(Pk)[order(-Pk, seq_along(Pk))][seq_along(S)]
      j = S[which.min(Pk[S])]
      l = others[which.max(Pk[others])]
      holds = setequal(top, S) && min(Pk[S]) > max(Pk[others]) && min(Pk[S]) >= f * max(Pk[others])
      f_eff = if (Pk[[l]] >= 0) f else 1
      d = Pk[[j]] - f_eff * Pk[[l]]
      se = sqrt(var(raw[k, j, ]) / repetitions + var(f_eff * raw[k, l, ]) / repetitions)
    } else {
      holds = Pk[[a]] > Pk[[b]]
      d = Pk[[a]] - Pk[[b]]
      se = sqrt(var(raw[k, a, ]) / repetitions + var(raw[k, b, ]) / repetitions)
    }
    list(holds = holds, d = d, se = se)
  })
  folds = classify_failing(rbindlist(fold_rows), need, repetitions, delta)
  n_holds = sum(folds$class == "holds")
  n_undecided = sum(folds$class == "undecided")
  # .csdg_stability(): a shortfall of the share of fits leaves stability open (the fold results carry the held-out
  # sampling error); the classification of the failing fits is kept for the counts.
  stability = if (n_holds >= need) "supported" else "open"
  named = if (relies || topk) S else c(a, b)
  flagged_named = character(0L)
  flagged = if (is.null(cv$cor)) NA else {
    r2_on_others = 1 - 1 / diag(solve(cv$cor))
    flagged_named = named[r2_on_others[named] >= settings$max_r2 - 1e-12]
    length(flagged_named) > 0L
  }
  out = list(minimum = minimum, stability = stability, flagged = flagged, folds_holding = n_holds,
    folds_undecided = n_undecided, fits = fits, need = need, precise = precise, escalate = escalate,
    ratio_blocked = ratio_blocked,
    precision_ratio = max(comp$mc_ratio), permutations = repetitions,
    content_2_precision = worst_status(comp$status_2_precision),
    c_content = min(critical), c_zero = min(critical_zero),
    c_met = if (minimum == "supported" && stability == "supported") min(critical) else -Inf,
    c_content_rule = min(critical / comp$rule_factor),
    c_met_rule = if (minimum == "supported" && stability == "supported") min(critical / comp$rule_factor) else -Inf,
    binding_estimate = weakest$estimate, binding_se = weakest$se, binding_mc_se = weakest$mc_se,
    binding_versus = weakest$versus, improvement = improvement, variance = variance,
    comparisons = comp[, .(predictor, versus, estimate, se, mc_se, threshold, rule_factor)],
    flagged_named = flagged_named,
    floors = data.table(predictor = floor_named, estimate = unname(avg[floor_named]),
      threshold = vapply(floor_named, function(j) mc_average(raw[, j, ])[["threshold"]], numeric(1L))))
  # Default wording (without "under marginal permutation"): the extrapolation screen is an unresolved threat if a named
  # predictor is flagged; it bears on the marginal PFI of the flagged predictors, so a contradicted comparison of a
  # flagged predictor and a contradicted minimum importance of a flagged predictor are open (mlr3autoiml 0.4.1), and
  # the claim is open unless another property contradicts it.
  extrapolation_open = function(status, first, second) {
    fifelse(status == "contradicted" & (first %in% flagged_named | second %in% flagged_named), "open", status)
  }
  floor_default = fifelse(floor_statuses == "contradicted" & floor_named %in% flagged_named, "open", floor_statuses)
  out$minimum_default = if (has_scale) worst_status(floor_default) else "open"
  out$ratio_comparisons = ratio
  out$ratio_estimate = if (is.null(ratio)) NA_real_ else ratio$estimate[[1L]]
  out$ratio_se = if (is.null(ratio)) NA_real_ else ratio$se[[1L]]
  out$ratio_mirrored_estimate = if (is.null(ratio)) NA_real_ else ratio$estimate[[2L]]
  out$ratio_mirrored_se = if (is.null(ratio)) NA_real_ else ratio$se[[2L]]
  # Top-k claim under the tie rule: the comparisons within a dependent pair take their ratio decision, the others keep
  # their own interval; content_ratio_* is the content under the rule, pair_ratio_* the decision of the first such
  # comparison.
  for (k in names(decisions)) {
    statuses = decisions[[k]]
    if (compare_set) {
      statuses = comp[[paste0("status_", k)]]
      if (length(tie_rows)) statuses[tie_rows] = decisions[[k]]
      out[[paste0("pair_ratio_", k)]] = decisions[[k]][[1L]]
    }
    # Screen the individual comparisons before combining them. A flag on one member
    # of a proposed set cannot invalidate a contradiction involving another member.
    screened = if (compare_set || !is.null(ratio)) {
      extrapolation_open(statuses, comp$predictor, comp$versus)
    } else statuses
    out[[paste0("content_ratio_", k)]] = if (compare_set) worst_status(statuses) else statuses
    out[[paste0("content_ratio_default_", k)]] = if (compare_set) worst_status(screened) else screened
  }
  if (compare_set) out$tie_comparisons = length(tie_rows)
  # Under scope "all" only the affected comparisons remain open. A separate comparison
  # outside the pair can still contradict the claim, including when the wording is broad.
  related = if (is.null(cv$cor)) rep(FALSE, nrow(comp)) else
    cv$cor[cbind(comp$predictor, comp$versus)]^2 >= dependence_settings$r2 - 1e-12
  for (k in c("1", "2", "2_precision")) {
    broad = fifelse(related, "open", comp[[paste0("status_", k)]])
    out[[paste0("content_broad_", k)]] = worst_status(broad)
    out[[paste0("content_broad_default_", k)]] = worst_status(extrapolation_open(broad, comp$predictor, comp$versus))
    content = worst_status(comp[[paste0("status_", k)]])
    g2 = worst_status(c(content, minimum, "supported"))
    content_default = worst_status(extrapolation_open(comp[[paste0("status_", k)]], comp$predictor, comp$versus))
    g2_default = worst_status(c(content_default, out$minimum_default, "supported"))
    if (isTRUE(flagged) && g2_default != "contradicted") g2_default = "open"
    out[[paste0("content_", k)]] = content
    out[[paste0("content_default_", k)]] = content_default
    out[[paste0("assessment_", k)]] = assessment_of(c(g2, stability))
    out[[paste0("assessment_default_", k)]] = assessment_of(c(g2_default, stability))
  }
  out
}

# ---- True learner-level values ----

# One fit on an independent training sample of n_train cases, evaluated on an independent test sample. `which` restricts the PFI to some predictors (used by --mode=tune).
truth_fit = function(sc, n_train, seed, which = seq_len(p)) {
  set.seed(seed)
  train = simulate_data(n_train, sc)
  model = fit_learner(train$x, train$y)
  test = simulate_data(settings$truth_test_n, sc)
  base = log_loss(test$y, predict_learner(model, test$x))
  featureless = log_loss(test$y, rep(mean(train$y), length(test$y)))
  pfi = rep(NA_real_, p)
  pfi[which] = vapply(which, function(j) {
    mean(vapply(seq_len(settings$truth_permutations), function(r) {
      x_perm = test$x
      x_perm[, j] = x_perm[sample.int(nrow(x_perm)), j]
      log_loss(test$y, predict_learner(model, x_perm)) - base
    }, numeric(1L)))
  }, numeric(1L))
  c(setNames(pfi, predictors), improvement = featureless - base, loss = base, loss_featureless = featureless,
    prevalence_test = mean(test$y))
}

symmetric_pair = function(sc) {
  (identical(sc$family, "items") && isTRUE(all.equal(sc$r1, sc$r2))) ||
    (identical(sc$family, "boundary") && isTRUE(all.equal(sc$b_A, sc$b_B)))
}

# Expected PFI and improvement over the training samples; exchangeable X1 and X2 (S2, B1.0) get their average.
summarize_truth_values = function(values, sc, n_train) {
  pfi_raw = colMeans(values[, predictors, drop = FALSE])
  se_raw = apply(values[, predictors, drop = FALSE], 2L, sd) / sqrt(nrow(values))
  pfi = pfi_raw
  se = se_raw
  symmetric = symmetric_pair(sc)
  if (symmetric) {
    pair = rowMeans(values[, c("X1", "X2")])
    pfi[c("X1", "X2")] = mean(pair)
    se[c("X1", "X2")] = sd(pair) / sqrt(length(pair))
  }
  data.table(scenario = sc$scenario, n = sc$n, n_train = n_train, predictor = predictors, true_pfi = pfi, mc_se = se,
    raw_estimate = pfi_raw, raw_mc_se = se_raw, symmetrized = symmetric & predictors %in% c("X1", "X2"),
    improvement = mean(values[, "improvement"]), improvement_mc_se = sd(values[, "improvement"]) / sqrt(nrow(values)),
    loss = mean(values[, "loss"]), loss_featureless = mean(values[, "loss_featureless"]),
    prevalence = mean(values[, "prevalence_test"]), fits = nrow(values))
}

# Truth of a claim and its position relative to the boundary: R, true if each named
# predictor has at least twice the true PFI of every other predictor and at least 1% of the true improvement; O, true if
# PFI(first) - PFI(second) is at least 1% of the true improvement, false if it is at most 0, boundary otherwise.
# true_margin is the true value divided by the value the claim requires (R: min named / (2 max other); O: PFI(first) /
# PFI(second)); 1 is the boundary.
claim_truth = function(pfi, improvement, kind, first, second) {
  delta = settings$min_importance * max(improvement, 0)
  if (kind == "R") {
    named = c(first, second)
    others = setdiff(predictors, named)
    ratio = min(pfi[named]) / max(pfi[others])
    holds = min(pfi[named]) >= settings$factor * max(pfi[others]) && min(pfi[named]) >= delta
    list(truth = if (holds) "true" else "false", true_ratio = ratio, true_margin = ratio / settings$factor,
      true_difference = min(pfi[named]) - settings$factor * max(pfi[others]))
  } else {
    difference = pfi[[first]] - pfi[[second]]
    list(truth = if (difference <= 0) "false" else if (difference >= delta) "true" else "boundary",
      true_ratio = pfi[[first]] / pfi[[second]], true_margin = pfi[[first]] / pfi[[second]],
      true_difference = difference)
  }
}

# ---- One replication ----

draw_samples = function(sc, replication) {
  set.seed(replication_seed(sc, replication))
  explore = simulate_data(sc$n, sc)
  explore$fold = stratified_folds(explore$y, 10L)
  confirm = simulate_data(sc$n, sc)
  confirm$fold = stratified_folds(confirm$y, 10L)
  list(explore = explore, confirm = confirm)
}

# Test sets of a design: the 10-fold split drawn with the sample (K = 10 and the first repetition of 10 x 10); the
# 5-fold split and the further nine 10-fold splits from their own seeds.
design_tests = function(sample, sc, design, replication, stage) {
  if (design$design == "K10") return(test_sets(sample$fold))
  set.seed(fold_seed(sc, design, replication, stage))
  if (design$design == "K5") return(test_sets(stratified_folds(sample$y, 5L)))
  splits = c(list(sample$fold), lapply(2:10, function(r) stratified_folds(sample$y, 10L)))
  unlist(lapply(splits, test_sets), recursive = FALSE)
}

state_claims = function(cv) {
  avg = colMeans(cv$P)
  ranking = names(avg)[order(-avg, seq_along(avg))]
  list(ranking = ranking, avg = avg,
    R = list(kind = "relies_mainly", predictors = ranking[1:2], factor = settings$factor),
    O = list(kind = "order", first = ranking[[1L]], second = ranking[[2L]]))
}

# The point estimates satisfy the claim (R: each named predictor has at least twice the fold-averaged PFI of every other
# predictor; O: PFI(first) > PFI(second)).
point_claim_holds = function(avg, claim) {
  if (identical(claim$kind, "relies_mainly")) {
    others = setdiff(names(avg), claim$predictors)
    min(avg[claim$predictors]) >= claim$factor * max(avg[others])
  } else {
    avg[[claim$first]] > avg[[claim$second]]
  }
}

stage_columns = function(check, stage) {
  # A precise reversal of the simple difference can stop the simulation at 20 shuffles.
  # In that case only the precision-checked contrasts can decide the order.
  if (isTRUE(check$ratio_blocked) || !is.null(check$tie_comparisons)) {
    check$content_ratio_2 = check$content_ratio_2_precision
  }
  keep = c("content_1", "content_2", "minimum", "stability", "assessment_1", "assessment_2", "assessment_default_2",
    "content_broad_1", "content_broad_2", "content_default_2", "content_broad_default_2", "minimum_default",
    "flagged", "folds_holding", "folds_undecided", "fits", "need", "precise", "precision_ratio", "permutations",
    "escalated", "precise_after", "assessment_2_before", "content_2_before", "content_ratio_1", "content_ratio_2",
    "ratio_estimate", "ratio_se", "ratio_mirrored_estimate", "ratio_mirrored_se", "c_content", "c_zero", "c_met",
    "c_content_rule", "c_met_rule",
    "binding_estimate", "binding_se", "binding_mc_se", "binding_versus", "improvement")
  # Only sets subject to mirrored contrasts need a separate screened status.
  if (!is.null(check$tie_comparisons)) {
    check$content_ratio_default_2 = check$content_ratio_default_2_precision
    keep = c(keep, "content_ratio_default_2")
  }
  setNames(check[keep], paste0(stage, "_", keep))
}

run_replication = function(cell, replication) {
  sc = condition_of(cell$scenario, cell$n)
  design = design_of(cell$design)
  samples = draw_samples(sc, replication)
  fixed = fixed_of(sc$scenario)
  cv = list()
  for (stage in 1:2) {
    smp = samples[[stage]]
    tests = design_tests(smp, sc, design, replication, stage)
    set.seed(permutation_seed(sc, design, replication, stage))
    cv[[stage]] = cross_validated_pfi(smp$x, smp$y, tests, design$folds)
  }
  stated = state_claims(cv[[1L]])
  claims = list(R = stated$R, O = stated$O,
    R_fixed = list(kind = "relies_mainly", predictors = fixed$R, factor = settings$factor),
    O_fixed = list(kind = "order", first = fixed$O[[1L]], second = fixed$O[[2L]]))
  # With 10 x 10 repeated cross-validation, every claim is checked under both variances of the learner average
  # (Bouckaert and Frank, 2004, sensitivity analysis, and "rcv_k", main analysis), each with its own precision rule.
  variances = if (design$repetitions > 1L) c("bouckaert_frank", "rcv_k") else "bouckaert_frank"
  checks = list()
  claim_comparisons = list()
  comparison_rows = list()
  fold_values = list()
  for (stage in 1:2) {
    smp = samples[[stage]]
    # With 20 permutations, the record reports the content under the precision rule (open for imprecise
    # comparisons); a claim whose content is open for this reason is checked again with 500 permutations.
    initial = setNames(lapply(variances, function(v) lapply(claims, function(claim) check_claim(cv[[stage]], claim,
      v))), variances)
    escalate = lapply(initial, function(ch) names(ch)[vapply(ch, `[[`, logical(1L), "escalate")])
    needed = unique(unlist(escalate))
    cv_next = NULL
    if (length(needed)) {
      # A relies-mainly claim compares its named predictors with every other predictor, so all predictors get the
      # further permutations; an order claim needs only its two predictors.
      relies = vapply(claims[needed], function(claim) identical(claim$kind, "relies_mainly"), logical(1L))
      which = if (any(relies)) predictors else {
        intersect(predictors, unlist(lapply(claims[needed], function(claim) c(claim$first, claim$second))))
      }
      set.seed(permutation_seed(sc, design, replication, stage, extension = TRUE))
      cv_next = extend_permutations(cv[[stage]], smp$x, smp$y, which)
    }
    stage_checks = setNames(lapply(variances, function(v) {
      out = initial[[v]]
      for (name in names(out)) {
        before = out[[name]]
        if (name %in% escalate[[v]]) {
          again = check_claim(cv_next, claims[[name]], v)
          again$escalated = TRUE
          # With 500 permutations the rule is fulfilled; the ratio is kept to report how often it would still fail.
          again$precise_after = again$precision_ratio <= settings$precision_ratio
        } else {
          again = before
          again$escalated = FALSE
          again$precise_after = before$precise
        }
        again$assessment_2_before = before$assessment_2_precision
        again$content_2_before = before$content_2_precision
        out[[name]] = again
      }
      out
    }), variances)
    checks[[stage]] = stage_checks
    if (store_comparisons) {
      r2 = cor(smp$x)^2
      for (name in names(claims)) {
        for (which_check in c("initial", "final")) {
          ch = if (which_check == "initial") initial$bouckaert_frank[[name]] else stage_checks$bouckaert_frank[[name]]
          comp = copy(ch$comparisons)
          comp[, pair_r2 := r2[cbind(predictor, versus)]]
          claim_comparisons[[length(claim_comparisons) + 1L]] = data.table(stage = c("explore", "confirm")[[stage]],
            claim = name, check = which_check, permutations = ch$permutations, improvement = ch$improvement,
            escalated = isTRUE(initial$bouckaert_frank[[name]]$escalate), comp)
        }
      }
    }
    # Fixed comparisons (with the 20 permutations of the first run) for the calibration of the interval.
    P = cv[[stage]]$P
    test_ratio = mean(cv[[stage]]$n_test) / mean(cv[[stage]]$n_train)
    comparison_rows[[stage]] = rbindlist(lapply(fixed$comparisons, function(cmp) {
      f = as.numeric(cmp[[3L]])
      values = P[, cmp[[1L]]] - f * P[, cmp[[2L]]]
      list(stage = c("explore", "confirm")[[stage]], first = cmp[[1L]], second = cmp[[2L]], factor = f,
        estimate = mean(values), se = sqrt((1 / nrow(P) + test_ratio) * var(values)),
        se_rcv_k = sqrt((1 / design$folds + test_ratio) * var(values)),
        mc_se = mc_average(cv[[stage]]$raw[, cmp[[1L]], ], cv[[stage]]$raw[, cmp[[2L]], ], f)[["se"]],
        improvement = mean(cv[[stage]]$loss_baseline - cv[[stage]]$loss))
    }))
    # 10 x 10: fold-level values of the decisive quantities (kept in the cache only), from which the statuses can be
    # computed again under another variance without refits: the fold PFI with 20 permutations and with the further
    # permutations, and for each claim its comparisons (estimate, standard error, Monte Carlo standard error and
    # threshold), the minimum importance (estimate and Monte Carlo threshold), and stability.
    if (design$repetitions > 1L) {
      summary_of = function(check) {
        list(comparisons = check$comparisons, floors = check$floors, stability = check$stability,
          folds_holding = check$folds_holding, folds_undecided = check$folds_undecided, permutations = check$permutations)
      }
      fold_values[[stage]] = list(P = cv[[stage]]$P, P_next = if (!is.null(cv_next)) cv_next$P,
        n_test = cv[[stage]]$n_test, n_train = cv[[stage]]$n_train, loss = cv[[stage]]$loss,
        loss_baseline = cv[[stage]]$loss_baseline, folds = cv[[stage]]$folds,
        initial = lapply(initial$bouckaert_frank, summary_of),
        extended = if (!is.null(cv_next)) lapply(claims[needed], function(claim) {
          summary_of(check_claim(cv_next, claim, "bouckaert_frank"))
        }))
    }
  }
  avg = stated$avg
  avg_new = colMeans(cv[[2L]]$P)
  improvement = mean(cv[[1L]]$loss_baseline - cv[[1L]]$loss)
  third = stated$ranking[[3L]]
  claim_rows = rbindlist(lapply(names(claims), function(name) {
    claim = claims[[name]]
    named = if (identical(claim$kind, "relies_mainly")) claim$predictors else c(claim$first, claim$second)
    others = setdiff(predictors, named)
    largest_other = others[order(-avg[others], seq_along(others))][[1L]]
    margin = if (startsWith(name, "R")) {
      if (avg[[largest_other]] > 0) min(avg[named]) / avg[[largest_other]] else Inf
    } else {
      if (improvement > 0) (avg[[named[[1L]]]] - avg[[named[[2L]]]]) / (settings$min_importance * improvement) else
        NA_real_
    }
    # Main columns: the variance of Nadeau and Bengio (2003) for K-fold cross-validation and of Bouckaert and Frank
    # (2004) for 10 x 10; the columns explore_rcvk_* and confirm_rcvk_* hold the 10 x 10 results under "rcv_k".
    c(list(cell = cell$cell, scenario = sc$scenario, n = sc$n, design = design$design, replication = replication,
      claim = name, first = named[[1L]], second = named[[2L]], third = if (name == "R") third else largest_other,
      pfi_first = avg[[named[[1L]]]], pfi_second = avg[[named[[2L]]]], pfi_third = avg[[largest_other]],
      improvement = improvement, margin = margin,
      standard_reported = point_claim_holds(avg, claim), standard_holds_new = point_claim_holds(avg_new, claim),
      variance = if (design$repetitions > 1L) "bouckaert_frank" else "nadeau_bengio"),
      stage_columns(checks[[1L]]$bouckaert_frank[[name]], "explore"),
      stage_columns(checks[[2L]]$bouckaert_frank[[name]], "confirm"),
      if (design$repetitions > 1L) c(stage_columns(checks[[1L]]$rcv_k[[name]], "explore_rcvk"),
        stage_columns(checks[[2L]]$rcv_k[[name]], "confirm_rcvk")))
  }), fill = TRUE)
  comparisons = rbindlist(comparison_rows)
  comparisons[, `:=`(cell = cell$cell, scenario = sc$scenario, n = sc$n, design = design$design,
    replication = replication)]
  list(claims = claim_rows, comparisons = comparisons,
    fold_values = if (design$repetitions > 1L) setNames(fold_values, c("explore", "confirm")),
    claim_comparisons = if (store_comparisons) rbindlist(claim_comparisons))
}

# ---- True values for all conditions ----

truth_jobs = function() {
  shares = unique(cells[, .(scenario, n, train_share = designs$train_share[match(design, designs$design)])])
  shares[, `:=`(fits = ifelse(startsWith(scenario, "B"), settings$truth_fits_boundary, settings$truth_fits),
    n_train = as.integer(round(train_share * n)))]
  shares[rep(seq_len(.N), fits)][, m := seq_len(.N), by = .(scenario, n, train_share)][]
}

settings_key = function() settings[setdiff(names(settings), "replications")]

compute_truth = function() {
  file = file.path(cache_dir, "truth.rds")
  key = list(settings = settings_key(), conditions = as.data.frame(conditions),
    cells = as.data.frame(cells[, .(scenario, n, design)]))
  if (file.exists(file)) {
    cached = readRDS(file)
    if (identical(cached$key, key)) return(cached)
  }
  started = Sys.time()
  jobs = truth_jobs()
  values = mclapply(seq_len(nrow(jobs)), function(i) {
    sc = condition_of(jobs$scenario[[i]], jobs$n[[i]])
    truth_fit(sc, jobs$n_train[[i]], truth_seed(sc, jobs$train_share[[i]], jobs$m[[i]]))
  }, mc.cores = workers, mc.preschedule = TRUE)
  stopifnot(!any(vapply(values, inherits, logical(1L), what = "try-error")))
  jobs[, values := values]
  groups = jobs[, .(values = list(do.call(rbind, values))), by = .(scenario, n, train_share, n_train)]
  truth = rbindlist(lapply(seq_len(nrow(groups)), function(i) {
    sc = condition_of(groups$scenario[[i]], groups$n[[i]])
    share = groups$train_share[[i]]
    out = summarize_truth_values(groups$values[[i]], sc, groups$n_train[[i]])
    out[, train_share := share]
  }))
  out = list(key = key, truth = truth, minutes = as.numeric(difftime(Sys.time(), started, units = "mins")),
    fits = nrow(jobs))
  saveRDS(out, file)
  out
}

# ---- Replications with a cache per cell ----

cell_file = function(cell_id) file.path(cache_dir, paste0(cell_id, ".rds"))
cell_key = function(cell) {
  key = list(settings = settings_key(), condition = condition_of(cell$scenario, cell$n),
    design = design_of(cell$design), fixed = fixed_of(cell$scenario))
  key$factor = factor_settings
  key$dependence_r2 = dependence_settings$r2
  key$store_comparisons = store_comparisons
  key$version = "0.4.1"
  key$pairwise_scope = TRUE
  key
}
read_cell = function(cell) {
  file = cell_file(cell$cell)
  if (!file.exists(file)) return(list(done = list(), minutes = 0))
  cached = readRDS(file)
  if (!identical(cached$key, cell_key(cell))) {
    stop(sprintf("The cache of cell %s uses other settings. Choose a new cache directory to preserve %s.", cell$cell, file))
  }
  cached
}

run_cell = function(cell) {
  cached = read_cell(cell)
  done = cached$done
  todo = setdiff(seq_len(cell$replications), as.integer(names(done)))
  if (!length(todo)) return(invisible(cached))
  started = Sys.time()
  minutes_so_far = function() cached$minutes + as.numeric(difftime(Sys.time(), started, units = "mins"))
  batch_size = 10L * workers
  for (start in seq.int(1L, length(todo), by = batch_size)) {
    batch = todo[start:min(length(todo), start + batch_size - 1L)]
    out = mclapply(batch, function(r) {
      tryCatch(run_replication(cell, r), error = function(e) structure(conditionMessage(e), class = "replication_error"))
    }, mc.cores = workers, mc.preschedule = TRUE)
    failed = vapply(out, function(o) inherits(o, c("replication_error", "try-error")) || is.null(o), logical(1L))
    if (any(failed)) stop(sprintf("Cell %s: replication failed: %s", cell$cell, paste(unique(unlist(out[failed])),
      collapse = "; ")))
    done[as.character(batch)] = out
    # Written to a temporary file first, so that an interrupted run never leaves a damaged cache.
    temporary = paste0(cell_file(cell$cell), ".partial")
    saveRDS(list(key = cell_key(cell), done = done, minutes = minutes_so_far(), workers = workers), temporary)
    file.rename(temporary, cell_file(cell$cell))
    message(sprintf("%s %s: %d of %d replications (%.1f minutes).", format(Sys.time(), "%H:%M:%S"), cell$cell,
      length(done), cell$replications, minutes_so_far()))
  }
  invisible(list(done = done, minutes = minutes_so_far()))
}

# ---- Aggregates ----

# Proportion with Monte Carlo standard error and Wilson 95% interval.
proportion = function(x) {
  x = x[!is.na(x)]
  m = length(x)
  k = sum(x)
  if (!m) {
    return(list(numerator = 0L, denominator = 0L, estimate = NA_real_, mc_se = NA_real_, lower = NA_real_,
      upper = NA_real_))
  }
  est = k / m
  z = qnorm(0.975)
  center = (est + z^2 / (2 * m)) / (1 + z^2 / m)
  half = z * sqrt(est * (1 - est) / m + z^2 / (4 * m^2)) / (1 + z^2 / m)
  list(numerator = as.integer(k), denominator = m, estimate = est, mc_se = sqrt(est * (1 - est) / m),
    lower = max(0, center - half), upper = min(1, center + half))
}

# Procedures, each declaring a claim in the exploratory sample and in both samples. Select-then-test has no
# exploratory version: it selects by the point estimates and tests in the confirmation sample.
supported_in = function(d, stage, property) d[[paste0(stage, "_", property)]] == "supported"
met_in = function(d, stage, rule = "assessment_2") d[[paste0(stage, "_", rule)]] == "met"
procedures = list(
  point = list(label = "Point estimates", explore = function(d) d$standard_reported,
    both = function(d) d$standard_reported & d$standard_holds_new),
  interval_doubled = list(label = "Interval rule alone",
    explore = function(d) supported_in(d, "explore", "content_2"),
    both = function(d) supported_in(d, "explore", "content_2") & supported_in(d, "confirm", "content_2")),
  interval_undoubled = list(label = "Undoubled interval rule alone",
    explore = function(d) supported_in(d, "explore", "content_1"),
    both = function(d) supported_in(d, "explore", "content_1") & supported_in(d, "confirm", "content_1")),
  # Careful practice: the corrected interval without doubling against 0 (no smallest relevant difference, no tie rule;
  # c_zero > 1 on the checks of the defaults).
  careful_practice = list(label = "Careful practice (undoubled interval against 0)",
    explore = function(d) d$explore_c_zero > 1,
    both = function(d) d$explore_c_zero > 1 & d$confirm_c_zero > 1),
  select_then_test = list(label = "Select-then-test (doubled interval)", explore = NULL,
    both = function(d) d$standard_reported & supported_in(d, "confirm", "content_2")),
  select_then_test_undoubled = list(label = "Select-then-test (undoubled interval)", explore = NULL,
    both = function(d) d$standard_reported & supported_in(d, "confirm", "content_1")),
  content_and_minimum = list(label = "Content and minimum importance (G2)",
    explore = function(d) supported_in(d, "explore", "content_2") & supported_in(d, "explore", "minimum"),
    both = function(d) supported_in(d, "explore", "content_2") & supported_in(d, "explore", "minimum") &
      supported_in(d, "confirm", "content_2") & supported_in(d, "confirm", "minimum")),
  stability = list(label = "Selection stability (G5)", explore = function(d) supported_in(d, "explore", "stability"),
    both = function(d) supported_in(d, "explore", "stability") & supported_in(d, "confirm", "stability")),
  csdg = list(label = "CSDG defaults", explore = function(d) met_in(d, "explore"),
    both = function(d) met_in(d, "explore") & met_in(d, "confirm")),
  csdg_undoubled = list(label = "CSDG defaults, undoubled interval",
    explore = function(d) met_in(d, "explore", "assessment_1"),
    both = function(d) met_in(d, "explore", "assessment_1") & met_in(d, "confirm", "assessment_1")),
  csdg_default_wording = list(label = "CSDG defaults, default wording",
    explore = function(d) met_in(d, "explore", "assessment_default_2"),
    both = function(d) met_in(d, "explore", "assessment_default_2") & met_in(d, "confirm", "assessment_default_2"))
)

measures = function(d) {
  is_true = d$truth == "true"
  is_false = d$truth == "false"
  is_boundary = d$truth == "boundary"
  rows = list()
  add = function(rule, stage, quantity, x) {
    rows[[length(rows) + 1L]] <<- c(list(rule = rule, stage = stage, quantity = quantity), proportion(x))
  }
  for (rule in names(procedures)) {
    for (stage in c("explore", "both")) {
      fun = procedures[[rule]][[stage]]
      if (is.null(fun)) next
      x = fun(d)
      add(rule, stage, "among_false", x[is_false])
      add(rule, stage, "among_true", x[is_true])
      add(rule, stage, "among_boundary", x[is_boundary])
      add(rule, stage, "declared", x)
      add(rule, stage, "false_among_declared", is_false[x])
    }
  }
  add("claims", "explore", "true", is_true)
  add("claims", "explore", "false", is_false)
  add("claims", "explore", "boundary", is_boundary)
  add("claims", "explore", "improvement_not_positive", d$improvement <= 0)
  add("claims", "explore", "dependence_flagged", d$explore_flagged)
  add("claims", "explore", "dependent_pair", d$explore_dependent_broad)
  for (stage in c("explore", "confirm")) {
    add("precision", stage, "escalated", d[[paste0(stage, "_escalated")]])
    add("precision", stage, "imprecise_after_escalation",
      !d[[paste0(stage, "_precise_after")]][d[[paste0(stage, "_escalated")]]])
    add("precision", stage, "assessment_changed_by_escalation",
      (d[[paste0(stage, "_assessment_2")]] != d[[paste0(stage, "_assessment_2_before")]])[d[[paste0(stage,
        "_escalated")]]])
    add("csdg", stage, "met_in_stage", met_in(d, stage))
    add("csdg", stage, "not_met_in_stage", d[[paste0(stage, "_assessment_2")]] == "not_met")
    add("csdg", stage, "unresolved_in_stage", d[[paste0(stage, "_assessment_2")]] == "unresolved")
  }
  add("csdg", "confirm", "met_again_among_met", met_in(d, "confirm")[met_in(d, "explore")])
  rbindlist(rows)
}

# Truth of every claim with the true values of its condition and the training share of its design.
add_truth = function(claims, truth) {
  claims[, train_share := output_designs$train_share[match(design, output_designs$design)]]
  claims[, c("truth", "true_ratio", "true_margin", "true_difference") := {
    tv = truth[scenario == .BY$scenario & n == .BY$n & train_share == .BY$train_share]
    pfi = setNames(tv$true_pfi, tv$predictor)
    improvement = tv$improvement[[1L]]
    out = lapply(seq_len(.N), function(i) claim_truth(pfi, improvement, substr(claim[[i]], 1L, 1L), first[[i]],
      second[[i]]))
    list(vapply(out, `[[`, character(1L), "truth"), vapply(out, `[[`, numeric(1L), "true_ratio"),
      vapply(out, `[[`, numeric(1L), "true_margin"), vapply(out, `[[`, numeric(1L), "true_difference"))
  }, by = .(scenario, n, train_share)]
  # A relies-mainly claim whose true margin lies within 3% of the boundary is classed as a boundary claim, and so is,
  # by construction, a relies-mainly claim on X1 and X2 in B1.0 (the count outside the near-boundary scenarios is
  # reported in workflow_truth_check.csv).
  claims[startsWith(claim, "R") & (abs(true_margin - 1) <= 0.03 | (scenario == "B1.0" & first %in% c("X1", "X2") &
    second %in% c("X1", "X2"))), truth := "boundary"]
  claims[]
}

# Position of a claim relative to its boundary (true margin; 1 is the boundary).
position_breaks = c(-Inf, 0.5, 0.75, 0.9, 0.97, 1.03, 1.25, 1.5, 2, Inf)
position_labels = c("< .50", ".50 to .75", ".75 to .90", ".90 to .97", ".97 to 1.03 (boundary)", "1.03 to 1.25",
  "1.25 to 1.50", "1.50 to 2", ">= 2")

# Largest-factor summaries: rate met at factors 1 and 2 and the factor for 2.5% (97.5% quantile), with a bootstrap
# standard error and a distribution-free 95% interval (as in criteria_simulation_round6.R).
factor_summary = function(values, strict, seed) {
  m = length(values)
  level = 1 - (1 - settings$level) / 2
  sorted = sort(values)
  set.seed(seed)
  boot = replicate(settings$bootstrap, quantile(sample(values, m, replace = TRUE), level, names = FALSE))
  met = function(c) if (strict) mean(values > c) else mean(values >= c)
  list(analyses = m, met_factor_1 = met(1), met_factor_1_mc_se = sqrt(met(1) * (1 - met(1)) / m),
    met_factor_2 = met(settings$se_factor), met_factor_2_mc_se = sqrt(met(2) * (1 - met(2)) / m),
    factor_needed = quantile(values, level, names = FALSE), factor_needed_mc_se = sd(boot[is.finite(boot)]),
    factor_needed_lower = sorted[[max(1L, qbinom(0.025, m, level))]],
    factor_needed_upper = sorted[[min(m, qbinom(0.975, m, level) + 1L)]])
}

# ---- Dependent predictors (tie rule) ----

# Regenerate each stage from its seed to recover pairwise squared correlations. The narrow variant
# evaluates order claims by the ratio decision. The broad variant leaves all affected comparisons open.
pair_r2 = function(claims) {
  keys = unique(claims[, .(scenario, n, replication)])
  keys[, r2 := lapply(seq_len(.N), function(i) {
    smp = draw_samples(condition_of(scenario[[i]], n[[i]]), replication[[i]])
    list(explore = cor(smp$explore$x)^2, confirm = cor(smp$confirm$x)^2)
  })]
  keys
}
comparison_dependent = function(r2, kind, first, second) {
  threshold = dependence_settings$r2 - 1e-12
  if (kind == "O") return(r2[first, second] >= threshold)
  named = c(first, second)
  any(r2[named, setdiff(predictors, named)] >= threshold)
}
add_dependence = function(claims) {
  keys = pair_r2(claims)
  index = match(paste(claims$scenario, claims$n, claims$replication), paste(keys$scenario, keys$n, keys$replication))
  for (stage in c("explore", "confirm")) {
    broad = vapply(seq_len(nrow(claims)), function(i) {
      comparison_dependent(keys$r2[[index[[i]]]][[stage]], claims$kind[[i]], claims$first[[i]], claims$second[[i]])
    }, logical(1L))
    set(claims, j = paste0(stage, "_dependent_broad"), value = broad)
    set(claims, j = paste0(stage, "_dependent_narrow"),
      value = broad & (claims$kind == "O" | settings$factor < 2 - 1e-12))
  }
  claims
}
worst_of = function(...) {
  m = cbind(...)
  fifelse(rowSums(m == "contradicted") > 0, "contradicted", fifelse(rowSums(m == "open") > 0, "open", "supported"))
}
assessment_from = function(status) fifelse(status == "contradicted", "not_met", fifelse(status == "open",
  "unresolved", "met"))
apply_dependence_rule = function(claims, variant) {
  out = copy(claims)
  out[, dependence_rule := variant]
  if (identical(variant, "none")) return(out)
  for (stage in c("explore", "confirm")) {
    column = function(x) paste0(stage, "_", x)
    dependent = out[[column(paste0("dependent_", variant))]]
    for (k in c("1", "2")) {
      content = out[[column(paste0("content_", k))]]
      ratio = if (identical(variant, "narrow")) out[[column(paste0("content_ratio_", k))]] else NULL
      content = if (identical(variant, "broad")) out[[column(paste0("content_broad_", k))]] else
        tie_open(content, dependent, ratio)
      g2 = worst_of(content, out[[column("minimum")]])
      assessment = assessment_from(worst_of(g2, out[[column("stability")]]))
      # Without a dependent pair, the recomputed assessment equals the stored one.
      stopifnot(all(assessment[!dependent] == out[[column(paste0("assessment_", k))]][!dependent]))
      set(out, j = column(paste0("content_", k)), value = content)
      set(out, j = column(paste0("assessment_", k)), value = assessment)
      if (k == "2") {
        flagged = out[[column("flagged")]]
        content_default = if (identical(variant, "broad")) out[[column("content_broad_default_2")]] else {
          screened_ratio = fifelse(flagged & ratio == "contradicted", "open", ratio)
          set_status = out[[column("content_ratio_default_2")]]
          if (!is.null(set_status)) screened_ratio = fifelse(is.na(set_status), screened_ratio, set_status)
          tie_open(out[[column("content_default_2")]], dependent, screened_ratio)
        }
        g2_default = worst_of(content_default, out[[column("minimum_default")]])
        g2_default = fifelse(flagged & g2_default != "contradicted", "open", g2_default)
        set(out, j = column("assessment_default_2"), value = assessment_from(worst_of(g2_default,
          out[[column("stability")]])))
      }
    }
    for (x in c("c_content", "c_met", "c_content_rule", "c_met_rule")) {
      if (column(x) %in% names(out)) set(out, j = column(x), value = fifelse(dependent, -Inf, out[[column(x)]]))
    }
  }
  out
}

# Check the recurrence decisions saved by check_claim() before tabulating them. Retain the actual
# assessments from both permutation counts, including a possible change in minimum importance.
check_stability = function(claims) {
  prefixes = sub("_stability$", "", grep("^(explore|confirm)(_rcvk)?_stability$", names(claims), value = TRUE))
  for (prefix in prefixes) {
    field = function(name) claims[[paste0(prefix, "_", name)]]
    valid = !is.na(field("stability"))
    expected = fifelse(field("folds_holding") >= field("need"), "supported", "open")
    stopifnot(all(field("stability")[valid] == expected[valid]))
  }
  claims
}

aggregate_results = function(truth_result) {
  truth = truth_result$truth
  loaded = lapply(seq_len(nrow(cells)), function(i) {
    done = read_cell(as.list(cells[i]))$done
    done[as.character(seq_len(cells$replications[[i]]))]
  })
  stopifnot(all(lengths(loaded) == cells$replications), !any(vapply(loaded, function(d) any(vapply(d, is.null,
    logical(1L))), logical(1L))))
  claims = rbindlist(lapply(loaded, function(done) rbindlist(lapply(done, `[[`, "claims"))), fill = TRUE)
  claims = check_stability(claims)
  comparisons = rbindlist(lapply(loaded, function(done) rbindlist(lapply(done, `[[`, "comparisons"))))
  cell_minutes = vapply(seq_len(nrow(cells)), function(i) read_cell(as.list(cells[i]))$minutes, numeric(1L))
  # The 10 x 10 results under the variance "rcv_k" become rows of the design "R10xK10_rcv_k".
  rcvk_columns = grep("^(explore|confirm)_rcvk_", names(claims), value = TRUE)
  if (length(rcvk_columns)) {
    rcv = claims[design == "R10xK10"]
    for (column in rcvk_columns) set(rcv, j = sub("_rcvk_", "_", column), value = rcv[[column]])
    rcv[, `:=`(design = "R10xK10_rcv_k", variance = "rcv_k")]
    claims = rbind(claims, rcv)
    claims[, (rcvk_columns) := NULL]
    rcv_comparisons = comparisons[design == "R10xK10"]
    rcv_comparisons[, `:=`(se = se_rcv_k, design = "R10xK10_rcv_k")]
    comparisons = rbind(comparisons, rcv_comparisons)
  }
  claims = add_truth(claims, truth)
  claims[, position := as.character(cut(true_margin, position_breaks, labels = position_labels, right = FALSE))]
  claims[, kind := fifelse(startsWith(claim, "R"), "R", "O")]
  # Dependent predictors (tie rule): the main results use the variant of --dependence-rule; all three variants are in
  # workflow_dependence_variants.csv.
  claims = add_dependence(claims)
  variants = setNames(lapply(dependence_variants, function(v) apply_dependence_rule(claims, v)), dependence_variants)
  claims = variants[[dependence_rule_main]]
  # Order rows and record the variance of the learner average that each row used.
  order_claims = function(x) {
    levels_of = list(scenario = unique(c(conditions$scenario, "S1+S2")), design = output_designs$design,
      claim = c("R", "O", "R_fixed", "O_fixed"))
    present = intersect(names(levels_of), names(x))
    for (column in present) set(x, j = column, value = factor(x[[column]], levels = levels_of[[column]]))
    setorderv(x, intersect(c("claim", "scenario", "n", "design"), names(x)))
    for (column in present) set(x, j = column, value = as.character(x[[column]]))
    if ("design" %in% names(x)) {
      x[, `:=`(variance = output_designs$variance[match(design, output_designs$design)],
        role = output_designs$role[match(design, output_designs$design)])]
    }
    setcolorder(x, intersect(c("scenario", "n", "design", "variance", "role"), names(x)))
    x
  }

  # Operating characteristics by cell and claim; S1 and S2 pooled by n and over n (n = 0) for 10-fold CV.
  characteristics_of = function(claims) {
    main = claims[scenario %in% c("S1", "S2") & design == "K10" & claim %in% c("R", "O")]
    out = rbind(
      claims[, measures(.SD), by = .(scenario, n, design, claim)],
      main[, measures(.SD), by = .(n, design, claim)][, scenario := "S1+S2"],
      main[, measures(.SD), by = .(design, claim)][, `:=`(scenario = "S1+S2", n = 0L)],
      use.names = TRUE
    )
    setcolorder(out, c("scenario", "n", "design", "claim", "rule", "stage", "quantity"))
    out = order_claims(out)
    out[, dependence_rule := claims$dependence_rule[[1L]]]
    out
  }
  characteristics = characteristics_of(claims)

  # The three variants of the dependence rule: shares of false, true, and boundary claims declared, by cell and
  # claim, for all claims and separately for claims with and without a comparison between dependent predictors in
  # the exploratory data (relies-mainly claims: a named and another predictor; order claims: the two named ones).
  dependence_table = rbindlist(lapply(dependence_variants, function(v) {
    d = copy(variants[[v]])
    d[, group := fifelse(explore_dependent_broad, "dependent pair", "no dependent pair")]
    rbindlist(lapply(c("point", "interval_doubled", "select_then_test", "csdg", "csdg_undoubled"), function(rule) {
      rbindlist(lapply(c("explore", "both"), function(stage) {
        fun = procedures[[rule]][[stage]]
        if (is.null(fun)) return(NULL)
        set(d, j = "declared", value = fun(d))
        counts = function(x) x[, .(false_claims = sum(truth == "false"), false_declared = sum(declared & truth ==
          "false"), true_claims = sum(truth == "true"), true_declared = sum(declared & truth == "true"),
          boundary_claims = sum(truth == "boundary"), boundary_declared = sum(declared & truth == "boundary")),
          by = c("scenario", "n", "design", "claim", "group")]
        rbind(counts(copy(d)[, group := "all"]), counts(d))[, `:=`(dependence_rule = v, rule = rule, stage = stage)]
      }))
    }))
  }))
  for (q in c("false", "true", "boundary")) {
    m = dependence_table[[paste0(q, "_claims")]]
    k = dependence_table[[paste0(q, "_declared")]]
    set(dependence_table, j = paste0(q, "_rate"), value = fifelse(m > 0, k / m, NA_real_))
    set(dependence_table, j = paste0(q, "_rate_mc_se"), value = fifelse(m > 0, sqrt((k / m) * (1 - k / m) / m),
      NA_real_))
  }
  dependence_table = order_claims(dependence_table)
  setcolorder(dependence_table, c("scenario", "n", "design", "variance", "role", "claim", "dependence_rule", "rule",
    "stage", "group"))

  # Main table: false-claim rates and power of each procedure in the exploratory sample and in both samples.
  rates = dcast(characteristics[rule %in% names(procedures) & stage %in% c("explore", "both") &
    quantity %in% c("among_false", "among_true", "among_boundary")], scenario + n + design + claim + rule ~
    stage + quantity,
    value.var = c("estimate", "numerator", "denominator"))
  rates[, rule := factor(rule, levels = names(procedures))]
  rates = order_claims(rates)
  setorder(rates, claim, scenario, n, design, rule)
  rates[, rule := as.character(rule)]

  # Position of the false claims relative to the boundary and the false claims each procedure declared.
  position_counts = function(d) {
    out = list(false_claims = nrow(d))
    for (rule in c("point", "interval_doubled", "select_then_test", "csdg", "csdg_undoubled")) {
      for (stage in c("explore", "both")) {
        fun = procedures[[rule]][[stage]]
        if (!is.null(fun)) out[[paste0(rule, "_", stage)]] = sum(fun(d))
      }
    }
    out
  }
  false_stated = claims[truth %in% c("false", "boundary") & claim %in% c("R", "O")]
  false_position = rbind(
    false_stated[, position_counts(.SD), by = .(scenario, n, design, claim, truth, position)],
    false_stated[scenario %in% c("S1", "S2") & design == "K10", position_counts(.SD),
      by = .(design, claim, truth, position)][, `:=`(scenario = "S1+S2", n = 0L)],
    use.names = TRUE
  )
  false_position[, position := factor(position, levels = position_labels)]
  false_position = order_claims(false_position)
  setorder(false_position, claim, scenario, n, design, truth, position)
  false_position[, position := as.character(position)]

  # K comparison: the cells with 5-fold, 10-fold, and 10 x 10 repeated cross-validation.
  k_cells = unique(cells[design != "K10", .(scenario, n)])
  k_comparison = characteristics[k_cells, on = .(scenario, n)][rule %in% c("point", "interval_doubled",
    "select_then_test", "stability", "csdg", "csdg_undoubled") & quantity %in% c("among_false", "among_true",
    "among_boundary")]
  stability_shares = claims[k_cells, on = .(scenario, n)][, .(stability_supported = mean(explore_stability ==
    "supported"), stability_open = mean(explore_stability == "open"),
    share_of_fits_holding = mean(explore_folds_holding / explore_fits), escalated = mean(explore_escalated)),
    by = .(scenario, n, design, claim)]
  k_comparison = merge(k_comparison, stability_shares, by = c("scenario", "n", "design", "claim"))
  k_comparison = order_claims(k_comparison)

  # Calibration at the boundary with fixed claims (both samples of every replication are independent analyses),
  # without the dependence rule (the calibration of the interval itself); met_2_main is the share met under the main
  # variant of the dependence rule.
  unruled = variants$none
  fixed = unruled$claim %in% c("R_fixed", "O_fixed")
  fixed_long = rbind(
    unruled[fixed, .(scenario, n, design, claim, stage = "explore", truth, true_margin,
      point = standard_reported, c_zero = explore_c_zero, c_content = explore_c_content, c_met = explore_c_met,
      c_met_rule = explore_c_met_rule, met_1 = explore_assessment_1 == "met", met_2 = explore_assessment_2 == "met",
      dependent = explore_dependent_broad)][, met_2_main := claims$explore_assessment_2[fixed] == "met"],
    unruled[fixed, .(scenario, n, design, claim, stage = "confirm", truth, true_margin,
      point = standard_holds_new, c_zero = confirm_c_zero, c_content = confirm_c_content, c_met = confirm_c_met,
      c_met_rule = confirm_c_met_rule, met_1 = confirm_assessment_1 == "met", met_2 = confirm_assessment_2 == "met",
      dependent = confirm_dependent_broad)][, met_2_main := claims$confirm_assessment_2[fixed] == "met"]
  )
  # The largest factors reproduce the assessments: met at factor 1 exactly when c_met >= 1, and under the interval
  # rule exactly when c_met_rule >= 1.
  stopifnot(all((fixed_long$c_met >= 1) == fixed_long$met_1), all((fixed_long$c_met_rule >= 1) == fixed_long$met_2))
  fixed_long[, cell_id := .GRP, by = .(scenario, n, design, claim)]
  boundary_claims = rbind(
    fixed_long[, c(list(criterion = "interval_beyond_zero"), factor_summary(c_zero, TRUE,
      settings$bootstrap_seed + 10L * cell_id[[1L]])), by = .(scenario, n, design, claim, true_margin)],
    fixed_long[, c(list(criterion = "content"), factor_summary(c_content, FALSE,
      settings$bootstrap_seed + 10L * cell_id[[1L]] + 1L)), by = .(scenario, n, design, claim, true_margin)],
    fixed_long[, c(list(criterion = "all_defaults"), factor_summary(c_met, FALSE,
      settings$bootstrap_seed + 10L * cell_id[[1L]] + 2L)), by = .(scenario, n, design, claim, true_margin)]
  )
  # Also the share met under the interval rule without the dependence rule (met_rule_without_dependence_rule; for
  # a multiplier of 3 for predictors with R^2 >= .16).
  point_rates = fixed_long[, .(point_met = mean(point), dependent_pair = mean(dependent),
    met_factor_2_main_rule = mean(met_2_main), met_rule_without_dependence_rule = mean(met_2),
    dependence_rule = dependence_rule_main), by = .(scenario, n, design, claim)]
  boundary_claims = merge(boundary_claims, point_rates, by = c("scenario", "n", "design", "claim"))
  boundary_claims[, criterion := factor(criterion, levels = c("interval_beyond_zero", "content", "all_defaults"))]
  boundary_claims = order_claims(boundary_claims)
  setorder(boundary_claims, claim, scenario, n, design, criterion)
  boundary_claims[, criterion := as.character(criterion)]

  # Calibration of the interval for fixed comparisons: the factor needed for a one-sided 97.5% bound of the true
  # difference, from (estimate - truth) / (t quantile x corrected standard error).
  comparisons[, train_share := output_designs$train_share[match(design, output_designs$design)]]
  comparisons[, c("true_difference", "true_difference_mc_se") := {
    tv = truth[scenario == .BY$scenario & n == .BY$n & train_share == .BY$train_share]
    pfi = setNames(tv$true_pfi, tv$predictor)
    se = setNames(tv$mc_se, tv$predictor)
    list(pfi[first] - factor * pfi[second], sqrt(se[first]^2 + factor^2 * se[second]^2))
  }, by = .(scenario, n, train_share)]
  comparisons[, q := q_level(output_designs$folds[match(design, output_designs$design)] - 1L)]
  comparisons[, pivot := (estimate - true_difference) / (q * se)]
  comparisons[, cell_id := .GRP, by = .(scenario, n, design, first, second, factor)]
  boundary_comparisons = comparisons[, {
    level = 1 - (1 - settings$level) / 2
    set.seed(settings$bootstrap_seed + 100000L + cell_id[[1L]])
    boot = replicate(settings$bootstrap, quantile(sample(pivot, .N, replace = TRUE), level, names = FALSE))
    list(analyses = .N, true_difference = true_difference[[1L]], true_difference_mc_se = true_difference_mc_se[[1L]],
      mean_estimate = mean(estimate), empirical_sd = sd(estimate), corrected_se = sqrt(mean(se^2)),
      variance_ratio = mean(se^2) / var(estimate), factor_from_variance_ratio = sqrt(var(estimate) / mean(se^2)),
      lower_above_truth_1 = mean(estimate - q * se > true_difference),
      lower_above_truth_2 = mean(estimate - settings$se_factor * q * se > true_difference),
      coverage_1 = mean(abs(estimate - true_difference) <= q * se),
      coverage_2 = mean(abs(estimate - true_difference) <= settings$se_factor * q * se),
      factor_needed = quantile(pivot, level, names = FALSE), factor_needed_mc_se = sd(boot),
      mc_se_ratio = mean(mc_se / (settings$se_factor * se)), mean_improvement = mean(improvement))
  }, by = .(scenario, n, design, first, second, factor)]
  boundary_comparisons = order_claims(boundary_comparisons)

  # Precision rule: escalations to 500 permutations by cell, claim, and stage.
  precision = characteristics[rule == "precision" & scenario != "S1+S2", .(scenario, n, design, variance, claim,
    stage, quantity, numerator, denominator, estimate)]

  # Status of each property in each stage (content with the doubled interval).
  status_long = melt(claims, id.vars = c("scenario", "n", "design", "claim"),
    measure.vars = c("explore_content_2", "explore_minimum", "explore_stability", "explore_assessment_2",
      "confirm_content_2", "confirm_minimum", "confirm_stability", "confirm_assessment_2"),
    variable.name = "property", value.name = "status")
  status_long[, `:=`(stage = sub("_.*$", "", property), property = sub("_2$", "", sub("^[a-z]+_", "", property)))]
  property_status = status_long[, .N, by = .(scenario, n, design, claim, stage, property, status)]
  property_status[, share := N / sum(N), by = .(scenario, n, design, claim, stage, property)]
  property_status = dcast(property_status, scenario + n + design + claim + stage + property ~ status,
    value.var = "share", fill = 0)
  for (column in setdiff(c("supported", "open", "contradicted", "met", "unresolved", "not_met"),
    names(property_status))) property_status[, (column) := 0]
  property_status[property == "assessment", c("supported", "open", "contradicted") := NA_real_]
  property_status[property != "assessment", c("met", "unresolved", "not_met") := NA_real_]
  property_status = order_claims(property_status)

  # Reference values and the pairs named in each cell.
  truth_summary = truth[, {
    ordered = order(-true_pfi)
    pfi = true_pfi[ordered]
    names(pfi) = predictor[ordered]
    .(top1 = names(pfi)[[1L]], top2 = names(pfi)[[2L]], third = names(pfi)[[3L]], pfi_top1 = pfi[[1L]],
      pfi_top2 = pfi[[2L]], pfi_third = pfi[[3L]], ratio_top2_third = pfi[[2L]] / pfi[[3L]],
      ratio_top1_top2 = pfi[[1L]] / pfi[[2L]], pfi_X1 = true_pfi[predictor == "X1"],
      pfi_X2 = true_pfi[predictor == "X2"], pfi_X3 = true_pfi[predictor == "X3"],
      mc_se_X1 = mc_se[predictor == "X1"], mc_se_X2 = mc_se[predictor == "X2"], mc_se_X3 = mc_se[predictor == "X3"],
      improvement = improvement[[1L]], improvement_mc_se = improvement_mc_se[[1L]],
      min_difference = settings$min_importance * max(improvement[[1L]], 0), loss = loss[[1L]],
      loss_featureless = loss_featureless[[1L]], prevalence = prevalence[[1L]], fits = fits[[1L]])
  }, by = .(scenario, n, n_train, train_share)]
  truth_summary = merge(conditions[, .(scenario, n, label, family, r1, r2, b_A, b_B, b_C, m, b0)], truth_summary,
    by = c("scenario", "n"))
  truth_summary = order_claims(truth_summary)
  claim_pairs = claims[claim %in% c("R", "O"), .N, by = .(scenario, n, design, claim, first, second, truth,
    true_margin)]
  claim_pairs[, share := N / sum(N), by = .(scenario, n, design, claim)]
  claim_pairs = order_claims(claim_pairs)
  setorder(claim_pairs, claim, scenario, n, design, -N)

  runtime = data.table(cell = cells$cell, minutes = cell_minutes, workers = workers,
    replications = cells$replications)
  runtime = rbind(runtime, data.table(cell = "truth", minutes = truth_result$minutes, workers = workers,
    replications = truth_result$fits))

  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  fwrite(characteristics, file.path(output_dir, "workflow_operating_characteristics.csv"))
  fwrite(rates, file.path(output_dir, "workflow_rates.csv"))
  fwrite(false_position, file.path(output_dir, "workflow_false_claim_position.csv"))
  fwrite(k_comparison, file.path(output_dir, "workflow_k_comparison.csv"))
  fwrite(boundary_claims, file.path(output_dir, "workflow_boundary_claims.csv"))
  fwrite(boundary_comparisons, file.path(output_dir, "workflow_boundary_comparisons.csv"))
  fwrite(precision, file.path(output_dir, "workflow_precision.csv"))
  fwrite(property_status, file.path(output_dir, "workflow_property_status.csv"))
  fwrite(truth, file.path(output_dir, "workflow_truth.csv"))
  fwrite(truth_summary, file.path(output_dir, "workflow_truth_summary.csv"))
  fwrite(claim_pairs, file.path(output_dir, "workflow_claim_pairs.csv"))
  fwrite(runtime, file.path(output_dir, "workflow_runtime.csv"))
  fwrite(dependence_table, file.path(output_dir, "workflow_dependence_variants.csv"))
  writeLines(capture.output(sessionInfo()), file.path(output_dir, "sessionInfo.txt"))
  invisible(list(claims = claims, characteristics = characteristics))
}

run_simulation = function() {
  dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
  started = Sys.time()
  truth_result = compute_truth()
  message(sprintf("True values: %d fits (%.1f minutes).", truth_result$fits, truth_result$minutes))
  # Cells run in the order given by --cells (all cells in table order by default).
  selected = if (is.null(cell_filter)) cells else cells[match(strsplit(cell_filter, ",", fixed = TRUE)[[1L]], cell)]
  for (i in seq_len(nrow(selected))) run_cell(as.list(selected[i]))
  # The validation cells are summarized by validation_workflow.R together with the reported cells.
  if (design_set == "validation") return(invisible(NULL))
  complete = vapply(seq_len(nrow(cells)), function(i) {
    all(as.character(seq_len(cells$replications[[i]])) %in% names(read_cell(as.list(cells[i]))$done))
  }, logical(1L))
  if (!all(complete)) {
    message(sprintf("%d of %d cells complete; results are written once all cells are complete.", sum(complete),
      length(complete)))
    return(invisible(NULL))
  }
  aggregate_results(truth_result)
  message(sprintf("Finished in %.1f minutes; results written to %s", as.numeric(difftime(Sys.time(), started,
    units = "mins")), output_dir))
}

# ---- Tuning of the near-boundary scenarios ----

# For each margin m and n: find bA and bC (bB = 1) with PFI(X2) = 2 PFI(X3) and PFI(X1) = m PFI(X2) for the learner
# fitted on 0.9 n cases (with m = 1, bA = bB and X1, X2 are exchangeable). Each step estimates the true PFI of X1 to X3
# from settings$tune_fits fits with the same seeds (common random numbers) and updates log bC and log bA by secant
# steps on the log ratios.
tune_boundary = function(max_steps = 12L, tolerance = 0.002) {
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  history = list()
  for (row in seq_len(nrow(boundary_effects))) {
    target = boundary_effects[row]
    sc = condition_of(target$scenario, target$n)
    b_A = if (target$m == 1) 1 else sqrt(target$m)
    b_C = 0.7
    slope_C = -2
    slope_A = 2
    previous = NULL
    for (step in seq_len(max_steps)) {
      sc$b_A = b_A
      sc$b_C = b_C
      sc$b0 = intercept_for_prevalence(linear_sd("boundary", b_A, 1, b_C))
      values = do.call(rbind, mclapply(seq_len(settings$tune_fits), function(m) {
        truth_fit(sc, as.integer(round(0.9 * target$n)), settings$seed_tune + 1000000L * row + m, which = 1:3)
      }, mc.cores = workers, mc.preschedule = TRUE))
      P = colMeans(values[, c("X1", "X2", "X3")])
      if (target$m == 1) P[c("X1", "X2")] = mean(P[c("X1", "X2")])
      r23 = P[["X2"]] / (2 * P[["X3"]])
      r12 = P[["X1"]] / P[["X2"]]
      history[[length(history) + 1L]] = data.table(scenario = target$scenario, n = target$n, m = target$m,
        step = step, b_A = b_A, b_B = 1, b_C = b_C, b0 = sc$b0, pfi_X1 = P[["X1"]], pfi_X2 = P[["X2"]],
        pfi_X3 = P[["X3"]], ratio_X2_2X3 = r23, ratio_X1_X2 = r12, improvement = mean(values[, "improvement"]),
        fits = settings$tune_fits)
      message(sprintf("%s n = %d step %d: bA %.4f bC %.4f; PFI(X2) / 2 PFI(X3) = %.4f; PFI(X1) / PFI(X2) = %.4f",
        target$scenario, target$n, step, b_A, b_C, r23, r12))
      if (abs(r23 - 1) < tolerance && (target$m == 1 || abs(r12 / target$m - 1) < tolerance)) break
      if (!is.null(previous)) {
        if (abs(log(b_C) - log(previous$b_C)) > 1e-6) {
          slope_C = min(-0.5, max(-4, (log(r23) - log(previous$r23)) / (log(b_C) - log(previous$b_C))))
        }
        if (target$m != 1 && abs(log(b_A) - log(previous$b_A)) > 1e-6) {
          slope_A = max(0.5, min(4, (log(r12) - log(previous$r12)) / (log(b_A) - log(previous$b_A))))
        }
      }
      previous = list(b_A = b_A, b_C = b_C, r23 = r23, r12 = r12)
      b_C = exp(log(b_C) - log(r23) / slope_C)
      if (target$m != 1) b_A = exp(log(b_A) - (log(r12) - log(target$m)) / slope_A)
    }
  }
  history = rbindlist(history)
  fwrite(history, file.path(output_dir, "workflow_tuning.csv"))
  final = history[, .SD[.N], by = .(scenario, n, m)]
  print(final[, .(scenario, n, m, b_A = round(b_A, 4), b_C = round(b_C, 4), ratio_X2_2X3, ratio_X1_X2, step)])
  invisible(history)
}

# ---- Timing ----

time_replications = function(count = 3L) {
  timing = rbindlist(lapply(seq_len(nrow(cells)), function(i) {
    cell = as.list(cells[i])
    seconds = vapply(seq_len(count), function(r) system.time(run_replication(cell, r))[["elapsed"]], numeric(1L))
    data.table(cell = cell$cell, seconds_per_replication = mean(seconds), max_seconds = max(seconds))
  }))
  print(timing)
  message(sprintf("Single process: %.2f hours for %d replications per cell; %.2f hours with %d workers (ideal).",
    sum(timing$seconds_per_replication) * settings$replications / 3600, settings$replications,
    sum(timing$seconds_per_replication) * settings$replications / 3600 / workers, workers))
  invisible(timing)
}

# ---- Verification against mlr3autoiml 0.4.1 ----

# (1) End to end with the script's folds: for replication 1 of S1 and S2 at each n (10-fold) and of S1 at n = 1,000
# (5-fold), the same samples are analyzed with csdg_fit(), csdg_importance() (20 permutations), claim_relies_mainly(),
# claim_order(), csdg_check() (with mc_precision = 0.1 and without the precision rule), csdg_assess(), and
# csdg_confirm(); the script's rules are applied to the package's fold PFI, permutation values, and fold losses, and
# every status is compared (with 20 permutations, before further permutations). The PFI of this script with the
# package's permutation seeds is compared with the package's PFI. (2) 10 x 10 repeated cross-validation with the
# package's own folds (mlr3::rsmp("repeated_cv")): statuses and the interval (K - 1 degrees of freedom, variance
# rcv_k (1/K + n_test/n_train) s^2, doubled standard error). (3) Rules on random inputs that reach every branch, for
# K = 10, K = 5, and 10 x 10, with 20 and 500 permutations, passed to .csdg_content(), .csdg_minimum_importance(), and
# .csdg_stability() with and without the precision rule.
verify_against_package = function() {
  suppressPackageStartupMessages({
    library(mlr3)
    library(mlr3learners)
    library(mlr3autoiml)
  })
  version = as.character(packageVersion("mlr3autoiml"))
  if (version != "0.4.1") stop("The verification needs mlr3autoiml 0.4.1 on the library path; found ", version, ".")
  # The scope and the decision of the tie rule are passed explicitly: the narrow variant ("no_ratio") at --dependence-r2
  # and the decision of --tie-precedence ("ratio" or "open").
  stopifnot(dependence_settings$precedence %in% c("ratio", "open"), "tie_decision" %in% names(formals(csdg_check)))
  tie_decision = dependence_settings$precedence
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  pkg = asNamespace("mlr3autoiml")
  learner = lrn("classif.xgboost", predict_type = "prob", nrounds = settings$nrounds, max_depth = 3L, eta = 0.1,
    subsample = 1, colsample_bytree = 1, nthread = 1L)
  make_task = function(sample, id) {
    dat = as.data.frame(sample$x)
    dat$y = factor(ifelse(sample$y == 1L, "event", "none"), levels = c("event", "none"))
    task = as_task_classif(dat, target = "y", positive = "event", id = id)
    stopifnot(setequal(task$feature_names, predictors)) # mlr3 orders the features alphabetically (X1, X10, X2, ...)
    task
  }
  package_importance = function(task, tests, seed, resampling = NULL) {
    if (is.null(resampling)) {
      resampling = rsmp("custom")
      all_rows = seq_len(task$nrow)
      resampling$instantiate(task, train_sets = lapply(tests, function(test) setdiff(all_rows, test)),
        test_sets = tests)
    }
    fits = csdg_fit(task, list(xgboost = learner), resampling = resampling, seed = 1L)
    csdg_importance(fits, repetitions = settings$permutations, seed = seed)
  }
  # The script's input from a CSDGImportance result: fold PFI, permutation values, fold losses, and fold sizes.
  cv_from_package = function(imp, folds) {
    P = pkg$.csdg_fold_matrix(imp, "xgboost", "marginal")[, predictors]
    raw_list = pkg$.csdg_raw_all(imp$pfi[["xgboost"]])
    raw = simplify2array(lapply(predictors, function(j) raw_list[[j]]))
    raw = aperm(raw, c(1L, 3L, 2L))
    dimnames(raw) = list(NULL, predictors, NULL)
    perf = imp$performance[imp$performance$learner == "xgboost"][order(iteration)]
    dat = imp$fits$task$data(cols = predictors)
    list(P = P, raw = raw, loss = perf$loss,
      loss_baseline = perf$loss_baseline, n_test = perf$n_test, n_train = perf$n_train, cor = cor(as.matrix(dat)),
      folds = folds)
  }
  # csdg_fold_pfi() seeds permutation r of feature group g in fold k with seed + k * 1e5 + g * 1000 + r, where g
  # indexes the task's (alphabetical) feature order.
  package_seed_permutation = function(seed) {
    function(k, j, r, m) {
      set.seed(as.integer(seed) + k * 100000L + j * 1000L + r)
      sample(seq_len(m))
    }
  }
  status_of = function(check, name) {
    table = check$table
    hit = table$status[table$check == name & table$role != "context"]
    if (length(hit)) hit[[1L]] else NA_character_
  }
  g0b = csdg_judge("G0b", supported(), note = "Predictors and outcome recorded as simulated.")
  claim_objects = function(imp, ranking, marginal_only) {
    list(
      R = suppressWarnings(claim_relies_mainly(imp, k = 2L, factor = settings$factor, marginal_only = marginal_only)),
      O = suppressWarnings(claim_order(imp, ranking[1:2], marginal_only = marginal_only))
    )
  }
  # The package applies the tie rule of its defaults (dependence_scope "no_ratio", dependence_r2 of --dependence-r2); the
  # script applies it to the content of an order claim whose two predictors have R^2 >= dependence_r2 in the data.
  compare_stage = function(check, assessment, mine, precision, wording, dependent = FALSE) {
    st = script_property_statuses(mine, precision, wording, dependent)
    data.table(property = c("content", "minimum", "stability", "dependence_flag", "assessment"),
      package = c(status_of(check, "content"), status_of(check, "minimum_importance"), status_of(check, "stability"),
        if (any(check$details$dependence$flagged)) "flagged" else "not_flagged", assessment),
      script = c(st$content, st$minimum, mine$stability, if (isTRUE(mine$flagged)) "flagged" else "not_flagged",
        st$assessment))
  }
  end_to_end = list()
  pfi_agreement = list()
  verify_cells = rbind(cells[design == "K10" & scenario %in% c("S1", "S2")], cells[cell == "S1_n1000_K5"])
  if (quick) verify_cells = verify_cells[cell == "S2_n300_K10"]
  for (i in seq_len(nrow(verify_cells))) {
    cell = as.list(verify_cells[i])
    sc = condition_of(cell$scenario, cell$n)
    design = design_of(cell$design)
    samples = draw_samples(sc, 1L)
    imp = list()
    cv = list()
    for (stage in 1:2) {
      smp = samples[[stage]]
      tests = design_tests(smp, sc, design, 1L, stage)
      seed = 1000L * sc$s + 10L * i_n_of(sc$n) + stage + 100L * design$code
      task = make_task(smp, sprintf("%s_%d", cell$cell, stage))
      imp[[stage]] = package_importance(task, tests, seed)
      cv[[stage]] = cv_from_package(imp[[stage]], design$folds)
      features = imp[[stage]]$fits$features
      own = cross_validated_pfi(smp$x[, features], smp$y, tests, design$folds,
        permutation = package_seed_permutation(seed))
      pfi_agreement[[length(pfi_agreement) + 1L]] = data.table(cell = cell$cell, stage = stage,
        max_abs_difference_pfi = max(abs(own$P[, predictors] - cv[[stage]]$P)),
        max_abs_difference_raw = max(abs(own$raw[, predictors, ] - cv[[stage]]$raw)),
        max_abs_difference_loss = max(abs(own$loss - cv[[stage]]$loss)),
        max_abs_difference_baseline = max(abs(own$loss_baseline - cv[[stage]]$loss_baseline)))
    }
    stated = state_claims(cv[[1L]])
    for (precision in c(TRUE, FALSE)) {
      for (wording in c("marginal_only", "default")) {
        claims = claim_objects(imp[[1L]], stated$ranking, wording == "marginal_only")
        for (claim_type in c("R", "O")) {
          claim = claims[[claim_type]]
          named = c(claim$predictors, claim$first, claim$second)
          stopifnot(setequal(named, stated$ranking[1:2]))
          chk = suppressWarnings(csdg_check(claim, imp[[1L]], judgments = g0b,
            mc_precision = if (precision) settings$precision_ratio else NULL, dependence_scope = "no_ratio",
            dependence_r2 = dependence_settings$r2, tie_decision = tie_decision))
          explore_assessment = suppressWarnings(csdg_assess(chk))$assessment
          confirmation = suppressWarnings(csdg_confirm(chk, imp[[2L]]))
          for (stage in 1:2) {
            check = if (stage == 1L) chk else confirmation$check
            package_assessment = if (stage == 1L) explore_assessment else confirmation$assessment
            mine = check_claim(cv[[stage]], stated[[claim_type]])
            dependent = if (claim_type == "O") {
              cv[[stage]]$cor[stated$O$first, stated$O$second]^2 >= dependence_settings$r2 - 1e-12
            } else isTRUE(mine$tie_comparisons > 0L)
            end_to_end[[length(end_to_end) + 1L]] = data.table(cell = cell$cell, replication = 1L,
              precision_rule = precision, wording = wording, claim = claim_type,
              stage = c("explore", "confirm")[[stage]], named = paste(named, collapse = ", "), dependent = dependent,
              compare_stage(check, package_assessment, mine, precision, wording, dependent))
          }
        }
      }
    }
    message(sprintf("Verified %s.", cell$cell))
  }

  # 10 x 10 repeated cross-validation with the package's folds.
  repeated = list()
  for (scenario_id in if (quick) "S1" else c("S1", "B1.0")) {
    sc = condition_of(scenario_id, 1000L)
    samples = draw_samples(sc, 1L)
    task = make_task(samples$explore, sprintf("repeated_%s", scenario_id))
    resampling = rsmp("repeated_cv", folds = 10L, repeats = 10L)
    set.seed(settings$seed + 77L)
    resampling$instantiate(task)
    imp10 = package_importance(task, NULL, 4242L, resampling = resampling)
    cv10 = cv_from_package(imp10, 10L)
    stopifnot(nrow(cv10$P) == 100L)
    stated = state_claims(cv10)
    claims = claim_objects(imp10, stated$ranking, TRUE)
    for (claim_type in c("R", "O")) {
      chk = suppressWarnings(csdg_check(claims[[claim_type]], imp10, judgments = g0b, mc_precision = 0.1,
        dependence_scope = "no_ratio", dependence_r2 = dependence_settings$r2, tie_decision = tie_decision))
      mine = check_claim(cv10, stated[[claim_type]], "rcv_k")
      repeated[[length(repeated) + 1L]] = data.table(scenario = scenario_id, claim = claim_type,
        compare_stage(chk, suppressWarnings(csdg_assess(chk))$assessment, mine, TRUE, "marginal_only"))
    }
    a = stated$ranking[[1L]]
    b = stated$ranking[[2L]]
    values = cv10$P[, a] - cv10$P[, b]
    interval = csdg_learner_pfi_interval(values, n_train = cv10$n_train, n_test = cv10$n_test, se_factor = 2,
      folds = 10L)
    se_mine = sqrt((1 / 10 + mean(cv10$n_test) / mean(cv10$n_train)) * var(values))
    repeated[[length(repeated) + 1L]] = data.table(scenario = scenario_id, claim = "interval",
      property = c("df", "se", "lower"), package = c(interval$df, interval$se, interval$lower),
      script = c(9, se_mine, mean(values) - 2 * q_level(9L) * se_mine))
  }
  repeated = rbindlist(repeated, fill = TRUE)

  # Rules on random inputs.
  rule_checks = rbindlist(lapply(seq_len(if (quick) 12L else 3000L), function(i) {
    set.seed(settings$seed + 9000000L + i)
    shape = sample(c("K10", "K5", "R10xK10"), 1L, prob = c(0.5, 0.25, 0.25))
    folds = if (shape == "K5") 5L else 10L
    fits = if (shape == "R10xK10") 100L else folds
    repetitions = sample(c(settings$permutations, settings$permutations_next), 1L, prob = c(0.8, 0.2))
    scale = sample(c(0.002, 0.01, 0.05), 1L)
    means = sort(rexp(p) * scale, decreasing = TRUE)
    pattern = sample(c("dominance", "near_boundary", "flat", "reversed", "volatile_competitor"), 1L)
    if (pattern == "dominance") means[3:p] = means[3:p] / 4
    if (pattern == "near_boundary") means[[2L]] = 2 * means[[3L]] * runif(1L, 0.9, 1.1)
    if (pattern == "flat") means[1:3] = mean(means[1:3])
    if (pattern == "reversed") means[1:2] = means[2:1]
    if (pattern == "volatile_competitor") means[3:4] = means[[2L]] / 2 * c(runif(1L, 0.5, 0.9), runif(1L, 0.3, 0.5))
    fold_sd = scale * sample(c(0.02, 0.2, 1), 1L)
    perm_sd = scale * sample(c(0.01, 0.2, 2), 1L)
    mu = matrix(means, fits, p, byrow = TRUE) + matrix(rnorm(fits * p, sd = fold_sd), fits)
    if (pattern == "volatile_competitor") mu[, 4L] = mu[, 4L] + rnorm(fits, sd = 2 * means[[4L]])
    raw = array(rep(mu, repetitions), c(fits, p, repetitions)) +
      array(rnorm(fits * p * repetitions, sd = perm_sd), c(fits, p, repetitions))
    dimnames(raw) = list(NULL, predictors, NULL)
    P = apply(raw, c(1L, 2L), mean)
    rownames(P) = seq_len(fits)
    improvement = sample(c(-5, 1, 10, 50, 100, 200, 400), 1L) * scale * runif(1L, 0.5, 1.5)
    avg = colMeans(P)
    ranking = names(avg)[order(-avg, seq_along(avg))]
    pair = if (runif(1L) < 0.7) ranking[1:2] else sample(predictors, 2L)
    claims = list(R = list(kind = "relies_mainly", predictors = pair, factor = settings$factor),
      O = list(kind = "order", first = pair[[1L]], second = pair[[2L]]))
    n_test = rep(if (shape == "K5") 200L else 100L, fits)
    n_train = rep(if (shape == "K5") 800L else 900L, fits)
    # Under the graded interval rule, a random correlation structure (a two-factor model of random strength), whose
    # squared correlations set the factor of each comparison in the script and in the package.
    loadings = matrix(rnorm(p * 2L), p, 2L) * sample(c(0, 0.5, 1.5), 1L)
    r2_cor = cov2cor(loadings %*% t(loadings) + diag(p))
    dimnames(r2_cor) = list(predictors, predictors)
    cv = list(P = P, raw = raw, loss = rep(1, fits), loss_baseline = rep(1 + improvement, fits), n_test = n_test,
      n_train = n_train, cor = r2_cor, folds = folds)
    rbindlist(lapply(c(TRUE, FALSE), function(precision) {
      view = list(learner = "xgboost", label = "XGBoost", mc = TRUE, P = P, avg = avg,
        raw = setNames(lapply(predictors, function(j) matrix(raw[, j, ], fits)), predictors),
        raw_conditional = list(), I = improvement, tau = settings$min_importance * improvement,
        delta = settings$min_importance * max(improvement, 0), K = fits, R = repetitions,
        repetitions = if (shape == "R10xK10") 10L else 1L, folds = folds, n_train = n_train, n_test = n_test,
        level = settings$level, se_factor = settings$se_factor,
        mc_precision = if (precision) settings$precision_ratio else NULL, mc_repetitions = settings$permutations_next,
        pair_r2 = if (!is.null(r2_cor)) function(x, y) r2_cor[x, y]^2,
        se_factor_dependent = if (!is.null(r2_cor)) factor_settings$se_factor_dependent,
        se_factor_r2 = if (!is.null(r2_cor)) factor_settings$se_factor_r2)
      criteria = list(interval_rule = "open_if_inconclusive", need = as.integer(ceiling(settings$stability * fits -
        1e-8)), level = settings$level, se_factor = settings$se_factor,
        mc_precision = if (precision) settings$precision_ratio else NULL,
        mc_repetitions = settings$permutations_next)
      rbindlist(lapply(c("R", "O"), function(claim_type) {
        claim = claims[[claim_type]]
        mine = check_claim(cv, claim, if (shape == "R10xK10") "rcv_k" else "bouckaert_frank")
        package = c(pkg$.csdg_content(claim, view, criteria)$status,
          pkg$.csdg_minimum_importance(claim, view, criteria)$status, pkg$.csdg_stability(claim, view, criteria)$status)
        data.table(case = i, shape = shape, permutations = repetitions, pattern = pattern, precision_rule = precision,
          claim = claim_type, property = c("content", "minimum", "stability"), package = package,
          script = c(if (precision) mine$content_2_precision else mine$content_2, mine$minimum, mine$stability))
      }))
    }))
  }))
  rule_checks[, agree := package == script]
  rule_summary = rule_checks[, .(cases = .N, agree = sum(agree)), by = .(shape, permutations, precision_rule, claim,
    property, package_status = package)]
  setorder(rule_summary, shape, permutations, precision_rule, claim, property, package_status)

  end_to_end = rbindlist(end_to_end)
  end_to_end[, agree := package == script]
  repeated[, agree := if (is.character(package)) package == script else NA]
  repeated[property %in% c("df", "se", "lower"), agree := abs(as.numeric(package) - as.numeric(script)) < 1e-12]
  pfi_agreement = rbindlist(pfi_agreement)
  fwrite(end_to_end, file.path(output_dir, "workflow_verification_end_to_end.csv"))
  fwrite(pfi_agreement, file.path(output_dir, "workflow_verification_pfi.csv"))
  fwrite(repeated, file.path(output_dir, "workflow_verification_repeated_cv.csv"))
  fwrite(rule_summary, file.path(output_dir, "workflow_verification_rules.csv"))
  writeLines(capture.output(sessionInfo()), file.path(output_dir, "sessionInfo_verify.txt"))
  message(sprintf("End to end: %d of %d statuses agree; PFI max abs difference %.2e.", sum(end_to_end$agree),
    nrow(end_to_end), max(pfi_agreement$max_abs_difference_pfi)))
  message(sprintf("10 x 10 repeated cross-validation: %d of %d agree.", sum(repeated$agree), nrow(repeated)))
  message(sprintf("Rules on random inputs: %d of %d statuses agree.", sum(rule_checks$agree), nrow(rule_checks)))
  stopifnot(nrow(end_to_end) > 0L, all(end_to_end$agree), all(repeated$agree), all(rule_checks$agree),
    max(as.matrix(pfi_agreement[, grep("^max_abs_difference", names(pfi_agreement)), with = FALSE])) < 1e-8)
  invisible(list(end_to_end = end_to_end, pfi = pfi_agreement, repeated = repeated, rules = rule_summary))
}

# ---- Verification of the tie rule for dependent predictors against mlr3autoiml 0.4.1 ----

# For the listed cells and replications, the same samples and folds are analyzed with csdg_fit(), csdg_importance()
# (20 permutations), the stated claims (claim_relies_mainly(), claim_order()) and the fixed claims of the scenario,
# csdg_check() with dependence_scope "no_ratio", "all", and "none" (dependence_r2 of --dependence-r2), each with and
# without mc_precision = 0.1 and with both wordings, csdg_assess(), and csdg_confirm(). The script's statuses are those
# of check_claim() on the package's fold PFI with the rule of the aggregation step applied (variants narrow, broad,
# none). Writes
# workflow_verification_dependence_end_to_end.csv and workflow_verification_dependence_summary.csv.
verify_dependence = function() {
  suppressPackageStartupMessages({
    library(mlr3)
    library(mlr3learners)
    library(mlr3autoiml)
  })
  version = as.character(packageVersion("mlr3autoiml"))
  if (version != "0.4.1") stop("The verification needs mlr3autoiml 0.4.1 on the library path; found ", version, ".")
  stopifnot("dependence_scope" %in% names(formals(csdg_check)), "tie_decision" %in% names(formals(csdg_check)),
    dependence_settings$precedence %in% c("ratio", "open"))
  tie_decision = dependence_settings$precedence
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  pkg = asNamespace("mlr3autoiml")
  learner = lrn("classif.xgboost", predict_type = "prob", nrounds = settings$nrounds, max_depth = 3L, eta = 0.1,
    subsample = 1, colsample_bytree = 1, nthread = 1L)
  make_task = function(sample, id) {
    dat = as.data.frame(sample$x)
    dat$y = factor(ifelse(sample$y == 1L, "event", "none"), levels = c("event", "none"))
    as_task_classif(dat, target = "y", positive = "event", id = id)
  }
  package_importance = function(task, tests, seed) {
    resampling = rsmp("custom")
    all_rows = seq_len(task$nrow)
    resampling$instantiate(task, train_sets = lapply(tests, function(test) setdiff(all_rows, test)), test_sets = tests)
    fits = csdg_fit(task, list(xgboost = learner), resampling = resampling, seed = 1L)
    csdg_importance(fits, repetitions = settings$permutations, seed = seed)
  }
  cv_from_package = function(imp, folds) {
    P = pkg$.csdg_fold_matrix(imp, "xgboost", "marginal")[, predictors]
    raw_list = pkg$.csdg_raw_all(imp$pfi[["xgboost"]])
    raw = aperm(simplify2array(lapply(predictors, function(j) raw_list[[j]])), c(1L, 3L, 2L))
    dimnames(raw) = list(NULL, predictors, NULL)
    perf = imp$performance[imp$performance$learner == "xgboost"][order(iteration)]
    dat = imp$fits$task$data(cols = predictors)
    list(P = P, raw = raw, loss = perf$loss, loss_baseline = perf$loss_baseline, n_test = perf$n_test,
      n_train = perf$n_train, cor = cor(as.matrix(dat)), folds = folds)
  }
  status_of = function(check, name) {
    hit = check$table$status[check$table$check == name & check$table$role != "context"]
    if (length(hit)) hit[[1L]] else NA_character_
  }
  g0b = csdg_judge("G0b", supported(), note = "Predictors and outcome recorded as simulated.")
  # "no_ratio", the default scope of mlr3autoiml (every comparison without a ratio margin: here the order claims), is
  # the narrow variant of the script; "order" gives the same statuses for these claims.
  variant_of = c(no_ratio = "narrow", all = "broad", none = "none")
  # The script's content and assessment under a variant of the rule.
  script_statuses = function(mine, claim, r2, variant, precision, wording) {
    kind = if (identical(claim$kind, "order")) "O" else "R"
    first = if (kind == "O") claim$first else claim$predictors[[1L]]
    second = if (kind == "O") claim$second else claim$predictors[[2L]]
    dependent = switch(variant, none = FALSE,
      narrow = (kind == "O" || uses_mirrored_set(claim)) && comparison_dependent(r2, kind, first, second),
      broad = comparison_dependent(r2, kind, first, second))
    # dependence_scope "all" (the broad variant) leaves a dependent comparison open; the ratio decision is for "no_ratio".
    st = script_property_statuses(mine, precision, wording, dependent, use_ratio = variant != "broad")
    list(dependent = dependent, content = st$content, assessment = st$assessment)
  }
  plan = rbind(
    CJ(cell = cells[scenario == "S2" & design == "K10", cell], replication = 1:4),
    CJ(cell = cells[scenario == "B1.0" & design %in% c("K10", "K5"), cell], replication = 1:3),
    CJ(cell = c("S1_n300_K10", "S1_n1000_K10", "S3_n300_K10", "S3_n500_K10"), replication = 1:2)
  )
  # Include the historical discrepancy under scope "all" as a regression test.
  if (quick) plan = plan[(cell == "S2_n300_K10" & replication == 1L) |
    (cell == "S2_n5000_K10" & replication == 2L)]
  rows = list()
  for (i in seq_len(nrow(plan))) {
    cell = as.list(cells[cell == plan$cell[[i]]])
    replication = plan$replication[[i]]
    sc = condition_of(cell$scenario, cell$n)
    design = design_of(cell$design)
    fixed = fixed_of(sc$scenario)
    samples = draw_samples(sc, replication)
    imp = cv = list()
    for (stage in 1:2) {
      smp = samples[[stage]]
      tests = design_tests(smp, sc, design, replication, stage)
      seed = 1000L * sc$s + 10L * i_n_of(sc$n) + stage + 100L * design$code + 10000L * replication
      imp[[stage]] = package_importance(make_task(smp, sprintf("%s_%d_%d", cell$cell, replication, stage)), tests,
        seed)
      cv[[stage]] = cv_from_package(imp[[stage]], design$folds)
    }
    stated = state_claims(cv[[1L]])
    for (wording in c("marginal_only", "default")) {
      marginal_only = wording == "marginal_only"
      claims = list(
        R = suppressWarnings(claim_relies_mainly(imp[[1L]], k = 2L, factor = settings$factor,
          marginal_only = marginal_only)),
        O = suppressWarnings(claim_order(imp[[1L]], stated$ranking[1:2], marginal_only = marginal_only)),
        R_fixed = suppressWarnings(claim_relies_mainly(imp[[1L]], predictors = fixed$R, factor = settings$factor,
          marginal_only = marginal_only)),
        O_fixed = suppressWarnings(claim_order(imp[[1L]], fixed$O[[1L]], fixed$O[[2L]], marginal_only = marginal_only))
      )
      mine_claims = list(R = stated$R, O = stated$O,
        R_fixed = list(kind = "relies_mainly", predictors = fixed$R, factor = settings$factor),
        O_fixed = list(kind = "order", first = fixed$O[[1L]], second = fixed$O[[2L]]))
      stopifnot(setequal(claims$R$predictors, stated$ranking[1:2]), identical(claims$O$first, stated$ranking[[1L]]))
      for (scope in names(variant_of)) {
        for (precision in c(TRUE, FALSE)) {
          for (name in names(claims)) {
            chk = suppressWarnings(csdg_check(claims[[name]], imp[[1L]], judgments = g0b,
              mc_precision = if (precision) settings$precision_ratio else NULL, dependence_scope = scope,
              dependence_r2 = dependence_settings$r2, tie_decision = tie_decision))
            explore_assessment = suppressWarnings(csdg_assess(chk))$assessment
            confirmation = suppressWarnings(csdg_confirm(chk, imp[[2L]]))
            for (stage in 1:2) {
              check = if (stage == 1L) chk else confirmation$check
              mine = check_claim(cv[[stage]], mine_claims[[name]])
              s = script_statuses(mine, mine_claims[[name]], cv[[stage]]$cor^2, variant_of[[scope]], precision,
                wording)
              rows[[length(rows) + 1L]] = data.table(cell = cell$cell, replication = replication,
                dependence_scope = scope, variant = variant_of[[scope]], precision_rule = precision, wording = wording,
                claim = name, stage = c("explore", "confirm")[[stage]], dependent = s$dependent,
                property = c("content", "minimum", "stability", "assessment"),
                package = c(status_of(check, "content"), status_of(check, "minimum_importance"),
                  status_of(check, "stability"), if (stage == 1L) explore_assessment else confirmation$assessment),
                script = c(s$content, mine$minimum, mine$stability, s$assessment))
            }
          }
        }
      }
    }
    message(sprintf("Verified the dependence rule: %s, replication %d.", cell$cell, replication))
  }
  rows = rbindlist(rows)
  rows[, agree := package == script]
  summary = rows[, .(statuses = .N, agree = sum(agree), dependent_statuses = sum(dependent),
    dependent_agree = sum(agree[dependent])), by = .(dependence_scope, variant, claim, property)]
  setorder(summary, dependence_scope, claim, property)
  fwrite(rows, file.path(output_dir, "workflow_verification_dependence_end_to_end.csv"))
  fwrite(summary, file.path(output_dir, "workflow_verification_dependence_summary.csv"))
  writeLines(capture.output(sessionInfo()), file.path(output_dir, "sessionInfo_verify_dependence.txt"))
  message(sprintf("Dependence rule: %d of %d statuses agree (%d of %d with a dependent pair).", sum(rows$agree),
    nrow(rows), sum(rows$agree[rows$dependent]), sum(rows$dependent)))
  stopifnot(nrow(rows) > 0L, all(rows$agree))
  invisible(rows)
}

if (mode == "run") run_simulation()
if (mode == "verify_dependence") verify_dependence()
if (mode == "tune") tune_boundary()
if (mode == "verify") verify_against_package()
if (mode == "timing") time_replications()
