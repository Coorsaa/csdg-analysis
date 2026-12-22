# Verification of the escalation step of out_of_design_simulation.R against mlr3autoiml 0.4.1 (after the correction of
# the trigger: 500 permutations also when the Monte Carlo rule alone keeps a ratio comparison of the tie rule from
# being supported, the package's flag ratio_mc). For the given cells and replications, the samples and folds are analyzed with csdg_fit() and
# csdg_importance() with 20 and with 500 permutations, and the script's rules are applied to the package's fold PFI:
#   * with 20 permutations, the script's trigger from the ratio comparisons (ratio_blocked of check_claim()) against
#     the package's flag ratio_mc (a ratio comparison open only by the Monte Carlo rule), for every claim;
#   * with 500 permutations, the statuses of content (with the tie rule), minimum importance, stability, and the
#     assessment, script against package.
# Usage (from the repository root):
#   Rscript analysis/simulation/verify_escalation.R \
#     --cells=Lead_ranger,Lead_xgboost,Lead_xgboost_n5000 --replications=1,2 [--extra=<cell>:<r>,...] \
#     --output-dir=<folder with ood_tuning.csv>
# Writes ood_verification_escalation.csv to --output-dir.
suppressPackageStartupMessages({
  library(data.table)
  library(mlr3)
  library(mlr3learners)
  library(mlr3autoiml)
})
args = commandArgs(trailingOnly = TRUE)
arg_value = function(name, default = NULL) {
  hit = grep(paste0("^--", name, "="), args, value = TRUE)
  if (length(hit)) sub(paste0("^--", name, "="), "", hit[[1L]]) else default
}
root = normalizePath(arg_value("root", "."), mustWork = TRUE)
cells_wanted = strsplit(arg_value("cells"), ",", fixed = TRUE)[[1L]]
replications = as.integer(strsplit(arg_value("replications", "1,2"), ",", fixed = TRUE)[[1L]])
extra = arg_value("extra")
output_dir = arg_value("output-dir")
ood = new.env()
ood$commandArgs = function(trailingOnly = FALSE) c("--mode=none", paste0("--root=", root),
  paste0("--cells=", paste(cells_wanted, collapse = ",")), paste0("--output-dir=", output_dir))
sys.source(file.path(root, "analysis/simulation/out_of_design_simulation.R"), envir = ood)
stopifnot(as.character(packageVersion("mlr3autoiml")) == "0.4.1")
pkg = asNamespace("mlr3autoiml")
s = ood$settings
learners = list(
  ranger = lrn("regr.ranger", num.trees = s$num_trees, mtry = s$mtry, min.node.size = s$min_node_size,
    num.threads = 1L),
  xgboost = lrn("regr.xgboost", nrounds = s$nrounds, max_depth = s$xgb_params$max_depth, eta = s$xgb_params$eta,
    subsample = 1, colsample_bytree = 1, objective = "reg:squarederror", nthread = 1L))
g0b = csdg_judge("G0b", supported(), note = "Predictors and outcome recorded as simulated.")
status_of = function(check, name) {
  hit = check$table$status[check$table$check == name & check$table$role != "context"]
  if (length(hit)) hit[[1L]] else NA_character_
}
cv_of = function(imp, learner, smp) {
  P = pkg$.csdg_fold_matrix(imp, learner, "marginal")[, ood$predictors]
  raw_list = pkg$.csdg_raw_all(imp$pfi[[learner]])
  raw = aperm(simplify2array(lapply(ood$predictors, function(j) raw_list[[j]])), c(1L, 3L, 2L))
  dimnames(raw) = list(NULL, ood$predictors, NULL)
  perf = imp$performance[imp$performance$learner == learner][order(iteration)]
  list(P = P, raw = raw, loss = perf$loss, loss_baseline = perf$loss_baseline, n_test = perf$n_test,
    n_train = perf$n_train, cor = cor(smp$x), folds = s$folds)
}
jobs = rbindlist(lapply(cells_wanted, function(id) data.table(cell = id, replication = replications)))
if (!is.null(extra)) {
  parts = strsplit(strsplit(extra, ",", fixed = TRUE)[[1L]], ":", fixed = TRUE)
  jobs = unique(rbind(jobs, data.table(cell = vapply(parts, `[[`, "", 1L), replication = as.integer(vapply(parts,
    `[[`, "", 2L)))))
}
rows = list()
for (i in seq_len(nrow(jobs))) {
  cell = as.list(ood$cells[cell == jobs$cell[[i]]])
  replication = jobs$replication[[i]]
  n = ood$n_of_cell[[cell$cell]]
  smp = ood$draw_sample(cell$scenario, replication, n)
  y = ood$outcome_of(smp$x, smp$e, cell$scenario, ood$tuned_value(cell$scenario, cell$learner, n))
  dat = as.data.frame(smp$x)
  dat$y = y
  task = as_task_regr(dat, target = "y", id = sprintf("%s_%d", cell$cell, replication))
  resampling = rsmp("custom")
  tests = lapply(seq_len(s$folds), function(k) which(smp$fold == k))
  resampling$instantiate(task, train_sets = lapply(tests, function(test) setdiff(seq_len(n), test)), test_sets = tests)
  fits = csdg_fit(task, setNames(list(learners[[cell$learner]]), cell$learner), resampling = resampling,
    measure = msr("regr.mse"), seed = replication)
  imp20 = csdg_importance(fits, repetitions = s$permutations, seed = 100L + replication)
  imp500 = csdg_importance(fits, repetitions = s$permutations_next, seed = 100L + replication)
  cv20 = cv_of(imp20, cell$learner, smp)
  cv500 = cv_of(imp500, cell$learner, smp)
  r2 = cor(smp$x)^2
  claims = ood$claims_of(cell$scenario)
  for (name in names(claims)) {
    claim = claims[[name]]
    pkg_claim = function(imp) {
      if (identical(claim$kind, "top_k")) {
        suppressWarnings(claim_top_k(imp, k = length(claim$predictors), predictors = claim$predictors,
          marginal_only = TRUE))
      } else {
        suppressWarnings(claim_order(imp, claim$first, claim$second, marginal_only = TRUE))
      }
    }
    check = function(imp) suppressWarnings(csdg_check(pkg_claim(imp), imp, judgments = g0b,
      mc_precision = ood$rule_settings$precision_ratio, dependence_scope = "no_ratio", dependence_r2 = 0.16,
      tie_decision = "ratio"))
    chk20 = check(imp20)
    chk500 = check(imp500)
    comp20 = chk20$details$content[[cell$learner]]$comparisons
    mine20 = ood$check_claim(cv20, claim, "nadeau_bengio")
    mine500 = ood$check_claim(cv500, claim, "nadeau_bengio")
    named = if (identical(claim$kind, "order")) c(claim$first, claim$second) else claim$predictors
    dependent = if (identical(claim$kind, "order")) r2[claim$first, claim$second] >= 0.16 - 1e-12 else
      any(r2[named, setdiff(ood$predictors, named)] >= 0.16 - 1e-12)
    content500 = ood$dependence_open(mine500$content_2_precision, dependent, mine500$content_ratio_2_precision)
    assessment500 = ood$assessment_from(ood$worst2(ood$worst2(content500, mine500$minimum), mine500$stability))
    rows[[length(rows) + 1L]] = data.table(cell = cell$cell, replication = replication, claim = name,
      dependent = dependent,
      property = c("trigger_20", "content_500", "minimum_500", "stability_500", "assessment_500"),
      package = c(as.character(any(comp20$ratio_mc %in% TRUE)), status_of(chk500, "content"),
        status_of(chk500, "minimum_importance"), status_of(chk500, "stability"),
        suppressWarnings(csdg_assess(chk500))$assessment),
      script = c(as.character(isTRUE(mine20$ratio_blocked)), content500, mine500$minimum, mine500$stability,
        assessment500))
  }
  message(sprintf("Verified %s, replication %d.", cell$cell, replication))
}
out = rbindlist(rows)
out[, agree := package == script]
fwrite(out, file.path(output_dir, "ood_verification_escalation.csv"))
print(out[, .(statuses = .N, agree = sum(agree), trigger_true = sum(property == "trigger_20" & package == "TRUE")),
  by = property])
writeLines(capture.output(sessionInfo()), file.path(output_dir, "sessionInfo_verify_escalation.txt"))
stopifnot(nrow(out) > 0L, all(out$agree))
