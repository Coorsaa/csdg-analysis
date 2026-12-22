# Lasso at the ties of the out-of-design check (an analysis after the validation simulation): the share of analyses in
# which the lasso set one predictor of a tied pair to zero in at least one fold, and the mean number of such folds per
# analysis. The caches of out_of_design_simulation.R do not store the lasso's coefficients, so the fold models are
# refitted with the samples, folds, tuned effects, and seeds of the runs (no permutations). Writes
# results/validation/tie_ratio/lasso_zero_share.csv (one row per cell and pair: analyses, share with a zero coefficient
# in at least one fold, mean number of such folds).
# Usage (from the repository root; a few minutes with 4 workers):
#   Rscript analysis/simulation/lasso_pair_zero_share.R --workers=4 [--cells=T_lasso_n300,T_lasso,...]
suppressPackageStartupMessages({
  library(data.table)
  library(parallel)
})
args = commandArgs(trailingOnly = TRUE)
arg_value = function(name, default = NULL) {
  hit = grep(paste0("^--", name, "="), args, value = TRUE)
  if (length(hit)) sub(paste0("^--", name, "="), "", hit[[1L]]) else default
}
root = normalizePath(arg_value("root", "."), mustWork = TRUE)
workers = as.integer(arg_value("workers", "1"))
cells_wanted = strsplit(arg_value("cells", "T_lasso_n300,T_lasso,T_lasso_n5000,T_lasso_n20000,D_lasso_n300,D45_lasso"),
  ",", fixed = TRUE)[[1L]]
out_dir = file.path(root, "analysis/simulation/results/validation/tie_ratio")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

# The definitions of the out-of-design check (samples, folds, tuned effects, learner fits).
ood = new.env()
ood$commandArgs = function(trailingOnly = FALSE) c("--mode=none", paste0("--root=", root),
  paste0("--cells=", paste(cells_wanted, collapse = ",")),
  paste0("--output-dir=", file.path(root, "analysis/simulation/results/validation/out_of_design")))
sys.source(file.path(root, "analysis/simulation/out_of_design_simulation.R"), envir = ood)
stopifnot(all(ood$cells$learner == "lasso"), setequal(ood$cells$cell, cells_wanted))

rows = rbindlist(lapply(cells_wanted, function(id) {
  cell = as.list(ood$cells[cell == id])
  n = ood$n_of_cell[[id]]
  pairs = if (cell$scenario == "T") list(c("X1", "X2"), c("X3", "X4")) else list(c("X1", "X2"))
  b_C = ood$tuned_value(cell$scenario, cell$learner, n)
  out = mclapply(seq_len(ood$settings$replications), function(r) {
    smp = ood$draw_sample(cell$scenario, r, n)
    y = ood$outcome_of(smp$x, smp$e, cell$scenario, b_C)
    # Seed of the fits, as in run_replication().
    seed = if (cell$index <= 12L) {
      ood$settings$seed + 10000000L * ood$learner_index(cell$learner) + 1000000L * ood$index_of(cell$scenario) +
        100L * r
    } else {
      ood$settings$seed + 400000000L + 10000000L * ood$learner_index(cell$learner) +
        100000L * ood$sample_index(cell$scenario, n) + 100L * r
    }
    zero = matrix(FALSE, ood$settings$folds, length(pairs))
    for (k in seq_len(ood$settings$folds)) {
      test = which(smp$fold == k)
      model = ood$fit_learner("lasso", smp$x[-test, , drop = FALSE], y[-test], seed + k)
      zero[k, ] = vapply(pairs, function(pr) any(model$beta[pr] == 0), logical(1L))
    }
    data.table(cell = id, replication = r, pair = vapply(pairs, paste, character(1L), collapse = "-"),
      any_fold = colSums(zero) > 0, folds_zero = colSums(zero))
  }, mc.cores = workers)
  rbindlist(out)
}))
summary = rows[, .(n = ood$n_of_cell[[cell[[1L]]]], analyses = .N, share_any_fold = mean(any_fold),
  mean_folds_zero = mean(folds_zero)), by = .(cell, pair)]
fwrite(summary, file.path(out_dir, "lasso_zero_share.csv"))
print(summary)
message("Written ", file.path(out_dir, "lasso_zero_share.csv"))
