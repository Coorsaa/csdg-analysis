# Validation simulation, Part B (validation_plan.md): a fixed total sample N = 1,000 or 5,000, analyzed as one sample
# or split 50/50 into an exploratory and an independent sample. From the caches of workflow_simulation_round6.R:
#   * the whole sample: the exploratory sample of the cell n = N (reported cells for S1 and S2; validation cells
#     S3_n1000_K10 and, if run, S3_n5000_K10);
#   * the halves: the two samples of the cell n = N / 2 (validation cells S1 and S2 at n = 500 and 2,500 and S3 at
#     2,500; the reported cell S3_n500_K10).
# Procedures: the defaults in the whole sample (csdg, explore); select-then-test with the halves (select_then_test,
# both); the defaults required in both halves (csdg, both); the defaults without doubling required in both halves
# (csdg_undoubled, both). Shares of the true, false, and boundary stated claims declared, with Wilson 95% intervals,
# and the class of the share of false claims against the nominal .025 (validation_plan.md).
# Usage (from the repository root):
#   Rscript analysis/simulation/validation_workflow.R --reported-cache=<cache of the reported run> \
#     --validation-cache=<cache of --design-set=validation>
suppressPackageStartupMessages(library(data.table))
args = commandArgs(trailingOnly = TRUE)
arg_value = function(name, default = NULL) {
  hit = grep(paste0("^--", name, "="), args, value = TRUE)
  if (length(hit)) sub(paste0("^--", name, "="), "", hit[[1L]]) else default
}
root = normalizePath(arg_value("root", "."), mustWork = TRUE)
reported_cache = arg_value("reported-cache")
validation_cache = arg_value("validation-cache")
stopifnot(!is.null(reported_cache), !is.null(validation_cache))
out_dir = file.path(root, "analysis/simulation/results/validation")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

load_env = function(cache, design_set) {
  env = new.env()
  env$commandArgs = function(trailingOnly = FALSE) c("--mode=none", paste0("--root=", root),
    paste0("--cache-dir=", cache), paste0("--design-set=", design_set))
  sys.source(file.path(root, "analysis/simulation/workflow_simulation_round6.R"), envir = env)
  env
}
reported = load_env(reported_cache, "reported")
validation = load_env(validation_cache, "validation")

# Claims of one cell with truth and the main (narrow) tie rule at threshold r2, as in aggregate_results().
claims_of_cell = function(env, cell_id, r2) {
  cell = as.list(env$cells[cell == cell_id])
  if (!length(cell$cell)) return(NULL)
  cached = env$read_cell(cell)
  done = cached$done[as.character(seq_len(cell$replications))]
  if (any(vapply(done, is.null, logical(1L)))) return(NULL)
  claims = rbindlist(lapply(done, `[[`, "claims"), fill = TRUE)
  claims = env$check_stability(claims)
  truth = readRDS(file.path(env$cache_dir, "truth.rds"))$truth
  claims = env$add_truth(claims, truth)
  claims[, kind := fifelse(startsWith(claim, "R"), "R", "O")]
  saved = env$dependence_settings
  on.exit(env$dependence_settings <- saved)
  env$dependence_settings$r2 = r2
  env$dependence_settings$precedence = if (r2 == 0.5) "open" else "ratio"
  claims = env$add_dependence(claims)
  env$apply_dependence_rule(claims, "narrow")
}
cell_source = function(scenario, n) {
  id = sprintf("%s_n%d_K10", scenario, n)
  if (id %in% reported$cells$cell) list(env = reported, id = id) else list(env = validation, id = id)
}

procedures = list(
  whole = list(rule = "csdg", stage = "explore", half = FALSE, label = "Defaults, whole sample"),
  select_then_test = list(rule = "select_then_test", stage = "both", half = TRUE,
    label = "Select-then-test, halves"),
  both = list(rule = "csdg", stage = "both", half = TRUE, label = "Defaults, both halves"),
  both_undoubled = list(rule = "csdg_undoubled", stage = "both", half = TRUE,
    label = "Defaults without doubling, both halves"))
class_of = function(estimate, lower) fifelse(is.na(estimate), NA_character_, fifelse(estimate <= 0.025,
  "at or below", fifelse(lower <= 0.025, "above, within Monte Carlo error", "exceeds")))

# The tie rule at the final threshold (R^2 >= .16) and at the threshold of the validation plan (R^2 >= .50).
rows = list()
for (r2 in c(0.16, 0.5)) for (scenario in c("S1", "S2", "S3")) for (N in c(1000L, 5000L)) {
  for (name in names(procedures)) {
    pr = procedures[[name]]
    src = cell_source(scenario, if (pr$half) N / 2L else N)
    d = claims_of_cell(src$env, src$id, r2)
    if (is.null(d)) next
    fun = reported$procedures[[pr$rule]][[pr$stage]]
    for (claim_type in c("R", "O")) {
      x = d[claim == claim_type]
      declared = fun(x)
      for (tr in c("true", "false", "boundary")) {
        p = reported$proportion(declared[x$truth == tr])
        rows[[length(rows) + 1L]] = data.table(tie_rule_r2 = r2, scenario = scenario, N = N, procedure = pr$label,
          rule = pr$rule,
          stage = pr$stage, cell = src$id, claim = claim_type, truth = tr, numerator = p$numerator,
          denominator = p$denominator, estimate = p$estimate, mc_se = p$mc_se, lower = p$lower, upper = p$upper)
      }
    }
  }
}
out = rbindlist(rows)
out[truth != "true", class := class_of(estimate, lower)]
fwrite(out, file.path(out_dir, "fixed_total_sample.csv"))
writeLines(capture.output(sessionInfo()), file.path(out_dir, "sessionInfo_fixed_total_sample.txt"))
print(out[denominator > 0])
message("Written ", file.path(out_dir, "fixed_total_sample.csv"))
