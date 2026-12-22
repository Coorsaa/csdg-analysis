# The ratio decision of the tie rule, evaluated after the validation simulation: a comparison of an order claim between
# two predictors with R^2 >= .16 is decided by its ratio comparisons with the tripled standard error (supported if
# PFI(first) exceeds twice PFI(second), contradicted if PFI(second) exceeds twice PFI(first), open otherwise). The cells
# run before the ratio decision were originally reevaluated with the same seeds and folds. A fresh run saves
# these decisions in the ordinary cell caches. The workflow comparison uses S1, S2 and S3 at n = 300 and S2
# at n = 1,000 and 5,000 (cache --workflow-cache). Writes results/validation/tie_ratio/tie_ratio_cells.csv (per cell and tie: met
# under the ratio decision, ratio_*, and under the tie rule at .16 that leaves a dependent comparison open, open16_*;
# contradicted by the ratio decision; Wilson 95% intervals and classes; and the ratio of the corrected to the empirical
# variance of the ratio comparison), tie_ratio_workflow.csv (procedures of Table S43 for the order claims, under both
# rules), and tie_ratio_workflow_fixed_tie.csv (the fixed claims of the workflow cells).
# Usage (from the repository root):
#   Rscript analysis/simulation/tie_ratio_summary.R --pair-cache=<folder>[,<folder>] --workflow-cache=<folder>
suppressPackageStartupMessages(library(data.table))
args = commandArgs(trailingOnly = TRUE)
arg_value = function(name, default = NULL) {
  hit = grep(paste0("^--", name, "="), args, value = TRUE)
  if (length(hit)) sub(paste0("^--", name, "="), "", hit[[1L]]) else default
}
root = normalizePath(arg_value("root", "."), mustWork = TRUE)
pair_cache = arg_value("pair-cache")
workflow_cache = arg_value("workflow-cache")
out_dir = file.path(root, "analysis/simulation/results/validation/tie_ratio")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
wilson = function(k, m) {
  z = qnorm(0.975)
  p = k / m
  center = (p + z^2 / (2 * m)) / (1 + z^2 / m)
  half = z * sqrt(p * (1 - p) / m + z^2 / (4 * m^2)) / (1 + z^2 / m)
  list(lower = pmax(0, center - half), upper = pmin(1, center + half))
}
class_of = function(k, m) {
  p = k / m
  fifelse(p <= 0.025, "at or below", fifelse(wilson(k, m)$lower <= 0.025, "above, within Monte Carlo error",
    "exceeds"))
}

# ---- Out-of-design and validation ties ----

if (!is.null(pair_cache)) {
  need = as.integer(ceiling(0.9 * 10 - 1e-8))
  # Read comma-separated cache paths in order and retain each cell once.
  files = unlist(lapply(strsplit(pair_cache, ",", fixed = TRUE)[[1L]], list.files, pattern = "^[A-Z].*\\.rds$",
    full.names = TRUE))
  files = files[!duplicated(basename(files))]
  rows = rbindlist(lapply(files, function(f) {
    done = readRDS(f)$done
    cl = rbindlist(lapply(done, `[[`, "claims"), fill = TRUE)
    stopifnot(nrow(cl) > 0L, "content_ratio" %in% names(cl))
    cl = cl[kind == "order"]
    if (!nrow(cl)) return(NULL)
    cl[, `:=`(stability = fifelse(folds_holding >= need, "supported", "open"),
      dependent = pair_r2 >= 0.16 - 1e-12)]
    # Met under the ratio decision (ratio) and under the tie rule at .16 that leaves a dependent comparison open
    # (open16); contradicted by the ratio decision.
    cl[, `:=`(ratio_met = fifelse(dependent, content_ratio == "supported" & minimum == "supported" &
      stability == "supported", c_met_rule >= 1), open16_met = !dependent & c_met_rule >= 1,
      contradicted = dependent & content_ratio == "contradicted")]
    cl[, .(analyses = .N, dependent = mean(dependent), ratio_met = sum(ratio_met), open16_met = sum(open16_met),
      contradicted = sum(contradicted), ratio_comparison_variance_ratio = mean(ratio_se^2) / var(ratio_estimate),
      ratio_comparison_mean_estimate = mean(ratio_estimate)), by = .(cell, learner, claim)]
  }))
  rows[, `:=`(ratio_rate = ratio_met / analyses, open16_rate = open16_met / analyses,
    contradicted_rate = contradicted / analyses)]
  rows[, c("ratio_lower", "ratio_upper") := wilson(ratio_met, analyses)]
  rows[, c("contradicted_lower", "contradicted_upper") := wilson(contradicted, analyses)]
  rows[, `:=`(ratio_class = class_of(ratio_met, analyses), open16_class = class_of(open16_met, analyses))]
  setorder(rows, cell, claim)
  fwrite(rows, file.path(out_dir, "tie_ratio_cells.csv"))
  print(rows[, .(cell, claim, analyses, dependent = round(dependent, 2), ratio = sprintf("%.3f [%.3f, %.3f]",
    ratio_rate, ratio_lower, ratio_upper), ratio_class, open16 = round(open16_rate, 3),
    contradicted = round(contradicted_rate, 3), variance_ratio = round(ratio_comparison_variance_ratio, 2))],
    nrows = 200)
}

# ---- Workflow simulation ----

if (!is.null(workflow_cache)) {
  wf = new.env()
  wf$commandArgs = function(trailingOnly = FALSE) c("--mode=none", paste0("--root=", root),
    paste0("--cache-dir=", workflow_cache))
  sys.source(file.path(root, "analysis/simulation/workflow_simulation_round6.R"), envir = wf)
  ids = c("S1_n300_K10", "S2_n300_K10", "S3_n300_K10", "S2_n1000_K10", "S2_n5000_K10")
  truth = readRDS(file.path(workflow_cache, "truth.rds"))$truth
  load_cell = function(id) {
    cell = as.list(wf$cells[cell == id])
    done = wf$read_cell(cell)$done[as.character(seq_len(cell$replications))]
    if (any(vapply(done, is.null, logical(1L)))) return(NULL)
    claims = rbindlist(lapply(done, `[[`, "claims"), fill = TRUE)
    claims = wf$check_stability(claims)
    claims = wf$add_truth(claims, truth)
    claims[, kind := fifelse(startsWith(claim, "R"), "R", "O")]
    wf$add_dependence(claims)
  }
  results = list()
  ratio_rows = list()
  for (id in ids) {
    claims = load_cell(id)
    if (is.null(claims)) next
    for (precedence in c("ratio", "open")) {
      wf$dependence_settings$precedence = precedence
      d = wf$apply_dependence_rule(claims, "narrow")[kind == "O"]
      for (rule in c("csdg", "select_then_test", "csdg_undoubled", "interval_doubled")) {
        for (stage in c("explore", "both")) {
          fun = wf$procedures[[rule]][[stage]]
          if (is.null(fun)) next
          d[, declared := fun(d)]
          results[[length(results) + 1L]] = d[, .(claims = .N, true_claims = sum(truth == "true"),
            true_met = sum(declared & truth == "true"), false_claims = sum(truth == "false"),
            false_met = sum(declared & truth == "false"), boundary_claims = sum(truth == "boundary"),
            boundary_met = sum(declared & truth == "boundary"), dependent_explore = sum(explore_dependent_narrow)),
            by = .(scenario, n, claim)][, `:=`(rule = rule, stage = stage, tie_rule = precedence)]
        }
      }
    }
    wf$dependence_settings$precedence = "ratio"
    fixed = claims[claim == "O_fixed"]
    ratio_rows[[id]] = rbind(fixed[, .(stage = "explore", estimate = explore_ratio_estimate, se = explore_ratio_se,
      dependent = explore_dependent_narrow, decision = explore_content_ratio_2)],
      fixed[, .(stage = "confirm", estimate = confirm_ratio_estimate, se = confirm_ratio_se,
        dependent = confirm_dependent_narrow, decision = confirm_content_ratio_2)])[, cell := id]
  }
  out = rbindlist(results)
  fwrite(out, file.path(out_dir, "tie_ratio_workflow.csv"))
  print(dcast(out[claim %in% c("O", "O_fixed")], scenario + n + claim + rule + stage ~ tie_rule,
    value.var = c("true_met", "false_met")))
  rr = rbindlist(ratio_rows)
  ratio_fixed = rr[, .(analyses = .N, dependent = mean(dependent), supported = sum(decision == "supported"),
    contradicted = sum(decision == "contradicted"), variance_ratio = mean(se^2) / var(estimate),
    mean_estimate = mean(estimate)), by = cell]
  fwrite(ratio_fixed, file.path(out_dir, "tie_ratio_workflow_fixed_tie.csv"))
  print(ratio_fixed)
}
message("Written to ", out_dir)
