# Run from the csdg-analysis root. Each mode gets its own copy of the simulation code and output tree.
# The full run generates all reference fits, samples and caches. No archived result enters that run.
args = commandArgs(trailingOnly = TRUE)
arg = function(name, default) {
  prefix = paste0("--", name, "=")
  hit = args[startsWith(args, prefix)]
  if (length(hit) > 1L) stop("Duplicate option --", name)
  if (length(hit)) substring(hit, nchar(prefix) + 1L) else default
}
if (any(!grepl("^--(mode|work-dir|workers)=", args))) stop("Use --mode, --work-dir and --workers.")
mode = arg("mode", "summary")
workers = as.integer(arg("workers", "1"))
stopifnot(mode %in% c("summary", "smoke", "verify", "full"), is.finite(workers), workers >= 1L)
if (.Platform$OS.type == "windows" && workers > 1L) stop("Use --workers=1 on Windows.")
if (mode != "summary") {
  stopifnot(as.character(packageVersion("mlr3autoiml")) == "0.4.1")
  packages = c("mlr3learners" = "0.12.0", "xgboost" = "1.7.11.1")
  for (pkg in names(packages)) {
    if (as.character(packageVersion(pkg)) != packages[[pkg]]) warning("The archived fits used ", pkg, " ", packages[[pkg]], ".")
  }
}
scripts = file.path("analysis", "simulation")
source_dir = normalizePath(scripts, mustWork = TRUE)
work = file.path(arg("work-dir", file.path(tempdir(check = TRUE), "..", "csdg-simulation")), mode)
dir.create(work, recursive = TRUE, showWarnings = FALSE)
work = normalizePath(work, mustWork = TRUE)
dest = file.path(work, scripts)
if (identical(normalizePath(dest, mustWork = FALSE), source_dir)) stop("Choose a separate work directory.")
dir.create(dest, recursive = TRUE, showWarnings = FALSE)
stopifnot(all(file.copy(list.files(source_dir, pattern = "[.]R$", full.names = TRUE), dest, overwrite = TRUE)))
shared = file.path(work, "analysis", "shared")
dir.create(shared, recursive = TRUE, showWarnings = FALSE)
stopifnot(file.copy("analysis/shared/interval_rule.R", shared, overwrite = TRUE))
setwd(work)
message("Simulation ", mode, " in ", work)
results = file.path(scripts, "results")
dir.create(results, recursive = TRUE, showWarnings = FALSE)
writeLines(capture.output(sessionInfo()), "driver_session.txt")
run = function(script, ...) {
  arguments = c(file.path(scripts, paste0(script, ".R")), ...)
  message("Rscript ", paste(arguments, collapse = " "))
  status = system2(file.path(R.home("bin"), "Rscript"), shQuote(arguments))
  if (status != 0L) stop("Failed in ", script, " (exit ", status, ").")
}
archive = function(path) file.path(source_dir, "results", path)
import = function(paths) {
  for (name in paths) {
    target = file.path(results, name)
    dir.create(dirname(target), recursive = TRUE, showWarnings = FALSE)
    stopifnot(file.copy(archive(name), target, overwrite = TRUE))
  }
}
workflow = "workflow_simulation_round6"
regression = "out_of_design_simulation"
criteria = "criteria_simulation_round6"
workers_arg = paste0("--workers=", workers)
cache = function(id) paste0("--cache-dir=cache/", id)
out = function(path) paste0("--output-dir=", file.path(results, path))
cells = function(ids) paste0("--cells=", paste(ids, collapse = ","))
folders = c(calibration = "out_of_design", additional = "out_of_design/xgboost_and_design_p",
  validation = "validation/out_of_design", ties = "validation/tie_rule_validation/corrected_escalation",
  weak = "validation/weak_ties_comparator")
ties = folders[["ties"]]
weak = folders[["weak"]]
summarize = function() {
  run("render_workflow_simulation")
  run("validation_summary")
  run("summarize_planned_intervals")
  run("tie_rule_validation_summary")
  run("tie_rule_validation_summary", paste0("--dir=", file.path(results, weak)), "--prefix=weak_ties")
}
if (mode == "summary") {
  import(c("workflow_round6/workflow_operating_characteristics.csv", "workflow_round6/workflow_claim_pairs.csv",
    "workflow_round6/workflow_boundary_claims.csv", "criteria_round6/criteria_rates.csv"))
  for (folder in folders) import(file.path(folder, c("ood_claims.csv", "ood_comparisons.csv", "ood_truth.csv")))
  summarize()
  run("planning_table")
  # The separate per-pair table requires replication caches.
  tables = c("workflow_round6/workflow_simulation_main_data.csv", "planning/planning_power.csv",
    file.path("validation", c("validation_cells.csv", "validation_classes.csv", "validation_n_trend.csv",
      "planned_interval_counts.csv")), file.path(ties, paste0("tie_rule_validation_", c("claims", "comparisons",
      "truth"), ".csv")), file.path(weak, paste0("weak_ties_", c("claims", "comparisons"), ".csv")))
  for (name in tables) {
    expected = read.csv(archive(name), stringsAsFactors = FALSE)
    observed = read.csv(file.path(results, name), stringsAsFactors = FALSE)
    rownames(expected) = NULL
    comparison = all.equal(expected, observed, tolerance = 1e-10)
    if (!isTRUE(comparison)) stop(name, " differs from its archived values. ", paste(comparison, collapse = " "))
  }
  # Check the article against independent totals from the six scenario-by-size cells.
  oc = read.csv(archive("workflow_round6/workflow_operating_characteristics.csv"))
  selected = subset(oc, scenario %in% c("S1", "S2") & design == "K10" & claim == "O" &
    stage == "explore" & quantity %in% c("among_true", "among_false"))
  for (procedure in c("csdg", "careful_practice", "csdg_default_wording")) {
    x = subset(selected, rule == procedure)
    by_truth = function(column) as.numeric(tapply(column, x$quantity, sum))
    declarations = switch(procedure, csdg = c(1, 558), careful_practice = c(36, 1227),
      csdg_default_wording = c(0, 40))
    stopifnot(nrow(x) == 12L, all(by_truth(x$denominator) == c(510, 2490)),
      all(by_truth(x$numerator) == declarations))
  }
  stopifnot(all(read.csv(archive("validation/planned_interval_counts.csv"))$count == c(60, 3, 2, 35, 28, 2)))
  lead = read.csv(archive(file.path(ties, "escalation_package_call.csv")))
  order = subset(lead, design == "Lead" & claim == "O12")
  stopifnot(nrow(order) == 3L, all(order$undetermined == 0L), all(order$analyses == 300L),
    all(order$met_script == c(94, 63, 244)), all(order$met_package == c(81, 57, 241)))
  message("Reproduced ", length(tables), " aggregate tables and checked the article counts.")
}

if (mode == "smoke") {
  run(criteria, "--quick", "--replications=12", workers_arg)
  run(workflow, "--quick", "--replications=3", cache("workflow"), workers_arg)
  ids = cells(c("D_lasso_n300", "WeakA_xgboost", "WeakB_xgboost"))
  run(regression, "--quick", "--mode=tune", ids, workers_arg)
  run(regression, "--quick", ids, "--store-comparisons", cache("regression"), workers_arg)
  run(workflow, "--quick", "--mode=verify")
  run(workflow, "--quick", "--mode=verify_dependence")
  run(regression, "--mode=verify", cells("WeakA_xgboost"), out("verification"))
}

if (mode %in% c("full", "verify")) {
  # Preserve the cell order used to draw bootstrap samples. The time-contingent T_ranger_n5000 and
  # S3_n5000_K10 were absent from the reported data. D_ranger_n5000 was excluded in the plan.
  sets = list(
    calibration = c("D_ranger", "D_lasso", "T_ranger", "T_lasso"),
    additional = c("D_xgboost", "T_xgboost", "D0_xgboost", "D0_lasso", "P_xgboost", "P_lasso", "P_ranger"),
    validation = c("D0_ranger", "D35_ranger", "D35_lasso", "D35_xgboost", "D45_ranger", "D45_lasso",
      "D45_xgboost", "Dpair_ranger", "Dpair_lasso", "Dpair_xgboost", "D_ranger_n300", "D_lasso_n300",
      "D_xgboost_n300", "T_ranger_n300", "T_lasso_n300", "T_xgboost_n300", "D_lasso_n5000", "D_xgboost_n5000",
      "T_lasso_n5000", "T_xgboost_n5000", "D_lasso_n20000", "T_lasso_n20000", "D_xgboost_n20000",
      "T_xgboost_n20000", "P_xgboost_n5000", "P_lasso_n5000", "D35_xgboost_n5000", "D35_lasso_n5000",
      "Dpair_xgboost_n5000", "Dpair_lasso_n5000", "D14_xgboost", "D14_lasso", "D14_xgboost_n5000",
      "D14_lasso_n5000", "D35_lasso_n20000", "Dpair_lasso_n20000", "D14_lasso_n20000", "D0_xgboost_tuned",
      "Dpair_xgboost_tuned"),
    ties = c("TieA_ranger", "TieA_xgboost", "TieA_xgboost_n5000", "TieB_ranger", "TieB_xgboost",
      "TieB_xgboost_n5000", "Lead_ranger", "Lead_xgboost", "Lead_xgboost_n5000"),
    weak = c("WeakA_xgboost", "WeakB_xgboost", "WeakA_xgboost_n5000", "WeakB_xgboost_n5000"))
  if (mode == "verify") {
    import(file.path(folders[names(folders) != "weak"], "ood_tuning.csv"))
    run(workflow, "--mode=verify")
    run(workflow, "--mode=verify_dependence")
    for (key in names(sets)) {
      fixed = sets[[key]][!endsWith(sets[[key]], "_tuned")]
      run(regression, "--mode=verify", cells(fixed), out(folders[[key]]))
    }
    run("verify_escalation", cells(c("Lead_ranger", "Lead_xgboost", "Lead_xgboost_n5000")),
      "--replications=1,2", "--extra=Lead_ranger:15,Lead_ranger:24,Lead_xgboost:28,Lead_xgboost:41", out(ties))
  } else {
    run(criteria, workers_arg)
    # Recreate the tuning history separately. The workflow uses the rounded coefficients fixed in its design.
    run(workflow, "--mode=tune", workers_arg)
    run(workflow, cache("workflow"), workers_arg,
      paste0("--cell-replications=B1.0_n5000_K10:250,B1.0_n1000_R10xK10:200,",
        "S1_n1000_R10xK10:200,S3_n500_R10xK10:100,B0.9_n5000_K10:100"))
    run("planning_table", cache("workflow"))
    run(workflow, "--design-set=validation", cache("budget"), workers_arg,
      cells(c("S1_n500_K10", "S1_n2500_K10", "S2_n500_K10", "S2_n2500_K10", "S3_n1000_K10", "S3_n2500_K10")))
    run("validation_workflow", "--reported-cache=cache/workflow", "--validation-cache=cache/budget")
    for (key in names(sets)) {
      ids = cells(sets[[key]])
      folder = out(folders[[key]])
      if (key != "weak") run(regression, "--mode=tune", ids, folder, workers_arg)
      run(regression, ids, folder, cache(key), "--store-comparisons", workers_arg)
    }
    summarize()
    run("tie_ratio_summary", "--pair-cache=cache/calibration,cache/additional,cache/validation",
      "--workflow-cache=cache/workflow")
    run("comparator_reanalysis", cache("workflow"))
    run("lasso_pair_zero_share", workers_arg)
    run("escalation_sensitivity", "--tie-cache=cache/ties", "--weak-cache=cache/weak",
      "--recompute-dir=cache/escalation", workers_arg)
    for (key in c("additional", "validation", "ties")) {
      id = switch(key, additional = "P_xgboost", validation = "P_xgboost_n5000", ties = "Lead_xgboost_n5000")
      run("conservative_z_comparator", cells(id), cache("comparator"), paste0("--reference-cache=cache/", key),
        if (key == "validation") "--replications=1:200" else "--replications=1:300", workers_arg)
    }
    run("conservative_z_comparator", "--mode=aggregate", cache("comparator"))
  }
}
message("Finished ", mode, ". Results in ", file.path(work, results))
