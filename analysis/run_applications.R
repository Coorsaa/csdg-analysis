#!/usr/bin/env Rscript
# Rebuild the application extensions or evaluate the available aggregate results.
# Run from the compendium root. The SHILD extensions use the primary run's private outputs.

args = commandArgs(trailingOnly = TRUE)
option = function(name, default) {
  key = paste0("--", name, "=")
  found = args[startsWith(args, key)]
  if (length(found) > 1L) stop("Duplicate argument ", key, call. = FALSE)
  if (length(found)) substring(found, nchar(key) + 1L) else default
}
if (any(!grepl("^--(stage=.+|workers=[0-9]+|plan$)", args))) {
  stop("Usage: Rscript analysis/run_applications.R [--stage=all|shild|pisa|summaries] [--workers=N] [--plan]")
}
stage = match.arg(option("stage", "all"), c("all", "shild", "pisa", "summaries"))
workers = as.integer(option("workers", "1"))
plan = "--plan" %in% args
stopifnot(is.finite(workers), workers > 0L, file.exists("analysis/run_applications.R"))
if (workers > 1L && .Platform$OS.type == "windows") stop("Use --workers=1 on Windows.")
if (!plan) {
  if (!requireNamespace("mlr3autoiml", quietly = TRUE) || packageVersion("mlr3autoiml") != "0.4.0") {
    stop("These analyses require mlr3autoiml 0.4.0. Run Rscript setup.R from the compendium root.")
  }
  if (Sys.getenv("CSDG_QUICK", "0") != "0" || Sys.getenv("CSDG_ANALYSIS_SEED", "20260714") != "20260714") {
    stop("Application extensions require the publication settings, CSDG_QUICK=0 and CSDG_ANALYSIS_SEED=20260714.")
  }
}

shild = stage %in% c("all", "shild")
pisa = stage %in% c("all", "pisa")
summaries = stage %in% c("all", "summaries")
private = Sys.getenv("CSDG_PRIVATE_DIR", unset = "")
if (!nzchar(private)) private = if (plan) "<private-dir>" else file.path(tempdir(), "applications")
if (!plan && (shild || pisa)) {
  if (shild && !file.exists("paper_artifacts/current/shild/private/tables/shild_fold_assignment.csv")) {
    stop("SHILD extensions require private study and evidence outputs. Run analysis/run_all.R first.")
  }
  dir.create(private, showWarnings = FALSE, recursive = TRUE, mode = "0700")
  private = normalizePath(private, mustWork = TRUE)
  if (startsWith(paste0(private, "/"), paste0(normalizePath("."), "/"))) {
    stop("Set CSDG_PRIVATE_DIR to a private working directory outside the compendium.")
  }
  Sys.setenv(CSDG_PRIVATE_DIR = private)
}
checkpoint = function(name) {
  path = file.path(private, name)
  if (!plan) dir.create(path, showWarnings = FALSE, recursive = TRUE, mode = "0700")
  paste0("--checkpoint-dir=", path)
}
run = function(script, ...) {
  command = c(file.path("analysis", script), ...)
  message("Rscript ", paste(command, collapse = " "))
  if (!plan) {
    status = system2(file.path(R.home("bin"), "Rscript"), shQuote(command))
    if (status != 0L) stop(script, " failed with exit status ", status, ".", call. = FALSE)
  }
}
parallel_jobs = paste0("--workers=", workers)
two_jobs = paste0("--workers=", min(workers, 2L))

if (shild) {
  for (part in c("importance", "loco", "conditional", "selection", "local", "export")) {
    run("shild/claim_extensions.R", paste0("--part=", part), parallel_jobs)
  }
  run("shild/tuning_check.R", parallel_jobs)
  run("shild/package_check.R", parallel_jobs)
  run("shild/round6_checks.R", "--part=all", parallel_jobs, paste0("--cache=", private))
  for (part in c("all", "latent")) run("shild/construct_claim.R", paste0("--part=", part), two_jobs)
  run("shild/construct_margins.R", "--workers=1")
  run("shild/construct_reliability.R")
  run("shild/construct_group_shifts.R")
  run("shild/construct_invariance_effects.R", "--part=all")
  run("shild/ordinal_pair_dependence.R")
  run("sensitivity/khan_k1_brier.R", two_jobs)
  run("targeted/run.R", "--mode=protected_extension", "--authorized-workspace=.", two_jobs,
    paste0("--private-output=", file.path(private, "targeted_shild")))
  run("targeted/verify_targeted_results.R", file.path(private, "targeted_shild"))
  run("sensitivity/article_checks.R")
  run("sensitivity/render_paired_difference_figure.R")
}

if (shild || summaries) run("shild/figure_shild.R")

without_spain = "analysis/pisa/results/ses_reanalysis/without_spain"
budget = "analysis/pisa/results/tuned_learners_budget100"
if (pisa) {
  for (sample in c("exploratory", "confirmatory")) {
    run("pisa/ses_reanalysis.R", paste0("--stage=", sample), parallel_jobs, checkpoint(paste0("pisa_", sample)))
  }
  run("pisa/predictor_dependence.R")
  for (sample in c("exploratory", "confirmatory")) {
    run("pisa/ses_reanalysis.R", paste0("--stage=", sample), "--exclude-country=ESP", "--designs=full",
      "--learners=xgboost,random_forest,ridge_fixed,ridge_cv,featureless",
      paste0("--output-dir=", file.path(without_spain, sample)), parallel_jobs, checkpoint(paste0("no_esp_", sample)))
  }
  run("pisa/tuning_check.R", parallel_jobs)
  run("pisa/tuned_learners.R", "--reuse-exploratory", "--interval-factor=uniform", parallel_jobs,
    "--threads=2", checkpoint("pisa_tuned"))
  run("pisa/tuning_budget100.R", "--workers=1", "--threads=5", checkpoint("pisa_tuning100"))
  run("pisa/tuned_learners.R", "--reuse-exploratory", "--workers=1", "--threads=5", "--xgboost-tree-method=hist",
    paste0("--tuning-file=", file.path(budget, "tuning/tuning_folds.csv")), paste0("--output-dir=", budget),
    checkpoint("pisa_tuned100"))
}
if (pisa || summaries) {
  run("pisa/evaluate_confirmatory.R")
  run("pisa/evaluate_confirmatory.R", paste0("--results-dir=", without_spain))
  run("pisa/compare_without_spain.R")
  run("pisa/posthoc_intervals.R")
  run("pisa/tuned_budget100_comparison.R")
  run("pisa/rubin_barnard_rubin.R")
  run("pisa/render_ses_figure.R", "exploratory")
  run("pisa/render_country_exclusion.R")
}
if (summaries) {
  if (!shild) run("sensitivity/khan_k1_brier.R", "--from-stored")
  run("sensitivity/tie_rule_applications.R")
  if (shild) {
    run("sensitivity/tie_rule_applications.R", "--k1-fold-file=analysis/sensitivity/results/khan_k1_brier_fold_pfi.csv")
  }
  run("sensitivity/article_derivations.R")
}
