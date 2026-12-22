# Escalation step of the validations of the final tie rule (Supplement L.6): how the reported shares depend on the step
# that calls for 500 permutations per fold, from the stored caches of out_of_design_simulation.R (the nine cells of
# validation_plan_tie_rule.md with the corrected escalation step, and the four weak-tie cells of
# validation_plan_weak_ties_comparator.md). No PFI is recomputed; the rules are the functions of the two sourced
# scripts (margin_statuses(), the Monte Carlo rule, and the settings of check_claim()).
#
# Three versions of the step:
#   * the script's step (check_claim() of workflow_simulation_round6.R), which produced the reported results: 500
#     permutations when (i) a comparison of the claim fails the Monte Carlo rule, including the claim's own comparison
#     within a correlated pair, which decides nothing under the tie rule, or (ii) a ratio comparison of the tie rule
#     would be supported but is open only by the Monte Carlo rule; no further permutations when a precise comparison
#     of the claim already contradicts its content (the script's exception);
#   * the package call evaluated in the sensitivity analysis: 500 permutations when (a) a deciding comparison outside correlated pairs fails the
#     Monte Carlo rule (here the comparisons of a top-1 claim with the 18 predictors outside the pair), or (b) as (ii)
#     (flag `ratio_mc` of csdg_check(), for the ratio comparison or its mirror); within a pair, only (b); no exception;
#   * the wording of the plans: 500 permutations whenever a decisive comparison fails the Monte Carlo rule, so also for
#     a ratio comparison that fails it and falls short of support with 20 permutations.
# Definitions, as in the code: with 20 permutations, a comparison fails the Monte Carlo rule (is imprecise) if its
# Monte Carlo standard error exceeds one tenth of its doubled corrected standard error. The ratio comparison that would
# support a claim is X1 - 2 X2 for O12 and T1, X2 - 2 X1 for O21 and T2, X3 - 2 X4 for O34, and X4 - 2 X3 for O43; with
# the standard error tripled (pair R^2 >= .16), it is supported if estimate - 3 t se >= delta, |estimate| > t19 mc_se,
# and estimate >= 0 (t = qt(.975, 9), t19 = qt(.975, 19), delta = 0.01 times the improvement over the featureless
# baseline). Closeness to support: (estimate - delta) / (3 t se), the estimate's distance from the smallest relevant
# difference in half-widths of the interval; the comparison is supported exactly when its closeness is at least 1 and
# its estimate exceeds t19 mc_se (the Monte Carlo threshold).
#
# Outputs (for the nine cells in results/validation/tie_rule_validation/corrected_escalation/, for the four weak-tie
# cells in results/validation/weak_ties_comparator/; with --output-dir, all thirteen cells in that folder):
#   * escalation_sensitivity.csv: per cell and claim, the analyses that the script's step did not escalate although the
#     supporting ratio comparison failed the Monte Carlo rule and fell short of support with 20 permutations (the plans'
#     wording would escalate them), by closeness bin; among the escalated analyses with the same 20-permutation profile
#     (imprecise, short of support, same bin), the share supported with 500 permutations, pooled over the cells with
#     the same learner and n (each analysis and ratio comparison counted once: O12 and T1, and O21 and T2, share
#     theirs), and over all thirteen cells as a check; the expected number of additional supported comparisons (sum over bins of
#     count times that share), its upper bound (all of them), the analyses near support (closeness >= .7), those whose
#     other properties (minimum importance, stability, and for a top-1 claim the comparisons outside the pair) were
#     supported, so that a supported ratio comparison would make the claim met, and the mean Monte Carlo ratios. An
#     analysis counted here can have its ratio comparison computed with 500 permutations for another claim of the same
#     analysis (columns observed_500*). For the true claims (O12 and T1 in Lead) the expected number estimates the
#     understatement of power, for the false claims the understatement of the share met.
#   * escalation_package_call.csv: per cell and claim, the shares escalated, met, and contradicted by the ratio decision
#     (Wilson 95% intervals) under the script's step, as reported, and under the package's call. Under the package's
#     call an analysis has its 500-permutation statuses if the call escalates it and its 20-permutation statuses
#     otherwise. Where the script escalated an analysis that the call would not, the 20-permutation statuses are
#     recomputed from the stored comparisons: the content exactly; the minimum importance and stability through bounds
#     (the mean PFI beyond its Monte Carlo threshold, which is at most t19 times the Monte Carlo standard error of the
#     pair's difference; and Samuelson's inequality, by which at most one of the ten fold differences can lie at or
#     below 0 if their mean exceeds twice their population standard deviation, recovered from the corrected standard
#     error). Where the call escalates an analysis that the script did not (the script's exception), the
#     500-permutation decision within the pair is that of another claim of the same analysis on the same pair, which
#     the script escalated (the same 500 permutations). With --recompute-dir, the analyses that neither resolves are run
#     again with the seeds of their run and checked with 20 and 500 permutations (65 analyses in the reported run: the
#     reversed top-1 claim T2 in 21, 22, and 21 analyses of the three Lead cells and T1 in one analysis of TieA with
#     XGBoost at n = 1,000; about 30 minutes with one worker, 20 of them for the random forest); without it, they are
#     counted as undetermined.
#   * sessionInfo_escalation_sensitivity.txt.
# The script checks that its recomputed trigger, ratio decisions, minimum importance, and stability agree with the
# stored results, that the recomputed analyses reproduce their stored statuses, and that the shares met, contradicted,
# and escalated under the script's step equal the reported ones (ood_claims.csv of the two result folders).
# Usage (from the repository root):
#   Rscript analysis/simulation/escalation_sensitivity.R --tie-cache=<cache of the nine cells with the corrected step> \
#     --weak-cache=<cache of the four weak-tie cells> --recompute-dir=<folder outside the repository> [--workers=1] \
#     [--output-dir=<folder>] [--analyses=<file for per-analysis rows, outside the repository>]

Sys.setenv(OMP_NUM_THREADS = "1")
suppressPackageStartupMessages(library(data.table))
args = commandArgs(trailingOnly = TRUE)
arg_value = function(name, default = NULL) {
  hit = grep(paste0("^--", name, "="), args, value = TRUE)
  if (length(hit)) sub(paste0("^--", name, "="), "", hit[[1L]]) else default
}
root = normalizePath(arg_value("root", "."), mustWork = TRUE)
if (is.null(arg_value("tie-cache")) || is.null(arg_value("weak-cache"))) {
  stop("Give --tie-cache and --weak-cache (the conversion shares pool cells of both).")
}
tie_cache = normalizePath(arg_value("tie-cache"), mustWork = TRUE)
weak_cache = normalizePath(arg_value("weak-cache"), mustWork = TRUE)
output_dir = arg_value("output-dir")
analyses_file = arg_value("analyses")
tie_ids = c("TieA_ranger", "TieA_xgboost", "TieA_xgboost_n5000", "TieB_ranger", "TieB_xgboost", "TieB_xgboost_n5000",
  "Lead_ranger", "Lead_xgboost", "Lead_xgboost_n5000")
weak_ids = c("WeakA_xgboost", "WeakA_xgboost_n5000", "WeakB_xgboost", "WeakB_xgboost_n5000")
result_dir = file.path(root, "analysis/simulation/results/validation")
folders = list(tie = list(ids = tie_ids, cache = tie_cache,
    out = file.path(result_dir, "tie_rule_validation/corrected_escalation")),
  weak = list(ids = weak_ids, cache = weak_cache, out = file.path(result_dir, "weak_ties_comparator")))

# ---- Rules: out_of_design_simulation.R and, through it, workflow_simulation_round6.R ----

ood = new.env()
ood$commandArgs = function(trailingOnly = FALSE) c("--mode=none", paste0("--root=", root),
  paste0("--cells=", paste(c(tie_ids, weak_ids), collapse = ",")))
sys.source(file.path(root, "analysis/simulation/out_of_design_simulation.R"), envir = ood)
rules = ood$rules
rs = ood$rule_settings
K = ood$settings$folds
R = rs$permutations # 20
stopifnot(R < rs$permutations_next, identical(rules$factor_settings$rule, "graded"))
q = ood$q_level(K - 1L) # interval: t quantile with K - 1 degrees of freedom
q_mc = ood$q_level(R - 1L) # Monte Carlo threshold: t quantile with R - 1 degrees of freedom
r2_tie = ood$dependence_r2 - 1e-12 # tie rule (pair R^2 >= .16)
r2_factor = rules$factor_settings$se_factor_r2 - 1e-12 # factor 3 of the interval rule
need = as.integer(ceiling(rs$stability * K - 1e-8)) # folds of 10 in which the claim must hold
# Each test fold holds n / K cases (draw_sample()), so the correction of the variance is 1 / K + 1 / (K - 1).
correction = 1 / K + 1 / (K - 1)
bins = data.table(bin = c("lt050", "050_070", "070_080", "080_090", "090_095", "095_100"),
  label = c("< .5", ".5 to .7", ".7 to .8", ".8 to .9", ".9 to .95", ".95 to 1"))
bin_breaks = c(-Inf, 0.5, 0.7, 0.8, 0.9, 0.95, 1)
near = 0.7
claim_label = c(O12 = "X1 over X2", O21 = "X2 over X1", T1 = "X1 is the most important",
  T2 = "X2 is the most important", O34 = "X3 over X4", O43 = "X4 over X3")
mc_ratio_of = function(mc_se, se) fifelse(mc_se <= 0, 0, fifelse(se <= 0, Inf, mc_se / (rs$se_factor * se)))
imprecise_of = function(mc_se, se) R < rs$permutations_next & mc_ratio_of(mc_se, se) > rs$precision_ratio
flip = function(x) fifelse(x == "supported", "contradicted", fifelse(x == "contradicted", "supported", x))

# ---- Stored analyses ----

read_cell = function(dir, id) {
  x = readRDS(file.path(dir, paste0(id, ".rds")))
  info = ood$cells[cell == id]
  stopifnot(nrow(info) == 1L, identical(x$key$index, info$index), identical(x$key$n, ood$n_of_cell[[id]]),
    identical(x$key$factor, rules$factor_settings),
    identical(x$key$settings, ood$settings[setdiff(names(ood$settings), "replications")]),
    identical(names(x$done), as.character(seq_len(ood$settings$replications))))
  done = x$done
  list(tuned = x$key$tuned,
    claims = rbindlist(lapply(done, function(d) d$claims[, .(cell, scenario, learner, replication, claim, kind,
      dependent, escalated, content_ratio, pair_decision, minimum, folds_holding, improvement)])),
    comparisons = rbindlist(lapply(done, `[[`, "comparisons")),
    own = rbindlist(lapply(done, function(d) d$claim_comparisons[check == "initial", .(cell, replication, claim,
      permutations, predictor, versus, estimate, se, mc_se, threshold, rule_factor, pair_r2)])),
    pfi = rbindlist(lapply(done, `[[`, "mean_pfi")))
}
cells = rbindlist(lapply(names(folders), function(g) data.table(group = g, cell = folders[[g]]$ids)))
cells = merge(cells, ood$cells[, .(cell, scenario, learner)], by = "cell", sort = FALSE)
cells[, n := as.integer(ood$n_of_cell[cell])]
stored = lapply(seq_len(nrow(cells)), function(i) read_cell(folders[[cells$group[[i]]]]$cache, cells$cell[[i]]))
tuned_of = setNames(lapply(stored, `[[`, "tuned"), cells$cell)
claims = rbindlist(lapply(stored, `[[`, "claims"))
comparisons = rbindlist(lapply(stored, `[[`, "comparisons"))
own = rbindlist(lapply(stored, `[[`, "own"))
pfi = rbindlist(lapply(stored, `[[`, "pfi"))
stopifnot(all(own$permutations == R))

# The claims: the predictor a that the claim puts first, the other member b of the correlated pair, and the pair.
spec = rbindlist(lapply(unique(cells$scenario), function(s) {
  S = ood$correlation_of(s)
  hit = which(upper.tri(S) & S != 0, arr.ind = TRUE)
  stopifnot(nrow(hit) == 1L)
  pair = rownames(S)[hit[1L, ]]
  cl = ood$claims_of(s)
  rbindlist(lapply(names(cl), function(name) {
    a = if (identical(cl[[name]]$kind, "order")) cl[[name]]$first else cl[[name]]$predictors
    stopifnot(length(a) == 1L, a %in% pair, !identical(cl[[name]]$kind, "order") ||
      identical(cl[[name]]$second, setdiff(pair, a)))
    data.table(scenario = s, claim = name, a = a, b = setdiff(pair, a), pair_1 = pair[[1L]])
  }))
}))
an = merge(claims, spec, by = c("scenario", "claim"))
an = merge(an, cells[, .(cell, group, n)], by = "cell")
stopifnot(nrow(an) == nrow(claims), all(an$dependent))
an[, delta := rs$min_importance * pmax(improvement, 0)]
an[, truth := fifelse(scenario == "Lead" & claim %in% c("O12", "T1"), "true", "false")]

# ---- The claim's own comparisons with 20 permutations ----

own = merge(own, an[, .(cell, replication, claim, a, b, delta)], by = c("cell", "replication", "claim"))
stopifnot(all(own$predictor == own$a), all(own$rule_factor == fifelse(own$pair_r2 >= r2_factor,
  rules$factor_settings$se_factor_dependent, rs$se_factor)))
own[, status := rules$margin_statuses(estimate, se, threshold, q, delta, TRUE, rule_factor)]
own[, imprecise := imprecise_of(mc_se, se)]
own[, status_precision := fifelse(imprecise, "open", status)]
own[, in_pair := pair_r2 >= r2_tie]
# Stability: the claim holds in a fold if a exceeds the other predictor(s) there. For n values with mean m and
# population standard deviation sigma, the j-th smallest is at least m - sigma sqrt((n - j) / j), so a comparison with
# m > sigma sqrt(K - 1) has no fold at or below 0 and one with m > sigma sqrt((K - 2) / 2) at most one.
own[, sigma := se / sqrt(correction) * sqrt((K - 1) / K)]
own[, failing_max := fifelse(estimate > sigma * sqrt(K - 1), 0, fifelse(estimate > sigma * sqrt((K - 2) / 2), 1, Inf))]
own_summary = own[, .(precise = !any(imprecise), own_worst = rules$worst_status(status_precision),
  tie_rows = sum(in_pair), tie_versus = versus[in_pair][1L], outside_imprecise = any(imprecise & !in_pair),
  outside_worst = if (any(!in_pair)) rules$worst_status(status_precision[!in_pair]) else "supported",
  stability_20_bound = sum(failing_max) <= K - need,
  pair_r2_ab = pair_r2[versus == b[[1L]]], mc_se_ab = mc_se[versus == b[[1L]]]), by = .(cell, replication, claim)]
an = merge(an, own_summary, by = c("cell", "replication", "claim"))
stopifnot(all(an$tie_rows == 1L), all(an$tie_versus == an$b))

# ---- Ratio comparisons with 20 permutations: the supporting one (a - 2 b) and its mirror (b - 2 a) ----

ratio = comparisons[factor == 2, .(cell, replication, first, second, estimate, se, mc_se)]
an = merge(an, ratio[, .(cell, replication, a = first, b = second, fwd_estimate = estimate, fwd_se = se,
  fwd_mc_se = mc_se)], by = c("cell", "replication", "a", "b"))
an = merge(an, ratio[, .(cell, replication, a = second, b = first, mir_estimate = estimate, mir_se = se,
  mir_mc_se = mc_se)], by = c("cell", "replication", "a", "b"))
stopifnot(nrow(an) == nrow(claims))
an[, ratio_factor := fifelse(pair_r2_ab >= r2_factor, rules$factor_settings$se_factor_dependent, rs$se_factor)]
for (side in c("fwd", "mir")) {
  e = an[[paste0(side, "_estimate")]]
  s = an[[paste0(side, "_se")]]
  m = an[[paste0(side, "_mc_se")]]
  status = rules$margin_statuses(e, s, q_mc * m, q, an$delta, FALSE, an$ratio_factor)
  set(an, j = paste0(side, "_status"), value = status)
  set(an, j = paste0(side, "_imprecise"), value = imprecise_of(m, s))
  set(an, j = paste0(side, "_mc_ratio"), value = mc_ratio_of(m, s))
  set(an, j = paste0(side, "_status_precision"), value = fifelse(imprecise_of(m, s), "open", status))
}
an[, closeness := fifelse(fwd_se > 0, (fwd_estimate - delta) / (q * ratio_factor * fwd_se),
  fifelse(fwd_estimate >= delta, Inf, -Inf))]
an[, supported_20 := fwd_status == "supported"]
an[, mc_threshold_binding := closeness >= 1 & !supported_20]
stopifnot(all(an$supported_20 == (an$closeness >= 1 & an$fwd_estimate > q_mc * an$fwd_mc_se)))

# ---- The script's step, recomputed and checked against the stored flag; the package's call ----

an[, pair_20 := rules$.order_from_contrasts(fwd_status_precision == "supported",
  mir_status_precision == "supported", fwd_estimate, mir_estimate)]
an[, ratio_blocked := tie_rows > 0L & pair_20 == "open" &
  rules$.order_from_contrasts(fwd_status == "supported", mir_status == "supported",
    fwd_estimate, mir_estimate) != "open"]
an[, escalate_script := (!precise | ratio_blocked) & own_worst != "contradicted"]
stopifnot(identical(an$escalate_script, an$escalated))
an[, escalated_package := outside_imprecise | ratio_blocked]
an[, case := fifelse(escalated & escalated_package, "both", fifelse(escalated, "script_only",
  fifelse(escalated_package, "package_only", "neither")))]

# Ratio decision within the pair and content under the tie rule with 20 permutations (Monte Carlo rule applied),
# checked against the stored results of the analyses that the script did not escalate.
an[, content_20 := ood$worst2(pair_20, outside_worst)]
stopifnot(an[escalated == FALSE, all(pair_20 == pair_decision & content_20 == content_ratio)])
# Minimum importance with 20 permutations (bound; mean PFI from the stored mean over the folds) and stability (bound),
# checked against the stored results of the analyses that the script did not escalate.
an = merge(an, pfi[, .(cell, replication, a = predictor, pfi_a = pfi)], by = c("cell", "replication", "a"))
an[, minimum_20_bound := improvement > 0 & pfi_a - rs$min_importance * improvement > q_mc * mc_se_ab]
stopifnot(an[escalated == FALSE & minimum_20_bound, all(minimum == "supported")],
  an[escalated == FALSE & stability_20_bound, all(folds_holding >= need)])

# Statuses under the script's step (as stored and reported): the claim is met if the ratio decision supports it and
# the minimum importance and stability are supported; contradicted if the ratio decision contradicts it.
an[, met_script := content_ratio %in% "supported" & minimum == "supported" & folds_holding >= need]
an[, contradicted_script := pair_decision %in% "contradicted"]
an[, short_20 := !supported_20]
an[, supported_500 := fifelse(escalated, pair_decision == "supported", NA)]
# The 500-permutation decision within the pair from any claim of the same analysis that the script escalated.
an[, orient := a == pair_1]
an[, pair_oriented := fifelse(orient, pair_decision, flip(pair_decision))]
partner = an[escalated == TRUE, .(pair_500_oriented = {
  u = unique(pair_oriented)
  stopifnot(length(u) == 1L)
  u
}), by = .(cell, replication)]
an = merge(an, partner, by = c("cell", "replication"), all.x = TRUE)
an[, pair_500 := fifelse(orient, pair_500_oriented, flip(pair_500_oriented))]
stopifnot(an[escalated == TRUE, all(pair_500 == pair_decision)])

# Statuses under the package's call.
an[, `:=`(met_package = met_script, contradicted_package = contradicted_script)]
an[case == "script_only", `:=`(met_package = fifelse(content_20 == "supported",
  fifelse(minimum_20_bound & stability_20_bound, TRUE, NA), FALSE), contradicted_package = pair_20 == "contradicted")]
an[case == "package_only", `:=`(met_package = fifelse(is.na(pair_500), NA, fifelse(pair_500 == "supported", NA, FALSE)),
  contradicted_package = fifelse(is.na(pair_500), NA, pair_500 == "contradicted"))]
an[, undetermined := is.na(met_package) | is.na(contradicted_package)]

# ---- Recomputation of the analyses that the cache leaves undetermined (--recompute-dir) ----

# The analysis is run again with the seeds of its run (run_replication() of out_of_design_simulation.R; the effect b1
# of Lead from the cache key), and its claims are checked with 20 and with 500 permutations (the 500 permutations of a
# fold are drawn with the first 20, so they are those the run would have computed). Per cell, the first analysis in
# which the script escalated every claim is recomputed as a control: its stored 500-permutation statuses must be
# reproduced. Results are kept in --recompute-dir (recomputed_<cell>.rds), outside the repository.
recompute_cell = function(id, replications, b_C) {
  info = as.list(ood$cells[cell == id])
  n = ood$n_of_cell[[id]]
  fit_seed = function(r) 100L * r + if (info$scenario %in% ood$tie_designs) {
    ood$tie_seed("fit", info$scenario, n, info$learner)
  } else {
    ood$weak_seed("fit", info$scenario, n, info$learner)
  }
  cl = ood$claims_of(info$scenario)
  rows = parallel::mclapply(replications, function(r) {
    smp = ood$draw_sample(info$scenario, r, n)
    y = ood$outcome_of(smp$x, smp$e, info$scenario, b_C)
    cv = ood$cross_validated_pfi(info$learner, smp$x, y, smp$fold, ood$needed_predictors(info$scenario, info$learner),
      fit_seed(r))
    rbindlist(lapply(names(cl), function(name) {
      first = ood$check_claim(cv$initial, cl[[name]], "nadeau_bengio")
      final = ood$check_claim(cv$extended, cl[[name]], "nadeau_bengio")
      top_k = identical(cl[[name]]$kind, "top_k")
      data.table(cell = id, replication = r, claim = name, escalated_20 = isTRUE(first$escalate),
        pair_20_rec = if (top_k) first$pair_ratio_2_precision else first$content_ratio_2_precision,
        content_20_rec = first$content_ratio_2_precision, ratio_estimate_20 = first$ratio_estimate,
        pair_500_rec = if (top_k) final$pair_ratio_2 else final$content_ratio_2,
        content_500_rec = final$content_ratio_2, minimum_500_rec = final$minimum,
        folds_holding_500_rec = final$folds_holding)
    }))
  }, mc.cores = workers, mc.preschedule = FALSE)
  failed = vapply(rows, function(o) inherits(o, "try-error") || is.null(o), logical(1L))
  if (any(failed)) stop("Recomputation failed in ", id, ": ", paste(unique(unlist(rows[failed])), collapse = "; "))
  rbindlist(rows)
}
recompute_dir = arg_value("recompute-dir")
workers = as.integer(arg_value("workers", "1"))
an[, recomputed := FALSE]
if (any(an$undetermined) && !is.null(recompute_dir)) {
  dir.create(recompute_dir, recursive = TRUE, showWarnings = FALSE)
  recomputed_rows = rbindlist(lapply(unique(an$cell[an$undetermined]), function(id) {
    control = an[cell == id, .(all_escalated = all(escalated)), by = replication][all_escalated == TRUE,
      min(replication)]
    wanted = sort(unique(c(an[cell == id & undetermined == TRUE, replication], control)))
    file = file.path(recompute_dir, paste0("recomputed_", id, ".rds"))
    have = if (file.exists(file)) readRDS(file) else NULL
    todo = setdiff(wanted, have$replication)
    if (length(todo)) {
      started = Sys.time()
      have = rbind(have, recompute_cell(id, todo, tuned_of[[id]]))
      saveRDS(have, file)
      message(sprintf("%s: %d analyses recomputed (%.1f minutes).", id, length(todo),
        as.numeric(difftime(Sys.time(), started, units = "mins"))))
    }
    have[replication %in% wanted]
  }))
  check = merge(an[, .(cell, replication, claim, escalated, pair_20, content_20, fwd_estimate, pair_decision,
    content_ratio, minimum, folds_holding)], recomputed_rows, by = c("cell", "replication", "claim"))
  stopifnot(all(check$escalated_20 == check$escalated), all(check$pair_20_rec == check$pair_20),
    all(check$content_20_rec == check$content_20), isTRUE(all.equal(check$ratio_estimate_20, check$fwd_estimate)),
    check[escalated == TRUE, all(pair_500_rec == pair_decision & content_500_rec == content_ratio &
      minimum_500_rec == minimum & folds_holding_500_rec == folds_holding)],
    check[escalated == FALSE, all(pair_20_rec == pair_decision & content_20_rec == content_ratio)])
  message(sprintf("Recomputed analyses reproduce the stored statuses (%d claims, %d of them escalated).", nrow(check),
    sum(check$escalated)))
  an = merge(an, recomputed_rows[, .(cell, replication, claim, met_rec = content_500_rec == "supported" &
    minimum_500_rec == "supported" & folds_holding_500_rec >= need, contradicted_rec = pair_500_rec == "contradicted")],
    by = c("cell", "replication", "claim"), all.x = TRUE)
  an[undetermined & !is.na(met_rec), `:=`(met_package = met_rec, contradicted_package = contradicted_rec,
    recomputed = TRUE)]
  an[, undetermined := is.na(met_package) | is.na(contradicted_package)]
}

# ---- Sensitivity to the narrow trigger (the plans' wording) ----

an[, bin := as.character(cut(closeness, bin_breaks, labels = bins$bin, right = FALSE))]
an[, not_escalated_short := !escalated & fwd_imprecise & short_20]
an[, exempt := own_worst == "contradicted"]
stopifnot(!any(an$not_escalated_short & an$mc_threshold_binding), !anyNA(an$bin[an$not_escalated_short]))
# Each analysis and ratio comparison once: escalated if any claim on it was escalated (the 500 permutations are those of
# the analysis, shared by its claims).
units = an[, .(learner = learner[[1L]], n = n[[1L]], escalated_any = any(escalated), supported_500 = {
  s = unique(supported_500[escalated])
  stopifnot(length(s) <= 1L)
  if (length(s)) s else NA
}, fwd_imprecise = fwd_imprecise[[1L]], short_20 = short_20[[1L]], bin = bin[[1L]],
  fwd_mc_ratio = fwd_mc_ratio[[1L]]), by = .(cell, replication, a, b)]
# An analysis counted as not escalated for one claim can have its ratio comparison computed with 500 permutations for
# another claim on the same comparison (a top-1 claim escalated by a comparison outside the pair): its observed
# 500-permutation status is recorded (columns observed_500*).
an = merge(an, units[, .(cell, replication, a, b, unit_escalated = escalated_any, unit_supported_500 = supported_500)],
  by = c("cell", "replication", "a", "b"))
an[, observed_500 := not_escalated_short & unit_escalated]
an[, observed_500_supported := observed_500 & unit_supported_500 %in% TRUE]
profile = units[escalated_any & fwd_imprecise & short_20]
conversion = profile[, .(escalated = .N, supported_500 = sum(supported_500), mean_mc_ratio = mean(fwd_mc_ratio)),
  by = .(learner, n, bin)]
conversion_all = profile[, .(escalated_all = .N, supported_500_all = sum(supported_500)), by = .(bin)]

sensitivity = an[, {
  ne = not_escalated_short
  row = list(design = scenario[[1L]], learner = learner[[1L]], n = n[[1L]], group = group[[1L]],
    statement = claim_label[[claim[[1L]]]], truth = truth[[1L]],
    ratio_comparison = sprintf("%s - 2 %s", a[[1L]], b[[1L]]), analyses = .N, escalated = sum(escalated),
    imprecise_20 = sum(fwd_imprecise), supported_20 = sum(supported_20),
    not_escalated_short = sum(ne), not_escalated_short_rate = mean(ne), exempt = sum(ne & exempt),
    mean_mc_ratio_not_escalated = if (any(ne)) mean(fwd_mc_ratio[ne]) else NA_real_)
  for (b_name in bins$bin) row[[paste0("not_escalated_", b_name)]] = sum(ne & bin == b_name, na.rm = TRUE)
  row$near_support = sum(ne & closeness >= near)
  row$mean_mc_ratio_near = if (any(ne & closeness >= near)) mean(fwd_mc_ratio[ne & closeness >= near]) else NA_real_
  # The other properties of the claim (stored with 20 permutations): minimum importance, stability, and, for a top-1
  # claim, the comparisons with the predictors outside the pair. Where they hold, a supported ratio comparison would
  # make the claim met.
  row$other_properties_supported = sum(ne & minimum == "supported" & folds_holding >= need &
    outside_worst == "supported")
  row$observed_500 = sum(observed_500)
  row$observed_500_supported = sum(observed_500_supported)
  row
}, by = .(cell, claim)]
sensitivity[, near_support_cell := an[, .(k = uniqueN(replication[not_escalated_short & closeness >= near])),
  by = cell][match(sensitivity$cell, cell), k]]
for (b_name in bins$bin) {
  pooled = conversion[bin == b_name]
  all_cells = conversion_all[bin == b_name]
  at = match(paste(sensitivity$learner, sensitivity$n), paste(pooled$learner, pooled$n))
  set(sensitivity, j = paste0("pool_escalated_", b_name), value = fifelse(is.na(at), 0L, pooled$escalated[at]))
  set(sensitivity, j = paste0("pool_supported_500_", b_name), value = fifelse(is.na(at), 0L,
    pooled$supported_500[at]))
  set(sensitivity, j = paste0("all_escalated_", b_name), value = if (nrow(all_cells)) all_cells$escalated_all else 0L)
  set(sensitivity, j = paste0("all_supported_500_", b_name), value = if (nrow(all_cells)) all_cells$supported_500_all
    else 0L)
}
# Mean Monte Carlo ratio of the escalated analyses with the same profile near support (closeness .7 to 1), per pool.
near_bins = bins$bin[bin_breaks[-length(bin_breaks)] >= near - 1e-12]
pool_near = profile[bin %in% near_bins, .(mc = mean(fwd_mc_ratio)), by = .(learner, n)]
sensitivity[, pool_mean_mc_ratio_near := pool_near$mc[match(paste(learner, n), paste(pool_near$learner, pool_near$n))]]
expected_from = function(prefix) {
  Reduce(`+`, lapply(bins$bin, function(b_name) {
    k = sensitivity[[paste0("not_escalated_", b_name)]]
    m = sensitivity[[paste0(prefix, "escalated_", b_name)]]
    fifelse(k == 0L, 0, fifelse(m > 0L, k * sensitivity[[paste0(prefix, "supported_500_", b_name)]] / m, NA_real_))
  }))
}
sensitivity[, expected_additional := expected_from("pool_")]
sensitivity[, expected_additional_rate := expected_additional / analyses]
sensitivity[, upper_bound := not_escalated_short]
sensitivity[, upper_bound_rate := upper_bound / analyses]
sensitivity[, expected_additional_all_cells := expected_from("all_")]
sensitivity[, expected_additional_all_cells_rate := expected_additional_all_cells / analyses]
setcolorder(sensitivity, c("design", "learner", "n", "cell", "claim", "statement", "truth", "ratio_comparison"))

# ---- Shares under the script's step and under the package's call ----

wilson = function(x, name) {
  p = rules$proportion(x)
  setNames(list(p$numerator, p$estimate, p$lower, p$upper), paste0(name, c("", "_rate", "_lower", "_upper")))
}
package_call = an[, c(list(design = scenario[[1L]], learner = learner[[1L]], n = n[[1L]], group = group[[1L]],
  statement = claim_label[[claim[[1L]]]], truth = truth[[1L]], analyses = .N,
  escalated_script = sum(escalated), escalated_script_rate = mean(escalated),
  escalated_package = sum(escalated_package), escalated_package_rate = mean(escalated_package),
  script_only = sum(case == "script_only"), package_only = sum(case == "package_only"),
  package_only_other_claim = sum(case == "package_only" & !is.na(pair_500)), package_only_recomputed = sum(recomputed),
  undetermined = sum(undetermined)),
  wilson(met_script, "met_script"), wilson(met_package, "met_package"),
  list(met_script_only = sum(met_script & !met_package, na.rm = TRUE),
    met_script_only_short_20 = sum(met_script & !met_package & short_20, na.rm = TRUE),
    met_package_only = sum(!met_script & met_package, na.rm = TRUE),
    script_only_met_500_short_20 = sum(case == "script_only" & met_script & short_20)),
  wilson(contradicted_script, "contradicted_script"), wilson(contradicted_package, "contradicted_package")),
  by = .(cell, claim)]
setcolorder(package_call, c("design", "learner", "n", "cell", "claim", "statement", "truth"))

# ---- Checks against the reported tables (ood_claims.csv of the result folders) ----

for (g in names(folders)) {
  file = file.path(folders[[g]]$out, "ood_claims.csv")
  if (!file.exists(file)) next
  reported = fread(file)[cell %in% folders[[g]]$ids]
  mine = package_call[match(paste(reported$cell, reported$claim), paste(cell, claim))]
  stopifnot(nrow(reported) == length(folders[[g]]$ids) * (if (g == "tie") 4L else 2L),
    all(reported$all_defaults_final_met == mine$met_script),
    all(reported$pair_contradicted_met == mine$contradicted_script),
    isTRUE(all.equal(reported$escalated, mine$escalated_script_rate)))
  message("Reported shares met, contradicted, and escalated reproduced: ", file)
}
if (any(an$undetermined)) warning(sum(an$undetermined), " analyses undetermined under the package's call.")

# ---- Output ----

round_df = function(x) {
  x = copy(x)
  for (j in names(x)) if (is.double(x[[j]])) set(x, j = j, value = signif(x[[j]], 6L))
  x
}
write_set = function(dir, ids) {
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  order_of = function(x) x[order(match(cell, c(tie_ids, weak_ids)), claim)]
  fwrite(round_df(order_of(sensitivity[cell %in% ids])[, !"group"]), file.path(dir, "escalation_sensitivity.csv"))
  fwrite(round_df(order_of(package_call[cell %in% ids])[, !"group"]), file.path(dir, "escalation_package_call.csv"))
  writeLines(capture.output(sessionInfo()), file.path(dir, "sessionInfo_escalation_sensitivity.txt"))
  message("Written to ", dir)
}
if (is.null(output_dir)) {
  for (g in names(folders)) write_set(folders[[g]]$out, folders[[g]]$ids)
} else {
  write_set(normalizePath(output_dir, mustWork = FALSE), c(tie_ids, weak_ids))
}
if (!is.null(analyses_file)) {
  keep = c("cell", "claim", "replication", "truth", "escalated", "escalated_package", "case", "fwd_estimate", "fwd_se",
    "fwd_mc_se", "fwd_mc_ratio", "fwd_imprecise", "delta", "closeness", "bin", "supported_20", "supported_500",
    "not_escalated_short", "exempt", "ratio_blocked", "outside_imprecise", "pair_20", "content_20", "pair_500",
    "minimum_20_bound", "stability_20_bound", "met_script", "met_package", "contradicted_script",
    "contradicted_package", "recomputed", "undetermined")
  fwrite(round_df(an[, ..keep]), analyses_file)
}

print(sensitivity[, .(cell, claim, truth, escalated, not_escalated_short, exempt, near_support, near_support_cell,
  bins = paste(not_escalated_lt050, not_escalated_050_070, not_escalated_070_080, not_escalated_080_090,
    not_escalated_090_095, not_escalated_095_100), expected = round(expected_additional, 2),
  expected_all = round(expected_additional_all_cells, 2), upper = upper_bound)], nrows = 100)
print(conversion[order(learner, n, bin)])
print(package_call[, .(cell, claim, esc_script = escalated_script, esc_pkg = escalated_package, script_only,
  package_only, other_claim = package_only_other_claim, recomputed = package_only_recomputed, undetermined,
  met_script = sprintf("%d %.3f [%.3f, %.3f]", met_script, met_script_rate, met_script_lower, met_script_upper),
  met_package = sprintf("%d %.3f [%.3f, %.3f]", met_package, met_package_rate, met_package_lower, met_package_upper),
  lost = met_script_only, lost_short = met_script_only_short_20, gained = met_package_only,
  contra_script = round(contradicted_script_rate, 3), contra_pkg = round(contradicted_package_rate, 3))], nrows = 100)
