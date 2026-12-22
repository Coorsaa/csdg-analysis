# Conservative Z comparator for the standard-error multiplier (validation_plan_weak_ties_comparator.md): the
# conservative Z test of Nadeau and Bengio (2003), adapted to PFI comparisons, in the cells P_xgboost (n = 1,000),
# P_xgboost_n5000, and Lead_xgboost_n5000 of out_of_design_simulation.R, paired with their replications (same samples,
# folds, fits, and permutations of the full-sample analysis). Per analysis: J = 15 random splits into two halves; in
# each half, 10-fold cross-validation (folds drawn within the half) and PFI with 20 permutations; for each comparison,
# sigma^2 = (1 / (2 J)) sum_j (mu_j1 - mu_j2)^2; the comparator's interval is the full-sample estimate +/- z_.975 sigma,
# with the smallest relevant difference and the status rules of the defaults and no factor. The full-sample estimates,
# the minimum importance, and stability are those of the defaults (after their Monte Carlo rule). In P, every comparison
# of the relies-mainly claim is judged by the comparator; in Lead, the two ratio comparisons of the pair (the other
# comparisons of the top-1 claims as in the defaults).
# Usage (from the repository root):
#   Rscript analysis/simulation/conservative_z_comparator.R --cells=P_xgboost --replications=1:300 --workers=4 \
#     --cache-dir=<folder outside the repository> [--reference-cache=<cache of the original cells>]
#   Rscript analysis/simulation/conservative_z_comparator.R --mode=aggregate --cache-dir=<same folder>
# Results: results/validation/weak_ties_comparator/comparator_claims.csv (shares met by the defaults and by the
# comparator in the same analyses, Wilson intervals, classes, power, contradicted) and comparator_factors.csv (the
# implied factor sigma / corrected standard error: median and quantiles, for the binding comparison and for all
# comparisons of the claim).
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
mode = arg_value("mode", "run")
workers = as.integer(arg_value("workers", "1"))
cache_dir = arg_value("cache-dir")
stopifnot(!is.null(cache_dir))
reference_cache = arg_value("reference-cache")
out_dir = file.path(root, "analysis/simulation/results/validation/weak_ties_comparator")
comparator_cells = c("P_xgboost", "P_xgboost_n5000", "Lead_xgboost_n5000")
J = 15L
z = qnorm(0.975)

wilson = function(k, m) {
  p = k / m
  center = (p + z^2 / (2 * m)) / (1 + z^2 / m)
  half = z * sqrt(p * (1 - p) / m + z^2 / (4 * m^2)) / (1 + z^2 / m)
  list(lower = pmax(0, center - half), upper = pmin(1, center + half))
}
class_of = function(k, m) fifelse(k / m <= 0.025, "at or below", fifelse(wilson(k, m)$lower <= 0.025,
  "above, within Monte Carlo error", "exceeds"))

if (mode == "run") {
  cells_wanted = strsplit(arg_value("cells"), ",", fixed = TRUE)[[1L]]
  stopifnot(all(cells_wanted %in% comparator_cells))
  range = as.integer(strsplit(arg_value("replications"), ":", fixed = TRUE)[[1L]])
  replications = seq.int(range[[1L]], range[[2L]])
  ood = new.env()
  ood$commandArgs = function(trailingOnly = FALSE) c("--mode=none", paste0("--root=", root),
    paste0("--cells=", paste(cells_wanted, collapse = ",")),
    paste0("--output-dir=", file.path(root, "analysis/simulation/results/validation/tie_rule_validation/corrected_escalation")))
  sys.source(file.path(root, "analysis/simulation/out_of_design_simulation.R"), envir = ood)
  # Tuned effects of P at n = 5,000 (validation cells) besides those of Lead (tie-rule validation) and P at 1,000 (L.4).
  ood$tuned = unique(rbind(ood$tuned, ood$read_tuning(file.path(root,
    "analysis/simulation/results/validation/out_of_design/ood_tuning.csv"))), by = c("scenario", "learner", "n"))
  q = ood$q_level(ood$settings$folds - 1L)
  margin_cz = function(estimate, sigma, threshold, delta, strict) {
    point = if (strict) estimate > 0 else estimate >= 0
    beyond = abs(estimate) > threshold
    fifelse(!point & beyond & estimate + z * sigma <= -delta, "contradicted", fifelse(point & beyond &
      estimate - z * sigma >= delta, "supported", "open"))
  }
  worst = function(s) if (any(s == "contradicted")) "contradicted" else if (any(s == "open")) "open" else "supported"
  decision = function(forward, mirror) if (forward == "supported") "supported" else if (mirror == "supported")
    "contradicted" else "open"
  # Seed of the full-sample analysis, as in run_replication() of out_of_design_simulation.R.
  full_seed = function(cell, r, n) {
    if (cell$scenario %in% ood$tie_designs) return(ood$tie_seed("fit", cell$scenario, n, cell$learner) + 100L * r)
    if (cell$index <= 12L) {
      return(ood$settings$seed + 10000000L * ood$learner_index(cell$learner) + 1000000L * ood$index_of(cell$scenario) +
        100L * r)
    }
    ood$settings$seed + 400000000L + 10000000L * ood$learner_index(cell$learner) + 100000L *
      ood$sample_index(cell$scenario, n) + 100L * r
  }
  # Seeds of the halves (validation_plan_weak_ties_comparator.md).
  half_base = function(c_index, r, j, h) {
    ood$settings$seed + 1100000000L + 100000000L * (c_index - 1L) + 330000L * (r - 1L) + 11000L * (2L * (j - 1L) +
      h - 1L)
  }
  analysis = function(cell, r) {
    started = Sys.time()
    n = ood$n_of_cell[[cell$cell]]
    smp = ood$draw_sample(cell$scenario, r, n)
    y = ood$outcome_of(smp$x, smp$e, cell$scenario, ood$tuned_value(cell$scenario, cell$learner, n))
    cv = ood$cross_validated_pfi(cell$learner, smp$x, y, smp$fold, ood$needed_predictors(cell$scenario, cell$learner),
      full_seed(cell, r, n))
    claims = ood$claims_of(cell$scenario, cell$learner)
    checks = lapply(claims, function(cl) {
      first = ood$check_claim(cv$initial, cl, "nadeau_bengio")
      final = if (isTRUE(first$escalate)) ood$check_claim(cv$extended, cl, "nadeau_bengio") else first
      list(first = first, final = final)
    })
    lead = cell$scenario == "Lead"
    # Comparisons judged by the comparator (first, second, factor) and their full-sample values.
    comp = rbindlist(lapply(names(claims), function(name) {
      ch = checks[[name]]$final
      tab = if (lead) ch$ratio_comparisons else ch$comparisons
      if (is.null(tab)) return(NULL)
      data.table(claim = name, first = tab$predictor, second = tab$versus,
        factor = if (lead) 2 else claims[[name]]$factor, estimate = tab$estimate, se = tab$se,
        threshold = tab$threshold, improvement = ch$improvement)
    }))
    keys = unique(comp[, .(first, second, factor)])
    which = if (lead) c("X1", "X2") else ood$predictors
    c_index = match(cell$cell, comparator_cells)
    mu = array(NA_real_, c(J, 2L, nrow(keys)))
    for (j in seq_len(J)) {
      set.seed(half_base(c_index, r, j, 1L) + 500L)
      idx = sample.int(n)
      halves = list(idx[seq_len(n / 2)], idx[n / 2 + seq_len(n / 2)])
      for (h in 1:2) {
        rows = halves[[h]]
        base = half_base(c_index, r, j, h)
        set.seed(base + 600L)
        fold = sample(rep_len(seq_len(ood$settings$folds), length(rows)))
        cvh = ood$cross_validated_pfi(cell$learner, smp$x[rows, , drop = FALSE], y[rows], fold, which, base)
        Ph = cvh$initial$P
        mu[j, h, ] = vapply(seq_len(nrow(keys)), function(i) mean(Ph[, keys$first[[i]]] - keys$factor[[i]] *
          Ph[, keys$second[[i]]]), numeric(1L))
      }
    }
    keys[, sigma := sqrt(as.vector(colSums((mu[, 1L, , drop = FALSE] - mu[, 2L, , drop = FALSE])^2)) / (2 * J))]
    comp = merge(comp, keys, by = c("first", "second", "factor"), sort = FALSE)
    comp[, delta := 0.01 * pmax(improvement, 0)]
    comp[, status_cz := margin_cz(estimate, sigma, threshold, delta, FALSE)]
    comp[, implied_factor := sigma / se]
    rows = rbindlist(lapply(names(claims), function(name) {
      cl = claims[[name]]
      first = checks[[name]]$first
      final = checks[[name]]$final
      escalated = isTRUE(first$escalate)
      named = if (identical(cl$kind, "order")) c(cl$first, cl$second) else cl$predictors
      r2 = cor(smp$x)^2
      dependent = if (identical(cl$kind, "order")) r2[cl$first, cl$second] >= 0.16 - 1e-12 else
        identical(cl$kind, "top_k") && any(r2[named, setdiff(ood$predictors, named)] >= 0.16 - 1e-12)
      content = if (escalated) final$content_2 else first$content_2_precision
      content_ratio = if (escalated) final$content_ratio_2 else first$content_ratio_2_precision
      content_default = if (dependent) content_ratio else content
      stab = final$stability
      minimum = final$minimum
      cc = comp[claim == name]
      if (lead) {
        fw = cc[first == named[[1L]] & second == setdiff(c("X1", "X2"), named[[1L]])[[1L]]]
        if (identical(cl$kind, "top_k")) fw = cc[first == cl$predictors[[1L]]]
        mr = cc[first != fw$first[[1L]]]
        pair_cz = decision(fw$status_cz[[1L]], mr$status_cz[[1L]])
        if (identical(cl$kind, "top_k")) {
          # Other comparisons of the top-1 claim as in the defaults (interval rule and Monte Carlo rule).
          oc = final$comparisons[versus != setdiff(c("X1", "X2"), cl$predictors[[1L]])]
          delta = 0.01 * max(final$improvement, 0)
          st = rules_status(oc, q, delta, final$permutations)
          content_cz = worst(c(pair_cz, st))
        } else {
          content_cz = pair_cz
        }
      } else {
        pair_cz = NA_character_
        content_cz = worst(cc$status_cz)
      }
      data.table(cell = cell$cell, replication = r, claim = name, kind = cl$kind, dependent = dependent,
        escalated = escalated, minimum = minimum, stability = stab, content_default = content_default,
        content_cz = content_cz, pair_decision_cz = pair_cz,
        met_default = content_default == "supported" && minimum == "supported" && stab == "supported",
        met_cz = content_cz == "supported" && minimum == "supported" && stab == "supported",
        c_content = final$c_content, folds_holding = final$folds_holding)
    }))
    list(claims = rows, comparisons = comp[, .(cell = cell$cell, replication = r, claim, first, second, factor,
      estimate, se, sigma, implied_factor, status_cz)],
      seconds = as.numeric(difftime(Sys.time(), started, units = "secs")))
  }
  rules_status = function(oc, q, delta, permutations) {
    status = ood$rules$margin_statuses(oc$estimate, oc$se, oc$threshold, q, delta, TRUE, oc$rule_factor)
    imprecise = permutations < ood$settings$permutations_next &
      fifelse(oc$se > 0, oc$mc_se / (ood$rule_settings$se_factor * oc$se), Inf) > ood$rule_settings$precision_ratio
    fifelse(imprecise, "open", status)
  }
  dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
  for (id in cells_wanted) {
    cell = as.list(ood$cells[cell == id])
    file = file.path(cache_dir, sprintf("%s_%d_%d.rds", id, range[[1L]], range[[2L]]))
    done = if (file.exists(file)) readRDS(file)$done else list()
    todo = setdiff(replications, as.integer(names(done)))
    for (start in seq.int(1L, max(1L, length(todo)), by = 2L * workers)) {
      if (!length(todo)) break
      batch = todo[start:min(length(todo), start + 2L * workers - 1L)]
      out = mclapply(batch, function(r) tryCatch(analysis(cell, r), error = function(e) conditionMessage(e)),
        mc.cores = workers)
      bad = vapply(out, is.character, logical(1L))
      if (any(bad)) stop(sprintf("%s: %s", id, paste(unique(unlist(out[bad])), collapse = "; ")))
      done[as.character(batch)] = out
      saveRDS(list(done = done), paste0(file, ".partial"))
      file.rename(paste0(file, ".partial"), file)
      message(sprintf("%s %s: %d of %d replications.", format(Sys.time(), "%H:%M:%S"), id, length(done),
        length(replications)))
    }
    # Identity of the full-sample analysis with the original cell.
    if (!is.null(reference_cache)) {
      ref = readRDS(file.path(reference_cache, paste0(id, ".rds")))$done
      mine = rbindlist(lapply(done, `[[`, "claims"))
      theirs = rbindlist(lapply(ref[names(done)], `[[`, "claims"), fill = TRUE)[, .(replication, claim,
        escalated_ref = escalated, folds_ref = folds_holding, c_content_ref = c_content)]
      m = merge(mine, theirs, by = c("replication", "claim"))
      stopifnot(nrow(m) == nrow(mine), all(m$escalated == m$escalated_ref), all(m$folds_holding == m$folds_ref),
        isTRUE(all.equal(m$c_content, m$c_content_ref)))
      message(id, ": full-sample analyses identical to the original cell (", nrow(m), " claim rows).")
    }
  }
}

if (mode == "aggregate") {
  files = list.files(cache_dir, pattern = "^(P|Lead)_.*[.]rds$", full.names = TRUE)
  done = unlist(lapply(files, function(f) readRDS(f)$done), recursive = FALSE)
  claims = rbindlist(lapply(done, `[[`, "claims"))
  claims = unique(claims, by = c("cell", "replication", "claim"))
  comparisons = unique(rbindlist(lapply(done, `[[`, "comparisons")), by = c("cell", "replication", "claim", "first",
    "second", "factor"))
  seconds = rbindlist(lapply(done, function(d) data.table(cell = d$claims$cell[[1L]], seconds = d$seconds)))
  truth_of = function(cell, claim) fifelse(grepl("^Lead", cell), fifelse(claim %in% c("O12", "T1"), "true", "false"),
    "boundary")
  out = claims[, .(analyses = .N, truth = truth_of(cell[[1L]], claim[[1L]]), dependent = mean(dependent),
    escalated = mean(escalated), met_default = sum(met_default), met_cz = sum(met_cz),
    contradicted_default = sum(content_default == "contradicted"), contradicted_cz = sum(content_cz == "contradicted")),
    by = .(cell, claim, kind)]
  for (x in c("met_default", "met_cz", "contradicted_default", "contradicted_cz")) {
    w = wilson(out[[x]], out$analyses)
    set(out, j = paste0(x, "_rate"), value = out[[x]] / out$analyses)
    set(out, j = paste0(x, "_lower"), value = w$lower)
    set(out, j = paste0(x, "_upper"), value = w$upper)
  }
  out[, `:=`(class_default = fifelse(truth == "true", "power", class_of(met_default, analyses)),
    class_cz = fifelse(truth == "true", "power", class_of(met_cz, analyses)))]
  out = merge(out, seconds[, .(seconds_per_analysis = mean(seconds)), by = cell], by = "cell")
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  fwrite(out, file.path(out_dir, "comparator_claims.csv"))
  comparisons[, binding := (first == "X1" & second == "X2")]
  qs = function(v) list(median = median(v), q10 = quantile(v, 0.10, names = FALSE), q25 = quantile(v, 0.25,
    names = FALSE), q75 = quantile(v, 0.75, names = FALSE), q90 = quantile(v, 0.90, names = FALSE))
  factors = rbind(
    comparisons[binding == TRUE, c(list(comparisons = "binding (X1 - 2 X2)", values = .N), qs(implied_factor)),
      by = .(cell, claim)],
    comparisons[, c(list(comparisons = "all of the claim", values = .N), qs(implied_factor)), by = .(cell, claim)])
  fwrite(factors, file.path(out_dir, "comparator_factors.csv"))
  print(out[, .(cell, claim, truth, analyses, default = sprintf("%d %.3f [%.3f, %.3f]", met_default, met_default_rate,
    met_default_lower, met_default_upper), comparator = sprintf("%d %.3f [%.3f, %.3f]", met_cz, met_cz_rate,
    met_cz_lower, met_cz_upper), class_default, class_cz, seconds = round(seconds_per_analysis))])
  print(factors)
}
