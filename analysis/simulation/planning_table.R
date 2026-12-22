# Planning table: power of relies-mainly and order claims under the reported rules, by sample size and
# by true margin, with the layers of the defaults added one at a time, from the stored results of
# criteria_simulation_round6.R and workflow_simulation_round6.R (no new replications).
#
# Layers (workflow simulation, XGBoost; rule names of workflow_operating_characteristics.csv): the doubled interval
# rule alone (`interval_doubled`, the content property), the content with the minimum importance
# (`content_and_minimum`), and all defaults (`csdg`: content, minimum importance, and stability in 9 of 10 folds);
# stability alone (`stability`), the corrected interval without doubling (`interval_undoubled`), point estimates
# (`point`), and select-then-test (`select_then_test`) as references. The cost of the minimum importance is the
# difference between `interval_doubled` and `content_and_minimum`, that of stability the difference between
# `content_and_minimum` and `csdg`. Criteria simulation (ordinary least squares; criteria of criteria_rates.csv): the
# two-sided interval undoubled (`interval_two_sided`) and doubled (`interval_two_sided_doubled`), the doubled interval
# with the claim holding in 90% of the fits (`interval_two_sided_doubled_and_share`), and every fit (`every_fold`).
# Every share has a Wilson 95% interval (for a zero count, the upper limit is the Wilson upper bound).
#
# Sources:
#   workflow       true stated claims of S1, S2, and S3 by n (workflow_operating_characteristics.csv), with the most
#                  frequent named pair, its share of the true claims, its true margin, and the range of the true
#                  margins over the pairs with at least 5% of the true claims (workflow_claim_pairs.csv);
#   criteria       claims at fixed true margins (criteria_rates.csv);
#   boundary_fixed fixed claims of the near-boundary scenarios B1.0, B0.9, and B0.8 (true margins 1, .9, and .8;
#                  workflow_boundary_claims.csv; both samples of every replication as analyses);
#   workflow_pairs (planning_power_by_pair.csv, only with --cache-dir) true stated claims by named pair
#                  and true margin, for pairs with at least 30 claims, in the 10-fold cells of every scenario.
#
# Usage (from the repository root):
#   Rscript analysis/simulation/planning_table.R --cache-dir=<cache of workflow_simulation_round6.R>
#   Rscript analysis/simulation/planning_table.R          # without the rows by named pair
# Options: --root, --output-dir (default analysis/simulation/results/planning), --dependence-r2 (threshold of the tie
# rule passed to workflow_simulation_round6.R; default 0.16, 0.5 for the earlier results).

suppressPackageStartupMessages(library(data.table))

args = commandArgs(trailingOnly = TRUE)
arg_value = function(name, default = NULL) {
  hit = grep(paste0("^--", name, "="), args, value = TRUE)
  if (length(hit)) sub(paste0("^--", name, "="), "", hit[[1L]]) else default
}
root = normalizePath(arg_value("root", "."), mustWork = TRUE)
output_dir = arg_value("output-dir", file.path(root, "analysis/simulation/results/planning"))
cache_dir = arg_value("cache-dir")
results = file.path(root, "analysis/simulation/results")

wilson = function(k, m) {
  z = qnorm(0.975)
  est = ifelse(m > 0, k / m, NA_real_)
  center = (est + z^2 / (2 * m)) / (1 + z^2 / m)
  half = z * sqrt(est * (1 - est) / m + z^2 / (4 * m^2)) / (1 + z^2 / m)
  list(estimate = est, lower = pmax(0, center - half), upper = pmin(1, center + half))
}
layer_labels = c(
  point = "Point estimates", interval_undoubled = "Corrected interval, not doubled",
  interval_doubled = "Interval rule (content)", content_and_minimum = "Content and minimum importance",
  csdg = "All defaults (content, minimum importance, stability)", stability = "Stability alone",
  select_then_test = "Select-then-test",
  interval_two_sided = "Corrected interval, not doubled", interval_two_sided_doubled = "Interval rule",
  interval_two_sided_doubled_and_share = "Interval rule and 90% of fits", every_fold = "Every fit",
  content = "Interval rule (content)", all_defaults = "All defaults (content, minimum importance, stability)")

# ---- Workflow simulation: true stated claims by n ----

oc = fread(file.path(results, "workflow_round6/workflow_operating_characteristics.csv"))
workflow_rules = c("point", "interval_undoubled", "interval_doubled", "content_and_minimum", "stability", "csdg",
  "select_then_test")
by_n = oc[scenario %in% c("S1", "S2", "S3") & n > 0 & claim %in% c("R", "O") & quantity == "among_true" &
  rule %in% workflow_rules & design %in% c("K10", "K5", "R10xK10_rcv_k") & denominator > 0,
  .(source = "workflow", learner = "XGBoost", scenario, n, design, claim, layer = rule, stage, numerator,
    denominator)]
# True margin of the stated true claims: that of the most frequent named pair (`pair`, with its share of the true
# claims in `pair_share`), and the range over the pairs with at least 5% of the true claims.
pairs = fread(file.path(results, "workflow_round6/workflow_claim_pairs.csv"))
# A relies-mainly claim names a set of predictors, so its two orders are one pair.
pair_label = function(claim, first, second) {
  fifelse(claim == "R", paste(pmin(first, second), "and", pmax(first, second)), paste(first, "over", second))
}
margins = pairs[truth == "true" & claim %in% c("R", "O"), .(N = sum(N), true_margin = mean(true_margin)),
  by = .(scenario, n, design, claim, pair = pair_label(claim, first, second))]
margins = margins[, share_true := N / sum(N), by = .(scenario, n, design, claim)][order(-N), .(pair = pair[[1L]],
  pair_share = share_true[[1L]], true_margin = true_margin[[1L]],
  true_margin_min = min(true_margin[share_true >= 0.05]), true_margin_max = max(true_margin[share_true >= 0.05])),
  by = .(scenario, n, design, claim)]
by_n = merge(by_n, margins, by = c("scenario", "n", "design", "claim"), all.x = TRUE)

# ---- Criteria simulation: fixed true margins ----

criteria_rates = fread(file.path(results, "criteria_round6/criteria_rates.csv"))
grid = c(0.8, 1, 1.25, 1.5, 2, 2.5, 3)
by_margin = criteria_rates[role == "main" & criterion %in% c("interval_two_sided", "interval_two_sided_doubled",
  "interval_two_sided_doubled_and_share", "every_fold") & round(1000 * margin) %in% round(1000 * grid),
  .(source = "criteria", learner = "ordinary least squares", scenario = "criteria", n, design, claim = fifelse(
    claim == "dominance", "R", "O"), pair = fifelse(claim == "dominance", "A and B", "A over B"), layer = criterion,
    stage = "explore", numerator = as.integer(round(met * replications)), denominator = replications,
    true_margin = margin, true_margin_min = margin, true_margin_max = margin)]

# ---- Near-boundary scenarios: fixed claims at true margins 1, .9, and .8 ----

boundary = fread(file.path(results, "workflow_round6/workflow_boundary_claims.csv"))
boundary_fixed = boundary[scenario %in% c("B1.0", "B0.9", "B0.8") & design == "K10" &
  criterion %in% c("content", "all_defaults"),
  .(source = "boundary_fixed", learner = "XGBoost", scenario, n, design, claim = sub("_fixed$", "", claim),
    pair = fifelse(claim == "R_fixed", "X1 and X2", "X1 over X2"), layer = criterion, stage = "explore",
    numerator = as.integer(round(fifelse(criterion == "all_defaults", met_factor_2_main_rule, met_factor_2) *
      analyses)), denominator = analyses, true_margin, true_margin_min = true_margin, true_margin_max = true_margin)]

# ---- Workflow simulation: true stated claims by named pair (needs the cache) ----

by_pair = NULL
if (!is.null(cache_dir)) {
  rules = new.env()
  rules$commandArgs = function(trailingOnly = FALSE) c("--mode=none", paste0("--root=", root),
    paste0("--cache-dir=", normalizePath(cache_dir, mustWork = TRUE)), grep("^--dependence-r2=", args, value = TRUE))
  sys.source(file.path(root, "analysis/simulation/workflow_simulation_round6.R"), envir = rules)
  with(rules, {
    truth = compute_truth()$truth
    k10 = cells[design == "K10"]
    loaded = rbindlist(lapply(seq_len(nrow(k10)), function(i) {
      done = read_cell(as.list(k10[i]))$done
      rbindlist(lapply(done, `[[`, "claims"), fill = TRUE)
    }), fill = TRUE)
    loaded = loaded[claim %in% c("R", "O")]
    loaded = add_truth(loaded, truth)
    loaded[, kind := fifelse(startsWith(claim, "R"), "R", "O")]
    loaded = add_dependence(loaded)
    loaded = apply_dependence_rule(loaded, "narrow")
    pair_rows = list()
    loaded[, pair := fifelse(claim == "R", paste(pmin(first, second), "and", pmax(first, second)),
      paste(first, "over", second))]
    groups = unique(loaded[truth == "true", .(scenario, n, claim, pair)])
    for (g in seq_len(nrow(groups))) {
      key = groups[g]
      d = loaded[truth == "true" & scenario == key$scenario & n == key$n & claim == key$claim & pair == key$pair]
      if (nrow(d) < 30L) next
      for (rule in c("point", "interval_undoubled", "interval_doubled", "content_and_minimum", "stability", "csdg",
        "select_then_test")) {
        for (stage in c("explore", "both")) {
          fun = procedures[[rule]][[stage]]
          if (is.null(fun)) next
          x = fun(d)
          pair_rows[[length(pair_rows) + 1L]] = data.table(source = "workflow_pairs", learner = "XGBoost",
            scenario = key$scenario, n = key$n, design = "K10", claim = key$claim,
            pair = key$pair, layer = rule, stage = stage, numerator = sum(x), denominator = length(x),
            true_margin = mean(d$true_margin), true_margin_min = min(d$true_margin),
            true_margin_max = max(d$true_margin))
        }
      }
    }
    by_pair <<- rbindlist(pair_rows)
  })
}

# ---- Output ----

planning = rbindlist(list(by_n, by_margin, boundary_fixed, by_pair), use.names = TRUE, fill = TRUE)
planning[, c("estimate", "lower", "upper") := wilson(numerator, denominator)]
planning[, layer_label := unname(layer_labels[layer])]
planning[, claim := fifelse(claim == "R", "relies_mainly", "order")]
setcolorder(planning, c("source", "learner", "scenario", "n", "design", "claim", "pair", "pair_share", "true_margin",
  "true_margin_min", "true_margin_max", "layer", "layer_label", "stage", "numerator", "denominator", "estimate",
  "lower", "upper"))
source_order = c("workflow", "workflow_pairs", "criteria", "boundary_fixed")
planning[, source_rank := match(source, source_order)]
setorderv(planning, c("source_rank", "claim", "scenario", "pair", "design", "n", "true_margin", "layer", "stage"))
planning[, source_rank := NULL]
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
fwrite(planning[source != "workflow_pairs"], file.path(output_dir, "planning_power.csv"))
if (!is.null(cache_dir)) fwrite(planning[source == "workflow_pairs"], file.path(output_dir, "planning_power_by_pair.csv"))
message(sprintf("Wrote %d rows to %s.", nrow(planning), output_dir))
