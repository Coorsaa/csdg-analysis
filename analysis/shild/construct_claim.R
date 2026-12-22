# SHILD: a claim that names a construct, decided through measurement and data (G0b) on psychometric evidence.
#
# The claim is the construct-level reading of Statement (a) of the article: "XGBoost relies mainly on self-rated health
# and neuroticism," with neuroticism measured by the six neuroticism items among the 27 predictors (D2, D4, D6, D8, D10,
# D16), permuted jointly. The claim and all criteria below were fixed before this script was first run; the results of
# Statement (a) were known, so the claim is exploratory.
#
#   --part=psychometrics  the personality battery D1-D17 (wording, keying, response distribution in the analytic
#                         sample of 16,971 respondents); one-factor models of the neuroticism items (WLSMV on polychoric
#                         correlations; items scored so that higher values mean more of the trait); categorical omega
#                         (Green & Yang, 2009) with a bootstrap interval; measurement invariance with the identification
#                         of Wu & Estabrook (2016) (configural, thresholds, metric = thresholds and loadings, scalar =
#                         also intercepts) across sex, age groups (16-34, 35-49, 50-64), the two modes of data
#                         collection, and the outcome classes (full sample and 100 balanced subsamples, Yoon & Lai,
#                         2018); intercept shifts of each item across the outcome classes; the three conscientiousness
#                         items as context.
#   --part=pfi            held-out PFI of XGBoost with the fits, folds, and permutation seeds of
#                         analysis/shild/package_check.R (mlr3autoiml; 20 permutations per unit and fold), with
#                         the six neuroticism items permuted jointly (and, as context, the five without D2 and the three
#                         conscientiousness items); content, minimum importance, and stability of the claim under the
#                         corrected resampled t interval with doubled standard errors; the Monte Carlo precision rule;
#                         the dependence screen.
#   --part=comparisons    the 40 margins of the content (G2) under the interval rule, recomputed from the stored
#                         fold-level PFI of --part=pfi (pfi_fold.csv, pfi_fold_precise.csv), without refitting
#                         (seconds); minimum importance and stability do not depend on the factor and are kept.
#   --part=record         the claim record, composed from the aggregate tables of the two other parts.
#   --part=all            psychometrics, pfi, and record in this order (default).
#   --part=latent         the claim with a latent-variable predictor (Table S8: a ranking of constructs also holds with
#                         latent-variable predictors), not part of --part=all. In each training fold of --part=pfi, the
#                         keying model of the record (one factor, residual covariance D4 ~~ D10; ordinal, WLSMV) is
#                         fitted to the training rows only, and the six items are replaced by one EAP factor score
#                         (posterior mean under that model, with the D4-D10 covariance in the likelihood) for training
#                         and test rows; XGBoost with the fixed settings is refitted on the score and the 21 other
#                         items. The score is a preprocessing step of the learner, so the joint permutation of the six
#                         items is a permutation of the score, with the folds, fit seed, and permutation seeds of
#                         --part=pfi. The properties of G2 and G5 as above (the pairwise R^2 of the score is its tie-rule
#                         R^2 with the other item, the largest over the 10 fold scores); held-out log loss of the score
#                         model against the item model (corrected interval, standard error doubled); local fit of the
#                         keying model (residual polychoric correlations); a MIMIC check of the direct effects of the
#                         outcome on D2 and D16 with the leading predictors of XGBoost as covariates of the factor.
#                         Results in analysis/shild/results/round6_construct_latent/ (aggregates only).
#
# Criteria (fixed in advance). Measurement and data (G0b): (a) wording, response format, scoring, and recoding of every
# named variable documented; (b) outcome coding and population documented, no population beyond the analytic sample
# named; (c) validity: (c1) the items are identified as the neuroticism items of an established inventory and the scope
# names the subset, (c2) a one-factor model fits (scaled CFI >= .95, SRMR <= .08, RMSEA <= .08 with its 90% upper limit
# <= .08; if it fails, the model with a residual covariance between the reverse-keyed items D4 and D10 is assessed with
# the same criteria and then used below), (c3) the outcome relates to the items only through their common factor:
# scalar invariance across the outcome classes, decided on the medians of 100 balanced subsamples; (d) categorical omega
# >= .70 (95% bootstrap interval, 500 resamples); (e) metric invariance across sex and across age groups. An invariance
# step is supported if the change in scaled CFI is >= -.010 and the change in scaled RMSEA <= .015 relative to the
# preceding model (Chen, 2007; Cheung & Rensvold, 2002), contradicted if both are violated, and open otherwise.
# Procedure (G2): each of self-rated health (A2) and the neuroticism group has, on average over the 10 folds, at least
# twice the PFI of each of the 20 other items: corrected resampled t interval of each margin (named minus twice the
# other) with doubled standard error (two-sided 95%, df 9) above the smallest relevant difference (1% of the
# improvement), the mean beyond Monte Carlo error; each mean PFI at least the minimum importance (1% of the improvement)
# beyond Monte Carlo error; a Monte Carlo standard error above one tenth of the doubled sampling standard error leaves
# the property open until 500 permutations per fold have been run (the script then runs them for the units whose Monte
# Carlo variance dominates the failing estimate and evaluates the properties again). Stability (G5): with the two
# leading units selected anew among A2, the group, and the 20 other items, A2 and the group lead with the factor 2 in at
# least 9 of 10 folds; a fold fails only beyond Monte Carlo error and by at least the smallest relevant difference.
# Interval rule: by default (graded factor), the standard error of a margin is tripled instead of doubled if the item
# compared and A2 or a member of the group predict each other with a pairwise R^2 of at least .16 (the R^2 of the tie
# rule of mlr3autoiml, stored with the factor in each comparison); --interval-factor=uniform doubles it for every
# margin, as the criteria were first fixed. The Monte Carlo rule keeps one tenth of the doubled standard error.
#
# Only aggregates are written, to analysis/shild/results/round6_construct/ (no respondent-level values, fitted models,
# or row identifiers).
# Usage (from the repository root, with mlr3autoiml 0.4.0, lavaan, and semTools):
#   Rscript analysis/shild/construct_claim.R --part=all --workers=2
#   Rscript analysis/shild/construct_claim.R --part=comparisons && Rscript analysis/shild/construct_claim.R --part=record
#   Rscript analysis/shild/construct_claim.R --part=latent
# Runtime: about 15 minutes with the two parts run side by side on one worker each under heavy machine load
# (psychometrics about 14 minutes, of which the 500 bootstrap fits take 7; PFI about 14 minutes, including the 500
# permutations of the Monte Carlo precision rule; record a few seconds). Results were produced with lavaan 0.7-3 and
# semTools 0.5-10.

suppressPackageStartupMessages({
  library(data.table)
  library(mlr3)
  library(mlr3learners)
  library(mlr3pipelines)
  library(mlr3autoiml)
  library(lavaan)
  library(semTools)
})
lgr::get_logger("mlr3")$set_threshold("warn")
stopifnot(packageVersion("mlr3autoiml") == "0.4.0")

args = commandArgs(trailingOnly = TRUE)
arg_value = function(name, default = NULL) {
  hit = grep(paste0("^--", name, "="), args, value = TRUE)
  if (length(hit)) sub(paste0("^--", name, "="), "", hit[[1L]]) else default
}
part = arg_value("part", "all")
stopifnot(part %in% c("all", "psychometrics", "pfi", "comparisons", "record", "latent"))
workers = as.integer(arg_value("workers", "2"))
stopifnot(workers >= 1L, workers <= 2L)
n_bootstrap = as.integer(arg_value("bootstrap", "500"))
n_subsamples = as.integer(arg_value("subsamples", "100"))
root = normalizePath(arg_value("root", "."), mustWork = TRUE)
construct_dir = file.path(root, "analysis/shild/results/round6_construct")
output_dir = arg_value("output", if (identical(part, "latent")) {
  file.path(root, "analysis/shild/results/round6_construct_latent")
} else construct_dir)
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
fwrite_out = function(table, name) fwrite(table, file.path(output_dir, name))
read_out = function(name) fread(file.path(output_dir, name))

source(file.path(root, "analysis/shared/study_helpers.R"), local = FALSE)
source(file.path(root, "analysis/shild/prepare_data.R"), local = FALSE)
source(file.path(root, "analysis/shared/interval_rule.R"), local = FALSE)
interval_rule = .interval_rule(args)
settings = .analysis_settings("SHILD")
stopifnot(!settings$quick, settings$folds == 10L, settings$xgb_rounds == 200L)
seed = settings$seed

# ---- The personality battery and the claim ----

# D1-D17 are, in content, order, and keying, the conscientiousness (odd codes) and neuroticism (even codes) items of the
# Big Five Inventory (BFI items 3, 4, 8, 9, 13, 14, 18, 19, 23, 24, 28, 29, 33, 34, 38, 39, 43), administered with a
# five-point frequency format (1 = always to 5 = never). Items are scored so that higher values mean more of the trait:
# 6 - code for items keyed toward the trait, the code itself for reverse-keyed items.
battery = data.table(
  item = paste0("D", 1:17),
  trait = rep(c("conscientiousness", "neuroticism"), length.out = 17L),
  bfi_item = c(3L, 4L, 8L, 9L, 13L, 14L, 18L, 19L, 23L, 24L, 28L, 29L, 33L, 34L, 38L, 39L, 43L),
  reverse_keyed = c(FALSE, FALSE, TRUE, TRUE, FALSE, FALSE, TRUE, FALSE, TRUE, TRUE, FALSE, FALSE, FALSE, TRUE, FALSE,
    FALSE, TRUE)
)
neuroticism = c("D2", "D4", "D6", "D8", "D10", "D16")
neuroticism_battery = battery[trait == "neuroticism", item]
conscientiousness = c("D11", "D15", "D17")
categories = c("always", "often", "sometimes", "rarely", "never")

raw = fread(file.path(root, "data/SHILD/archive/Danish_SHILD_draft_data.csv"), na.strings = c("", "NA", "NaN"))
preparation = .prepare_shild_raw(raw)
dt = preparation$data
items = preparation$predictors
for (column in items[vapply(dt[, ..items], is.character, logical(1L))]) set(dt, j = column, value = factor(dt[[column]]))
stopifnot(nrow(dt) == 16971L, length(items) == 27L, all(neuroticism %in% items), all(conscientiousness %in% items),
  !any(setdiff(battery$item, c(neuroticism, conscientiousness)) %in% items))
source_rows = raw[dt$respondent_id]
others = setdiff(items, c("A2", neuroticism))
stopifnot(length(others) == 20L)
units = c("A2", "neuroticism", others)
# Pairwise R^2 (tie rule of mlr3autoiml) of two items, or the largest of an item with a member of the group, which
# sets the factor of the interval of their comparison.
pair_r2 = .pair_r2_from_data(dt[, ..items], groups = list(neuroticism = neuroticism))

# ---- Rules of the claim (used by --part=pfi and --part=comparisons; `ratio`, `delta`, and `K` are set there) ----

# Corrected resampled t interval with the standard error multiplied by `se_factor`; `se_doubled`, the reference of the
# Monte Carlo rule, is the doubled standard error whatever the factor.
corrected = function(values, se_factor = 2, level = 0.95) {
  se = sqrt((1 / length(values) + ratio) * stats::var(values))
  q = stats::qt(1 - (1 - level) / 2, length(values) - 1L)
  m = mean(values)
  list(estimate = m, se = se, se_doubled = 2 * se, lower = m - q * se_factor * se,
    upper = m + q * se_factor * se, lower_undoubled = m - q * se, upper_undoubled = m + q * se)
}
margin_status = function(estimate, lower, upper, mc_threshold) {
  if (lower > -delta && upper < delta) return("open (negligible difference)")
  beyond = abs(estimate) > mc_threshold
  if (estimate > 0 && beyond && lower >= delta) return("supported")
  if (estimate < 0 && beyond && upper <= -delta) return("contradicted")
  "open"
}
# The properties of the claim from fold-level PFI values. Units may differ in their number of permutations (after the
# Monte Carlo precision rule); the Monte Carlo threshold uses t(.975, R - 1) with the smaller R of the two units.
evaluate = function(values) {
  wide = dcast(values, fold ~ unit, value.var = "pfi")
  mcv = dcast(values, fold ~ unit, value.var = "mc_var")
  reps = values[, .(R = min(n_permutations)), by = unit][, stats::setNames(R, unit)]
  comparisons = rbindlist(lapply(c("A2", "neuroticism"), function(named) {
    rbindlist(lapply(others, function(other) {
      margin = wide[[named]] - 2 * wide[[other]]
      r2 = pair_r2(named, other)
      factor = .interval_factor(r2, interval_rule)
      ci = corrected(margin, se_factor = factor)
      named_term = sum(mcv[[named]])
      other_term = 4 * sum(mcv[[other]])
      mc_se = sqrt(named_term + other_term) / K
      q_mc = stats::qt(0.975, min(reps[[named]], reps[[other]]) - 1L)
      data.table(named = named, other = other, estimate = ci$estimate, se = ci$se, se_doubled = ci$se_doubled,
        lower = ci$lower, upper = ci$upper, lower_undoubled = ci$lower_undoubled,
        upper_undoubled = ci$upper_undoubled,
        mc_se = mc_se, mc_threshold = q_mc * mc_se, precision_ratio = mc_se / (0.1 * ci$se_doubled),
        mc_share_named = named_term / (named_term + other_term), n_permutations_named = reps[[named]],
        n_permutations_other = reps[[other]], pair_r2 = r2, se_factor = factor)
    }))
  }))
  comparisons[, status := mapply(margin_status, estimate, lower, upper, mc_threshold)]
  setcolorder(comparisons, c(setdiff(names(comparisons), c("pair_r2", "se_factor")), "pair_r2", "se_factor"))
  minimum = rbindlist(lapply(c("A2", "neuroticism"), function(named) {
    ci = corrected(wide[[named]])
    mc_se = sqrt(sum(mcv[[named]])) / K
    threshold = stats::qt(0.975, reps[[named]] - 1L) * mc_se
    status = if (abs(ci$estimate - delta) <= threshold) "open" else if (ci$estimate >= delta) "supported" else
      if (ci$upper < delta) "contradicted" else "open"
    data.table(named = named, mean_pfi = ci$estimate, minimum_importance = delta, mc_se = mc_se,
      mc_threshold = threshold, se_doubled = ci$se_doubled, lower = ci$lower, upper = ci$upper,
      precision_ratio = mc_se / (0.1 * ci$se_doubled), n_permutations = reps[[named]], status = status)
  }))
  stability = rbindlist(lapply(seq_len(K), function(k) {
    row = wide[fold == k]
    m = mcv[fold == k]
    values_k = unlist(row[, ..units])
    top = names(sort(values_k, decreasing = TRUE))[1:2]
    largest_other = others[[which.max(unlist(row[, ..others]))]]
    margins = c(A2 = row$A2 - 2 * row[[largest_other]], neuroticism = row$neuroticism - 2 * row[[largest_other]])
    mc_se = c(A2 = sqrt(m$A2 + 4 * m[[largest_other]]), neuroticism = sqrt(m$neuroticism + 4 * m[[largest_other]]))
    q_mc = stats::qt(0.975, min(reps[c("A2", "neuroticism", largest_other)]) - 1L)
    holds = setequal(top, c("A2", "neuroticism")) && all(margins >= 0)
    fails = !holds && any(margins < 0 & abs(margins) > q_mc * mc_se & abs(margins) >= delta)
    data.table(fold = k, first = top[[1L]], second = top[[2L]], largest_other = largest_other, pfi_A2 = row$A2,
      pfi_neuroticism = row$neuroticism, pfi_largest_other = row[[largest_other]],
      ratio_A2 = row$A2 / row[[largest_other]], ratio_neuroticism = row$neuroticism / row[[largest_other]],
      margin_A2 = margins[["A2"]], margin_neuroticism = margins[["neuroticism"]],
      class = if (holds) "holds" else if (fails) "fails" else "undecided")
  }))
  n_holds = sum(stability$class == "holds")
  n_undecided = sum(stability$class == "undecided")
  need = as.integer(ceiling(0.9 * K - 1e-8))
  stability_status = if (n_holds >= need) "supported" else if (n_holds + n_undecided < need) "contradicted" else
    "open"
  list(comparisons = comparisons, minimum = minimum, stability = stability, stability_status = stability_status,
    n_holds = n_holds)
}
write_claim = function(result, suffix) {
  fwrite_out(result$comparisons, paste0("claim_comparisons", suffix, ".csv"))
  fwrite_out(result$minimum, paste0("claim_minimum_importance", suffix, ".csv"))
  fwrite_out(result$stability, paste0("claim_stability", suffix, ".csv"))
}
# The neuroticism group minus self-rated health (context), under the interval rule.
group_versus_A2 = function(wide) corrected(wide$neuroticism - wide$A2,
  se_factor = .interval_factor(pair_r2("neuroticism", "A2"), interval_rule))

# ---- Part: psychometrics of the battery items in the analytic sample ----

if (part %in% c("all", "psychometrics")) {
  started = Sys.time()
  score = function(code, reverse) {
    code = as.integer(code)
    code[!code %in% 1:5] = NA_integer_
    if (reverse) code else 6L - code
  }
  scored = as.data.table(lapply(stats::setNames(battery$item, battery$item), function(v) {
    score(source_rows[[v]], battery[item == v, reverse_keyed])
  }))
  # The scored items of the predictors equal the recoded predictors (same missing values; levels always ... never).
  for (v in intersect(battery$item, items)) {
    reverse = battery[item == v, reverse_keyed]
    code = as.integer(dt[[v]])
    stopifnot(identical(is.na(code), is.na(scored[[v]])), all(scored[[v]] == (if (reverse) code else 6L - code),
      na.rm = TRUE))
  }
  dictionary = fread(file.path(root, "data/SHILD/archive/Danish_SHILD_dictionnary.csv"))
  battery_table = merge(battery, dictionary[, .(item = variable, label)], by = "item", sort = FALSE)
  battery_table[, predictor := item %in% items]
  shares = rbindlist(lapply(battery$item, function(v) {
    code = as.integer(source_rows[[v]])
    valid = code[code %in% 1:5]
    counts = tabulate(valid, nbins = 5L)
    as.data.table(c(list(item = v, n_valid = length(valid), n_missing = length(code) - length(valid)),
      stats::setNames(as.list(counts / length(valid)), paste0("share_", categories))))
  }))
  battery_table = merge(battery_table, shares, by = "item", sort = FALSE)
  battery_table = battery_table[order(as.integer(sub("D", "", item)))]
  fwrite_out(battery_table, "battery_items.csv")

  ordered_items = function(data, vars) {
    as.data.frame(lapply(stats::setNames(vars, vars), function(v) ordered(data[[v]], levels = 1:5)))
  }
  age_group = cut(dt$age, breaks = c(15, 34, 49, 64), labels = c("16-34", "35-49", "50-64"))
  groups_all = data.table(sex = as.character(dt$gender), age_group = as.character(age_group),
    mode = paste("code", source_rows$method), outcome = as.character(dt$life_satisfaction))
  stopifnot(!anyNA(groups_all), all(source_rows$method %in% 1:2))
  complete_data = function(vars) {
    keep = stats::complete.cases(scored[, ..vars])
    cbind(ordered_items(scored[keep], vars), as.data.frame(groups_all[keep]))
  }
  measures = c("chisq.scaled", "df.scaled", "pvalue.scaled", "cfi.scaled", "tli.scaled", "rmsea.scaled",
    "rmsea.ci.lower.scaled", "rmsea.ci.upper.scaled", "srmr", "cfi.robust", "rmsea.robust")
  fit_row = function(fit, model, grouping = "none", step = "single group") {
    fm = as.list(stats::setNames(as.numeric(lavaan::fitMeasures(fit, measures)), measures))
    data.table(model = model, grouping = grouping, step = step, n = sum(lavaan::lavInspect(fit, "nobs")),
      n_groups = lavaan::lavInspect(fit, "ngroups"), converged = lavaan::lavInspect(fit, "converged"),
      chisq_scaled = fm$chisq.scaled, df = fm$df.scaled, pvalue_scaled = fm$pvalue.scaled, cfi = fm$cfi.scaled,
      tli = fm$tli.scaled, rmsea = fm$rmsea.scaled, rmsea_lower = fm$rmsea.ci.lower.scaled,
      rmsea_upper = fm$rmsea.ci.upper.scaled, srmr = fm$srmr, cfi_robust = fm$cfi.robust,
      rmsea_robust = fm$rmsea.robust)
  }
  fit_cfa = function(model, data, vars, ...) {
    lavaan::cfa(model, data = data, ordered = vars, estimator = "WLSMV", std.lv = TRUE, ...)
  }
  structure_status = function(row) {
    if (row$cfi >= 0.95 && row$srmr <= 0.08 && row$rmsea <= 0.08 && row$rmsea_upper <= 0.08) return("supported")
    if (row$cfi < 0.95 || row$srmr > 0.08 || row$rmsea_lower > 0.08) return("contradicted")
    "open"
  }
  categorical_omega = function(fit) as.numeric(semTools::compRelSEM(fit, ord.scale = TRUE, simplify = TRUE))
  latent_omega = function(fit) as.numeric(semTools::compRelSEM(fit, ord.scale = FALSE, simplify = TRUE))
  alpha_of = function(data, vars) {
    x = sapply(data[vars], as.integer)
    k = length(vars)
    k / (k - 1) * (1 - sum(apply(x, 2L, stats::var)) / stats::var(rowSums(x)))
  }
  loadings_of = function(fit, model) {
    est = as.data.table(lavaan::standardizedSolution(fit))[op == "=~"]
    est[, .(model = model, factor = lhs, item = rhs, std_loading = est.std, se = se)]
  }

  # One-factor models.
  syntax = list(
    neuroticism_6 = paste("neuroticism =~", paste(neuroticism, collapse = " + ")),
    neuroticism_6_keying = paste0("neuroticism =~ ", paste(neuroticism, collapse = " + "), "\nD4 ~~ D10"),
    neuroticism_8 = paste("neuroticism =~", paste(neuroticism_battery, collapse = " + ")),
    conscientiousness_3 = paste("conscientiousness =~", paste(conscientiousness, collapse = " + "))
  )
  model_items = list(neuroticism_6 = neuroticism, neuroticism_6_keying = neuroticism,
    neuroticism_8 = neuroticism_battery, conscientiousness_3 = conscientiousness)
  data6 = complete_data(neuroticism)
  single = lapply(names(syntax), function(m) {
    vars = model_items[[m]]
    fit_cfa(syntax[[m]], if (identical(vars, neuroticism)) data6 else complete_data(vars), vars)
  })
  names(single) = names(syntax)
  model_rows = rbindlist(lapply(names(single), function(m) fit_row(single[[m]], m)))
  model_rows[, structure_status := vapply(seq_len(.N), function(i) structure_status(.SD[i]), character(1L))]
  model_rows[model == "conscientiousness_3", structure_status := "not testable (df = 0)"]
  # Internal structure (c2): the one-factor model, or, if it fails, the model with the keying covariance.
  decisive = if (model_rows[model == "neuroticism_6", structure_status] == "supported") "neuroticism_6" else
    "neuroticism_6_keying"
  decisive_syntax = syntax[[decisive]]
  loadings = rbindlist(lapply(names(single), function(m) loadings_of(single[[m]], m)))
  residual_covariance = as.data.table(lavaan::standardizedSolution(single$neuroticism_6_keying))[
    op == "~~" & lhs == "D4" & rhs == "D10", .(model = "neuroticism_6_keying", parameter = "D4 ~~ D10",
      std_estimate = est.std, se = se)]
  polychoric = as.data.table(unclass(lavaan::lavCor(data6[neuroticism], ordered = neuroticism)), keep.rownames = "item")

  # Reliability: categorical omega of the decisive model with a percentile bootstrap interval; context coefficients.
  # The resamples need only point estimates (no standard errors or test statistics), which leaves omega unchanged.
  point_only = fit_cfa(decisive_syntax, data6, neuroticism, se = "none", test = "none")
  stopifnot(abs(categorical_omega(point_only) - categorical_omega(single[[decisive]])) < 1e-8)
  boot_omega = parallel::mclapply(seq_len(n_bootstrap), function(b) {
    set.seed(seed + 7000000L + b)
    rows = sample.int(nrow(data6), replace = TRUE)
    value = tryCatch({
      fit = suppressWarnings(fit_cfa(decisive_syntax, data6[rows, ], neuroticism, se = "none", test = "none"))
      if (lavaan::lavInspect(fit, "converged")) categorical_omega(fit) else NA_real_
    }, error = function(e) NA_real_)
    value
  }, mc.cores = workers, mc.preschedule = TRUE)
  boot_omega = unlist(boot_omega)
  stopifnot(length(boot_omega) == n_bootstrap)
  omega_ci = stats::quantile(boot_omega, c(0.025, 0.975), na.rm = TRUE, names = FALSE)
  reliability = rbindlist(list(
    data.table(model = decisive, items = paste(neuroticism, collapse = " "),
      coefficient = "categorical omega (Green & Yang, 2009; observed sum score)",
      estimate = categorical_omega(single[[decisive]]), lower = omega_ci[[1L]], upper = omega_ci[[2L]],
      n_bootstrap = sum(is.finite(boot_omega)), decisive = TRUE),
    rbindlist(lapply(c("neuroticism_6", "neuroticism_6_keying", "neuroticism_8", "conscientiousness_3"), function(m) {
      vars = model_items[[m]]
      data = if (identical(vars, neuroticism)) data6 else complete_data(vars)
      data.table(model = m, items = paste(vars, collapse = " "),
        coefficient = c("categorical omega (Green & Yang, 2009; observed sum score)",
          "omega of the latent responses (ord.scale = FALSE)", "coefficient alpha (Pearson, item scores 1-5)"),
        estimate = c(categorical_omega(single[[m]]), latent_omega(single[[m]]), alpha_of(data, vars)),
        lower = NA_real_, upper = NA_real_, n_bootstrap = NA_integer_, decisive = FALSE)
    }))
  ))
  fwrite_out(model_rows, "psychometric_models.csv")
  fwrite_out(loadings, "psychometric_loadings.csv")
  fwrite_out(residual_covariance, "psychometric_keying_covariance.csv")
  fwrite_out(polychoric, "polychoric_neuroticism.csv")
  fwrite_out(reliability, "reliability.csv")
  print(model_rows)
  print(reliability)
  message("Single-group models and reliability finished after ", format(round(difftime(Sys.time(), started,
    units = "mins"), 1)))

  # Measurement invariance (Wu & Estabrook, 2016, identification; theta parameterization).
  steps = list(configural = "", thresholds = "thresholds", metric = c("thresholds", "loadings"),
    scalar = c("thresholds", "loadings", "intercepts"), strict = c("thresholds", "loadings", "intercepts", "residuals"))
  fit_step = function(data, group, labels, equal, partial = "") {
    suppressWarnings(semTools::measEq.syntax(configural.model = decisive_syntax, data = data, ordered = neuroticism,
      parameterization = "theta", ID.fac = "std.lv", ID.cat = "Wu.Estabrook.2016", group = group, group.label = labels,
      group.equal = equal, group.partial = partial, return.fit = TRUE, estimator = "WLSMV"))
  }
  step_status = function(delta_cfi, delta_rmsea) {
    ifelse(delta_cfi >= -0.010 & delta_rmsea <= 0.015, "supported",
      ifelse(delta_cfi < -0.010 & delta_rmsea > 0.015, "contradicted", "open"))
  }
  invariance_rows = function(data, group, labels, step_names) {
    fits = lapply(steps[step_names], function(eq) fit_step(data, group, labels, eq))
    rows = rbindlist(lapply(step_names, function(s) fit_row(fits[[s]], decisive, group, s)))
    rows[, `:=`(delta_cfi = cfi - shift(cfi), delta_rmsea = rmsea - shift(rmsea), versus = shift(step))]
    rows[, step_status := fifelse(is.na(delta_cfi), NA_character_, step_status(delta_cfi, delta_rmsea))]
    list(rows = rows, fits = fits)
  }
  group_sizes = rbindlist(lapply(c("sex", "age_group", "mode", "outcome"), function(g) {
    data6_dt = as.data.table(data6)
    data6_dt[, .(n = .N), by = c(g)][, .(grouping = g, group = get(g), n)]
  }))
  labels = list(sex = c("Man", "Woman"), age_group = c("16-34", "35-49", "50-64"), mode = c("code 1", "code 2"),
    outcome = c("content", "discontent"))
  full_steps = c("configural", "thresholds", "metric", "scalar")
  invariance = list(
    sex = invariance_rows(data6, "sex", labels$sex, full_steps),
    age_group = invariance_rows(data6, "age_group", labels$age_group, full_steps),
    mode = invariance_rows(data6, "mode", labels$mode, full_steps),
    outcome = invariance_rows(data6, "outcome", labels$outcome, c(full_steps, "strict"))
  )
  invariance_full = rbindlist(lapply(invariance, `[[`, "rows"))
  invariance_full[, sample := "full analytic sample (complete item data)"]
  print(invariance_full[, .(grouping, step, n, cfi, rmsea, srmr, delta_cfi, delta_rmsea, step_status)])

  # Intercept shifts across the outcome classes: partial scalar models with one item's intercept free in the
  # dissatisfied group. The shift beyond the factor (DIF) and the shift implied by the factor mean are expressed in
  # standard deviations of the item's latent response among the satisfied (theta parameterization: residual variance 1
  # and factor variance 1 in the first group).
  scalar_outcome = invariance$outcome$fits$scalar
  dif = rbindlist(lapply(neuroticism, function(v) {
    fit = fit_step(data6, "outcome", labels$outcome, steps$scalar, partial = paste0(v, " ~ 1"))
    pe = as.data.table(lavaan::parameterEstimates(fit))
    lambda = pe[op == "=~" & rhs == v & group == 1L, est]
    theta1 = pe[op == "~~" & lhs == v & rhs == v & group == 1L, est]
    kappa = pe[op == "~1" & lhs == "neuroticism" & group == 2L, est]
    nu = pe[op == "~1" & lhs == v & group == 2L, est]
    nu_se = pe[op == "~1" & lhs == v & group == 2L, se]
    sd1 = sqrt(lambda^2 + theta1)
    row = fit_row(fit, decisive, "outcome", paste("scalar, intercept of", v, "free"))
    data.table(item = v, std_loading_satisfied = lambda / sd1, factor_mean_dissatisfied = kappa,
      shift_factor_sd = lambda * kappa / sd1, shift_dif_sd = nu / sd1, shift_dif_se_sd = nu_se / sd1,
      cfi = row$cfi, rmsea = row$rmsea,
      delta_cfi_vs_scalar = row$cfi - as.numeric(lavaan::fitMeasures(scalar_outcome, "cfi.scaled")),
      delta_rmsea_vs_scalar = row$rmsea - as.numeric(lavaan::fitMeasures(scalar_outcome, "rmsea.scaled")))
  }))
  scalar_pe = as.data.table(lavaan::parameterEstimates(scalar_outcome))
  dif[, factor_mean_dissatisfied_scalar := scalar_pe[op == "~1" & lhs == "neuroticism" & group == 2L, est]]
  fwrite_out(dif, "outcome_intercept_shifts.csv")
  print(dif)

  # Balanced subsamples (Yoon & Lai, 2018): all dissatisfied respondents with complete item data and as many satisfied
  # respondents drawn at random; a draw in which a response category of an item is empty in one class is redrawn.
  dissatisfied = which(data6$outcome == "discontent")
  satisfied = which(data6$outcome == "content")
  subsample_rows = parallel::mclapply(seq_len(n_subsamples), function(r) {
    attempt = 0L
    repeat {
      attempt = attempt + 1L
      set.seed(seed + 6000000L + 1000L * r + attempt)
      rows = c(dissatisfied, sample(satisfied, length(dissatisfied)))
      d = data6[rows, ]
      complete_categories = all(vapply(neuroticism, function(v) all(table(d$outcome, d[[v]]) > 0), logical(1L)))
      if (complete_categories || attempt >= 100L) break
    }
    out = tryCatch(invariance_rows(d, "outcome", labels$outcome, full_steps)$rows, error = function(e) NULL)
    if (is.null(out)) return(data.table(subsample = r, attempts = attempt, failed = TRUE))
    cbind(subsample = r, attempts = attempt, failed = FALSE, out)
  }, mc.cores = workers, mc.preschedule = TRUE)
  subsample_rows = rbindlist(subsample_rows, fill = TRUE)
  fwrite_out(subsample_rows, "outcome_subsamples.csv")
  ok = subsample_rows[failed == FALSE & converged == TRUE]
  subsample_summary = ok[!is.na(delta_cfi), .(n_subsamples = uniqueN(subsample), n_per_subsample = n[[1L]],
    median_cfi = stats::median(cfi), median_rmsea = stats::median(rmsea),
    delta_cfi = stats::median(delta_cfi), delta_cfi_q05 = stats::quantile(delta_cfi, 0.05, names = FALSE),
    delta_cfi_q95 = stats::quantile(delta_cfi, 0.95, names = FALSE), delta_rmsea = stats::median(delta_rmsea),
    delta_rmsea_q05 = stats::quantile(delta_rmsea, 0.05, names = FALSE),
    delta_rmsea_q95 = stats::quantile(delta_rmsea, 0.95, names = FALSE),
    share_steps_meeting_criteria = mean(delta_cfi >= -0.010 & delta_rmsea <= 0.015),
    share_steps_violating_both = mean(delta_cfi < -0.010 & delta_rmsea > 0.015)), by = .(step, versus)]
  subsample_summary[, step_status := step_status(delta_cfi, delta_rmsea)]
  subsample_summary[, `:=`(grouping = "outcome", sample = "balanced subsamples (medians)",
    n_failed = sum(subsample_rows$failed), max_attempts = max(subsample_rows$attempts))]
  fwrite_out(rbindlist(list(invariance_full, subsample_summary), fill = TRUE), "invariance.csv")
  fwrite_out(group_sizes, "invariance_group_sizes.csv")
  print(subsample_summary)
  message("Psychometrics finished in ", format(round(difftime(Sys.time(), started, units = "mins"), 1)))
}

# ---- Part: grouped PFI of XGBoost and the properties of the claim ----

if (part %in% c("all", "pfi")) {
  started = Sys.time()
  task = TaskClassif$new("shild_life_satisfaction", backend = dt[, c(items, "life_satisfaction"), with = FALSE],
    target = "life_satisfaction", positive = "discontent")
  stopifnot(task$nrow == 16971L, setequal(task$feature_names, items))
  split = .stratified_resampling(task, dt$life_satisfaction, settings$folds, seed)
  stored_path = file.path(root, "paper_artifacts/current/shild/private/tables/shild_fold_assignment.csv")
  if (file.exists(stored_path)) {
    stored_folds = fread(stored_path)
    stopifnot(identical(as.integer(stored_folds$row_id), as.integer(task$row_ids)),
      identical(as.integer(stored_folds$fold), as.integer(split$assignment$fold)))
  }
  xgboost_learner = .make_pipeline_learner(lrn("classif.xgboost", predict_type = "prob",
    nrounds = settings$xgb_rounds, max_depth = 3L, eta = 0.05, nthread = 1L, subsample = 1, colsample_bytree = 1),
    "shild_xgboost")
  fits = csdg_fit(task, list(xgboost = xgboost_learner), resampling = split$resampling,
    labels = c(xgboost = "XGBoost"), seed = seed)
  unit_groups = list(neuroticism = neuroticism, neuroticism_without_D2 = setdiff(neuroticism, "D2"),
    conscientiousness = conscientiousness)
  repetitions = 20L
  imp = csdg_importance(fits, repetitions = repetitions, groups = unit_groups, seed = seed)
  improvement = imp$improvement[learner == "xgboost"]
  delta = 0.01 * improvement$improvement
  K = fits$K
  ratio = mean(fits$n_test) / mean(fits$n_train)

  # The single-item PFI values are those of package_check.R: same fits, folds, and permutation seeds (groups are
  # appended after the 27 items, so the seeds of the items are unchanged).
  item_means = imp$fold_pfi[learner == "xgboost" & type == "marginal" & feature_group %in% items,
    .(mean_importance = mean(importance)), by = feature_group]
  stored_means = fread(file.path(root, "analysis/shild/results/package_check/importance_xgboost.csv"))
  reproduction = merge(item_means, stored_means[, .(feature_group, stored = mean_importance)], by = "feature_group")
  stopifnot(nrow(reproduction) == 27L, max(abs(reproduction$mean_importance - reproduction$stored)) < 1e-12)

  pfi_raw = as.data.table(imp$pfi$xgboost$raw)
  pfi_values = function(raw, unit_names) {
    raw[feature_group %in% unit_names, .(pfi = mean(importance), mc_var = stats::var(importance) / .N,
      n_permutations = .N, n_assessment = max(n_assessment)), by = .(fold, unit = feature_group)][order(fold, unit)]
  }
  write_result = function(result, values, suffix) {
    fwrite_out(values[, .(fold, unit, pfi, mc_se = sqrt(mc_var), n_permutations, n_assessment)],
      paste0("pfi_fold", suffix, ".csv"))
    write_claim(result, suffix)
  }
  # The six neuroticism items enter as context only (share of the group's PFI that depressiveness carries alone).
  values20 = pfi_values(pfi_raw, c(units, names(unit_groups), neuroticism))
  result20 = evaluate(values20)
  write_result(result20, values20, "")
  print(result20$comparisons[order(-precision_ratio)][1:6])
  print(result20$minimum)

  # Monte Carlo precision rule: if the Monte Carlo SE of a decisive estimate exceeds one tenth of its doubled sampling
  # SE, the units whose Monte Carlo variance dominates that estimate are permuted 500 times per fold on the same fold
  # models (seeds outside the seed ranges of package_check.R and of csdg_importance() above), and the properties are
  # evaluated again; this is repeated while the rule fails for an estimate with a unit still at 20 permutations.
  values = copy(values20)
  result = result20
  rerun_units = character()
  for (round in 1:3) {
    failing_c = result$comparisons[precision_ratio > 1]
    failing_m = result$minimum[precision_ratio > 1]
    dominant = unique(c(failing_c[mc_share_named >= 0.5, named], failing_c[mc_share_named < 0.5, other],
      failing_m$named))
    dominant = setdiff(dominant, rerun_units)
    if (!length(dominant)) break
    message("Monte Carlo precision rule: 500 permutations per fold for ", paste(dominant, collapse = ", "))
    groups500 = lapply(stats::setNames(dominant, dominant), function(u) if (u == "neuroticism") neuroticism else u)
    raw500 = as.data.table(csdg_fold_pfi(fits$resamples$xgboost, feature_groups = groups500, loss = fits$loss,
      repetitions = 500L, batch_size = 20L, seed = seed + 8000000L + 2000000L * (round - 1L))$raw)
    values = rbindlist(list(values[!unit %in% dominant], pfi_values(raw500, dominant)))[order(fold, unit)]
    rerun_units = c(rerun_units, dominant)
    result = evaluate(values)
  }
  imprecise = length(rerun_units) > 0L
  if (imprecise) write_result(result, values[unit %in% units], "_precise")

  # Context: the group without depressiveness, the conscientiousness items, the share of the group's PFI that
  # depressiveness carries alone, and the comparison of the group with self-rated health.
  wide20 = dcast(values20, fold ~ unit, value.var = "pfi")
  summarize_units = function(v) {
    v[, {
      ci = corrected(pfi)
      list(mean_pfi = ci$estimate, sd_folds = stats::sd(pfi), se = ci$se, lower = ci$lower, upper = ci$upper,
        lower_undoubled = ci$lower_undoubled, upper_undoubled = ci$upper_undoubled,
        mc_se = sqrt(sum(mc_var)) / K, min_fold = min(pfi), max_fold = max(pfi), positive_folds = sum(pfi > 0),
        relative_to_improvement = ci$estimate / improvement$improvement, n_permutations = min(n_permutations))
    }, by = unit][order(-mean_pfi)]
  }
  unit_summary = summarize_units(values20)
  if (imprecise) fwrite_out(summarize_units(values[unit %in% units]), "pfi_summary_precise.csv")
  share = wide20$D2 / wide20$neuroticism
  group_vs_A2 = group_versus_A2(wide20)
  group_precise = values[unit == "neuroticism", mean(pfi)]
  context = data.table(
    quantity = c("mean PFI of D2 / mean PFI of the neuroticism group",
      "mean PFI of D2 / mean PFI of the neuroticism group (decisive permutations)",
      "fold minimum of PFI(D2) / PFI(group)", "fold maximum of PFI(D2) / PFI(group)",
      "neuroticism group minus A2: mean", "neuroticism group minus A2: lower",
      "neuroticism group minus A2: upper", "neuroticism group minus A2: folds with group larger",
      "improvement over the model without predictors", "held-out log loss, XGBoost",
      "held-out log loss, model without predictors", "smallest relevant difference and minimum importance"),
    value = c(mean(wide20$D2) / mean(wide20$neuroticism), mean(wide20$D2) / group_precise, min(share), max(share),
      group_vs_A2$estimate, group_vs_A2$lower, group_vs_A2$upper, sum(wide20$neuroticism > wide20$A2),
      improvement$improvement,
      improvement$loss, improvement$loss_baseline, delta))

  # Dependence screen of mlr3autoiml: R^2 of a predictor's indicator columns on the indicator columns of the
  # other predictors (complete cases), for A2 on the other 26 items and for each group member on the 21 items outside
  # the
  # group.
  indicator_columns = getFromNamespace(".csdg_indicator_columns", "mlr3autoiml")
  r2_on_others = getFromNamespace(".csdg_r2_on_others", "mlr3autoiml")
  task_data = task$data(cols = items)
  columns = lapply(stats::setNames(items, items), function(feature) indicator_columns(task_data[[feature]]))
  dependence = rbindlist(lapply(c("A2", neuroticism), function(j) {
    all_others = r2_on_others(columns, j)
    outside = r2_on_others(columns, j, exclude = if (j == "A2") character() else neuroticism)
    data.table(predictor = j, group = if (j == "A2") "" else "neuroticism", r2_other_26 = all_others$r2,
      r2_outside_group = outside$r2, partner_outside = outside$partner, partner_outside_r2 = outside$partner_r2,
      n_complete = all_others$n)
  }))

  fwrite_out(unit_summary, "pfi_summary.csv")
  fwrite_out(context, "pfi_context.csv")
  fwrite_out(dependence, "dependence.csv")
  fwrite_out(data.table(stability_status = result$stability_status, folds_holding = result$n_holds,
    precision_rule_triggered = imprecise, units_with_500_permutations = paste(rerun_units, collapse = " "),
    max_precision_ratio_20 = max(c(result20$comparisons$precision_ratio, result20$minimum$precision_ratio)),
    max_precision_ratio = max(c(result$comparisons$precision_ratio, result$minimum$precision_ratio))),
    "claim_pfi_status.csv")
  print(unit_summary[1:6])
  print(result$comparisons[order(lower)][1:6])
  print(result$minimum)
  print(result$stability)
  print(context)
  print(dependence)
  message("PFI finished in ", format(round(difftime(Sys.time(), started, units = "mins"), 1)))
}

# ---- Part: the properties of the claim from the stored fold-level PFI (no refitting) ----

if (identical(part, "comparisons")) {
  task = TaskClassif$new("shild_life_satisfaction", backend = dt[, c(items, "life_satisfaction"), with = FALSE],
    target = "life_satisfaction", positive = "discontent")
  split = .stratified_resampling(task, dt$life_satisfaction, settings$folds, seed)
  n_test = tabulate(split$assignment$fold, settings$folds)
  ratio = mean(n_test) / mean(task$nrow - n_test)
  K = settings$folds
  context = read_out("pfi_context.csv")
  delta = context[quantity == "smallest relevant difference and minimum importance", value]
  read_values = function(name) read_out(name)[, .(fold, unit, pfi, mc_var = mc_se^2, n_permutations, n_assessment)]
  # Margins whose factor changes are recomputed; the others keep their stored rows (computed from the full-precision
  # fold values; the stored fold values carry 15 significant digits).
  update_comparisons = function(values, name) {
    recomputed = evaluate(values)$comparisons
    stored = read_out(name)
    stopifnot(identical(stored$named, recomputed$named), identical(stored$other, recomputed$other))
    stored_factor = if ("se_factor" %in% names(stored)) stored$se_factor else rep(2, nrow(stored))
    stored[, `:=`(pair_r2 = recomputed$pair_r2, se_factor = recomputed$se_factor)]
    stored = stored[, names(recomputed), with = FALSE]
    changed = recomputed$se_factor != stored_factor
    fwrite_out(rbindlist(lapply(seq_len(nrow(stored)), function(i) if (changed[[i]]) recomputed[i] else stored[i])),
      name)
  }
  values20 = read_values("pfi_fold.csv")
  stopifnot(setequal(unique(values20$fold), seq_len(K)), all(units %in% values20$unit))
  update_comparisons(values20, "claim_comparisons.csv")
  pfi_status = read_out("claim_pfi_status.csv")
  if (pfi_status$precision_rule_triggered) {
    update_comparisons(read_values("pfi_fold_precise.csv"), "claim_comparisons_precise.csv")
  }
  # The neuroticism group minus self-rated health (context), under the interval rule.
  group_vs_A2 = group_versus_A2(dcast(values20, fold ~ unit, value.var = "pfi"))
  context[quantity == "neuroticism group minus A2: lower", value := group_vs_A2$lower]
  context[quantity == "neuroticism group minus A2: upper", value := group_vs_A2$upper]
  fwrite_out(context, "pfi_context.csv")
}

# ---- Part: the claim record ----

if (part %in% c("all", "record")) {
  num = function(x, digits = 3L) formatC(x, digits = digits, format = "f")
  models = read_out("psychometric_models.csv")
  reliability = read_out("reliability.csv")
  invariance = read_out("invariance.csv")
  shifts = read_out("outcome_intercept_shifts.csv")
  loadings = read_out("psychometric_loadings.csv")
  comparisons = read_out("claim_comparisons.csv")
  minimum = read_out("claim_minimum_importance.csv")
  stability = read_out("claim_stability.csv")
  pfi_status = read_out("claim_pfi_status.csv")
  pfi_summary = read_out("pfi_summary.csv")
  context = read_out("pfi_context.csv")
  dependence = read_out("dependence.csv")
  if (pfi_status$precision_rule_triggered) {
    comparisons = read_out("claim_comparisons_precise.csv")
    minimum = read_out("claim_minimum_importance_precise.csv")
    stability = read_out("claim_stability_precise.csv")
  }
  combine = function(statuses) {
    if (any(statuses == "contradicted")) "contradicted" else if (all(statuses == "supported")) "supported" else "open"
  }
  ctx = function(q) context[quantity == q, value]

  # G0b.
  m6 = models[model == "neuroticism_6"]
  m6k = models[model == "neuroticism_6_keying"]
  decisive = if (m6$structure_status == "supported") "neuroticism_6" else "neuroticism_6_keying"
  status_c2 = models[model == decisive, structure_status]
  omega = reliability[decisive == TRUE]
  status_d = if (omega$lower >= 0.70) "supported" else if (omega$upper < 0.70) "contradicted" else "open"
  full = invariance[sample == "full analytic sample (complete item data)"]
  metric_steps = function(g) full[grouping == g & step %in% c("thresholds", "metric")]
  status_e = combine(c(metric_steps("sex")$step_status, metric_steps("age_group")$step_status))
  outcome_sub = invariance[sample == "balanced subsamples (medians)" & step %in% c("thresholds", "metric", "scalar")]
  status_c3 = combine(outcome_sub$step_status)
  status_c = combine(c("supported", status_c2, status_c3))
  status_g0b = combine(c("supported", "supported", status_c, status_d, status_e))
  step_text = function(rows) paste(sprintf("%s %s and %s", rows$step, num(rows$delta_cfi, 4L),
    num(rows$delta_rmsea, 4L)), collapse = "; ")
  fit_text = function(row) sprintf("CFI %s, SRMR %s, RMSEA %s [%s, %s]", num(row$cfi), num(row$srmr), num(row$rmsea),
    num(row$rmsea_lower), num(row$rmsea_upper))
  l6 = loadings[model == decisive]
  dif_max = shifts[which.max(abs(shift_dif_sd))]

  # G2 and G5.
  status_content = combine(comparisons$status)
  weakest_by = comparisons[, .SD[which.min(lower)], by = named]
  status_minimum = combine(minimum$status)
  status_stability = pfi_status$stability_status
  status_screen = if (max(dependence$r2_outside_group[dependence$predictor != "A2"], dependence$r2_other_26[
    dependence$predictor == "A2"]) < 0.50) "supported" else "open"
  statuses = c(G0a = "supported", G0b = status_g0b, G2_content = status_content, G2_minimum = status_minimum,
    G2_procedure = status_screen, G5 = status_stability)
  assessment = if (any(statuses == "contradicted")) "not met (exploratory)" else if (any(statuses == "open"))
    "unresolved (exploratory)" else "met (exploratory)"

  precise_units = character()
  if (pfi_status$precision_rule_triggered) {
    precise_units = strsplit(pfi_status$units_with_500_permutations, " ")[[1L]]
  }
  permutations_text = if (length(precise_units)) {
    sprintf("20 permutations per unit and fold, 500 for %s (Monte Carlo precision rule)",
      paste(sub("^neuroticism$", "the neuroticism items", precise_units), collapse = " and "))
  } else "20 permutations per unit and fold"
  conscientiousness_omega = reliability[model == "conscientiousness_3" & startsWith(coefficient, "categorical"),
    estimate]
  context_text = sprintf(paste("Depressiveness alone has %s of the joint PFI of the six items (20 permutations); the",
    "five other neuroticism items, permuted jointly, %s; the neuroticism items minus self-rated health %s [%s, %s];",
    "the three conscientiousness items among the predictors: PFI %s, categorical omega %s, one-factor model with",
    "df = 0."), num(ctx("mean PFI of D2 / mean PFI of the neuroticism group"), 2L),
    num(pfi_summary[unit == "neuroticism_without_D2", mean_pfi], 4L), num(ctx("neuroticism group minus A2: mean"), 4L),
    num(ctx("neuroticism group minus A2: lower"), 4L), num(ctx("neuroticism group minus A2: upper"), 4L),
    num(pfi_summary[unit == "conscientiousness", mean_pfi], 4L), num(conscientiousness_omega, 2L))
  record = data.table(
    field = c("claim", "scope", "origin", "G0a", "G0b (a)", "G0b (b)", "G0b (c1)", "G0b (c2)", "G0b (c3)", "G0b (d)",
      "G0b (e)", "G0b", "G1", "G2 content", "G2 minimum importance", "G2 procedure", "G5", "context", "assessment"),
    criterion = c(
      "XGBoost relies mainly on self-rated health and neuroticism.",
      paste("Quantity: held-out PFI (increase in log loss), learner average over 10 folds; neuroticism = the six",
        "neuroticism items among the predictors (D2, D4, D6, D8, D10, D16) permuted jointly. Model: XGBoost with the",
        "fixed settings of Statement (a). Procedure: the 10 stratified folds and permutation seeds of Statement (a),",
        sprintf("%s. Data: %s respondents of the analytic sample.", permutations_text, "16,971"),
        "Meaning: model description at the level of a construct. Use: scientific description."),
      paste0("Written after the results of Statement (a) were known (exploratory); criteria fixed before the grouped",
        " PFI and the psychometric models were computed."),
      "The six scope elements are stated.",
      "Wording, response format, scoring, and recoding of A2 and the six items are documented.",
      "Outcome coding and population documented; no population beyond the analytic sample is named; no weights.",
      "The items are identified as the neuroticism items of an established inventory; the scope names the subset.",
      paste0("One-factor model, WLSMV: CFI >= .95, SRMR <= .08, RMSEA <= .08 (90% upper limit <= .08); if it fails, ",
        "the model with a residual covariance between the reverse-keyed items."),
      paste0("Scalar invariance across the outcome classes (balanced subsamples, medians): each step with change in ",
        "CFI >= -.010 and change in RMSEA <= .015."),
      "Categorical omega >= .70 (95% bootstrap interval).",
      paste0("Metric invariance (thresholds and loadings) across sex and across age groups 16-34, 35-49, 50-64: each",
        " step with change in CFI >= -.010 and change in RMSEA <= .015."),
      "All of (a) to (e).",
      "Context.",
      if (identical(interval_rule$mode, "uniform")) {
        paste0("Each of A2 and the group >= 2 x the PFI of every other item: lower limit of each of 40 doubled ",
          "corrected intervals >= the smallest relevant difference.")
      } else {
        paste0("Each of A2 and the group >= 2 x the PFI of every other item: lower limit of each of 40 corrected ",
          "intervals (standard error doubled, tripled for an item with pairwise R^2 >= .16 with A2 or a group ",
          "member) >= the smallest relevant difference.")
      },
      "Each mean PFI >= the minimum importance (1% of the improvement), beyond Monte Carlo error.",
      paste0("Grouped PFI as the scope names it; dependence screen R^2 < .50 for A2 on the other 26 items and for ",
        "each member on the 21 items outside the group."),
      "A2 and the group are the two leading units with the factor 2 in >= 9 of 10 folds, selected anew.",
      "Not decisive.",
      "Not met if a property is contradicted; unresolved if one is open; met otherwise."),
    observation = c(
      "", "", "", "Stated.",
      "Table S14 and the recoding tables; items scored so that higher values mean more neuroticism.",
      "Satisfied versus dissatisfied, neutral and nonsubstantive answers excluded (16,971 of 18,957); unweighted.",
      paste0("D1-D17 match the conscientiousness and neuroticism items of the Big Five Inventory in content, order, ",
        "and keying; frequency format; six of the eight neuroticism items are predictors."),
      sprintf("One-factor model: %s; with D4 ~~ D10: %s; standardized loadings %s to %s.", fit_text(m6), fit_text(m6k),
        num(min(l6$std_loading), 2L), num(max(l6$std_loading), 2L)),
      sprintf(paste("Median changes over %d subsamples: %s; largest intercept shift beyond the factor: %s, %s SD",
        "(factor-implied shift %s SD)."),
        outcome_sub$n_subsamples[[1L]], step_text(outcome_sub), dif_max$item, num(dif_max$shift_dif_sd, 2L),
        num(dif_max$shift_factor_sd, 2L)),
      sprintf("%s [%s, %s] (%s).", num(omega$estimate), num(omega$lower), num(omega$upper), decisive),
      sprintf("Sex: %s. Age groups: %s.", step_text(metric_steps("sex")), step_text(metric_steps("age_group"))),
      "", sprintf("Held-out log loss %s versus %s without predictors.", num(ctx("held-out log loss, XGBoost")),
        num(ctx("held-out log loss, model without predictors"))),
      sprintf(paste("A2 %s, neuroticism %s, largest other item %s; weakest margins: A2 %s [%s, %s] (versus %s),",
        "neuroticism %s [%s, %s] (versus %s); smallest relevant difference %s; largest Monte Carlo ratio %s."),
        num(minimum[named == "A2", mean_pfi], 4L), num(minimum[named == "neuroticism", mean_pfi], 4L),
        num(max(pfi_summary[unit %in% c(others)]$mean_pfi), 4L),
        num(weakest_by[named == "A2", estimate], 4L), num(weakest_by[named == "A2", lower], 4L),
        num(weakest_by[named == "A2", upper], 4L), weakest_by[named == "A2", other],
        num(weakest_by[named == "neuroticism", estimate], 4L), num(weakest_by[named == "neuroticism", lower], 4L),
        num(weakest_by[named == "neuroticism", upper], 4L), weakest_by[named == "neuroticism", other],
        num(ctx("smallest relevant difference and minimum importance"), 4L), num(pfi_status$max_precision_ratio, 2L)),
      sprintf("A2 %s and neuroticism %s versus %s.", num(minimum[named == "A2", mean_pfi], 4L),
        num(minimum[named == "neuroticism", mean_pfi], 4L), num(minimum$minimum_importance[[1L]], 4L)),
      sprintf("Largest R^2: A2 %s on the other 26; members %s on the 21 outside the group.",
        num(dependence[predictor == "A2", r2_other_26], 2L),
        num(max(dependence[predictor != "A2"]$r2_outside_group), 2L)),
      sprintf("%d of 10 folds; smallest ratios to the largest other item %s (A2) and %s (neuroticism).",
        pfi_status$folds_holding, num(min(stability$ratio_A2), 1L), num(min(stability$ratio_neuroticism), 1L)),
      context_text, assessment),
    status = c("", "", "", "supported", "supported", "supported", "supported", status_c2, status_c3, status_d, status_e,
      status_g0b, "context", status_content, status_minimum, status_screen, status_stability, "context", assessment)
  )
  fwrite_out(record, "claim_record.csv")
  print(record[, .(field, status)])
  writeLines(capture.output({
    cat("Claim: XGBoost relies mainly on self-rated health and neuroticism (six items, permuted jointly).\n\n")
    print(record[, .(field, status, observation)])
  }), file.path(output_dir, "construct_claim.txt"))
}

# ---- Part: the claim with a latent-variable predictor for neuroticism ----

if (identical(part, "latent")) {
  started = Sys.time()
  read_construct = function(name) fread(file.path(construct_dir, name))

  # Scored codes (higher = more neuroticism) of the six items from the predictor columns (levels always ... never).
  latent_codes = function(data) {
    out = vapply(neuroticism, function(v) {
      code = match(tolower(as.character(data[[v]])), categories)
      if (battery[item == v, reverse_keyed]) code else 6L - code
    }, integer(nrow(data)))
    matrix(out, nrow = nrow(data), dimnames = list(NULL, neuroticism))
  }
  keying_syntax = paste0("neuroticism =~ ", paste(neuroticism, collapse = " + "), "\nD4 ~~ D10")
  one_factor_syntax = paste("neuroticism =~", paste(neuroticism, collapse = " + "))
  ordered_frame = function(codes) {
    as.data.frame(lapply(stats::setNames(neuroticism, neuroticism), function(v) ordered(codes[, v], levels = 1:5)))
  }
  # Residual polychoric correlations (observed minus model-implied) of a fitted model: the 15 pairs.
  residual_correlations = function(fit) {
    r = lavaan::lavResiduals(fit, type = "cor", summary = FALSE)$cov
    low = lower.tri(r)
    data.table(item_a = colnames(r)[col(r)[low]], item_b = rownames(r)[row(r)[low]], residual = r[low])
  }
  # The keying model (WLSMV, delta parameterization, factor variance 1) on the complete rows of `codes`: the
  # parameters for scoring, fit indices, and residual correlations.
  fit_keying = function(codes, syntax = keying_syntax, keep_fit = FALSE) {
    keep = stats::complete.cases(codes)
    fit = lavaan::cfa(syntax, data = ordered_frame(codes[keep, , drop = FALSE]), ordered = neuroticism,
      estimator = "WLSMV", std.lv = TRUE)
    stopifnot(lavaan::lavInspect(fit, "converged"))
    est = lavaan::lavInspect(fit, "est")
    lambda = stats::setNames(as.numeric(est$lambda[neuroticism, 1L]), neuroticism)
    theta = est$theta[neuroticism, neuroticism]
    tau = lapply(stats::setNames(neuroticism, neuroticism), function(v) as.numeric(est$tau[paste0(v, "|t", 1:4), 1L]))
    stopifnot(max(abs(lambda^2 + diag(theta) - 1)) < 1e-6)
    measures = c("cfi.scaled", "rmsea.scaled", "rmsea.ci.upper.scaled", "srmr")
    out = list(lambda = lambda, theta = theta, tau = tau, n = sum(keep),
      fit_measures = stats::setNames(as.numeric(lavaan::fitMeasures(fit, measures)), measures),
      residuals = residual_correlations(fit))
    if (keep_fit) out$fit = fit
    out
  }
  # EAP factor scores under the fitted keying model: the posterior mean of the factor (standard normal prior) given the
  # observed items, with the residual covariance of D4 and D10 in the likelihood (bivariate normal probabilities of the
  # pair); a missing item drops out of the likelihood. Grid integration over [-6, 6] in steps of 0.05.
  eap_scores = function(codes, params, nodes = seq(-6, 6, by = 0.05)) {
    weights = stats::dnorm(nodes)
    weights = weights / sum(weights)
    loglik = matrix(0, nrow(codes), length(nodes))
    add = function(rows, p) if (any(rows)) loglik[rows, ] <<- loglik[rows, ] + log(p)
    pair = c("D4", "D10")
    for (v in neuroticism) {
      tau = c(-Inf, params$tau[[v]], Inf)
      s = sqrt(params$theta[v, v])
      p = vapply(nodes, function(e) diff(stats::pnorm((tau - params$lambda[[v]] * e) / s)), numeric(5L))
      rows = !is.na(codes[, v])
      if (v %in% pair) rows = rows & is.na(codes[, setdiff(pair, v)])
      add(rows, p[codes[rows, v], , drop = FALSE])
    }
    rows = !is.na(codes[, "D4"]) & !is.na(codes[, "D10"])
    if (any(rows)) {
      clamp = function(x) pmin(pmax(x, -12), 12)
      s4 = sqrt(params$theta["D4", "D4"])
      s10 = sqrt(params$theta["D10", "D10"])
      rho = params$theta["D4", "D10"] / (s4 * s10)
      t4 = c(-Inf, params$tau$D4, Inf)
      t10 = c(-Inf, params$tau$D10, Inf)
      corner = expand.grid(i = 1:6, k = 1:6)
      # P(D4 = a, D10 = b | factor) for the 25 category pairs (row a + 5 (b - 1)) at each node.
      prob = vapply(nodes, function(e) {
        u = clamp((t4 - params$lambda[["D4"]] * e) / s4)
        w = clamp((t10 - params$lambda[["D10"]] * e) / s10)
        F = matrix(pbivnorm::pbivnorm(u[corner$i], w[corner$k], rho), 6L, 6L)
        as.numeric(pmax(F[-1L, -1L] - F[-6L, -1L] - F[-1L, -6L] + F[-6L, -6L], 1e-300))
      }, numeric(25L))
      add(rows, prob[codes[rows, "D4"] + 5L * (codes[rows, "D10"] - 1L), , drop = FALSE])
    }
    like = exp(loglik - apply(loglik, 1L, max))
    as.numeric((like %*% (weights * nodes)) / (like %*% weights))
  }
  # The factor score as the first step of the learner: trained on the training rows of a fold, it replaces the six items
  # by their EAP score (and keeps the items in `keep` beside it); prediction scores new rows with the parameters of the
  # training fold.
  PipeOpFactorScore = R6::R6Class("PipeOpFactorScore", inherit = mlr3pipelines::PipeOpTaskPreproc,
    public = list(
      keep = character(),
      initialize = function(id = "neuroticism_score", keep = character(), param_vals = list()) {
        self$keep = keep
        super$initialize(id = id, param_vals = param_vals, feature_types = c("factor", "ordered"),
          packages = c("lavaan", "pbivnorm"))
      }
    ),
    private = list(
      .additional_phash_input = function() self$keep,
      .train_dt = function(dt, levels, target) {
        stopifnot(setequal(names(dt), neuroticism))
        codes = latent_codes(dt)
        params = fit_keying(codes)
        self$state = list(params = params)
        cbind(data.table(neuroticism = eap_scores(codes, params)), dt[, self$keep, with = FALSE])
      },
      .predict_dt = function(dt, levels) {
        cbind(data.table(neuroticism = eap_scores(latent_codes(dt), self$state$params)), dt[, self$keep, with = FALSE])
      }
    )
  )
  make_xgboost = function() {
    lrn("classif.xgboost", predict_type = "prob", nrounds = settings$xgb_rounds, max_depth = 3L, eta = 0.05,
      nthread = 1L, subsample = 1, colsample_bytree = 1)
  }
  make_score_learner = function(id, keep = character()) {
    inner = .make_pipeline_learner(make_xgboost(), id)
    step = PipeOpFactorScore$new(id = paste0(id, "_neuroticism_score"), keep = keep,
      param_vals = list(affect_columns = mlr3pipelines::selector_name(neuroticism)))
    learner = as_learner(mlr3pipelines::`%>>%`(step, inner$graph))
    learner$id = id
    learner
  }
  score_id = "shild_xgboost_latent_neuroticism_score"
  latent_learner = make_score_learner("shild_xgboost_latent")

  # The scored codes agree with those of --part=psychometrics.
  all_codes = latent_codes(dt)
  for (v in neuroticism) {
    code = as.integer(source_rows[[v]])
    code[!code %in% 1:5] = NA_integer_
    stopifnot(identical(if (battery[item == v, reverse_keyed]) code else 6L - code, all_codes[, v]))
  }

  # Local fit in the analytic sample (complete item data): residual polychoric correlations of the keying model and of
  # the one-factor model (Xia & Yang, 2019: with WLSMV, CFI and RMSEA indicate closer fit than with ML).
  complete = stats::complete.cases(all_codes)
  full_fits = list(keying = fit_keying(all_codes, keying_syntax, keep_fit = TRUE),
    one_factor = fit_keying(all_codes, one_factor_syntax, keep_fit = TRUE))
  local_residuals = rbindlist(lapply(names(full_fits), function(m) cbind(model = m, full_fits[[m]]$residuals)))
  local_summary = rbindlist(lapply(names(full_fits), function(m) {
    f = full_fits[[m]]
    r = f$residuals
    crmr = tryCatch(as.numeric(lavaan::lavResiduals(f$fit, type = "cor")$summary["crmr", 1L]),
      error = function(e) NA_real_)
    data.table(model = m, n = f$n, n_pairs = nrow(r), n_above_010 = sum(abs(r$residual) > 0.10),
      n_above_005 = sum(abs(r$residual) > 0.05), largest_abs = max(abs(r$residual)),
      largest_pair = r[which.max(abs(residual)), paste(item_a, item_b, sep = "-")],
      largest_signed = r[which.max(abs(residual)), residual], crmr = crmr,
      cfi = f$fit_measures[["cfi.scaled"]], rmsea = f$fit_measures[["rmsea.scaled"]], srmr = f$fit_measures[["srmr"]])
  }))
  # The EAP score against the lavaan default for ordinal items (EBM, empirical Bayes modal) and the sum score.
  eap_full = eap_scores(all_codes[complete, , drop = FALSE], full_fits$keying)
  ebm_full = as.numeric(lavaan::lavPredict(full_fits$keying$fit, method = "EBM")[, 1L])
  local_summary[model == "keying", `:=`(cor_eap_ebm = stats::cor(eap_full, ebm_full),
    cor_eap_sum = stats::cor(eap_full, rowSums(all_codes[complete, , drop = FALSE])))]
  fwrite_out(local_residuals, "local_fit_residuals.csv")
  fwrite_out(local_summary, "local_fit_summary.csv")
  print(local_summary)

  # MIMIC check: the keying model with the outcome and the leading other predictors of XGBoost (item model, PFI
  # ranking of the 20 other items) as covariates of the factor, and direct effects of the outcome on D2 and D16
  # (theta parameterization: residual variance of each latent response 1; residual factor variance 1). Variants: the
  # outcome alone; the outcome and the two leading items with A2 on the factor; the same with direct effects of these
  # covariates on D2 and D16; and the same with the next two items added.
  main_summary = read_construct("pfi_summary.csv")
  ranking = main_summary[unit %in% others][order(-mean_pfi), unit]
  leading = c("A2", ranking[1:2])
  next_two = ranking[3:4]
  dummies = function(v) {
    x = dt[[v]]
    if (!is.factor(x)) return(stats::setNames(data.table(as.numeric(x)), v))
    x = droplevels(x)
    # Levels with fewer than 50 respondents are pooled (into the most frequent level if the pool has fewer than 50).
    counts = table(x)
    rare = names(counts)[counts < 50]
    if (length(rare)) {
      levels(x)[levels(x) %in% rare] = if (sum(counts[rare]) >= 50) "rare levels" else names(which.max(counts))
    }
    # Indicator columns of the levels after the first; a missing value stays missing (row order kept).
    m = vapply(levels(x)[-1L], function(level) as.numeric(x == level), numeric(length(x)))
    m = matrix(m, nrow = length(x))
    stats::setNames(as.data.table(m), paste0(v, "_", seq_len(ncol(m))))
  }
  covariate_columns = lapply(stats::setNames(c(leading, next_two), c(leading, next_two)), dummies)
  stopifnot(all(vapply(covariate_columns, nrow, integer(1L)) == nrow(dt)))
  mimic_data = cbind(as.data.table(ordered_frame(all_codes)),
    data.table(dissatisfied = as.numeric(dt$life_satisfaction == "discontent")), do.call(cbind, unname(covariate_columns)))
  stopifnot(nrow(mimic_data) == nrow(dt))
  flagged = c("D2", "D16")
  mimic_variants = list(
    outcome_only = list(factor = character(), direct = character()),
    leading_on_factor = list(factor = leading, direct = character()),
    leading_on_factor_and_items = list(factor = leading, direct = leading),
    next_two_added = list(factor = c(leading, next_two), direct = c(leading, next_two)))
  mimic = rbindlist(fill = TRUE, lapply(names(mimic_variants), function(m) {
    spec = mimic_variants[[m]]
    factor_x = c("dissatisfied", unlist(lapply(spec$factor, function(v) names(covariate_columns[[v]]))))
    direct_x = c("dissatisfied", unlist(lapply(spec$direct, function(v) names(covariate_columns[[v]]))))
    syntax = paste(c(keying_syntax, paste("neuroticism ~", paste(factor_x, collapse = " + ")),
      paste(flagged, "~", paste(direct_x, collapse = " + "))), collapse = "\n")
    columns = unique(c(neuroticism, factor_x, direct_x))
    d = as.data.frame(mimic_data[, ..columns])
    d = d[stats::complete.cases(d), , drop = FALSE]
    t0 = Sys.time()
    fit = lavaan::sem(syntax, data = d, ordered = neuroticism, estimator = "WLSMV", std.lv = TRUE,
      parameterization = "theta")
    if (!lavaan::lavInspect(fit, "converged")) {
      return(data.table(variant = m, path = paste(c(flagged, "neuroticism"), "~ dissatisfied"),
        covariates_factor = paste(spec$factor, collapse = " "), covariates_direct = paste(spec$direct, collapse = " "),
        n = nrow(d), margin_status = "not converged"))
    }
    pe = as.data.table(lavaan::parameterEstimates(fit))
    std = as.data.table(lavaan::standardizedSolution(fit, type = "std.nox"))
    fm = stats::setNames(as.numeric(lavaan::fitMeasures(fit, c("cfi.scaled", "rmsea.scaled", "srmr"))),
      c("cfi", "rmsea", "srmr"))
    rbindlist(lapply(c(flagged, "neuroticism"), function(v) {
      row = pe[op == "~" & lhs == v & rhs == "dissatisfied"]
      lambda = if (v == "neuroticism") NA_real_ else pe[op == "=~" & rhs == v, est]
      # Effect in SD of the item's latent response given the covariates: sqrt(lambda^2 + 1) (theta parameterization).
      scale = if (v == "neuroticism") 1 else sqrt(lambda^2 + 1)
      lower_sd = row$ci.lower / scale
      upper_sd = row$ci.upper / scale
      data.table(variant = m, path = paste(v, "~ dissatisfied"), covariates_factor = paste(spec$factor, collapse = " "),
        covariates_direct = paste(spec$direct, collapse = " "), n = lavaan::lavInspect(fit, "nobs"),
        estimate = row$est, se = row$se, z = row$z, p = row$pvalue, lower = row$ci.lower, upper = row$ci.upper,
        estimate_sd = row$est / scale, lower_sd = lower_sd, upper_sd = upper_sd,
        std_nox = std[op == "~" & lhs == v & rhs == "dissatisfied", est.std],
        margin_status = if (v == "neuroticism") NA_character_ else if (lower_sd > 0.20 || upper_sd < -0.20)
          "beyond 0.20 SD" else if (lower_sd > -0.20 && upper_sd < 0.20) "within 0.20 SD" else "open",
        cfi = fm[["cfi"]], rmsea = fm[["rmsea"]], srmr = fm[["srmr"]],
        seconds = as.numeric(difftime(Sys.time(), t0, units = "secs")))
    }))
  }))
  fwrite_out(mimic, "mimic_direct_effects.csv")
  print(mimic[, .(variant, path, n, estimate, se, estimate_sd, lower_sd, upper_sd, std_nox, margin_status)])
  message("Local fit and MIMIC finished after ", format(round(difftime(Sys.time(), started, units = "mins"), 1)))

  task = TaskClassif$new("shild_life_satisfaction", backend = dt[, c(items, "life_satisfaction"), with = FALSE],
    target = "life_satisfaction", positive = "discontent")
  split = .stratified_resampling(task, dt$life_satisfaction, settings$folds, seed)
  stored_path = file.path(root, "paper_artifacts/current/shild/private/tables/shild_fold_assignment.csv")
  if (file.exists(stored_path)) {
    stored_folds = fread(stored_path)
    stopifnot(identical(as.integer(stored_folds$row_id), as.integer(task$row_ids)),
      identical(as.integer(stored_folds$fold), as.integer(split$assignment$fold)))
  }
  fold_losses = getFromNamespace(".csdg_all_fold_losses", "mlr3autoiml")
  # The item model of --part=pfi (refitted for its fold losses) and the score model, on the same folds and seed.
  fits_items = csdg_fit(task, list(xgboost = .make_pipeline_learner(make_xgboost(), "shild_xgboost")),
    resampling = split$resampling, labels = c(xgboost = "XGBoost"), seed = seed)
  fits = csdg_fit(task, list(xgboost = latent_learner), resampling = split$resampling,
    labels = c(xgboost = "XGBoost with the neuroticism score"), seed = seed)
  stopifnot(identical(fits$n_test, fits_items$n_test))
  message("Fits finished after ", format(round(difftime(Sys.time(), started, units = "mins"), 1)))

  # Fold losses; the item model reproduces the held-out log loss of --part=pfi.
  fold_of = data.table(iteration = seq_len(fits$K), fold = fits$resamples$xgboost$fold_scores$fold)
  losses = merge(fold_losses(fits)[, .(iteration, loss_score = loss, loss_baseline)],
    fold_losses(fits_items)[, .(iteration, loss_items = loss, loss_baseline_items = loss_baseline)], by = "iteration")
  losses = merge(fold_of, losses, by = "iteration")[order(fold)]
  stopifnot(nrow(losses) == fits$K, max(abs(losses$loss_baseline - losses$loss_baseline_items)) < 1e-12)
  context_main = read_construct("pfi_context.csv")
  stopifnot(abs(mean(losses$loss_items) - context_main[quantity == "held-out log loss, XGBoost", value]) < 1e-10)
  print(losses)
  ratio = mean(fits$n_test) / mean(fits$n_train)
  # Context: the score model with D2, and with D2 and D16, added as items (held-out log loss only): the part of the
  # advantage of the item model that the two items with outcome-related shifts carry beside the score.
  added = list(score_and_D2 = "D2", score_and_D2_D16 = c("D2", "D16"))
  added_losses = rbindlist(lapply(names(added), function(m) {
    f = csdg_fit(task, list(xgboost = make_score_learner(paste0("shild_xgboost_", m), added[[m]])),
      resampling = split$resampling, labels = c(xgboost = "XGBoost"), seed = seed)
    l = merge(fold_of, fold_losses(f)[, .(iteration, loss)], by = "iteration")[order(fold)]
    stopifnot(identical(l$fold, losses$fold))
    versus_items = corrected(l$loss - losses$loss_items)
    versus_score = corrected(l$loss - losses$loss_score)
    data.table(model = m, items_added = paste(added[[m]], collapse = " "), loss = mean(l$loss),
      minus_items = versus_items$estimate, minus_items_lower = versus_items$lower,
      minus_items_upper = versus_items$upper, folds_worse_than_items = sum(l$loss > losses$loss_items),
      minus_score = versus_score$estimate, minus_score_lower = versus_score$lower,
      minus_score_upper = versus_score$upper,
      share_of_gap_closed = mean(losses$loss_score - l$loss) / mean(losses$loss_score - losses$loss_items))
  }))
  fwrite_out(added_losses, "added_items_losses.csv")
  print(added_losses)

  unit_groups = list(neuroticism = neuroticism, neuroticism_without_D2 = setdiff(neuroticism, "D2"),
    conscientiousness = conscientiousness)
  repetitions = 20L
  imp = csdg_importance(fits, repetitions = repetitions, groups = unit_groups, seed = seed)
  improvement = imp$improvement[learner == "xgboost"]
  stopifnot(abs(improvement$improvement - mean(losses$loss_baseline - losses$loss_score)) < 1e-12)
  delta = 0.01 * improvement$improvement
  K = fits$K
  ratio = mean(fits$n_test) / mean(fits$n_train)
  message("PFI (20 permutations) finished after ", format(round(difftime(Sys.time(), started, units = "mins"), 1)))

  # The keying model of each training fold, from the fitted learners; checked against a direct fit of fold 1.
  models = fits$resamples$xgboost$models
  fold_index = fits$resamples$xgboost$fold_scores$fold
  params = lapply(models, function(m) m$model[[score_id]]$params)
  direct = fit_keying(all_codes[fits$resamples$xgboost$train_sets[[1L]], , drop = FALSE])
  stopifnot(max(abs(direct$lambda - params[[1L]]$lambda)) < 1e-10)
  keying_folds = rbindlist(lapply(seq_along(params), function(i) {
    p = params[[i]]
    r = p$residuals
    as.data.table(c(list(fold = fold_index[[i]], n_complete = p$n, cfi = p$fit_measures[["cfi.scaled"]],
      rmsea = p$fit_measures[["rmsea.scaled"]], rmsea_upper = p$fit_measures[["rmsea.ci.upper.scaled"]],
      srmr = p$fit_measures[["srmr"]], residual_covariance_D4_D10 = p$theta["D4", "D10"],
      residual_correlation_D4_D10 = p$theta["D4", "D10"] / sqrt(p$theta["D4", "D4"] * p$theta["D10", "D10"]),
      n_residuals_above_010 = sum(abs(r$residual) > 0.10), largest_abs_residual = max(abs(r$residual)),
      largest_residual_pair = paste(r$item_a, r$item_b, sep = "-")[[which.max(abs(r$residual))]]),
      as.list(stats::setNames(p$lambda, paste0("loading_", neuroticism)))))
  }))[order(fold)]
  stopifnot(nrow(keying_folds) == K)

  # Scores of all rows under each fold's model (not written), for the pairwise R^2 of the interval rule.
  scores = lapply(params, function(p) eap_scores(all_codes, p))
  score_r2 = rbindlist(lapply(c("A2", others), function(b) {
    y = .interval_indicator_columns(dt[[b]])
    r2 = vapply(scores, function(s) {
      x = matrix(s, ncol = 1L)
      max(.interval_r2(y, x), .interval_r2(x, y), na.rm = TRUE)
    }, numeric(1L))
    data.table(other = b, r2_max = max(r2), r2_min = min(r2), r2_items_group = pair_r2("neuroticism", b))
  }))
  item_pair_r2 = pair_r2
  pair_r2 = function(a, b) {
    vapply(seq_along(a), function(i) {
      if (a[[i]] == "neuroticism" && b[[i]] %in% score_r2$other) return(score_r2[other == b[[i]], r2_max])
      if (b[[i]] == "neuroticism" && a[[i]] %in% score_r2$other) return(score_r2[other == a[[i]], r2_max])
      item_pair_r2(a[[i]], b[[i]])
    }, numeric(1L))
  }

  # A joint permutation of the six items permutes the score: checked on fold 1 for one permutation.
  test1 = fits$resamples$xgboost$test_sets[[1L]]
  newdata = task$data(rows = test1, cols = task$feature_names)
  set.seed(seed + 9000000L)
  index = sample.int(nrow(newdata))
  permuted = copy(newdata)
  for (v in neuroticism) set(permuted, j = v, value = newdata[[v]][index])
  stopifnot(max(abs(eap_scores(latent_codes(permuted), params[[1L]]) -
    eap_scores(latent_codes(newdata), params[[1L]])[index])) < 1e-12)

  # Properties of the claim, as in --part=pfi, with the score in place of the six items.
  pfi_raw = as.data.table(imp$pfi$xgboost$raw)
  pfi_values = function(raw, unit_names) {
    raw[feature_group %in% unit_names, .(pfi = mean(importance), mc_var = stats::var(importance) / .N,
      n_permutations = .N, n_assessment = max(n_assessment)), by = .(fold, unit = feature_group)][order(fold, unit)]
  }
  write_result = function(result, values, suffix) {
    fwrite_out(values[, .(fold, unit, pfi, mc_se = sqrt(mc_var), n_permutations, n_assessment)],
      paste0("pfi_fold", suffix, ".csv"))
    write_claim(result, suffix)
  }
  values20 = pfi_values(pfi_raw, c(units, names(unit_groups), neuroticism))
  result20 = evaluate(values20)
  write_result(result20, values20, "")
  values = copy(values20)
  result = result20
  rerun_units = character()
  for (round in 1:3) {
    failing_c = result$comparisons[precision_ratio > 1]
    failing_m = result$minimum[precision_ratio > 1]
    dominant = unique(c(failing_c[mc_share_named >= 0.5, named], failing_c[mc_share_named < 0.5, other],
      failing_m$named))
    dominant = setdiff(dominant, rerun_units)
    if (!length(dominant)) break
    message("Monte Carlo precision rule: 500 permutations per fold for ", paste(dominant, collapse = ", "))
    groups500 = lapply(stats::setNames(dominant, dominant), function(u) if (u == "neuroticism") neuroticism else u)
    raw500 = as.data.table(csdg_fold_pfi(fits$resamples$xgboost, feature_groups = groups500, loss = fits$loss,
      repetitions = 500L, batch_size = 20L, seed = seed + 8000000L + 2000000L * (round - 1L))$raw)
    values = rbindlist(list(values[!unit %in% dominant], pfi_values(raw500, dominant)))[order(fold, unit)]
    rerun_units = c(rerun_units, dominant)
    result = evaluate(values)
  }
  imprecise = length(rerun_units) > 0L
  if (imprecise) write_result(result, values[unit %in% units], "_precise")
  final_values = if (imprecise) values[unit %in% units] else values20[unit %in% units]

  summarize_units = function(v) {
    v[, {
      ci = corrected(pfi)
      list(mean_pfi = ci$estimate, sd_folds = stats::sd(pfi), se = ci$se, lower = ci$lower, upper = ci$upper,
        lower_undoubled = ci$lower_undoubled, upper_undoubled = ci$upper_undoubled,
        mc_se = sqrt(sum(mc_var)) / K, min_fold = min(pfi), max_fold = max(pfi), positive_folds = sum(pfi > 0),
        relative_to_improvement = ci$estimate / improvement$improvement, n_permutations = min(n_permutations))
    }, by = unit][order(-mean_pfi)]
  }
  unit_summary = summarize_units(values20)
  fwrite_out(unit_summary, "pfi_summary.csv")
  if (imprecise) fwrite_out(summarize_units(values[unit %in% units]), "pfi_summary_precise.csv")

  # Held-out log loss of the score model minus that of the item model, per fold (corrected interval, SE doubled).
  loss_difference = corrected(losses$loss_score - losses$loss_items)
  item_improvement = mean(losses$loss_baseline - losses$loss_items)
  fwrite_out(losses[, .(fold, loss_score, loss_items, loss_baseline, difference = loss_score - loss_items)],
    "fold_losses.csv")

  # Status of the properties (G2 content, minimum importance, procedure; G5).
  combine = function(statuses) {
    if (any(statuses == "contradicted")) "contradicted" else if (all(statuses == "supported")) "supported" else "open"
  }
  status_content = combine(result$comparisons$status)
  status_minimum = combine(result$minimum$status)
  status_stability = result$stability_status
  wide20 = dcast(values20, fold ~ unit, value.var = "pfi")
  wide_final = dcast(final_values, fold ~ unit, value.var = "pfi")
  score_vs_A2 = group_versus_A2(wide_final)
  main_precise = read_construct("pfi_summary_precise.csv")
  weakest = result$comparisons[, .SD[which.min(lower)], by = named]
  context = data.table(
    quantity = c("held-out log loss, score model", "held-out log loss, item model (refitted, equals --part=pfi)",
      "held-out log loss, model without predictors", "improvement, score model", "improvement, item model",
      "smallest relevant difference and minimum importance (1% of the improvement of the score model)",
      "score model minus item model, log loss: mean", "score model minus item model, log loss: lower (SE doubled)",
      "score model minus item model, log loss: upper (SE doubled)",
      "score model minus item model, log loss: lower (SE undoubled)",
      "score model minus item model, log loss: upper (SE undoubled)",
      "score model minus item model, log loss: folds with the score model worse",
      "share of the improvement of the item model kept by the score model",
      "mean PFI of the score (decisive permutations)", "mean PFI of the six items jointly, item model (decisive)",
      "PFI of the score / PFI of the six items in the item model",
      "mean PFI of D2 alone in the score model / mean PFI of the score (20 permutations)",
      "score minus A2: mean", "score minus A2: lower", "score minus A2: upper", "score minus A2: folds with score larger",
      "largest pairwise R^2 of the score with an other item (over folds)",
      "keying model in training folds: largest number of residual correlations above .10"),
    value = c(mean(losses$loss_score), mean(losses$loss_items), mean(losses$loss_baseline), improvement$improvement,
      item_improvement, delta, loss_difference$estimate, loss_difference$lower, loss_difference$upper,
      loss_difference$lower_undoubled, loss_difference$upper_undoubled,
      sum(losses$loss_score > losses$loss_items), improvement$improvement / item_improvement,
      mean(wide_final$neuroticism), main_precise[unit == "neuroticism", mean_pfi],
      mean(wide_final$neuroticism) / main_precise[unit == "neuroticism", mean_pfi],
      mean(wide20$D2) / mean(wide20$neuroticism), score_vs_A2$estimate, score_vs_A2$lower, score_vs_A2$upper,
      sum(wide_final$neuroticism > wide_final$A2), max(score_r2[other %in% others, r2_max]),
      max(keying_folds$n_residuals_above_010)))
  fwrite_out(context, "latent_context.csv")
  fwrite_out(keying_folds, "keying_model_folds.csv")
  fwrite_out(score_r2, "score_pair_r2.csv")
  fwrite_out(data.table(stability_status = status_stability, folds_holding = result$n_holds,
    precision_rule_triggered = imprecise, units_with_500_permutations = paste(rerun_units, collapse = " "),
    max_precision_ratio_20 = max(c(result20$comparisons$precision_ratio, result20$minimum$precision_ratio)),
    max_precision_ratio = max(c(result$comparisons$precision_ratio, result$minimum$precision_ratio)),
    status_content = status_content, status_minimum = status_minimum,
    assessment_G2_G5 = if (any(c(status_content, status_minimum, status_stability) == "contradicted"))
      "contradicted" else if (all(c(status_content, status_minimum, status_stability) == "supported")) "supported" else
      "open"), "claim_pfi_status.csv")
  print(unit_summary[1:8])
  print(result$comparisons[order(lower)][1:6])
  print(result$minimum)
  print(result$stability)
  print(context)
  message("Latent PFI finished after ", format(round(difftime(Sys.time(), started, units = "mins"), 1)))

  message("Latent part finished in ", format(round(difftime(Sys.time(), started, units = "mins"), 1)))
}

# The session of the parts that fit models; --part=comparisons and --part=record use only stored aggregates.
if (part %in% c("all", "psychometrics", "pfi", "latent")) {
  writeLines(capture.output(sessionInfo()), file.path(output_dir, "sessionInfo.txt"))
}
