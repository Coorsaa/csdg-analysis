# Simulation: operating characteristics of the decision criteria for claims about permutation feature importance,
# with K-fold and repeated cross-validation and with the standard error of the corrected interval doubled.
#
# The same data and permutations support 5-fold and 10-fold cross-validation.
# The 10-fold split also serves as the first of ten repetitions. The two claims are
#   * dominance: "the learner relies mainly on A and B" (the PFI of A and of B is each at least twice the PFI of every
#     other predictor; the binding comparison is A against C);
#   * ordering: "A has larger PFI than B".
# The lower limit of the two-sided 95% corrected resampled t interval
# (Nadeau and Bengio, 2003) with its standard error multiplied by the factor of the interval rule exceeds 0 for every
# comparison of the claim (criterion "interval_two_sided_doubled"), alone and together with the requirement that the
# comparison holds in at least 90% of the fits (9 of 10 folds, 5 of 5, or 90 of 100 fits). The factor of the interval
# rule is 2, or 3 for two predictors with squared correlation at least .16. With r repetitions of K
# folds, the estimate is the mean of the r K fold values, s^2 is their variance, and the t quantile has K - 1 degrees
# of freedom (two variances, below). For every criterion based on the two-sided interval, the script reports the factor
# by which the corrected standard error would have to be multiplied for the claim to be met in 2.5% of the replications
# at the boundary (the nominal rate of a one-sided 97.5% bound): the 97.5% quantile over replications of the largest
# factor at which the claim is still met, with a bootstrap standard error and a distribution-free 95% interval.
# Variance of 10 x 10 repeated cross-validation: the rule of the article is "rcv_k", (1/K + n_test/n_train) s^2 with
# s^2 the variance of the r K fold values (the repetitions are not credited). In criteria_rates.csv,
# criteria_estimates.csv, criteria_summary.csv, criteria_boundary_factors.csv, and criteria_boundary.csv, the 10 x 10
# design (R10xK10) has two rows per cell: variance "rcv_k" (role "main") and the variance of Bouckaert and Frank
# (2004), (1/(rK) + n_test/n_train) s^2 ("bouckaert_frank", role "sensitivity"); the K-fold rows have variance
# "nadeau_bengio" (role "main"). Both 10 x 10 variants use the same data, splits, and permutations (estimate: the mean of
# the r K values; t quantile with K - 1 degrees of freedom); criteria_repeated_cv_variants.csv and
# criteria_repeated_cv_variants_rates.csv compare them.
# Data: y = X b + e with eight standard normal predictors (A, B, C, and five noise predictors with small effects),
# pairwise correlation 0.3, and standard normal errors. The learner is ordinary least squares (chosen for speed).
# PFI is the held-out increase in mean squared error after marginal permutation, averaged over 10 permutations per
# fold. We set the boundaries using population PFI, 2 b_j^2. For OLS with an intercept, the slope covariance
# is V = solve(Sigma) / (m - p - 2) at unit error variance, averaged over normal training samples of size m.
# Under independent replacement the increment to expected PFI is -2 sum_{k != j} Sigma[j,k] V[j,k].
# It is common to all eight predictors, so the order boundary is exact and the twofold boundary approximate.
#
# Only aggregate tables and session details are written. The full run (2,000 replications per n) takes about 9 minutes with
# 4 workers. Usage (from the repository root):
#   Rscript analysis/simulation/criteria_simulation_round6.R --workers=4
#   Rscript analysis/simulation/criteria_simulation_round6.R --quick   # smoke test, writes results/criteria_round6_quick
# Options: --replications, --root, --output-dir.

suppressPackageStartupMessages({
  library(data.table)
  library(parallel)
})

args = commandArgs(trailingOnly = TRUE)
arg_value = function(name, default = NULL) {
  hit = grep(paste0("^--", name, "="), args, value = TRUE)
  if (length(hit)) sub(paste0("^--", name, "="), "", hit[[1L]]) else default
}
quick = "--quick" %in% args
factor_rule = "graded"
workers = as.integer(arg_value("workers", "1"))
root = normalizePath(arg_value("root", "."), mustWork = TRUE)
output_dir = arg_value("output-dir", file.path(root, "analysis/simulation/results/criteria_round6"))
if (quick) output_dir = paste0(output_dir, "_quick")
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

settings = list(
  seed = 20260928L,
  replications = as.integer(arg_value("replications", if (quick) "40" else "2000")),
  n = c(1000L, 5000L),
  permutations = 10L,
  correlation = 0.3,
  error_sd = 1,
  alpha = 0.05,
  share = 0.9,
  se_factor = 2,
  se_factor_dependent = 3, # interval rule: factor 3 for compared predictors with squared correlation >= .16
  se_factor_r2 = 0.16,
  population_n = if (quick) 1e5 else 1e6,
  margins = round(seq(0.5, 3, by = 0.025), 3),
  bootstrap = if (quick) 200L else 2000L,
  bootstrap_seed = 20261116L
)
# Resampling designs: K-fold cross-validation with K = 5 and K = 10 and 10 repetitions
# of 10-fold cross-validation.
designs = data.table(design = c("K5", "K10", "R10xK10"), folds = c(5L, 10L, 10L), repetitions = c(1L, 1L, 10L),
  label = c("K = 5", "K = 10", "10 x 10"))

# ---- Design: coefficients for each claim and true margin ----

predictors = c("A", "B", "C", paste0("N", 1:5))
p = length(predictors)
base_coefficients = c(A = 0.5, B = 0.625, C = 0.3, N1 = 0.1, N2 = 0.08, N3 = 0.06, N4 = 0.04, N5 = 0.02)
grid = CJ(claim = c("dominance", "ordering"), margin = settings$margins)
coefficient_matrix = t(vapply(seq_len(nrow(grid)), function(i) {
  b = base_coefficients
  if (grid$claim[[i]] == "dominance") b[["C"]] = b[["A"]] / sqrt(2 * grid$margin[[i]])
  else b[["B"]] = b[["A"]] / sqrt(grid$margin[[i]])
  b
}, numeric(p)))
colnames(coefficient_matrix) = predictors

comparisons = rbind(
  CJ(claim = "dominance", first = c("A", "B"), second = setdiff(predictors, c("A", "B")), factor = 2),
  data.table(claim = "ordering", first = "A", second = "B", factor = 1)
)
binding = data.table(claim = c("dominance", "ordering"), first = "A", second = c("C", "B"), factor = c(2, 1))

sigma = matrix(settings$correlation, p, p)
diag(sigma) = 1
chol_sigma = chol(sigma)
draw_predictors = function(n) matrix(rnorm(n * p), n, p) %*% chol_sigma

# ---- Held-out PFI for OLS ----

fold_moments = function(x, e, test) {
  d = lm.fit(cbind(1, x[-test, , drop = FALSE]), e[-test])$coefficients
  x_test = x[test, , drop = FALSE]
  r = e[test] - d[[1L]] - drop(x_test %*% d[-1L])
  m = length(test)
  moments = vapply(seq_len(p), function(j) {
    delta = matrix(x_test[, j][replicate(settings$permutations, sample.int(m))], m) - x_test[, j]
    c(mean(delta^2), mean(r * delta))
  }, numeric(2L))
  list(d = d[-1L], s2 = moments[1L, ], s1 = moments[2L, ])
}
fold_pfi = function(moments, coefficients = coefficient_matrix) {
  beta = sweep(coefficients, 2L, moments$d, "+")
  sweep(beta^2, 2L, moments$s2, "*") - 2 * sweep(beta, 2L, moments$s1, "*")
}

check_shortcut = function() {
  set.seed(settings$seed - 1L)
  x = draw_predictors(400L)
  e = rnorm(400L, sd = settings$error_sd)
  test = 301:400
  b = coefficient_matrix[1L, ]
  seed_state = .Random.seed
  shortcut = fold_pfi(fold_moments(x, e, test), coefficient_matrix[1L, , drop = FALSE])
  .Random.seed <<- seed_state
  y = drop(x %*% b) + e
  fit = lm.fit(cbind(1, x[-test, ]), y[-test])$coefficients
  predict_ols = function(z) drop(cbind(1, z) %*% fit)
  mse = mean((y[test] - predict_ols(x[test, ]))^2)
  explicit = vapply(seq_len(p), function(j) {
    perms = replicate(settings$permutations, sample.int(length(test)))
    mean(apply(perms, 2L, function(perm) {
      z = x[test, ]
      z[, j] = z[perm, j]
      mean((y[test] - predict_ols(z))^2) - mse
    }))
  }, numeric(1L))
  stopifnot(isTRUE(all.equal(unname(shortcut[1L, ]), explicit, tolerance = 1e-10)))
}
check_shortcut()

# ---- Population reference values and large-sample check ----

set.seed(settings$seed)
population_n = settings$population_n
x_fit = draw_predictors(population_n)
d_population = lm.fit(cbind(1, x_fit), rnorm(population_n, sd = settings$error_sd))$coefficients
rm(x_fit)
x_eval = draw_predictors(population_n)
r_eval = rnorm(population_n, sd = settings$error_sd) - d_population[[1L]] - drop(x_eval %*% d_population[-1L])
population_moments = vapply(seq_len(p), function(j) {
  delta = x_eval[sample.int(population_n), j] - x_eval[, j]
  c(mean(delta^2), mean(r_eval * delta))
}, numeric(2L))
rm(x_eval, r_eval)
pfi_population = fold_pfi(list(d = d_population[-1L], s2 = population_moments[1L, ], s1 = population_moments[2L, ]))
pfi_analytic = 2 * coefficient_matrix^2

binding_value = function(pfi, statistic) {
  vapply(seq_len(nrow(grid)), function(i) {
    row = binding[claim == grid$claim[[i]]]
    first = pfi[i, row$first]
    second = row$factor * pfi[i, row$second]
    if (statistic == "difference") first - second else first / second
  }, numeric(1L))
}
truth = copy(grid)
truth[, `:=`(b_A = coefficient_matrix[, "A"], b_B = coefficient_matrix[, "B"], b_C = coefficient_matrix[, "C"],
  pfi_A = pfi_analytic[, "A"], pfi_B = pfi_analytic[, "B"], pfi_C = pfi_analytic[, "C"],
  pfi_A_population = pfi_population[, "A"], pfi_B_population = pfi_population[, "B"],
  pfi_C_population = pfi_population[, "C"],
  difference = binding_value(pfi_analytic, "difference"),
  difference_population = binding_value(pfi_population, "difference"),
  margin_population = binding_value(pfi_population, "ratio"))]
stopifnot(max(abs(truth$margin_population / truth$margin - 1)) < if (quick) 0.1 else 0.03)

# ---- Replications ----

# Criteria (one-sided 95% and two-sided 95% corrected interval, alone and with 90% of the
# fits; every fit; mean only; uncorrected interval) and the two-sided interval with its standard error doubled, alone
# and with 90% of the fits. For 10 x 10 repeated cross-validation, "every fit" and "90% of the fits" count all 100
# fits, and the uncorrected interval uses the variance s^2 / (rK).
criteria = c("every_fold", "interval", "mean_only", "uncorrected_interval", "interval_and_share", "interval_two_sided",
  "interval_two_sided_and_share", "interval_two_sided_doubled", "interval_two_sided_doubled_and_share")
# Largest standard-error factor at which the claim is still met under the two-sided interval: the minimum over the
# comparisons of mean / (t quantile x corrected standard error); -Inf if a comparison fails the share of fits.
factor_columns = c("factor_two_sided", "factor_two_sided_and_share")

# `variance`: "bouckaert_frank", (1/(rK) + n_test/n_train) s^2; or "rcv_k", (1/K + n_test/n_train) s^2, which does
# not credit the repetitions (the two agree for a single K-fold cross-validation).
# `r2`: squared correlations of the predictors in the sample, which set the factor of the interval rule.
assess = function(pfi, k, n, r2, variance = "bouckaert_frank") {
  fits = dim(pfi)[[3L]]
  n_test = n / k
  correction = (if (identical(variance, "rcv_k")) 1 / k else 1 / fits) + n_test / (n - n_test)
  critical = qt(1 - settings$alpha, df = k - 1L)
  critical_two_sided = qt(1 - settings$alpha / 2, df = k - 1L)
  out = copy(grid)
  out[, (criteria) := TRUE]
  out[, (factor_columns) := Inf]
  for (claim_name in unique(grid$claim)) {
    rows = which(grid$claim == claim_name)
    for (i in which(comparisons$claim == claim_name)) {
      cmp = comparisons[i]
      dependent = r2[cmp$first, cmp$second] >= settings$se_factor_r2 - 1e-12
      rule_factor = if (dependent) settings$se_factor_dependent else
        settings$se_factor
      difference = pfi[rows, cmp$first, ] - cmp$factor * pfi[rows, cmp$second, ]
      mean_difference = rowMeans(difference)
      fold_variance = apply(difference, 1L, var)
      se = sqrt(correction * fold_variance)
      share_holds = rowMeans(difference >= 0) >= settings$share
      critical_factor = ifelse(se > 0, mean_difference / (critical_two_sided * se),
        ifelse(mean_difference > 0, Inf, -Inf))
      out[rows, `:=`(
        every_fold = every_fold & apply(difference >= 0, 1L, all),
        interval = interval & (mean_difference - critical * sqrt(correction * fold_variance) > 0),
        mean_only = mean_only & (mean_difference > 0),
        uncorrected_interval = uncorrected_interval & (mean_difference - critical * sqrt(fold_variance / fits) > 0),
        interval_and_share = interval_and_share & (mean_difference - critical * sqrt(correction * fold_variance) > 0) &
          (rowMeans(difference >= 0) >= 0.9),
        interval_two_sided = interval_two_sided &
          (mean_difference - critical_two_sided * sqrt(correction * fold_variance) > 0),
        interval_two_sided_and_share = interval_two_sided_and_share &
          (mean_difference - critical_two_sided * sqrt(correction * fold_variance) > 0) &
          (rowMeans(difference >= 0) >= 0.9),
        interval_two_sided_doubled = interval_two_sided_doubled &
          (mean_difference - critical_two_sided * rule_factor * se > 0),
        interval_two_sided_doubled_and_share = interval_two_sided_doubled_and_share &
          (mean_difference - critical_two_sided * rule_factor * se > 0) & share_holds,
        factor_two_sided = pmin(factor_two_sided, critical_factor),
        factor_two_sided_and_share = pmin(factor_two_sided_and_share, ifelse(share_holds, critical_factor, -Inf))
      )]
      if (cmp$first == "A" && cmp$second == binding[claim == claim_name]$second) {
        out[rows, `:=`(estimate = mean_difference, variance_corrected = correction * fold_variance,
          variance_uncorrected = fold_variance / fits)]
      }
    }
  }
  out
}

cross_validated = function(x, e, k) {
  fold = sample(rep_len(seq_len(k), nrow(x)))
  simplify2array(lapply(seq_len(k), function(f) fold_pfi(fold_moments(x, e, which(fold == f)))))
}

# The random numbers are drawn in the original order (predictors, errors, the 5-fold split and its
# permutations, the 10-fold split and its permutations); the nine further 10-fold splits follow.
run_replication = function(n, replication) {
  set.seed(settings$seed + 100000L * match(n, settings$n) + replication)
  x = draw_predictors(n)
  e = rnorm(n, sd = settings$error_sd)
  pfi_k5 = cross_validated(x, e, 5L)
  pfi_k10 = cross_validated(x, e, 10L)
  further = lapply(2:10, function(r) cross_validated(x, e, 10L))
  pfi_repeated = array(c(pfi_k10, unlist(further)), c(dim(pfi_k10)[1:2], 100L),
    dimnames = c(dimnames(pfi_k10)[1:2], list(NULL)))
  r2 = cor(x)^2
  dimnames(r2) = list(predictors, predictors)
  rbind(
    assess(pfi_k5, 5L, n, r2)[, `:=`(n = n, design = "K5", replication = replication)],
    assess(pfi_k10, 10L, n, r2)[, `:=`(n = n, design = "K10", replication = replication)],
    assess(pfi_repeated, 10L, n, r2)[, `:=`(n = n, design = "R10xK10", replication = replication)],
    assess(pfi_repeated, 10L, n, r2, variance = "rcv_k")[, `:=`(n = n, design = "R10xK10_rcv_k",
      replication = replication)]
  )
}

jobs = CJ(n = settings$n, replication = seq_len(settings$replications))
started = Sys.time()
results = rbindlist(mclapply(seq_len(nrow(jobs)), function(i) run_replication(jobs$n[[i]], jobs$replication[[i]]),
  mc.cores = workers, mc.preschedule = TRUE))
stopifnot(nrow(results) == nrow(jobs) * (nrow(designs) + 1L) * nrow(grid),
  !anyNA(results[, c(criteria, "estimate", "variance_corrected"), with = FALSE]))
# The 10 x 10 design under both variances: the main rows use rcv_k, the variance of the article; the rows of the
# variance of Bouckaert and Frank (2004) are a sensitivity analysis (column `variance`, `role`). K-fold rows:
# variance "nadeau_bengio". criteria_repeated_cv_variants*.csv compare the two 10 x 10 variances.
variant_results = results[design %in% c("R10xK10", "R10xK10_rcv_k")]
variant_results[, variance := fifelse(design == "R10xK10", "bouckaert_frank", "rcv_k")]
results[, variance := fifelse(design == "R10xK10", "bouckaert_frank", fifelse(design == "R10xK10_rcv_k", "rcv_k",
  "nadeau_bengio"))]
results[design == "R10xK10_rcv_k", design := "R10xK10"]
replication_minutes = as.numeric(difftime(Sys.time(), started, units = "mins"))
message(sprintf("Replications finished in %.1f minutes.", replication_minutes))
results = merge(results, designs[, .(design, folds, repetitions)], by = "design")
variance_roles = c(nadeau_bengio = "main", rcv_k = "main", bouckaert_frank = "sensitivity")

# ---- Aggregates ----

replications = settings$replications
rates = melt(results[, lapply(.SD, mean), by = .(claim, margin, n, design, folds, repetitions, variance),
  .SDcols = criteria], id.vars = c("claim", "margin", "n", "design", "folds", "repetitions", "variance"),
  variable.name = "criterion", value.name = "met")
rates[, `:=`(criterion = as.character(criterion), mc_se = sqrt(met * (1 - met) / replications),
  replications = replications, role = unname(variance_roles[variance]),
  status = fifelse(abs(margin - 1) < 1e-9, "boundary", fifelse(margin < 1, "false", "true")))]
rates = merge(rates, truth[, .(claim, margin, margin_population)], by = c("claim", "margin"))
rates[, `:=`(design = factor(design, levels = designs$design), variance = factor(variance, levels =
  names(variance_roles)))]
setcolorder(rates, c("claim", "margin", "margin_population", "status", "n", "design", "folds", "repetitions",
  "variance", "role", "criterion", "met", "mc_se", "replications"))
setorder(rates, claim, criterion, n, design, variance, margin)
rates[, `:=`(design = as.character(design), variance = as.character(variance))]

estimates = results[, .(mean_estimate = mean(estimate), empirical_sd = sd(estimate),
  corrected_se = sqrt(mean(variance_corrected)), uncorrected_se = sqrt(mean(variance_uncorrected))),
  by = .(claim, margin, n, design, folds, repetitions, variance)]
estimates = merge(estimates, truth[, .(claim, margin, difference, difference_population)], by = c("claim", "margin"))
estimates[, `:=`(bias = mean_estimate - difference, variance_ratio_corrected = corrected_se^2 / empirical_sd^2,
  variance_ratio_uncorrected = uncorrected_se^2 / empirical_sd^2, role = unname(variance_roles[variance]))]
estimates[, `:=`(design = factor(design, levels = designs$design), variance = factor(variance, levels =
  names(variance_roles)))]
setcolorder(estimates, c("claim", "margin", "n", "design", "folds", "repetitions", "variance", "role", "difference",
  "difference_population", "mean_estimate", "bias", "empirical_sd", "corrected_se", "uncorrected_se",
  "variance_ratio_corrected", "variance_ratio_uncorrected"))
setorder(estimates, claim, n, design, variance, margin)
estimates[, `:=`(design = as.character(design), variance = as.character(variance))]

# Standard-error factor needed at the boundary: the claim is met at factor c if its largest factor exceeds c, so the
# rate at factor c is the share of replications whose largest factor exceeds c, and the factor that gives 2.5% is the
# 97.5% quantile of the largest factors. Bootstrap standard error over replications; distribution-free 95% interval
# from the order statistics (binomial ranks).
quantile_level = 1 - settings$alpha / 2
factor_summary = function(values, seed) {
  m = length(values)
  sorted = sort(values)
  set.seed(seed)
  boot = replicate(settings$bootstrap, quantile(sample(values, m, replace = TRUE), quantile_level, names = FALSE,
    type = 7))
  rank_lower = max(1L, qbinom(0.025, m, quantile_level))
  rank_upper = min(m, qbinom(0.975, m, quantile_level) + 1L)
  list(factor_needed = quantile(values, quantile_level, names = FALSE, type = 7),
    factor_needed_mc_se = sd(boot[is.finite(boot)]),
    factor_needed_lower = sorted[[rank_lower]], factor_needed_upper = sorted[[rank_upper]],
    met_at_factor_1 = mean(values > 1), met_at_factor_2 = mean(values > settings$se_factor))
}
# Factors of the K-fold designs and of the 10 x 10 design with the variance of Bouckaert and Frank (bootstrap seeds by
# claim, n, and design); the 10 x 10 rows with rcv_k come from the comparison of the two variances below.
boundary_rows = results[abs(margin - 1) < 1e-9 & variance != "rcv_k"]
boundary_rows[, cell := .GRP, by = .(claim, n, design)]
factors = rbindlist(lapply(factor_columns, function(column) {
  boundary_rows[, c(list(criterion = sub("^factor_", "interval_", column)),
    factor_summary(get(column), settings$bootstrap_seed + cell[[1L]])), by = .(claim, n, design, folds,
    repetitions, variance)]
}))
variance_factor = estimates[abs(margin - 1) < 1e-9, .(claim, n, design, variance, variance_ratio_corrected,
  factor_from_variance_ratio = 1 / sqrt(variance_ratio_corrected))]

summary_table = rates[, .(
  met_at_boundary = met[status == "boundary"],
  mc_se_at_boundary = mc_se[status == "boundary"],
  max_met_at_or_below_boundary = max(met[status != "true"]),
  met_at_margin_0.8 = met[abs(margin - 0.8) < 1e-9],
  met_at_margin_1.25 = met[abs(margin - 1.25) < 1e-9],
  met_at_margin_1.5 = met[abs(margin - 1.5) < 1e-9],
  met_at_margin_2 = met[abs(margin - 2) < 1e-9],
  margin_for_80_percent = if (any(met >= 0.8)) min(margin[met >= 0.8]) else NA_real_
), by = .(claim, criterion, n, design, folds, repetitions, variance, role)]
summary_table = merge(summary_table, estimates[abs(margin - 1) < 1e-9,
  .(claim, n, design, variance, variance_ratio_corrected, variance_ratio_uncorrected)],
  by = c("claim", "n", "design", "variance"))
summary_table[, `:=`(design = factor(design, levels = designs$design), variance = factor(variance,
  levels = names(variance_roles)))]
setcolorder(summary_table, c("claim", "criterion", "n", "design", "folds", "repetitions", "variance", "role"))
setorder(summary_table, claim, criterion, n, design, variance)
summary_table[, `:=`(design = as.character(design), variance = as.character(variance))]

# ---- 10 x 10 repeated cross-validation under the two variances ----

# Shares met by margin, at the boundary, and the factor needed, for the variance of Bouckaert and Frank (2004),
# (1/(rK) + n_test/n_train) s^2, and for "rcv_k", (1/K + n_test/n_train) s^2; both with t quantiles with K - 1
# degrees of freedom and the same data, splits, and permutations.
variant_criteria = c("interval_two_sided", "interval_two_sided_doubled", "interval_two_sided_and_share",
  "interval_two_sided_doubled_and_share", "every_fold", "mean_only")
variant_rates = melt(variant_results[, lapply(.SD, mean), by = .(claim, margin, n, variance),
  .SDcols = variant_criteria], id.vars = c("claim", "margin", "n", "variance"), variable.name = "criterion",
  value.name = "met")
variant_rates[, `:=`(criterion = as.character(criterion), mc_se = sqrt(met * (1 - met) / replications),
  replications = replications, design = "R10xK10", folds = 10L, repetitions = 10L)]
setcolorder(variant_rates, c("claim", "margin", "n", "design", "folds", "repetitions", "variance", "criterion"))
setorder(variant_rates, claim, criterion, n, variance, margin)
same_as_main = merge(variant_rates[, .(claim, margin_key = round(1000 * margin), n, variance, criterion, met)],
  rates[design == "R10xK10", .(claim, margin_key = round(1000 * margin), n, variance, criterion, met_main = met)],
  by = c("claim", "margin_key", "n", "variance", "criterion"))
stopifnot(nrow(same_as_main) == nrow(variant_rates), max(abs(same_as_main$met - same_as_main$met_main)) == 0)
variant_boundary = variant_results[abs(margin - 1) < 1e-9]
variant_boundary[, cell := .GRP, by = .(claim, n, variance)]
variant_factors = rbindlist(lapply(factor_columns, function(column) {
  variant_boundary[, c(list(criterion = sub("^factor_", "interval_", column)),
    factor_summary(get(column), settings$bootstrap_seed + 1000L + cell[[1L]])), by = .(claim, n, variance)]
}))
variant_variance = variant_boundary[, .(variance_ratio_corrected = mean(variance_corrected) / var(estimate)),
  by = .(claim, n, variance)]
variant_variance[, factor_from_variance_ratio := 1 / sqrt(variance_ratio_corrected)]
variant_summary = variant_rates[, .(
  met_at_boundary = met[abs(margin - 1) < 1e-9],
  mc_se_at_boundary = mc_se[abs(margin - 1) < 1e-9],
  met_at_margin_0.8 = met[abs(margin - 0.8) < 1e-9],
  met_at_margin_1.25 = met[abs(margin - 1.25) < 1e-9],
  met_at_margin_1.5 = met[abs(margin - 1.5) < 1e-9],
  met_at_margin_2 = met[abs(margin - 2) < 1e-9],
  margin_for_80_percent = if (any(met >= 0.8)) min(margin[met >= 0.8]) else NA_real_
), by = .(claim, criterion, n, variance)]
variant_table = dcast(variant_summary, claim + n + variance ~ criterion, value.var = c("met_at_boundary",
  "mc_se_at_boundary", "met_at_margin_0.8", "met_at_margin_1.25", "met_at_margin_1.5", "met_at_margin_2",
  "margin_for_80_percent"))
variant_table = merge(variant_table, dcast(variant_factors, claim + n + variance ~ criterion,
  value.var = c("factor_needed", "factor_needed_mc_se", "factor_needed_lower", "factor_needed_upper")),
  by = c("claim", "n", "variance"))
variant_table = merge(variant_table, variant_variance, by = c("claim", "n", "variance"))
variant_table[, `:=`(design = "R10xK10", folds = 10L, repetitions = 10L, replications = replications)]
setcolorder(variant_table, c("claim", "n", "design", "folds", "repetitions", "variance"))
setorder(variant_table, claim, n, variance)

# Factors of all designs: K-fold, 10 x 10 with rcv_k (main; the values of criteria_repeated_cv_variants.csv), and
# 10 x 10 with the variance of Bouckaert and Frank (sensitivity).
factors = rbind(factors, variant_factors[variance == "rcv_k"][, `:=`(design = "R10xK10", folds = 10L,
  repetitions = 10L)], use.names = TRUE)
factors = merge(factors, variance_factor, by = c("claim", "n", "design", "variance"))
factors[, `:=`(role = unname(variance_roles[variance]), design = factor(design, levels = designs$design),
  variance = factor(variance, levels = names(variance_roles)))]
setcolorder(factors, c("claim", "criterion", "n", "design", "folds", "repetitions", "variance", "role"))
setorder(factors, claim, criterion, n, design, variance)
factors[, `:=`(design = as.character(design), variance = as.character(variance))]

# Key table: rates at the boundary for the two-sided interval, undoubled and doubled, and the factor needed.
boundary_table = dcast(summary_table[criterion %in% c("interval_two_sided", "interval_two_sided_doubled",
  "interval_two_sided_and_share", "interval_two_sided_doubled_and_share", "every_fold", "mean_only")],
  claim + n + design + variance + role ~ criterion, value.var = c("met_at_boundary", "mc_se_at_boundary"))
boundary_table = merge(boundary_table, dcast(factors, claim + n + design + variance ~ criterion,
  value.var = c("factor_needed", "factor_needed_mc_se", "factor_needed_lower", "factor_needed_upper")),
  by = c("claim", "n", "design", "variance"))
boundary_table = merge(boundary_table, variance_factor, by = c("claim", "n", "design", "variance"))
boundary_table[, `:=`(claim = factor(claim, levels = c("dominance", "ordering")),
  design = factor(design, levels = designs$design), variance = factor(variance, levels = names(variance_roles)))]
setorder(boundary_table, claim, n, design, variance)
boundary_table[, `:=`(claim = as.character(claim), design = as.character(design), variance = as.character(variance))]

runtime = data.table(factor_rule = factor_rule, workers = workers, replications_per_n = replications,
  replication_minutes = replication_minutes,
  total_minutes = as.numeric(difftime(Sys.time(), started, units = "mins")),
  started = format(started, "%Y-%m-%d %H:%M:%S %Z"))

fwrite(rates, file.path(output_dir, "criteria_rates.csv"))
fwrite(estimates, file.path(output_dir, "criteria_estimates.csv"))
fwrite(truth, file.path(output_dir, "criteria_truth.csv"))
fwrite(summary_table, file.path(output_dir, "criteria_summary.csv"))
fwrite(factors, file.path(output_dir, "criteria_boundary_factors.csv"))
fwrite(boundary_table, file.path(output_dir, "criteria_boundary.csv"))
fwrite(variant_table, file.path(output_dir, "criteria_repeated_cv_variants.csv"))
fwrite(variant_rates, file.path(output_dir, "criteria_repeated_cv_variants_rates.csv"))
fwrite(runtime, file.path(output_dir, "criteria_runtime.csv"))
writeLines(capture.output(sessionInfo()), file.path(output_dir, "sessionInfo.txt"))
message("Results written to ", output_dir)
