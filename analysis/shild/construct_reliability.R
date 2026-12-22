# SHILD construct claim: coefficient H for the six neuroticism items (D2, D4, D6, D8, D10, D16), which enter the learner
# separately and are permuted jointly. Complements analysis/shild/construct_claim.R and analysis/shild/construct_margins.R,
# whose results stay unchanged.
#
# The default reliability criterion of measurement and data (G0b) for items entered separately and permuted jointly is
# coefficient H (Hancock & Mueller, 2001), the reliability of the optimally weighted linear composite of the items'
# latent responses, at least .70. H is computed from the standardized loadings of the single-group models fitted as in
# construct_claim.R (WLSMV on the ordinal items, delta parameterization, factor variance 1):
#   H = S / (1 + S),  S = sum_j lambda_j^2 / (1 - lambda_j^2).
# For the keying model (residual covariance between the reverse-keyed items D4 and D10, the baseline of the construct
# record), the reliability of the optimally weighted composite with that residual covariance is reported as well:
#   rho_max = l' Theta^-1 l / (1 + l' Theta^-1 l), with Theta the residual covariance matrix of the latent responses.
# Categorical omega of the observed sum score (Green & Yang, 2009) is recomputed for both models as context. Intervals:
# 95% percentile bootstrap with the resamples of the omega interval of construct_claim.R (same seeds), keying model.
#
# Only aggregates are written, to analysis/shild/results/round6_construct/reliability_h.csv and construct_reliability.txt
# (no respondent-level values).
# Usage (from the repository root, with lavaan 0.7-3 and semTools 0.5-10):
#   Rscript analysis/shild/construct_reliability.R
# Runtime: a few minutes with one worker.

suppressPackageStartupMessages({
  library(data.table)
  library(lavaan)
  library(semTools)
})
args = commandArgs(trailingOnly = TRUE)
arg_value = function(name, default = NULL) {
  hit = grep(paste0("^--", name, "="), args, value = TRUE)
  if (length(hit)) sub(paste0("^--", name, "="), "", hit[[1L]]) else default
}
n_bootstrap = as.integer(arg_value("bootstrap", "500"))
root = normalizePath(arg_value("root", "."), mustWork = TRUE)
stored_dir = file.path(root, "analysis/shild/results/round6_construct")
output_dir = arg_value("output", stored_dir)
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
started = Sys.time()
source(file.path(root, "analysis/shared/study_helpers.R"), local = FALSE)
source(file.path(root, "analysis/shild/prepare_data.R"), local = FALSE)
seed = .canonical_analysis_seed

# ---- Items and scoring (as in analysis/shild/construct_claim.R) ----

neuroticism = c("D2", "D4", "D6", "D8", "D10", "D16")
reverse_keyed = c(D2 = FALSE, D4 = TRUE, D6 = FALSE, D8 = FALSE, D10 = TRUE, D16 = FALSE)
raw = fread(file.path(root, "data/SHILD/archive/Danish_SHILD_draft_data.csv"), na.strings = c("", "NA", "NaN"))
preparation = .prepare_shild_raw(raw)
dt = preparation$data
stopifnot(nrow(dt) == 16971L)
source_rows = raw[dt$respondent_id]
rm(raw)
score = function(code, reverse) {
  code = as.integer(code)
  code[!code %in% 1:5] = NA_integer_
  if (reverse) code else 6L - code
}
scored = as.data.table(lapply(stats::setNames(neuroticism, neuroticism), function(v) score(source_rows[[v]],
  reverse_keyed[[v]])))
keep = stats::complete.cases(scored)
data6 = as.data.frame(lapply(scored[keep], function(x) ordered(x, levels = 1:5)))
stopifnot(nrow(data6) == 16935L)

models = list(
  neuroticism_6 = paste("neuroticism =~", paste(neuroticism, collapse = " + ")),
  neuroticism_6_keying = paste0("neuroticism =~ ", paste(neuroticism, collapse = " + "), "\nD4 ~~ D10")
)
fit_cfa = function(model, data, ...) {
  lavaan::cfa(model, data = data, ordered = neuroticism, estimator = "WLSMV", std.lv = TRUE, ...)
}
coefficients_of = function(fit) {
  est = lavaan::lavInspect(fit, "est")
  lambda = est$lambda[neuroticism, 1L]
  theta = est$theta[neuroticism, neuroticism]
  psi = as.numeric(est$psi)
  stopifnot(abs(psi - 1) < 1e-8)
  # Delta parameterization: the latent responses have unit variance, so the loadings are standardized and the residual
  # variances are 1 - lambda^2.
  stopifnot(max(abs(diag(theta) - (1 - lambda^2))) < 1e-6)
  s = sum(lambda^2 / (1 - lambda^2))
  q = as.numeric(crossprod(lambda, solve(theta, lambda)))
  c(coefficient_h = s / (1 + s), maximal_reliability = q / (1 + q),
    categorical_omega = as.numeric(semTools::compRelSEM(fit, ord.scale = TRUE, simplify = TRUE)))
}

fits = lapply(models, fit_cfa, data = data6)
point = lapply(fits, coefficients_of)

# The fits are those of construct_claim.R: loadings and categorical omega are reproduced.
stored_loadings = fread(file.path(stored_dir, "psychometric_loadings.csv"))
for (m in names(models)) {
  l = lavaan::lavInspect(fits[[m]], "est")$lambda[neuroticism, 1L]
  s = stored_loadings[model == m][match(neuroticism, item), std_loading]
  stopifnot(max(abs(l - s)) < 1e-6)
}
stored_omega = fread(file.path(stored_dir, "reliability.csv"))[decisive == FALSE &
  coefficient == "categorical omega (Green & Yang, 2009; observed sum score)"]
for (m in names(models)) stopifnot(abs(point[[m]][["categorical_omega"]] - stored_omega[model == m, estimate]) < 1e-6)

# Bootstrap of the keying model (the baseline) with the resamples of the omega interval of construct_claim.R.
baseline = "neuroticism_6_keying"
boot = rbindlist(lapply(seq_len(n_bootstrap), function(b) {
  set.seed(seed + 7000000L + b)
  rows = sample.int(nrow(data6), replace = TRUE)
  value = tryCatch({
    fit = suppressWarnings(fit_cfa(models[[baseline]], data6[rows, ], se = "none", test = "none"))
    if (lavaan::lavInspect(fit, "converged")) as.list(coefficients_of(fit)) else NULL
  }, error = function(e) NULL)
  if (is.null(value)) data.table(resample = b, converged = FALSE) else cbind(data.table(resample = b, converged = TRUE),
    as.data.table(value))
}), fill = TRUE)
stopifnot(nrow(boot) == n_bootstrap)
ok = boot[converged == TRUE]

keys = c("coefficient_h", "maximal_reliability", "categorical_omega")
rows = rbindlist(lapply(names(models), function(m) {
  data.table(model = m, items = paste(neuroticism, collapse = " "), quantity = keys,
    coefficient = c("coefficient H (Hancock & Mueller, 2001; latent responses, from the standardized loadings)",
      "maximal reliability with the residual covariance (optimally weighted composite of the latent responses)",
      "categorical omega (Green & Yang, 2009; observed sum score)"),
    estimate = unname(point[[m]][keys]), lower = NA_real_, upper = NA_real_, n_bootstrap = NA_integer_,
    decisive = c(m == baseline, FALSE, FALSE))
}))
for (k in keys) {
  ci = stats::quantile(ok[[k]], c(0.025, 0.975), names = FALSE)
  rows[model == baseline & quantity == k, `:=`(lower = ci[[1L]], upper = ci[[2L]], n_bootstrap = nrow(ok))]
}
rows[, quantity := NULL]
rows[, status := fifelse(decisive, fifelse(lower >= 0.70, "supported", fifelse(upper < 0.70, "contradicted", "open")),
  NA_character_)]
fwrite(rows, file.path(output_dir, "reliability_h.csv"))
options(width = 160L)
sink(file.path(output_dir, "construct_reliability.txt"), split = TRUE)
cat("Construct claim, reliability of the six neuroticism items (analysis/shild/construct_reliability.R)\n\n")
print(rows[, .(model, coefficient, estimate, lower, upper, n_bootstrap, decisive, status)], digits = 4L)
cat(sprintf("\nBootstrap resamples converged: %d of %d.\n", nrow(ok), n_bootstrap))
cat(sprintf("lavaan %s, semTools %s; runtime %.1f minutes.\n", packageVersion("lavaan"), packageVersion("semTools"),
  as.numeric(difftime(Sys.time(), started, units = "mins"))))
sink()
