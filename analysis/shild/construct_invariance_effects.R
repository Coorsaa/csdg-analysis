# SHILD construct claim ("XGBoost relies mainly on self-rated health and neuroticism"): the Holm adjustment across the
# invariance effects that can contradict measurement and data (G0b), the margin sensitivity of criteria (c3) and (e)
# under it, and the ordinal d_MACS of the two items whose intercepts shift between the outcome classes (Supplement B).
# Complements analysis/shild/construct_margins.R and analysis/shild/construct_group_shifts.R, whose results stay
# unchanged.
#
# Part holm (stored aggregates of analysis/shild/results/round6_construct_margins/ only; no data):
#   Family: the 24 effects of the keying model with anchors selected sequentially that can contradict G0b, criterion
#   (c3) (outcome classes: six intercept shifts, intercept_shifts_final.csv, and six loading differences,
#   group_shifts_final.csv) and criterion (e) (the two survey modes: six intercept shifts and six loading differences).
#   Sex and the age groups are predictors of the learner (context) and are not in the family; a variant adds them.
#   Test per effect: beyond the margin of 0.20 SD in the direction of its estimate, one-sided p = 1 - Phi((|est| -
#   0.20) / SE), at level .025 (the two-sided 95% interval rule); Holm's step-down procedure over the family. The
#   Holm-adjusted inner limit of an effect is est -+ z(1 - .025 / (n - i + 1)) SE at its rank i. Holm limits apply to
#   "contradicted" only: "supported" requires every 95% interval within the margin (an intersection-union rule, which
#   needs no adjustment).
#   Margin sensitivity: for margins from 0.10 to 0.70 SD (step 0.0001), whether (c3) and (e) are contradicted under Holm
#   (the family's p-values recomputed at each margin), contradicted without adjustment, supported (every 95% interval
#   within the margin), or open.
# Part dmacs (needs the SHILD data in data/SHILD/archive/, lavaan 0.7-3, and semTools 0.5-10; about 20 s per fit):
#   Ordinal d_MACS (Nye & Drasgow, 2011; signed version: Nye et al., 2019) between the outcome classes (reference:
#   satisfied; focal: dissatisfied) from the final partial scalar keying model of criterion (c3) (WLSMV, theta
#   parameterization, Wu & Estabrook 2016 identification; thresholds, loadings, and intercepts equal except the
#   intercepts of D2 and D16): with E_g[Y | eta] the model-implied expected item score in group g (categories 1 to 5,
#   scored toward neuroticism), signed d_MACS = E_F[E_F[Y|eta] - E_R[Y|eta]] / SD_pooled and unsigned d_MACS =
#   sqrt(E_F[(E_F[Y|eta] - E_R[Y|eta])^2]) / SD_pooled, with eta distributed as in the focal group of the fitted model
#   and SD_pooled the pooled within-group SD of the observed item (treated as fixed). Intervals: delta method, and Monte
#   Carlo draws (5,000) from N(estimates, vcov). Sensitivity: the studied item's thresholds and loading also free.
#   Margin translation: the unsigned d_MACS that a latent intercept shift of exactly 0.20 SD would give with the
#   fitted parameters.
#
# Only aggregates are written, to analysis/shild/results/round6_construct_effects/ (parameter-level quantities,
# effect sizes, observed item means and SDs per outcome class; no respondent-level values).
# Usage (from the repository root): Rscript analysis/shild/construct_invariance_effects.R [--part=all|holm|dmacs]
# Runtime: about a minute (dmacs); seconds (holm).

suppressPackageStartupMessages(library(data.table))
setDTthreads(1L)
options(width = 200, datatable.print.nrows = 200)
args = commandArgs(trailingOnly = TRUE)
arg_value = function(name, default = NULL) {
  hit = grep(paste0("^--", name, "="), args, value = TRUE)
  if (length(hit)) sub(paste0("^--", name, "="), "", hit[[1L]]) else default
}
part = arg_value("part", "all")
stopifnot(part %in% c("all", "holm", "dmacs"))
root = normalizePath(arg_value("root", "."), mustWork = TRUE)
output_dir = arg_value("output", file.path(root, "analysis/shild/results/round6_construct_effects"))
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
margins_dir = file.path(root, "analysis/shild/results/round6_construct_margins")
margin = 0.20
alpha = 0.025

# ---- Part holm ----

holm = function(effects, m = margin) {
  x = copy(effects)
  x[, z_beyond := (abs(effect_sd) - m) / se_sd]
  x[, p_beyond := stats::pnorm(z_beyond, lower.tail = FALSE)]
  setorder(x, p_beyond)
  n = nrow(x)
  x[, holm_rank := seq_len(n)]
  x[, holm_threshold := alpha / (n - holm_rank + 1)]
  x[, holm_reject := cumprod(p_beyond <= holm_threshold) == 1]
  x[, p_holm := pmin(1, cummax((n - holm_rank + 1) * p_beyond))]
  x[, holm_inner_limit := fifelse(effect_sd > 0, effect_sd - stats::qnorm(1 - holm_threshold) * se_sd,
    effect_sd + stats::qnorm(1 - holm_threshold) * se_sd)]
  x
}
if (part %in% c("all", "holm")) {
  ints = fread(file.path(margins_dir, "intercept_shifts_final.csv"))[model == "keying",
    .(criterion = "c3", grouping = "outcome", parameter = "intercept", item, group = "discontent", effect_sd = shift_sd,
      se_sd, lower_95 = lower, upper_95 = upper)]
  gs = fread(file.path(margins_dir, "group_shifts_final.csv"))
  loadings_outcome = gs[grouping == "outcome" & parameter == "loading", .(criterion = "c3", grouping, parameter, item,
    group, effect_sd, se_sd, lower_95 = lower, upper_95 = upper)]
  mode = gs[grouping == "mode", .(criterion = "e", grouping, parameter, item, group, effect_sd, se_sd, lower_95 = lower,
    upper_95 = upper)]
  context = gs[grouping %in% c("sex", "age_group"), .(criterion = "context", grouping, parameter, item, group,
    effect_sd, se_sd, lower_95 = lower, upper_95 = upper)]
  family = rbind(ints, loadings_outcome, mode)
  stopifnot(nrow(family) == 24L, nrow(context) == 36L)
  fam = holm(family)
  fam[, contradicts_unadjusted := lower_95 > margin | upper_95 < -margin]
  fam[, decision := fifelse(holm_reject, "beyond the margin (Holm)", fifelse(lower_95 >= -margin & upper_95 <= margin,
    "within the margin", "open"))]
  fwrite(fam, file.path(output_dir, "holm_invariance_family.csv"))
  per_grouping = rbind(holm(family[grouping == "outcome"])[, family := "outcome classes only (12)"],
    holm(family[grouping == "mode"])[, family := "survey modes only (12)"])
  with_context = holm(rbind(family, context))[, family := "with sex and age groups (60)"]
  fwrite(rbind(per_grouping, with_context)[holm_reject == TRUE, .(family, criterion, grouping, parameter, item, group,
    effect_sd, se_sd, p_beyond, holm_threshold, p_holm, holm_inner_limit)],
    file.path(output_dir, "holm_variants.csv"))
  # Margin sensitivity of (c3) and (e) under Holm (family of 24 recomputed at each margin) and without adjustment.
  grid = seq(0.10, 0.70, by = 0.0001)
  sens = rbindlist(lapply(grid, function(m) {
    h = holm(family, m)
    rbindlist(lapply(c("c3", "e"), function(cr) {
      x = h[criterion == cr]
      data.table(margin = m, criterion = cr, contradicted_holm = any(x$holm_reject),
        contradicted_unadjusted = any(x$lower_95 > m | x$upper_95 < -m),
        supported = all(x$lower_95 >= -m & x$upper_95 <= m))
    }))
  }))
  sens[, status_holm := fifelse(contradicted_holm, "contradicted", fifelse(supported, "supported", "open"))]
  sens[, status_unadjusted := fifelse(contradicted_unadjusted, "contradicted", fifelse(supported, "supported", "open"))]
  bounds = sens[, .(contradicted_holm_below = max(margin[contradicted_holm]),
    contradicted_unadjusted_below = max(margin[contradicted_unadjusted]), supported_from = min(margin[supported])),
    by = criterion]
  # Check of the (c3) boundaries in closed form: its largest effect has rank 1, so it is beyond the margin under Holm
  # while m < |est| - z(1 - .025/24) SE and without adjustment while m < |est| - z(.975) SE; every interval lies within
  # the margin from the largest absolute 95% limit on. (The mode effect of (e) has rank 3 near the margin, so its
  # boundary needs the grid.)
  closed = family[criterion == "c3", .(holm_rank1 = max(abs(effect_sd) - stats::qnorm(1 - alpha / 24) * se_sd),
    unadjusted = max(abs(effect_sd) - stats::qnorm(1 - alpha) * se_sd), supported_from = max(pmax(abs(lower_95),
    abs(upper_95))))]
  stopifnot(abs(closed$holm_rank1 - bounds[criterion == "c3", contradicted_holm_below]) < 2e-4,
    abs(closed$supported_from - bounds[criterion == "c3", supported_from]) < 2e-4)
  fwrite(bounds, file.path(output_dir, "margin_sensitivity.csv"))
  one = fread(file.path(margins_dir, "intercept_shifts_one_at_a_time.csv"))
  one[, z_beyond := (abs(shift_sd) - margin) / se_sd]
  fwrite(one[, .(model, item, shift_sd, se_sd, lower, upper, z_beyond)], file.path(output_dir, "one_at_a_time_check.csv"))
  sink(file.path(output_dir, "construct_invariance_effects_holm.txt"))
  cat(sprintf("Holm across the %d invariance effects of (c3) and (e), keying model, margin %.2f SD, one-sided level %.3f\n",
    nrow(fam), margin, alpha))
  print(fam[, .(holm_rank, criterion, grouping, parameter, item, effect = round(effect_sd, 4), se = round(se_sd, 4),
    ci95 = sprintf("[%.3f, %.3f]", lower_95, upper_95), z_beyond = round(z_beyond, 2), p_beyond = signif(p_beyond, 3),
    holm_threshold = signif(holm_threshold, 3), p_holm = signif(p_holm, 3), holm_inner_limit = round(holm_inner_limit, 4),
    contradicts_unadjusted, decision)])
  cat("\nHolm variants (rejections): per grouping, and with the 36 sex and age effects (context) added\n")
  print(rbind(per_grouping, with_context)[holm_reject == TRUE, .(family, grouping, parameter, item,
    effect = round(effect_sd, 4), holm_inner_limit = round(holm_inner_limit, 4))])
  cat("\nMargin sensitivity (grid step 0.0001 SD): contradicted for margins below / supported from\n")
  print(bounds)
  cat("(c3) in closed form (rank-1 Holm limit, unadjusted limit, largest absolute 95% limit):\n")
  print(closed)
  cat(sprintf("\nMode intercept shift of D2: Holm-adjusted inner limit %.4f, beyond -%.2f by %.4f SD\n",
    fam[grouping == "mode" & parameter == "intercept" & item == "D2", holm_inner_limit], margin,
    -margin - fam[grouping == "mode" & parameter == "intercept" & item == "D2", holm_inner_limit]))
  cat("\nOne item free at a time (no sequential anchor selection): shifts and SEs beyond the margin\n")
  print(one[, .(model, item, shift = round(shift_sd, 3), se = round(se_sd, 4), ci = sprintf("[%.3f, %.3f]", lower, upper),
    z_beyond = round(z_beyond, 2))])
  cat("\nContext (predictors): D6 across sex and D16 at ages 16-34 (group_shifts_final.csv)\n")
  print(gs[(grouping == "sex" & item == "D6" & parameter == "intercept") | (grouping == "age_group" & item == "D16" &
    parameter == "intercept"), .(grouping, parameter, item, group, effect = round(effect_sd, 4),
    ci = sprintf("[%.4f, %.4f]", lower, upper), status)])
  sink()
  cat(readLines(file.path(output_dir, "construct_invariance_effects_holm.txt")), sep = "\n")
}

# ---- Part dmacs ----

if (part %in% c("all", "dmacs")) {
  suppressPackageStartupMessages({
    library(lavaan)
    library(semTools)
  })
  old_wd = setwd(root)
  source(file.path(root, "analysis/shared/study_helpers.R"), local = FALSE)
  source(file.path(root, "analysis/shild/prepare_data.R"), local = FALSE)
  setwd(old_wd)
  seed = .canonical_analysis_seed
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
  groups_all = data.table(outcome = as.character(dt$life_satisfaction))
  keep = stats::complete.cases(scored)
  data6 = cbind(as.data.frame(lapply(scored[keep], function(x) ordered(x, levels = 1:5))), as.data.frame(groups_all[keep]))
  stopifnot(nrow(data6) == 16935L)
  outcome_labels = c("content", "discontent")
  keying = paste0("neuroticism =~ ", paste(neuroticism, collapse = " + "), "\nD4 ~~ D10")
  fit_model = function(partial) {
    suppressWarnings(semTools::measEq.syntax(configural.model = keying, data = data6, ordered = neuroticism,
      parameterization = "theta", ID.fac = "std.lv", ID.cat = "Wu.Estabrook.2016", group = "outcome",
      group.label = outcome_labels, group.equal = c("thresholds", "loadings", "intercepts"), group.partial = partial,
      return.fit = TRUE, estimator = "WLSMV"))
  }
  pooled_sd = sapply(neuroticism, function(v) {
    x = as.integer(as.character(data6[[v]])); g = data6$outcome
    s = tapply(x, g, stats::var); n = tapply(x, g, length)
    sqrt(sum((n - 1) * s) / (sum(n) - 2))
  })
  group_means = rbindlist(lapply(neuroticism, function(v) {
    x = as.integer(as.character(data6[[v]]))
    data.table(item = v, mean_satisfied = mean(x[data6$outcome == "content"]),
      mean_dissatisfied = mean(x[data6$outcome == "discontent"]), sd_satisfied = stats::sd(x[data6$outcome == "content"]),
      sd_dissatisfied = stats::sd(x[data6$outcome == "discontent"]), sd_pooled = pooled_sd[[v]])
  }))
  item_parameters = function(pt, est, v, g) {
    pick = function(sel) { i = which(sel); stopifnot(length(i) == 1L); est[i] }
    lambda = pick(pt$op == "=~" & pt$lhs == "neuroticism" & pt$rhs == v & pt$group == g)
    nu = pick(pt$op == "~1" & pt$lhs == v & pt$group == g)
    theta = pick(pt$op == "~~" & pt$lhs == v & pt$rhs == v & pt$group == g)
    tau_rows = which(pt$op == "|" & pt$lhs == v & pt$group == g)
    tau = est[tau_rows][order(pt$rhs[tau_rows])]
    list(lambda = lambda, nu = nu, theta = theta, tau = tau)
  }
  factor_distribution = function(pt, est, g) {
    list(kappa = est[which(pt$op == "~1" & pt$lhs == "neuroticism" & pt$group == g)],
      psi = est[which(pt$op == "~~" & pt$lhs == "neuroticism" & pt$rhs == "neuroticism" & pt$group == g)])
  }
  expected_score = function(p, eta) {
    1 + rowSums(vapply(p$tau, function(t) stats::pnorm((p$nu + p$lambda * eta - t) / sqrt(p$theta)), numeric(length(eta))))
  }
  z_grid = seq(-8, 8, length.out = 2001L)
  w_grid = stats::dnorm(z_grid); w_grid = w_grid / sum(w_grid)
  dmacs_of = function(pt, est, v) {
    ref = item_parameters(pt, est, v, 1L)
    foc = item_parameters(pt, est, v, 2L)
    fd = factor_distribution(pt, est, 2L)
    eta = fd$kappa + sqrt(fd$psi) * z_grid
    d = expected_score(foc, eta) - expected_score(ref, eta)
    c(signed = sum(w_grid * d) / pooled_sd[[v]], unsigned = sqrt(sum(w_grid * d^2)) / pooled_sd[[v]],
      expected_difference = sum(w_grid * d))
  }
  latent_shift = function(pt, est, v) {
    ref = item_parameters(pt, est, v, 1L)
    foc = item_parameters(pt, est, v, 2L)
    (foc$nu - ref$nu) / sqrt(ref$lambda^2 + ref$theta)
  }
  intervals = function(fit, items, label) {
    pt = lavaan::parTable(fit)
    est = pt$est
    free = pt$free
    V = lavaan::vcov(fit)
    stopifnot(nrow(V) == max(free))
    # A symmetric square root makes the common draws invariant to eigenvector signs.
    ev = eigen((V + t(V)) / 2, symmetric = TRUE)
    root_v = tcrossprod(sweep(ev$vectors, 2L, sqrt(pmax(ev$values, 0)), "*"), ev$vectors)
    stopifnot(max(abs(tcrossprod(root_v) - V)) < 1e-7)
    set.seed(seed + 51L)
    draws = matrix(stats::rnorm(5000L * ncol(V)), nrow = 5000L) %*% t(root_v)
    base = est[free > 0][order(free[free > 0])]
    rbindlist(lapply(items, function(v) {
      point = dmacs_of(pt, est, v)
      grad = vapply(seq_len(max(free)), function(k) {
        i = which(free == k)
        h = 1e-5 * max(1, abs(est[i]))
        up = est; up[i] = up[i] + h
        dn = est; dn[i] = dn[i] - h
        (dmacs_of(pt, up, v) - dmacs_of(pt, dn, v)) / (2 * h)
      }, numeric(3L))
      se = sqrt(pmax(0, diag(grad %*% V %*% t(grad))))
      mc = t(vapply(seq_len(nrow(draws)), function(r) {
        e = est; e[free > 0] = (base + draws[r, ])[free[free > 0]]
        if (!all(e[pt$op == "~~" & pt$lhs == pt$rhs & pt$free > 0] > 0)) return(rep(NA_real_, 3L))
        dmacs_of(pt, e, v)
      }, numeric(3L)))
      data.table(model = label, item = v, latent_shift_sd = latent_shift(pt, est, v),
        dmacs_signed = point[["signed"]], dmacs_signed_se = se[1L],
        dmacs_signed_lower_delta = point[["signed"]] - 1.96 * se[1L],
        dmacs_signed_upper_delta = point[["signed"]] + 1.96 * se[1L],
        dmacs_signed_lower_mc = stats::quantile(mc[, 1L], .025, na.rm = TRUE, names = FALSE),
        dmacs_signed_upper_mc = stats::quantile(mc[, 1L], .975, na.rm = TRUE, names = FALSE),
        dmacs_unsigned = point[["unsigned"]], dmacs_unsigned_se = se[2L],
        dmacs_unsigned_lower_delta = point[["unsigned"]] - 1.96 * se[2L],
        dmacs_unsigned_upper_delta = point[["unsigned"]] + 1.96 * se[2L],
        dmacs_unsigned_lower_mc = stats::quantile(mc[, 2L], .025, na.rm = TRUE, names = FALSE),
        dmacs_unsigned_upper_mc = stats::quantile(mc[, 2L], .975, na.rm = TRUE, names = FALSE),
        expected_score_difference = point[["expected_difference"]], sd_pooled = pooled_sd[[v]],
        mc_draws_used = sum(!is.na(mc[, 1L])))
    }))
  }
  started = Sys.time()
  fit_final = fit_model(c("D2 ~ 1", "D16 ~ 1"))
  stopifnot(lavaan::lavInspect(fit_final, "converged"))
  label_final = "keying, partial scalar (D2, D16 intercepts free)"
  primary = intervals(fit_final, c("D2", "D16"), label_final)
  anchors = intervals(fit_final, setdiff(neuroticism, c("D2", "D16")), label_final)
  pt_final = lavaan::parTable(fit_final)
  params = rbindlist(lapply(neuroticism, function(v) rbindlist(lapply(1:2, function(g) {
    p = item_parameters(pt_final, pt_final$est, v, g)
    data.table(item = v, group = outcome_labels[g], lambda = p$lambda, nu = p$nu, theta = p$theta,
      tau = paste(sprintf("%.4f", p$tau), collapse = " "))
  }))))
  fd = factor_distribution(pt_final, pt_final$est, 2L)
  # Reproduction of the stored latent shifts of (c3) (intercept_shifts_final.csv, keying model).
  stored = fread(file.path(margins_dir, "intercept_shifts_final.csv"))[model == "keying" & item %in% c("D2", "D16")]
  stopifnot(max(abs(primary$latent_shift_sd - stored[match(primary$item, item), shift_sd])) < 1e-3)
  sens = rbindlist(lapply(c("D2", "D16"), function(v) {
    other = setdiff(c("D2", "D16"), v)
    partial = c(paste0(other, " ~ 1"), paste0(v, " | t", 1:4), paste0("neuroticism =~ ", v), paste0(v, " ~ 1"))
    fit = tryCatch(fit_model(partial), error = function(e) NULL)
    if (is.null(fit) || !lavaan::lavInspect(fit, "converged")) return(data.table(model = "item configural", item = v))
    out = intervals(fit, v, sprintf("keying, %s thresholds and loading free (%s intercept free)", v, other))
    out[, df_model := lavaan::fitMeasures(fit, "df")]
    out
  }), fill = TRUE)
  # Margin translation: unsigned d_MACS for a latent intercept shift of exactly +-0.20 SD (fitted parameters, focal
  # residual variance kept).
  eta = fd$kappa + sqrt(fd$psi) * z_grid
  translation = rbindlist(lapply(c("D2", "D16"), function(v) {
    r = item_parameters(pt_final, pt_final$est, v, 1L)
    f = item_parameters(pt_final, pt_final$est, v, 2L)
    rbindlist(lapply(c(-margin, margin), function(shift) {
      f_shift = f
      f_shift$nu = r$nu + shift * sqrt(r$lambda^2 + r$theta)
      d = expected_score(f_shift, eta) - expected_score(r, eta)
      data.table(item = v, latent_shift_sd = shift, dmacs_signed = sum(w_grid * d) / pooled_sd[[v]],
        dmacs_unsigned = sqrt(sum(w_grid * d^2)) / pooled_sd[[v]])
    }))
  }))
  result = rbindlist(list(primary, anchors, sens), fill = TRUE)
  fwrite(result, file.path(output_dir, "dmacs_ordinal.csv"))
  fwrite(params, file.path(output_dir, "dmacs_item_parameters.csv"))
  fwrite(group_means, file.path(output_dir, "dmacs_observed_item_moments.csv"))
  fwrite(translation, file.path(output_dir, "dmacs_margin_translation.csv"))
  sink(file.path(output_dir, "construct_invariance_effects_dmacs.txt"))
  cat("Ordinal d_MACS, keying model, outcome classes (reference satisfied, focal dissatisfied)\n")
  cat(sprintf("focal latent distribution: kappa %.4f, psi %.4f; df of the final model %d\n", fd$kappa, fd$psi,
    as.integer(lavaan::fitMeasures(fit_final, "df"))))
  print(result[, .(model = substr(model, 1, 50), item, latent_shift_sd = round(latent_shift_sd, 3),
    signed = sprintf("%.3f [%.3f, %.3f] mc [%.3f, %.3f]", dmacs_signed, dmacs_signed_lower_delta, dmacs_signed_upper_delta,
      dmacs_signed_lower_mc, dmacs_signed_upper_mc),
    unsigned = sprintf("%.3f [%.3f, %.3f] mc [%.3f, %.3f]", dmacs_unsigned, dmacs_unsigned_lower_delta,
      dmacs_unsigned_upper_delta, dmacs_unsigned_lower_mc, dmacs_unsigned_upper_mc),
    diff = round(expected_score_difference, 3), sd_pooled = round(sd_pooled, 3))])
  cat("\nMargin translation (latent shift of exactly 0.20 SD):\n")
  print(translation)
  print(params)
  print(group_means)
  cat(sprintf("runtime %.1f min\n", as.numeric(difftime(Sys.time(), started, units = "mins"))))
  sink()
  cat(readLines(file.path(output_dir, "construct_invariance_effects_dmacs.txt")), sep = "\n")
}
writeLines(capture.output(sessionInfo()), file.path(output_dir, "sessionInfo.txt"))
