#!/usr/bin/env Rscript
# Pairwise dependence of ordered SHILD items (Supplement A.1 of the article): for the 15 pairs of the six neuroticism
# items and for self-rated health (A2) with depressiveness (D2), the pairwise R^2 of the tie rule (categorical
# predictors as indicator columns, the larger R^2 of the two regressions, pairwise deletion), the correlation of the
# codes 1 to 5 and its square, and, for the neuroticism pairs, the squared polychoric correlation stored by
# construct_claim.R. Writes aggregates only.
#
# Usage (from the repository root): Rscript analysis/shild/ordinal_pair_dependence.R [--root=.]

suppressPackageStartupMessages(library(data.table))

args = commandArgs(trailingOnly = TRUE)
arg_value = function(name, default) {
  hit = grep(paste0("^--", name, "="), args, value = TRUE)
  if (length(hit)) sub(paste0("^--", name, "="), "", hit[[1L]]) else default
}
root = normalizePath(arg_value("root", "."), mustWork = TRUE)
output_dir = file.path(root, "analysis/shild/results/ordinal_pair_dependence")
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

source(file.path(root, "analysis/shared/study_helpers.R"), local = FALSE)
source(file.path(root, "analysis/shild/prepare_data.R"), local = FALSE)
source(file.path(root, "analysis/shared/interval_rule.R"), local = FALSE)

raw = fread(file.path(root, "data/SHILD/archive/Danish_SHILD_draft_data.csv"), na.strings = c("", "NA", "NaN"))
preparation = .prepare_shild_raw(raw)
dt = preparation$data
items = preparation$predictors
stopifnot(nrow(dt) == 16971L, length(items) == 27L)

neuroticism = c("D2", "D4", "D6", "D8", "D10", "D16")
stopifnot(all(c("A2", neuroticism) %in% items), all(vapply(dt[, c("A2", neuroticism), with = FALSE], is.factor,
  logical(1L))))

# The factor levels follow the questionnaire order (A2: very well to very poor; the D items: always to never), so the
# integer codes are the response codes 1 to 5.
codes = function(x) as.integer(x)
pair_r2 = .pair_r2_from_data(as.data.frame(dt[, c("A2", neuroticism), with = FALSE]))

polychoric = fread(file.path(root, "analysis/shild/results/round6_construct/polychoric_neuroticism.csv"))
rho = function(a, b) {
  if (!all(c(a, b) %in% polychoric$item)) return(NA_real_)
  polychoric[item == a][[b]]
}

pairs = rbind(as.data.table(t(utils::combn(neuroticism, 2L))), data.table(V1 = "A2", V2 = "D2"))
setnames(pairs, c("a", "b"))
result = pairs[, {
  x = codes(dt[[a]])
  y = codes(dt[[b]])
  ok = !is.na(x) & !is.na(y)
  r = stats::cor(x[ok], y[ok])
  p = rho(a, b)
  list(n = sum(ok), pair_r2_rule = pair_r2(a, b), r_codes = r, r2_codes = r^2, rho_polychoric = p,
    rho2_polychoric = p^2)
}, by = .(a, b)]
result[, `:=`(rule_correlated = pair_r2_rule >= 0.16, codes_correlated = r2_codes >= 0.16,
  polychoric_correlated = rho2_polychoric >= 0.16)]

fwrite(result, file.path(output_dir, "ordinal_pair_dependence.csv"))
writeLines(capture.output(sessionInfo()), file.path(output_dir, "sessionInfo.txt"))

neuro = result[a != "A2"]
cat(sprintf("Neuroticism pairs: %d; pairwise R^2 of the rule >= .16: %d (largest %.4f)\n", nrow(neuro),
  sum(neuro$rule_correlated), max(neuro$pair_r2_rule)))
cat(sprintf("Squared polychoric correlation >= .16: %d (%.3f to %.3f)\n", sum(neuro$polychoric_correlated),
  min(neuro[polychoric_correlated == TRUE, rho2_polychoric]), max(neuro[polychoric_correlated == TRUE, rho2_polychoric])))
cat(sprintf("Of these, |r| >= .40 on the codes: %d (%.3f to %.3f); the others: %s\n",
  sum(neuro[polychoric_correlated == TRUE, abs(r_codes) >= 0.40]),
  min(neuro[polychoric_correlated == TRUE & abs(r_codes) >= 0.40, abs(r_codes)]),
  max(neuro[polychoric_correlated == TRUE, abs(r_codes)]),
  paste(neuro[polychoric_correlated == TRUE & abs(r_codes) < 0.40, sprintf("%s-%s r = %.4f", a, b, r_codes)],
    collapse = "; ")))
cat(sprintf("A2 with D2: r^2 on the codes %.4f; pairwise R^2 of the rule %.4f\n", result[a == "A2", r2_codes],
  result[a == "A2", pair_r2_rule]))
