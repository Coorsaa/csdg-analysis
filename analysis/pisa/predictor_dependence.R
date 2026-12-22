# PISA: pairwise dependence between the 41 predictors. The tie rule of the article (an order comparison of two
# predictors that predict each other with R^2 >= .16 is open; relies-mainly and top-k claims are exempt) does not apply
# to the PISA claims, which contain no order claim between two named predictors; their comparisons of predictors with
# R^2 >= .16 are decided with the tripled standard error (analysis/pisa/posthoc_intervals.R). The script lists the
# pairs and the claim comparisons at or above a listing threshold: --threshold=0.50 (default; the stored results) lists
# the strongly dependent pairs, and --threshold=0.16 lists them from the cutoff of the tie rule and of the factor 3.
#
# For every pair of predictors and both samples (the exploratory sample, seed 20260714, and the confirmatory sample,
# seed 20260929, drawn as in analysis/pisa/ses_reanalysis.R), the script computes the least-squares R^2 of each
# predictor on the other: for two numeric predictors the squared correlation; when a predictor is categorical, the
# response is either the numeric predictor or one indicator of a category, the regressors are the indicators of all
# categories of the other predictor, and the largest R^2 over the categories of the response is reported (the
# conservative choice). The predictors are the same for all plausible values. Primary data: pairwise complete
# observations; check: median imputation of numeric and mode imputation of categorical predictors in the whole sample
# (the learners impute within training folds). The script then lists the decisive single-predictor comparisons of the
# PISA claims that involve a pair at or above the threshold: named versus every unnamed predictor for the top-five
# claims (initial analysis and confirmatory C1, model agreement, tuned learners) and assessing credibility versus every
# other predictor for C2. Pairs within the family of socioeconomic indices, which the complete-family rule covers, are
# marked. Only aggregate tables are written.
#
# Usage (from the repository root): Rscript analysis/pisa/predictor_dependence.R [--threshold=0.50]
# Runtime: about one minute on one core.

suppressPackageStartupMessages(library(data.table))
setDTthreads(1L)
root = normalizePath(".", mustWork = TRUE)
output_dir = file.path(root, "analysis/pisa/results/predictor_dependence")
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
# Listing threshold for the pairwise R^2 (default .50, as in the stored results; it is not the cutoff of the tie rule).
args = commandArgs(trailingOnly = TRUE)
threshold_arg = grep("^--threshold=", args, value = TRUE)
threshold = if (length(threshold_arg)) as.numeric(sub("^--threshold=", "", threshold_arg[[1L]])) else 0.50
stopifnot(is.finite(threshold), threshold > 0, threshold <= 1)

# ---- Samples as in analysis/pisa/ses_reanalysis.R ----

id_columns = c("CNT", "CNTSCHID", "CNTSTUID")
all_pv = paste0("PV", 1:10, "READ")
categorical = c("ST004D01T", "ST001D01T", "IMMIG", "LANGN", "ISCEDD", "ISCEDL", "ISCEDO")
source_data = fread(file.path(root, "data/PISA/pisa2018_reading_compactv2.csv"), na.strings = c("", "NA", "NaN"))
stopifnot(uniqueN(source_data$CNT) == 32L)
source_data[LANGN == 999, LANGN := NA_integer_]
draw_sample = function(data, n, sampling_seed) {
  set.seed(sampling_seed)
  index = data[, .I[sample.int(.N, n, replace = FALSE)], by = CNT]$V1
  data[index]
}
exploratory = draw_sample(source_data, 1500L, 20260714L)
remaining = source_data[!exploratory, on = c("CNT", "CNTSTUID")]
confirmatory = draw_sample(remaining, 1500L, 20260929L)
stopifnot(!nrow(confirmatory[exploratory, on = c("CNT", "CNTSTUID"), nomatch = 0L]))
predictors = setdiff(names(source_data), c(id_columns, all_pv))
stopifnot(length(predictors) == 41L)
ses_family = c("ESCS", "HISEI", "PARED", "HOMEPOS", "WEALTH", "HEDRES", "CULTPOSS", "ICTRES")

# ---- Least-squares R^2 of one predictor on another ----

# R^2 of numeric z on the category indicators of factor g (between-group share of the variance).
r2_on_factor = function(z, g) {
  grand = mean(z)
  total = sum((z - grand)^2)
  if (total == 0) return(NA_real_)
  means = data.table(z, g)[, .(n = .N, m = mean(z)), by = g]
  sum(means$n * (means$m - grand)^2) / total
}
# R^2 of response y on regressor x; a categorical response gives the largest R^2 over its category indicators.
r2_one_way = function(y, x, y_categorical, x_categorical) {
  responses = if (y_categorical) lapply(setdiff(unique(y), NA), function(level) as.numeric(y == level)) else list(y)
  values = vapply(responses, function(z) {
    if (x_categorical) r2_on_factor(z, x) else {
      if (stats::sd(z) == 0 || stats::sd(x) == 0) NA_real_ else stats::cor(z, x)^2
    }
  }, numeric(1L))
  if (all(is.na(values))) NA_real_ else max(values, na.rm = TRUE)
}
impute = function(data) {
  data = copy(data)
  for (column in predictors) {
    values = data[[column]]
    if (!anyNA(values)) next
    fill = if (column %in% categorical) {
      counts = table(values)
      type.convert(names(counts)[which.max(counts)], as.is = TRUE)
    } else stats::median(values, na.rm = TRUE)
    set(data, i = which(is.na(values)), j = column, value = fill)
  }
  data
}
pair_table = function(data, sample_name, version) {
  pairs = data.table(t(utils::combn(predictors, 2L)))
  setnames(pairs, c("predictor_a", "predictor_b"))
  pairs[, c("n", "r2_a_on_b", "r2_b_on_a") := {
    a = data[[predictor_a]]; b = data[[predictor_b]]
    keep = !is.na(a) & !is.na(b)
    a = a[keep]; b = b[keep]
    a_categorical = predictor_a %in% categorical; b_categorical = predictor_b %in% categorical
    list(sum(keep), r2_one_way(a, b, a_categorical, b_categorical), r2_one_way(b, a, b_categorical, a_categorical))
  }, by = .(predictor_a, predictor_b)]
  pairs[, `:=`(sample = sample_name, data = version,
    type = paste(ifelse(predictor_a %in% categorical, "categorical", "numeric"),
      ifelse(predictor_b %in% categorical, "categorical", "numeric"), sep = "-"),
    r2_max = pmax(r2_a_on_b, r2_b_on_a), r2_min = pmin(r2_a_on_b, r2_b_on_a),
    within_ses_family = predictor_a %in% ses_family & predictor_b %in% ses_family)]
  pairs
}
samples = list(exploratory = exploratory, confirmatory = confirmatory)
all_pairs = rbindlist(lapply(names(samples), function(name) rbind(
  pair_table(samples[[name]], name, "pairwise complete observations"),
  pair_table(impute(samples[[name]]), name, "median or mode imputation"))))
setcolorder(all_pairs, c("sample", "data", "predictor_a", "predictor_b", "type", "n", "r2_a_on_b", "r2_b_on_a",
  "r2_max", "r2_min", "within_ses_family"))
setorder(all_pairs, sample, data, -r2_max)
all_pairs[, dependent := r2_max >= threshold]

# ---- Decisive single-predictor comparisons of the PISA claims ----

pfi_dir = file.path(root, "analysis/pisa/results/ses_reanalysis")
top_five = function(stage, learner_id) {
  pfi = fread(file.path(pfi_dir, stage, "pfi_summary.csv"))[learner == learner_id & design == "full" &
    !grepl("|", features, fixed = TRUE)]
  pfi[, .(value = mean(mean_importance)), by = feature_group][order(-value)][1:5, feature_group]
}
initial_five = c("METASPAM", "METASUM", "SCREADCOMP", "JOYREAD", "SCREADDIFF")
stopifnot(setequal(top_five("exploratory", "xgboost"), initial_five))
claims = list(
  list("Exploratory: XGBoost top five across plausible values (initial settings)", "exploratory", initial_five),
  list("Exploratory: model agreement, XGBoost (initial settings)", "exploratory", initial_five),
  list("Exploratory: model agreement, random forest (initial settings)", "exploratory",
    top_five("exploratory", "random_forest")),
  list("Exploratory: model agreement, linear regression", "exploratory", top_five("exploratory", "ridge_fixed")),
  list("C1: XGBoost top five (initial settings)", "confirmatory", initial_five),
  list("C1 in the exploratory sample", "exploratory", initial_five))
tuned_dir = file.path(pfi_dir, "tuned_learners")
if (file.exists(file.path(tuned_dir, "pfi_summary.csv"))) {
  claims = c(claims, list(
    list("Tuned XGBoost top five", "exploratory", top_five("tuned_learners", "xgboost_tuned")),
    list("Tuned random forest top five", "exploratory", top_five("tuned_learners", "random_forest_tuned"))))
}
comparisons = rbindlist(lapply(claims, function(claim) {
  CJ(claim = claim[[1L]], sample = claim[[2L]], named = claim[[3L]], other = setdiff(predictors, claim[[3L]]))
}))
comparisons = rbind(comparisons, rbindlist(lapply(c("exploratory", "confirmatory"), function(sample_name) {
  data.table(claim = "C2: assessing credibility is the most important predictor (every admitted learner)",
    sample = sample_name, named = "METASPAM", other = setdiff(predictors, "METASPAM"))
})))
primary = all_pairs[data == "pairwise complete observations"]
lookup = rbind(primary[, .(sample, named = predictor_a, other = predictor_b, r2_max, r2_min, within_ses_family)],
  primary[, .(sample, named = predictor_b, other = predictor_a, r2_max, r2_min, within_ses_family)])
imputed = all_pairs[data == "median or mode imputation"]
lookup_imputed = rbind(imputed[, .(sample, named = predictor_a, other = predictor_b, r2_max_imputed = r2_max)],
  imputed[, .(sample, named = predictor_b, other = predictor_a, r2_max_imputed = r2_max)])
comparisons = merge(comparisons, lookup, by = c("sample", "named", "other"))
comparisons = merge(comparisons, lookup_imputed, by = c("sample", "named", "other"))
claim_check = comparisons[r2_max >= threshold | r2_max_imputed >= threshold]
setorder(claim_check, claim, -r2_max)
claim_summary = comparisons[, .(n_comparisons = .N,
  n_dependent = sum(r2_max >= threshold | r2_max_imputed >= threshold),
  n_dependent_outside_ses_family = sum((r2_max >= threshold | r2_max_imputed >= threshold) & !within_ses_family),
  largest_r2_outside_ses_family = max(r2_max[!within_ses_family])), by = .(claim, sample)]

fwrite(all_pairs, file.path(output_dir, "pair_r2.csv"))
fwrite(claim_check, file.path(output_dir, "claim_comparisons_dependent.csv"))
fwrite(claim_summary, file.path(output_dir, "claim_summary.csv"))
writeLines(capture.output(sessionInfo()), file.path(output_dir, "sessionInfo.txt"))
print(all_pairs[dependent == TRUE, .(sample, data, predictor_a, predictor_b, type, r2_a_on_b = round(r2_a_on_b, 3),
  r2_b_on_a = round(r2_b_on_a, 3), within_ses_family)])
print(claim_summary)
print(claim_check)
