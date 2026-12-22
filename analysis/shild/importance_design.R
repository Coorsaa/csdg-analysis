# Common SHILD task, training-fold preprocessing, XGBoost settings and ten outcome-stratified folds.
# The calling script supplies root and attaches data.table, mlr3, mlr3learners and mlr3pipelines.

source(file.path(root, "analysis/shared/study_helpers.R"), local = FALSE)
source(file.path(root, "analysis/shild/prepare_data.R"), local = FALSE)

settings = .analysis_settings("SHILD")
stopifnot(!settings$quick, settings$folds == 10L, settings$xgb_rounds == 200L)
seed = settings$seed

# ---- Analytic sample, task, and the retained folds (as in analysis/shild/claim_extensions.R) ----

raw = fread(file.path(root, "data/SHILD/archive/Danish_SHILD_draft_data.csv"), na.strings = c("", "NA", "NaN"))
preparation = .prepare_shild_raw(raw)
rm(raw)
dt = preparation$data
items = preparation$predictors
for (column in items[vapply(dt[, ..items], is.character, logical(1L))]) set(dt, j = column, value = factor(dt[[column]]))
task = TaskClassif$new("shild_life_satisfaction", backend = dt[, c(items, "life_satisfaction"), with = FALSE],
  target = "life_satisfaction", positive = "discontent")
stopifnot(task$nrow == 16971L, length(items) == 27L, setequal(task$feature_names, items))
split = .stratified_resampling(task, dt$life_satisfaction, settings$folds, seed)
resampling = split$resampling

xgboost_learner = .make_pipeline_learner(lrn("classif.xgboost", predict_type = "prob", nrounds = settings$xgb_rounds,
  max_depth = 3L, eta = 0.05, nthread = 1L, subsample = 1, colsample_bytree = 1), "shild_xgboost")
