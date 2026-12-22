# PISA exploratory sample with tuned learners

Written by `analysis/pisa/tuned_learners.R`. All files are aggregates over held-out folds (about 9,600 students each),
plausible values, predictors, or learners; no student-level values, fitted models, or predictions are written. The
sample is the exploratory sample of the PISA reanalysis (48,000 students, 1,500 per country, 9,366 schools; seed
20260714), with the school-grouped, country-stratified five folds of `analysis/pisa/ses_reanalysis.R`.

## Running

```sh
Rscript analysis/pisa/tuned_learners.R --reuse-exploratory --interval-factor=uniform --workers=3 --threads=2 \
  --checkpoint-dir=/path/to/directory/outside/the/repository
```

Run from the repository root with `mlr3autoiml` 0.4.0, after the exploratory stage of `analysis/pisa/ses_reanalysis.R`.
The script reads the PISA extract in `data/PISA/`, the configurations chosen by nested tuning in
`analysis/pisa/results/ses_reanalysis/tuning_check/tuning_check_folds.csv`, and, with `--reuse-exploratory`, the stored
tables in `analysis/pisa/results/ses_reanalysis/exploratory/`. A job is one learner, plausible value, design, and fold;
each finished job is saved in the checkpoint directory (aggregates only), so an interrupted run resumes. Without
`--reuse-exploratory`, all five learners are fitted. `--quick` runs a smoke test (100 students per country, 3 folds,
2 plausible values) and writes to the folder given by `--output-dir`.

## Learners

- `xgboost_tuned`: XGBoost (base score 500). In outer fold k it uses the configuration chosen by nested tuning within
  training fold k on the first plausible value (`configurations.csv`), for all 10 plausible values and all designs.
- `random_forest_tuned`: random forest (ranger, 300 trees, seed 20260714) with the per-fold configuration.
- `ridge_fixed`: the article's linear regression (ridge regression with the fixed penalty 0.10).
- `ridge_cv`: the article's ridge regression (penalty at lambda.1se by fivefold inner cross-validation within each
  training fold).
- `featureless`: the model without predictors (training-fold mean).

With `--reuse-exploratory`, the rows of `ridge_fixed`, `ridge_cv`, and `featureless` (fold RMSE, fold PFI,
coefficients, ALE) are taken from the stored tables of the exploratory stage, which these unchanged learners
reproduce: recomputed with this script on the first plausible value, they agreed to 4e-13 in fold RMSE and 4e-14 in
fold PFI. Each tuned learner uses the resampling and permutation seeds of its counterpart with fixed settings, so every
learner is evaluated with the permutations of the initial analysis. All learners are pipelines with median and mode
imputation, one-hot encoding, and removal of constant columns within the training fold; the ridge pipelines also
standardize all encoded columns.

## Conventions

- `stage`: always `exploratory` (the sample). `outcome_id`: plausible value, `PV1READ` to `PV10READ`. `fold`: outer
  fold 1 to 5.
- `design`: `full` (all 41 predictors); `composite_only` (ESCS as the only socioeconomic index, 34 predictors);
  `components_only` (without ESCS and HOMEPOS, 39 predictors).
- `feature_group`: one of the 41 predictor codes, or a group permuted jointly: `socioeconomic_joint_block` (ESCS,
  HISEI, HOMEPOS; "block"), `ses_family` (ESCS, HISEI, PARED, HOMEPOS, WEALTH, HEDRES, CULTPOSS, ICTRES; "complete
  family"), `homepos_family` (HOMEPOS, WEALTH, HEDRES, CULTPOSS, ICTRES); in `components_only`, `ses_components` (HISEI,
  PARED, WEALTH, HEDRES, CULTPOSS, ICTRES).
- RMSE is in reading-score points of the PISA scale (standard deviation about 100). PFI is the increase in held-out
  RMSE after permutation, in RMSE points: students permuted within country, school-level predictors (`SCH_*`)
  reassigned between schools of the same country, 10 permutations per fold.
- Averages over plausible values are means of the 10 values; ranges are minimum and maximum across plausible values.
- Similarly accurate: mean over plausible values of the pooled held-out RMSE at most 5 points above that of the tuned
  XGBoost.
- Fold-level intervals: corrected resampled t interval (Nadeau & Bengio, 2003) of the five fold values, each averaged
  over plausible values, with the standard error doubled: estimate +- t(.975, 4) x 2 x sqrt((1/5 + 1/4) s^2).
- Monte Carlo standard error of an average of m fold values: sqrt(sum_k se_k^2)/m.

## Files

| File | Content | Columns |
|---|---|---|
| `sample_description.csv` | The sample | `stage`; `n_students`; `n_countries`; `n_schools`; `n_schools_shared_with_exploratory` (empty for this sample); `seed` |
| `configurations.csv` | Configuration of each tuned learner in each fold, as recorded by the tuning check (three significant digits) | `learner`; `fold`; XGBoost: `nrounds` (boosting rounds), `eta` (learning rate), `max_depth`, `min_child_weight`, `subsample` (row subsampling fraction), `colsample_bytree` (column subsampling fraction); random forest: `num.trees`, `mtry` (candidate columns per split, of the one-hot encoded columns), `min.node.size`, `sample.fraction` (sampling with replacement); parameters of the other learner are empty |
| `fold_rmse.csv` | Held-out RMSE per learner, plausible value, design, and fold | `stage`; `learner`; `outcome_id`; `design`; `fold`; `rmse` (RMSE points); `n` (held-out students) |
| `pooled_rmse.csv` | Held-out RMSE per learner, plausible value, and design, pooled over the five folds | `stage`; `learner`; `outcome_id`; `design`; `pooled_rmse` = sqrt(sum_k n_k rmse_k^2 / sum_k n_k) (RMSE points) |
| `pfi_fold.csv` | Held-out PFI per learner, plausible value, design, fold, and predictor or group | `stage`; `learner`; `outcome_id`; `design`; `iteration` (= fold); `repetition` (1); `fold`; `feature_group`; `features` (members, separated by `\|`); `loss` (`rmse`); `importance` (mean increase in RMSE over the permutations, RMSE points); `monte_carlo_sd` (standard deviation across the 10 permutations); `monte_carlo_se` (`monte_carlo_sd`/sqrt(10)); `n_permutations`; `baseline_loss` (fold RMSE of the unpermuted fit); `permuted_loss` (mean RMSE after permutation); `n_assessment` (held-out students) |
| `pfi_summary.csv` | PFI per learner, plausible value, design, and predictor or group, summarized over the five folds | `stage`; `learner`; `outcome_id`; `design`; `feature_group`; `features`; `loss`; `n_iterations` (folds); `mean_importance` (learner PFI for the plausible value, RMSE points); `sd_importance`, `median_importance`, `q10_importance`, `q90_importance` (across folds; quantile type 7); `positive_fraction` (share of folds with PFI above 0); `mean_monte_carlo_se`, `maximum_monte_carlo_se` (across folds); `rank` (within learner, plausible value, and design, over all predictors and groups, ties averaged); `uncertainty_label` |
| `coefficients.csv` | Coefficients of the ridge learners, full design, per fold | `stage`; `learner` (`ridge_fixed`, `ridge_cv`); `outcome_id`; `design`; `fold`; `term` (intercept or encoded column); `coefficient` (reading-score points per training-fold standard deviation of the column; intercept in points); `lambda` (penalty used) |
| `ale.csv` | First-order ALE of assessing credibility (METASPAM) and ESCS on each held-out fold, full design | `stage`; `learner`; `outcome_id`; `design`; `fold`; `feature`; `grid` (quantile breakpoints of the predictor in the held-out fold, 20 intervals requested, in the units of the index; METASPAM has the same 7 points in every fold, ESCS fold-specific points); `ale` (accumulated effect at the grid point, reading-score points, centered at its mean over the fold); `q10_to_q90` (ALE at the 90th minus the 10th percentile of the predictor in the fold, repeated on every grid row); `nondecreasing_share` (share of adjacent grid steps without a decrease) |
| `learner_rmse.csv` | Accuracy and admission per learner | `learner`; `mean_rmse` (mean over plausible values of `pooled_rmse`, full design); `min_rmse`, `max_rmse` (across plausible values); `mean_fold_rmse` (mean of the 50 fold values); `difference_to_xgboost_tuned` (`mean_rmse` minus that of the tuned XGBoost); `similarly_accurate` (TRUE if the difference is at most 5; FALSE for the model without predictors); `retained_share` (share, as a proportion, of the tuned XGBoost's improvement over the model without predictors) |
| `top_predictors.csv` | The eight individual predictors with the largest PFI averaged over plausible values, per learner (full design; groups excluded) | `learner`; `feature_group`; `mean_pfi`; `min_pfi`, `max_pfi` (across plausible values); `n_pv_top5` (plausible values in which the predictor is among that value's five largest individual PFI); `monte_carlo_se` (of `mean_pfi`, over the 50 fold values); `rank`; `share_of_improvement` (`mean_pfi` over the learner's own improvement over the model without predictors); `share_of_xgboost_tuned_improvement` (over the tuned XGBoost's improvement) |
| `per_pv_summary.csv` | Per learner and plausible value: accuracy, socioeconomic groups, refits, and top five | `learner`; `outcome_id`; `pooled_rmse`; `block`, `ses_family`, `homepos_family` (grouped PFI, full design); `escs_composite_only` (PFI of ESCS in the composite-only refit); `components_jointly` (joint PFI of the six components in the components-only refit); `rmse_increase_composite_only`, `rmse_increase_components_only` (pooled RMSE of the refit minus that of the full design); `top5` (the five largest individual PFI of the plausible value, in order, separated by `\|`); `equals_averaged_top5` (TRUE if the set equals the top five of the PFI averaged over plausible values); `block_to_family` (`block`/`ses_family`) |
| `learner_summary.csv` | The numeric columns of `per_pv_summary.csv` summarized over plausible values | `learner`; `quantity`; `mean`, `min`, `max` across plausible values; for `block_to_family (mean: ratio of means)`, `mean` is the ratio of the averaged block to the averaged complete family, and `min` and `max` are the extreme per-value ratios |
| `initial_claim_tuned_comparators.csv` | The criterion of the initial socioeconomic claim with the tuned learners as comparators, per plausible value | `outcome_id`; `linear` (block PFI of linear regression); `random_forest_tuned`, `xgboost_tuned` (their block PFI); `ratio_to_xgboost_tuned`, `ratio_to_random_forest_tuned`; `holds` (TRUE if both ratios are at least 2) |
| `fold_level_intervals.csv` | Learner-level differences with the fold-level interval (standard error doubled) | `quantity` (label of the difference: RMSE of each comparison learner minus the tuned XGBoost; the tuned XGBoost's fifth minus sixth predictor; block minus complete family for each learner; linear regression's block minus twice each tuned learner's block; first minus second predictor of each similarly accurate learner); `estimate` (mean of the five fold values); `lower`, `upper`; `fold_values` (the five values, separated by `;`); `monte_carlo_se` (of the estimate; empty for RMSE differences); `note`. Units: RMSE points |
| `rubin_intervals.csv` | Assessing credibility and the three socioeconomic groups per learner with Rubin's total variance across plausible values (descriptive; standard error not doubled) | `learner`; `feature_group`; `mean` (over plausible values); `W` (mean over plausible values of the corrected resampled variance (1/5 + 1/4) s^2 of the five fold values); `B` (variance of the 10 plausible-value means); `T` = `W` + (1 + 1/10) `B`; `df` (Rubin's degrees of freedom); `lower`, `upper` (`mean` +- t(.975, `df`) sqrt(`T`)) |
| `comparison_with_fixed_settings.csv` | The tuned XGBoost and random forest next to the same learners with the settings of the initial analysis (from the exploratory stage) | `version`; `learner`; `mean_rmse`; `top5` (top five of the PFI averaged over plausible values, in order); `metaspam`, `block`, `ses_family`, `homepos_family`, `escs_composite_only`, `components_jointly` (PFI averaged over plausible values, RMSE points); `block_to_family` (ratio of the averages) |
| `claim_summary.csv` | Claim-level results as text | `item`; `learners`; `result`. Items: tuned XGBoost top five, its recurrence across plausible values, plausible values per predictor, shares of the improvement; mean RMSE and the similarly accurate set; the analog of the second exploratory claim; the top five of every learner with its overlap with the tuned XGBoost and the margin of fifth over sixth place; block over complete family; the criterion of the initial socioeconomic claim; analogs of C2, C3, and C5. In the C5 item, "fold average" is the largest decrease between adjacent grid points in a plausible value's fold-averaged curve (maximum over plausible values), and "single folds" the largest in any fold |
| `checks.csv` | Agreement with the tuning check and the source of the unchanged learners | `check`; `learner`; `outcome_id`; `design`; `fold`; `quantity`; `reference` (fold RMSE in `tuning_check_folds.csv`); `value` (fold RMSE of this run, first plausible value); `difference`; `n_compared` (on the rows of the unchanged learners: number of fold-RMSE rows taken from the exploratory stage) |
| `figure_source.csv` | Values for a version of the PISA importance figure with the tuned learners, in the format of `pisa_ses_figure_source.csv` of the exploratory stage | `panel` (`a`: predictors in the top five of any learner; `b`: block, complete family, and the two refit designs); `learner`; `feature_group`; `label`; `mean`, `low`, `high` (mean, minimum, and maximum across plausible values, RMSE points) |
| `sessionInfo.txt` | R session information | |

## Use in the article

- The main-text subsection on tuned learners reports the tuned XGBoost's RMSE and the admission of the tuned random
  forest by its point estimate with its doubled interval (`learner_rmse.csv`, `fold_level_intervals.csv`); the tuned
  XGBoost's top five and the plausible values in which home possessions and family wealth belong to it
  (`top_predictors.csv`, `per_pv_summary.csv`); the overlap with the tuned random forest (`claim_summary.csv`); the
  block and complete-family PFI of the tuned XGBoost, the undecided fold-level difference, and the refits
  (`learner_summary.csv`, `fold_level_intervals.csv`).
- The supplement section on the tuned PISA learners reports the configurations (`configurations.csv`); accuracy,
  differences, and admission (`learner_rmse.csv`, `fold_level_intervals.csv`); the top fives, shares, recurrence, and
  the leads of first and fifth place (`top_predictors.csv`, `per_pv_summary.csv`, `fold_level_intervals.csv`); the
  socioeconomic results and the criterion of the initial socioeconomic claim (`learner_summary.csv`,
  `per_pv_summary.csv`, `fold_level_intervals.csv`, `initial_claim_tuned_comparators.csv`); the analogs of the
  confirmatory claims (`claim_summary.csv`, `ale.csv`); and the table comparing the tuned learners with those of the
  initial analysis (`comparison_with_fixed_settings.csv`, `learner_summary.csv`).
- Three reported values are derived from these files: the decrease of the tuned XGBoost's ALE averaged over folds and
  plausible values (mean of `ale` over folds and plausible values at each `grid` value of METASPAM in `ale.csv`); the
  largest ratio of the Monte Carlo standard error to the doubled sampling standard error (`monte_carlo_se` over
  (`upper` - `estimate`)/t(.975, 4) in `fold_level_intervals.csv`); and the corrected standard error of the RMSE
  difference in the tolerance table ((`upper` - `estimate`)/(2 t(.975, 4))).
- The supplement on sensitivity reports the top fives of the tuned learners (`top_predictors.csv`) and their rows of
  the tolerance table (`learner_rmse.csv`, `fold_level_intervals.csv`); the supplement on uncertainty across plausible
  values reports the tuned learners' rows of the table with Rubin's total variance (`rubin_intervals.csv`).
- `figure_source.csv`, `coefficients.csv`, the ALE of ESCS, and `checks.csv` are not reported; the article's figure
  shows the learners of the initial analysis.
