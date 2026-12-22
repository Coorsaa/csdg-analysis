# PISA: interval rule applied after the confirmatory stage, admission, and tuning budget

Written by `analysis/pisa/posthoc_intervals.R` from stored aggregates (no data, no refitting): the exploratory and
confirmatory stages (`analysis/pisa/results/ses_reanalysis/exploratory/`, `.../confirmatory/`), the same stages without
Spain (`.../without_spain/exploratory/`, `.../without_spain/confirmatory/`), the tuned learners
(`.../tuned_learners/`), and the tuning check (`.../tuning_check/`). All files are aggregates over folds, plausible
values, predictors, or learners. The analyses were specified after the confirmatory stage and are post hoc; they do
not change the prespecified point-estimate assessment of C1-C5.

## Running

```sh
Rscript analysis/pisa/posthoc_intervals.R                            # graded factor (default)
Rscript analysis/pisa/posthoc_intervals.R --interval-factor=uniform  # standard error doubled for every comparison
```

Run from the repository root (under one minute on one core). The script uses `data.table` and no function of
`mlr3autoiml`.

## Rules

- Samples (`version`): `exploratory`, `confirmatory`, `exploratory_without_spain`, `confirmatory_without_spain`; the
  four learners of the initial analysis (`xgboost`, `random_forest`, `ridge_fixed` = linear regression, `ridge_cv` =
  ridge regression), all admitted in every sample.
- Smallest relevant difference (`srd`, RMSE points): 1% of the improvement of the learner whose PFI values are compared
  over the model without predictors (mean over plausible values of the pooled held-out RMSE), per sample; for C3, which
  compares learners, 1% of XGBoost's improvement. For C5 the minimum change of 10 points takes its place.
- Fold-level interval (`lower`, `upper`): corrected resampled t interval (Nadeau & Bengio, 2003) of the five fold values,
  each averaged over the 10 plausible values, with the standard error multiplied by the factor f (`se_factor`):
  mean +- t(.975, 4) x f x sqrt((1/5 + 1/4) s^2). f = 3 if the two predictors predict each other with a pairwise R^2
  (`pair_r2`) of at least .16, else 2; for a comparison that involves a group (a predictor and a group, or the two
  groups of C4), the largest R^2 between a member of one side and a member of the other counts, 1 if a predictor is on
  both sides (C4: the block lies within the complete family, so f = 3). `pair_r2` is `r2_max` of
  `analysis/pisa/results/predictor_dependence/pair_r2.csv` (pairwise complete observations) in the sample of the
  comparison; the samples without Spain use the R^2 of the full sample. C3 (learners) and C5 keep f = 2.
- Rubin interval (`rubin_lower`, `rubin_upper`): total variance T = f^2 W + (1 + 1/M)B with M = 10 (Rubin, 1987), where W
  is the mean over plausible values of the corrected resampled variance (1/5 + 1/4) s^2 of the five fold values of one
  plausible value (f^2 multiplies its standard error by f) and B the variance of the 10 plausible-value means; t with
  the small-sample degrees of freedom of Barnard and Rubin (1999) for complete-data degrees of freedom 4 (`rubin_df`);
  `rubin_lambda` = (1 + 1/M)B/T, the proportion of the total variance due to the plausible values, with the widened
  W in T (the article reports this proportion with the undoubled W, (1 + 1/M)B/(W + (1 + 1/M)B), which approximates the
  fraction of missing information only for large degrees of freedom). `rubin_lower_full` and `rubin_upper_full` multiply
  the whole standard error by f, T = f^2 W + f^2 (1 + 1/M)B (check).
- Status of a comparison: `supported` if the lower limit exceeds the SRD, `contradicted` if the upper limit lies below
  -SRD, otherwise `open` (`open (negligible difference)` if the whole interval lies within +-SRD). For C5: supported if
  the lower limit exceeds 10, contradicted if the upper limit lies below 10. A claim is supported if all its decisive
  comparisons are, contradicted if one is, and open otherwise.
- Decisive comparisons: C1, each of the five named predictors minus each of the 36 others in XGBoost; C2, assessing
  credibility (METASPAM) minus each of the 40 other predictors in each learner; "C2 with the complete family",
  METASPAM minus each predictor outside the family of eight socioeconomic indices and minus the complete family
  (`ses_family`), in each learner; C3, twice one learner's complete-family PFI minus another's, for every ordered pair
  of learners; C4, in linear regression, the block (ESCS, HISEI, HOMEPOS) minus twice the complete family; C5, the ALE
  difference between the 90th and the 10th percentile of METASPAM in each learner.
- Monte Carlo precision: `monte_carlo_se` = sqrt(sum of the squared Monte Carlo standard errors of the 50 fold values)/50;
  `monte_carlo_ratio` = `monte_carlo_se` over the doubled fold-level standard error (the rule asks for at most 0.1).
- Admission: point-estimate rule, mean RMSE difference from the explained learner at most 5 points; interval rule,
  admitted unless the lower limit of the difference exceeds 5 points.

## Files

| File | Content | Columns |
|---|---|---|
| `claim_status.csv` | Status of each claim per sample under the interval rule | `version`; `claim`; `n_comparisons`; `status` (fold-level interval); `status_rubin`; `status_rubin_full_doubling`; `largest_monte_carlo_ratio`; the weakest comparison (smallest lower limit relative to the SRD) with `weakest_learner`, `weakest_a`, `weakest_b`, `weakest_estimate`, `weakest_lower`, `weakest_upper`, `srd`; the same for the Rubin interval (`weakest_rubin_*`); `n_pv_all_comparisons_supported` (plausible values in which every decisive comparison has its fold-level lower limit under the interval rule, computed within that plausible value, above the SRD; C1-C4) |
| `comparisons.csv` | Every decisive comparison of C1-C4 and of C2 with the complete family | `version`; `claim`; `learner`; `a`, `b` (the difference is `a` minus `factor` x `b`; for C3, `a` is "2 x" the second learner of `learner` and `b` the first); `factor`; `estimate` (RMSE points); `se` (corrected fold-level standard error, not doubled); `lower`, `upper`; `fold_values`; `rubin_estimate`, `rubin_lower`, `rubin_upper`, `rubin_df`, `rubin_lambda`, `W`, `B`; `srd`; `status`; `status_rubin`; `rubin_lower_full`, `rubin_upper_full`, `status_rubin_full_doubling`; `n_pv_lower_above_srd` (plausible values whose own interval under the interval rule has its lower limit above the SRD); `monte_carlo_se`; `monte_carlo_ratio`; `pair_r2`; `se_factor` |
| `c5_ale.csv` | C5 per sample and learner: ALE of METASPAM, 90th minus 10th percentile | as in `comparisons.csv`, with `srd` = 10 (the minimum change), in reading-score points |
| `c2_complete_family.csv` | Lead of assessing credibility over the complete socioeconomic family per sample and learner | `version`; `learner`; `estimate`, `lower`, `upper`, `fold_values`, `rubin_estimate`, `rubin_lower`, `rubin_upper`, `srd`, `status`, `status_rubin`; `first` (largest individual predictor on average); `runner_up`, `runner_up_value` (second largest individual predictor and its PFI averaged over plausible values); `first_value`; `complete_family` (PFI of the complete family averaged over plausible values) |
| `c3_ratio.csv` | C3 as a ratio: per fold, the complete-family PFI of the learner largest on average over that of the learner smallest on average, each averaged over plausible values | `version`; `largest`; `smallest`; `ratio_of_averages`; `fold_ratio_mean`; `lower`, `upper` (fold-level interval, doubled; bound 2, no SRD); `fold_values` |
| `rise_condition.csv` | ALE condition for "rise" (no decrease beyond the minimum change of 10 points between adjacent quantiles), initial learners | `learner`; `largest_decrease_single_fold`; `largest_decrease_fold_averaged` (largest decrease in a plausible value's fold-averaged curve); `version` |
| `admission.csv` | RMSE difference of each comparison learner from the explained learner per analysis | `analysis` (the four samples and `tuned`); `explained` (`xgboost` or `xgboost_tuned`); `learner`; `difference` (RMSE points); `se`; `lower`, `upper` (fold-level, doubled); `rubin_lower`, `rubin_upper`; `fold_values`; `admitted_point_estimate`; `admitted_cautious`; `admitted_cautious_rubin` |
| `tuned_cautious_analogs.csv` | Tuned analysis with the learners admitted by the interval rule: analogs of the second exploratory claim, C2, C3, and C5 on point estimates | `learner`; `top5` (set, PFI averaged over plausible values); `largest`; `n_pv_metaspam_largest`; `c5_min_difference`, `c5_max_difference` (ALE difference, fold average, across plausible values); `admitted_set`; `same_top5_as_all`; `c3_ratio_average`, `c3_n_pv_at_most_2`, `c3_ratio_min`, `c3_ratio_max` (largest over smallest complete-family PFI across the admitted set) |
| `tuned_xgboost_ale_steps.csv` | ALE of METASPAM of the tuned XGBoost averaged over folds and plausible values, with the steps between adjacent quantiles | `grid`; `ale`; `step` (change from the previous grid point, reading-score points); `largest_decrease_fold_averaged_single_pv`; `largest_decrease_single_fold`; `minimum_change` |
| `tuning_budget.csv` | Configurations chosen by nested tuning and their position in the search space | `learner`; `fold`; `name` (hyperparameter); `value`; `lower`, `upper` (search bounds); `scale` (`log` for parameters searched on the log scale); `position` (0 = lower bound, 1 = upper bound, on the search scale); `evaluations` (random-search evaluations per outer fold, each with school-grouped threefold inner cross-validation) |
| `sessionInfo.txt` | R session information | |

## Use in the article

The article reports, as analyses computed after the confirmatory stage: the status of C1-C5 under the interval rule in
both samples, with and without Spain (`claim_status.csv`, with the weakest comparisons from `comparisons.csv` and
`c5_ale.csv`); the lead of assessing credibility over the complete family and the runner-ups of C2 in linear regression
(`c2_complete_family.csv`); the admission of the comparison learners by the interval rule in the tuned analysis and
in the stages of the initial analysis (`admission.csv`, `tuned_cautious_analogs.csv`); the condition for "rise" of the
tuned XGBoost (`tuned_xgboost_ale_steps.csv`); and the tuning budget with the position of the chosen configurations in
the search space (`tuning_budget.csv`).
