# PISA exploratory sample with tuned learners: larger tuning budget

Results of three scripts:
- `analysis/pisa/tuning_budget100.R`: nested tuning, in `tuning/`;
- `analysis/pisa/tuned_learners.R`, run with the configurations chosen by that tuning: the tables at the top level;
- `analysis/pisa/tuned_budget100_comparison.R`: comparison with the run with 30 evaluations, in `comparison/`.

All files are aggregates over folds, plausible values, predictors, configurations, or learners. No student-level
values, fitted models, or predictions are written. The results with 30 evaluations, those of the tuning check and of
`tuned_learners.R` with its configurations, are unchanged in `analysis/pisa/results/ses_reanalysis/tuning_check/`
and `analysis/pisa/results/ses_reanalysis/tuned_learners/`.

## Running

From the repository root, with `mlr3autoiml` 0.4.1, `mlr3tuning`, `xgboost` 1.7, and `ranger`. `<dir>` is a directory outside the repository.

```sh
# 1. Nested tuning, 100 evaluations per learner and outer fold
Rscript analysis/pisa/tuning_budget100.R --workers=1 --threads=5 --learners=xgboost --folds=1,2,3 --checkpoint-dir=<dir>
Rscript analysis/pisa/tuning_budget100.R --workers=1 --threads=5 --learners=xgboost --folds=4,5 --checkpoint-dir=<dir>
Rscript analysis/pisa/tuning_budget100.R --workers=1 --threads=5 --learners=random_forest --folds=1,2 --checkpoint-dir=<dir>
Rscript analysis/pisa/tuning_budget100.R --workers=1 --threads=5 --learners=random_forest --folds=3,4,5 --checkpoint-dir=<dir>
Rscript analysis/pisa/tuning_budget100.R --checkpoint-dir=<dir>     # assembles tuning/
# 2. Refit with the chosen configurations: all designs, PFI, ALE, and the summaries
Rscript analysis/pisa/tuned_learners.R --reuse-exploratory --workers=1 --threads=5 --xgboost-tree-method=hist \
  --tuning-file=analysis/pisa/results/tuned_learners_budget100/tuning/tuning_folds.csv \
  --output-dir=analysis/pisa/results/tuned_learners_budget100 --checkpoint-dir=<dir2>
# 3. Comparison with the run with 30 evaluations
Rscript analysis/pisa/tuned_budget100_comparison.R
```

**Tuning.** Run as independent R processes, one job at a time. Inside the forked workers of `mclapply()`, the tuned
learners ran single-threaded. The four tuning commands took about 12 process-hours:
- XGBoost: 44 to 52 minutes per outer fold;
- random forest: 86 to 105 minutes per outer fold.

**Refit.** The refit was run as restricted processes with the same options, which write checkpoints only:
- `--learners=xgboost_tuned` and `--learners=random_forest_tuned`;
- `--designs=full`, then `--designs=composite_only,components_only`.

The unrestricted command then assembled all tables from the checkpoints. The full-design refits with PFI took about 2
to 2.5 hours per learner with 5 threads; the refit designs take about 30 seconds per job.

`--interval-factor=uniform` gives every comparison in the summary tables the factor 2, as in the run with 30
evaluations. The default is the graded factor (below).

## Design

**Sample and tuning.**
- The exploratory sample: 48,000 students, seed 20260714.
- The five school-grouped, country-stratified outer folds of the primary analysis.
- The first plausible value; school-grouped threefold inner cross-validation; RMSE as the criterion.
- Random search with 100 evaluations per learner and outer fold.

**XGBoost.**
- Histogram-based split finding (tree method `hist`).
- Boosting rounds by early stopping on the inner validation fold: patience 50, at most 5,000. The final fit uses the
  mean of the three inner stopping rounds, rounded up.
- Learning rate 0.01 to 0.3 and minimum child weight 0.1 to 100, both on the log scale.
- Maximum depth 2 to 10; row subsampling 0.5 to 1; column subsampling 0.3 to 1; base score 500.

**Random forest.**
- 300 trees, seed 20260714.
- Candidate predictors per split 3 to 100, of about 170 one-hot encoded columns.
- Minimum node size 1 to 50 on the log scale.
- Sampling fraction 0.5 to 1, with replacement.

**Workaround.** The finalizer of the early-stopping callback in xgboost 1.7 checks the best score against a copy
stored as a string with 15 significant digits, at an absolute tolerance of 1e-14. This check fails at random for RMSE
values near 70. `tuning_budget100.R` makes the tolerance relative (1e-8). Training and stopping are unchanged.

**Refit.** As in `analysis/pisa/tuned_learners.R`:
- the same splits, permutations, groups, refit designs, and seeds;
- ridge regression, linear regression, and the model without predictors are taken from the exploratory stage;
- the configuration chosen in outer training fold k is used in outer fold k for all 10 plausible values.

**Interval rule.** Fold-level corrected resampled t interval of the five fold values, each averaged over the 10
plausible values.
- The standard error is multiplied by 2, or by 3 for a comparison of two predictors whose pairwise R² is at least .16.
- For two groups, the largest R² between a member of one and a member of the other counts, and 1 if a predictor
  belongs to both.
- The pairwise R² is the tie rule's estimate in the exploratory sample: the larger R² of the two least-squares
  regressions, factors one-hot encoded, on the rows where both predictors are observed (`analysis/shared/interval_rule.R`;
  `tuned_budget100_comparison.R` reads the same values from `analysis/pisa/results/predictor_dependence/pair_r2.csv`).
- Single-predictor properties and comparisons of two learners keep the factor 2.
- Monte Carlo rule: threshold one tenth of the doubled sampling standard error.

**Further rules.**
- Smallest relevant difference (SRD): 1% of the improvement of the learner whose PFI values are compared; for
  comparisons across learners, the tuned XGBoost's; for the ALE criterion, the minimum change of 10 points.
- Rubin interval in `comparison/`: T = f² W + (1 + 1/M) B, with the same factor f and Barnard–Rubin degrees of
  freedom (complete-data df 4). `rubin_intervals.csv` at the top level is descriptive, without a factor, as with 30
  evaluations.
- Admission relative to the tuned XGBoost, under a tolerance of 5 points and of 10% of its improvement. Each is
  applied on the point estimate and by the interval rule: admitted unless the lower limit of the doubled interval
  exceeds the tolerance.

## Files

### Top level (`tuned_learners.R`)

The same files and columns as `analysis/pisa/results/ses_reanalysis/tuned_learners/`; see its README. The
differences are:

| File | Difference |
|---|---|
| `configurations.csv` | The chosen configurations at full precision (15 significant digits). `nrounds` of XGBoost is the mean of the three inner stopping rounds of early stopping, rounded up. |
| `fold_level_intervals.csv` | Two added columns: `r2` (pairwise R² that sets the factor; empty for learner comparisons; 1 for the block against the complete family) and `factor` (2 or 3). The standard error is multiplied by `factor`; `note` names the rule (`graded`). |
| `checks.csv` | `reference` is the outer-fold RMSE in `tuning/tuning_folds.csv`. The random forest refit reproduces it exactly; XGBoost differs by at most 0.08 points, because row and column subsampling draw from R's random number generator, whose state differs between the tuning and the refit. |
| `learner_rmse.csv`, `claim_summary.csv` | As with 30 evaluations, `similarly_accurate` compares the point estimate of the difference with 5 points. Here that admits the tuned XGBoost alone, so the analogs in `claim_summary.csv` that need two learners are not computed. Admission by the interval rule and the tolerance of 10% of the improvement are in `comparison/admission.csv`, and the analogs for the sets they admit are in `comparison/analogs.csv`. |

### `tuning/` (`tuning_budget100.R`)

| File | Content | Columns |
|---|---|---|
| `tuning_folds.csv` | Outer-fold result of nested tuning, first plausible value, in the format of `tuning_check_folds.csv` of the tuning check | `learner` (`xgboost`, `random_forest`); `fold`; `version` (`tuned`); `rmse` (held-out RMSE of the final fit in the outer test fold, RMSE points); `n_test` (students in the outer test fold); `chosen` (the configuration, `name=value` separated by `; `, 15 significant digits) |
| `tuning_inner.csv` | Inner result of the chosen configuration | `learner`; `fold`; `inner_rmse` (mean over the three inner folds); `n_evaluations` |
| `tuning_evaluations.csv` | Every evaluated configuration | `learner`; `fold`; `evaluation` (1 to 100); the hyperparameters (XGBoost: `colsample_bytree`, `eta`, `max_depth`, `min_child_weight`, `subsample`, `nrounds` = mean inner stopping round; random forest: `min.node.size`, `mtry`, `sample.fraction`); `regr.rmse` (mean inner RMSE) |
| `chosen_bounds.csv` | Position of each chosen value in its range | `learner`; `name` (`size` = minimum node size, `fraction` = sampling fraction); `fold`; `value`; `lower`, `upper` (range searched; for `nrounds`, 1 to the cap of 5,000); `scale` (`linear`, `log`, `early stopping`); `position` (0 at `lower`, 1 at `upper`, on the scale of the search); `at_bound` (`position` at most .02 or at least .98) |
| `search_space.csv` | The search ranges | `learner`; `name`; `lower`; `upper`; `scale`; `evaluations`; `inner_resampling` |
| `sessionInfo.txt` | R session information | |

### `comparison/` (`tuned_budget100_comparison.R`)

Rows for both runs: `run` = `evaluations_30` (configurations of the tuning check) or `evaluations_100` (this folder).
PFI and RMSE in RMSE points, full design.

| File | Content | Columns |
|---|---|---|
| `rmse.csv` | Accuracy per learner | `run`; `learner`; `mean_rmse`, `min_rmse`, `max_rmse` (pooled held-out RMSE, mean and range over plausible values); `improvement` (over the model without predictors); `retained_share` (of the tuned XGBoost's improvement); `srd` (1% of `improvement`) |
| `admission.csv` | Admission relative to the tuned XGBoost | `run`; `learner`; `difference` (mean RMSE difference); `se` (corrected standard error); `lower`, `upper` (doubled interval); `rubin_lower`, `rubin_upper`; `fold_values`; `tolerance_10pct` (10% of the tuned XGBoost's improvement); `admitted_point_5`, `admitted_cautious_5`, `admitted_point_10pct`, `admitted_cautious_10pct`, `admitted_cautious_10pct_rubin` |
| `top_predictors.csv` | The eight largest individual predictors per learner | `learner`; `run`; `feature_group`; `mean_pfi`, `min_pfi`, `max_pfi` (over plausible values); `n_pv_top5`; `rank`; `improvement`; `share_of_improvement`; `n_pv_same_top5` (plausible values whose own top five equals the averaged top five) |
| `socioeconomic.csv` | Block (ESCS, `HISEI`, `HOMEPOS`) against the complete family of eight indices, per learner | `run`; `learner`; `block`, `complete_family`, `homepos_family` (means over plausible values); `ratio_of_means`, `ratio_min`, `ratio_max`, `n_pv_ratio_at_least_2`; `escs_composite_only`, `components_jointly` (PFI in the refit designs); `difference` (block minus complete family); `r2`, `factor`; `lower`, `upper`; `rubin_lower`, `rubin_upper`; `srd`; `status`, `status_rubin`; `lower_factor2`, `upper_factor2`, `status_factor2`; `monte_carlo_se`; `monte_carlo_ratio` (Monte Carlo standard error over the doubled sampling standard error; the Monte Carlo rule leaves a comparison open above 0.1); `fold_values` |
| `analogs.csv` | Analogs of the second exploratory claim, C1 to C5, and the initial socioeconomic claim for each admitted set | `run`; `admitted_rule` (`points_5` or `default_10pct`, both by the interval rule); `admitted`; `claim`; `point_estimate` (result on point estimates, as text); `n_comparisons`, `n_supported`, `n_supported_rubin`, `n_factor3`; `largest_monte_carlo_ratio`; `n_status_differs_from_factor2`; `status_factor2`, `status`, `status_rubin` (claim status: supported if every comparison is supported, contradicted if any is contradicted, otherwise open); `weakest` (comparison with the smallest lower limit minus SRD) |
| `comparisons.csv` | Every decisive comparison of the analogs | `run`; `admitted_rule`; `claim`; `label`; `r2`; `factor`; `estimate`; `lower`, `upper`; `rubin_lower`, `rubin_upper`; `srd`; `status`, `status_rubin`; `lower_factor2`, `upper_factor2`, `status_factor2`; `lower_factor3`, `upper_factor3`, `status_factor3`; `monte_carlo_se`, `monte_carlo_ratio` |
| `status_changes.csv` | Comparisons with the same label in both runs whose status or Rubin status differs | `admitted_rule`; `claim`; `label`; `estimate_30`, `lower_30`, `upper_30`, `status_30`; `estimate_100`, `lower_100`, `upper_100`, `status_100`; `status_rubin_30`, `status_rubin_100` |
| `configurations.csv` | Chosen configurations of both runs and their position in the ranges | `run`; `learner`; `fold`; `name`; `value`; `lower`, `upper`; `scale`; `position`; `at_bound` |
| `sessionInfo.txt` | R session information | |

**Comparison rules.**
- `status` is `supported` if the lower limit exceeds the SRD, `contradicted` if the upper limit lies below −SRD, and
  otherwise open. `open (negligible difference)` marks an interval within ±SRD.
- For C5, `status` is supported if the lower limit exceeds the minimum change of 10, and contradicted if the upper
  limit lies below it.
- C1 compares each predictor in the tuned XGBoost's own top five with every other predictor. Because the two runs have
  different top fives, comparisons are matched by label only where they coincide.

## Use in the article

The supplement section on the tuned PISA learners and its tables, the tolerance table, the top-five table, and the
table with Rubin's total variance report:
- the configurations (`tuning/tuning_folds.csv`, `tuning/chosen_bounds.csv`);
- accuracy and admission (`comparison/rmse.csv`, `comparison/admission.csv`);
- the top fives and leads (`comparison/top_predictors.csv`, `fold_level_intervals.csv`, `per_pv_summary.csv`);
- the socioeconomic results and the refit designs (`learner_summary.csv`, `comparison/socioeconomic.csv`);
- the analogs of the claims (`comparison/analogs.csv`, `comparison/comparisons.csv`, `ale.csv`);
- the tuned rows of the Rubin table (`../rubin_barnard_rubin/rubin_intervals.csv`, with Barnard–Rubin degrees of
  freedom; `rubin_intervals.csv` here uses large-sample degrees of freedom).

The main-text subsection on tuned learners reports the tuned XGBoost's RMSE, the admission of the tuned random forest,
the top five, and the block against the complete family with the refits. The article's figure shows the learners of
the initial analysis.
