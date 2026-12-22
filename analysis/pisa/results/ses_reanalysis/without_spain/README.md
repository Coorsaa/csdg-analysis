# PISA confirmatory claims without Spain

Sensitivity analysis of the five confirmatory claims C1-C5 (`analysis/pisa/confirmatory_claims.md`) without Spain's
students. The OECD did not publish Spain's PISA 2018 reading results because of implausible response behavior in the
reading-fluency tasks; Spain's 1,500 students per sample are part of both stages of the stored analysis
(`analysis/pisa/results/ses_reanalysis/{exploratory,confirmatory}/`). All files are aggregates over folds, plausible
values, predictors, or learners; no student-level values, fitted models, or predictions are written.

## Running

```sh
for stage in exploratory confirmatory; do
  Rscript analysis/pisa/ses_reanalysis.R --stage=$stage --exclude-country=ESP \
    --learners=xgboost,random_forest,ridge_fixed,ridge_cv,featureless --designs=full \
    --output-dir=analysis/pisa/results/ses_reanalysis/without_spain/$stage --workers=5
done
Rscript analysis/pisa/evaluate_confirmatory.R --results-dir=analysis/pisa/results/ses_reanalysis/without_spain
Rscript analysis/pisa/compare_without_spain.R
```

Run from the repository root with `mlr3autoiml` 0.4.1; the first command needs the PISA extract in `data/PISA/`, the
last two need only the stored aggregates and `data.table`. The refits take about 1.5 hours per stage with 5 workers.
`--checkpoint-dir=<private directory>` (outside the repository) saves each finished job, including its held-out
predictions, so that an interrupted run resumes with the same outputs.

## Design

- Samples: both samples are drawn exactly as in the original stages (exploratory seed 20260714; confirmatory seed
  20260929, from the students not in the exploratory sample), and Spain's students are then removed. The students of
  the other 31 countries are those of the original samples: 46,500 students per sample.
- Folds: the school-grouped, country-stratified five-fold splits are built on the complete sample as in the original
  stages, and Spain's students are then removed from every training and test set, so every other student keeps the
  fold of the original stage. Building the folds anew would change the folds of the countries ordered after Spain,
  because the fold assignment draws one random-number stream across all countries. Factor levels that only Spain's
  students had are dropped.
- Learners and quantities as in the original stages: XGBoost with the fixed settings of the initial analysis
  (`xgboost`), random forest (`random_forest`), linear regression, that is, ridge regression with the fixed penalty
  0.10 (`ridge_fixed`), ridge regression with the penalty chosen by inner five-fold cross-validation (`ridge_cv`), and
  the model without predictors (`featureless`, used only for the admission table); the same seeds; held-out PFI with
  permutation within country (school-level predictors permuted between schools of the same country), 10 permutations
  per fold, RMSE loss; first-order ALE of assessing credibility (METASPAM) and ESCS on the held-out folds. Only the
  design with all 41 predictors (`full`) is refitted, because the refit designs of the original stages do not enter
  C1-C5. The permutation seeds are those of the original stages; the permutation draws for the countries ordered
  after Spain differ, because Spain's students no longer take draws from the random-number stream.
- Evaluation: `evaluate_confirmatory.R` applies the criteria of `confirmatory_claims.md` exactly as written, with the
  code that produced the stored assessment, including the admission of the comparison learners (mean held-out RMSE
  over the 10 plausible values at most 5 points above that of XGBoost).

## Files

| File | Content |
|---|---|
| `exploratory/`, `confirmatory/` | Refits without Spain, one folder per stage, with the structure of the original stage folders (written by `ses_reanalysis.R`) |
| `<stage>/sample_description.csv` | Students, countries, schools, schools shared with the exploratory sample, seed, and `excluded_countries` (ESP) |
| `<stage>/fold_rmse.csv`, `<stage>/pooled_rmse.csv` | Held-out RMSE per learner, plausible value (`outcome_id`), and fold, with the number of held-out students (`n`); pooled over the folds |
| `<stage>/pfi_fold.csv` | PFI per learner, plausible value, fold, and `feature_group` (the 41 predictors, the block `socioeconomic_joint_block` of ESCS, parental occupation, and home possessions, the complete family `ses_family`, and `homepos_family`): `importance` (mean over permutations), `monte_carlo_se`, `baseline_loss`, `permuted_loss` |
| `<stage>/pfi_summary.csv` | The same averaged over the five folds per learner and plausible value (`mean_importance`, `mean_monte_carlo_se`, `rank`); the input of the evaluation |
| `<stage>/ale.csv` | ALE curves per learner, plausible value, fold, and `feature` (`grid`, `ale`), with the difference between the 90th and the 10th percentile (`q10_to_q90`) and the share of nondecreasing steps |
| `<stage>/coefficients.csv` | Coefficients and penalty (`lambda`) of the two ridge fits per plausible value and fold |
| `<stage>/sessionInfo.txt` | R session information of the refits |
| `confirmatory_assessment.csv` | C1-C5 per stage: `met` and the `observation` the criterion is applied to |
| `confirmatory_admission.csv` | Mean held-out RMSE per learner and stage, `admitted`, and `retained_share` (share of XGBoost's improvement over the model without predictors) |
| `confirmatory_detail_c2.csv` ... `confirmatory_detail_c5.csv` | Per-claim details: C2 per learner (largest on average, lead on average, plausible values with assessing credibility largest); C3 complete-family PFI per learner and the ratio; C4 block and family per plausible value and their ratio; C5 ALE difference per learner and plausible value |
| `comparison.csv` | One row per `stage`, `claim`, and `quantity` (sample, admission, and the decisive numbers of C1-C5): the value of the stored analysis (`original`), the value without Spain (`without_spain`), and, for verdict rows (admissions, `met`, and the logical parts of C2), whether it differs (`changed`; empty for numeric rows). Rows marked "(context)" are not part of a criterion: for C2 in linear regression, the fold-level lead of assessing credibility over the predictor second on average with the corrected resampled t interval (Nadeau & Bengio, 2003), plain and under the interval rule (standard error doubled, tripled for a pairwise R^2 of at least .16), with the pairwise R^2 of the two predictors and the factor, and the plausible values in which the order is within Monte Carlo error |
| `sessionInfo.txt` | R session information of the comparison |

## What the article reports

The PISA section of the main text and Supplement D report whether the assessments of C1-C5 change without Spain.
Without Spain, all four learners are again admitted, and C1, C3, C4, and C5 are met in both samples, as with Spain.
C2, not met in the confirmatory sample with Spain, meets its criterion without Spain: linear regression ranks
assessing credibility first in 9 of the 10 plausible values instead of 6. The lead behind this change is small: in
the confirmatory sample, the interval of the lead over home possessions with the standard error doubled contains zero
with and without Spain, and the one remaining reversal without Spain is within Monte Carlo error, so the assessment
of C2 rests on differences within their sampling error with or without Spain.
