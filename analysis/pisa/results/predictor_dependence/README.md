# PISA: pairwise dependence between the predictors

Written by `analysis/pisa/predictor_dependence.R`. All files are aggregates over students (one R^2 value per pair of
predictors, sample, and data version); no student-level values are written. The script uses no function of
`mlr3autoiml`.

## Running

```sh
Rscript analysis/pisa/predictor_dependence.R [--threshold=0.50]
```

Run from the repository root (about two minutes on one core). The script reads the PISA extract in `data/PISA/`, draws
the exploratory and the confirmatory sample as `analysis/pisa/ses_reanalysis.R` does, and reads the stored PFI
summaries in `analysis/pisa/results/ses_reanalysis/exploratory/` and, if present,
`analysis/pisa/results/ses_reanalysis/tuned_learners/` to obtain the top fives of the claims. Run it after
`analysis/pisa/tuned_learners.R`, so that the claims of the tuned learners are included.

## Definitions

- Samples: `exploratory` (seed 20260714) and `confirmatory` (seed 20260929), 48,000 students each. The predictors are
  the same for all plausible values; no outcome enters.
- R^2 of predictor y on predictor x (least squares, one on the other): for two numeric predictors, the squared
  correlation (the same in both directions); for a categorical regressor x, the regressors are the indicators of all
  categories of x; for a categorical response y, each category indicator of y is the response in turn, and the largest
  R^2 over the categories is reported. Categorical predictors: ST004D01T, ST001D01T, IMMIG, LANGN, ISCEDD, ISCEDL,
  ISCEDO (LANGN code 999 set to missing).
- Data versions: `pairwise complete observations` (the students observed on both predictors; primary) and `median or
  mode imputation` (median of numeric and mode of categorical predictors over the whole sample; the learners impute
  within training folds).
- Dependent pair: the larger of the two R^2 values is at least the listing threshold, .50 in the stored files
  (`--threshold=0.16` lists the pairs from the cutoff of the tie rule and of the factor 3).
- Socioeconomic family: ESCS, HISEI, PARED, HOMEPOS, WEALTH, HEDRES, CULTPOSS, ICTRES. Claims about its members fall
  under the complete-family rule, so pairs inside it are marked.
- Decisive comparisons: for a top-five claim, each named predictor against each of the 36 unnamed predictors (180
  comparisons); for C2, assessing credibility (METASPAM) against each of the other 40 predictors. Claims: the top five
  of XGBoost with the settings of the initial analysis (the exploratory claim on plausible values, model agreement for
  XGBoost, and C1 in both samples); model agreement for random forest and linear regression (their top fives of the PFI
  averaged over plausible values in the exploratory stage); C2 in both samples; the top fives of the tuned XGBoost and
  the tuned random forest. The socioeconomic claims, C3, and C4 compare groups and C5 compares no predictors, so they
  have no comparison of two single predictors.

## Files

| File | Content | Columns |
|---|---|---|
| `pair_r2.csv` | R^2 for all 820 pairs of the 41 predictors, in both samples and both data versions (3,280 rows), sorted by sample, data version, and decreasing `r2_max` | `sample`; `data` (data version); `predictor_a`, `predictor_b` (predictor codes); `type` (types of `predictor_a` and `predictor_b`, numeric or categorical); `n` (students used); `r2_a_on_b` (R^2 of `predictor_a` regressed on `predictor_b`); `r2_b_on_a`; `r2_max`, `r2_min` (larger and smaller of the two); `within_ses_family` (both predictors in the socioeconomic family); `dependent` (`r2_max` at least .50) |
| `claim_comparisons_dependent.csv` | The decisive comparisons that involve a dependent pair in either data version | `sample`; `named` (predictor named by the claim); `other` (the predictor it is compared with); `claim`; `r2_max`, `r2_min` (pairwise complete observations); `within_ses_family`; `r2_max_imputed` (`r2_max` after median or mode imputation) |
| `claim_summary.csv` | Decisive comparisons per claim and sample | `claim`; `sample`; `n_comparisons`; `n_dependent` (comparisons whose `r2_max` is at least .50 in either data version); `n_dependent_outside_ses_family`; `largest_r2_outside_ses_family` (largest `r2_max`, pairwise complete observations, among the comparisons not inside the family) |
| `sessionInfo.txt` | R session information | |

## Use in the article

Under the tie rule of the article, a comparison without a ratio margin of at least 2 (an order or top-k comparison)
between two predictors that predict each other with R^2 of at least .16 is decided by the twofold ratio comparison with
the standard error tripled, and is open otherwise; `analysis/sensitivity/tie_rule_applications.R` applies it to the
PISA claims. Ratio comparisons of predictors with R^2 of at least .16 are decided with the tripled standard error
(`analysis/pisa/posthoc_intervals.R`). The article reports from this folder which pairs reach R^2 of
.50 (`pair_r2.csv`) and the largest R^2 of the decisive comparisons of C1 and C2 (`largest_r2_outside_ses_family` in
`claim_summary.csv`; `claim_comparisons_dependent.csv`). The software description notes that this analysis uses no function of
`mlr3autoiml`.
