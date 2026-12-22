# PISA: Rubin's rules with Barnard-Rubin degrees of freedom

Written by `analysis/pisa/rubin_barnard_rubin.R` from the stored fold-level PFI (no data, no refitting). It recomputes
the descriptive intervals across plausible values of Table S27 (`analysis/sensitivity/article_derivations.R`) and the
tuned learners' `rubin_intervals.csv` (`analysis/pisa/tuned_learners.R`) with the degrees of freedom of Barnard and
Rubin (1999), complete-data df K - 1 = 4, as Supplement D.13 uses (`analysis/pisa/posthoc_intervals.R`). The stored
outputs of those scripts, with Rubin's (1987) large-sample degrees of freedom, are unchanged.

## Running

```sh
Rscript analysis/pisa/rubin_barnard_rubin.R
```

Run from the repository root; a few seconds on one core.

## Rules

For one learner and one predictor or group: W, the mean over the 10 plausible values of the corrected resampled
variance (1/5 + 1/4) s^2 of the five fold values; B, the variance of the 10 plausible-value means; T = W + (1 + 1/M) B
(no factor of the interval rule, as in Table S27); lambda = (1 + 1/M) B / T; degrees of freedom
1 / (1 / df_m + 1 / df_obs) with df_m = (M - 1) / lambda^2 and df_obs = (4 + 1) / (4 + 3) x 4 x (1 - lambda); 95%
interval mean +- t(df) sqrt(T). Without a factor, the lambda of the degrees of freedom equals the undoubled lambda;
with the factor f of the interval rule (columns `*_factor2`; D.13), T = f^2 W + (1 + 1/M) B and lambda uses the widened
within-imputation variance f^2 W. The large-sample intervals are recomputed and checked against the stored tables.

## Files

| File | Content |
|---|---|
| `rubin_intervals.csv` | Per run (initial settings; tuned with 100 evaluations, the article's; tuned with 30 evaluations, the tuning check), learner, and group (assessing credibility, block, complete family, home-possession family): mean, W, B, T, lambda, large-sample df and interval, Barnard-Rubin df and interval, width ratio, and the interval with the factor 2 |
| `d13_large_sample_df.csv` | Claim statuses of the decisive comparisons of C1 to C5 (D.13, own intervals) with Barnard-Rubin and with large-sample degrees of freedom, and the number of comparisons whose status differs |
| `rubin_barnard_rubin.txt`, `sessionInfo.txt` | Printed results; R session information |
