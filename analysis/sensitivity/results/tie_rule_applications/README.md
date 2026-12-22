# The tie rule in the applications

Written by `analysis/sensitivity/tie_rule_applications.R` from stored fold-level aggregates of the SHILD, K1, and PISA
analyses (no data, no refitting); the stored results of those analyses are unchanged. The rule is that of
`analysis/shared/interval_rule.R` (`.tie_rule()`, `.tie_rule_applies()`, `.tie_rule_status()`).

## Running

```sh
Rscript analysis/sensitivity/tie_rule_applications.R                    # final rule (default, --tie-rule=ratio)
Rscript analysis/sensitivity/tie_rule_applications.R --tie-rule=open    # leave covered orders open, to tie_rule_applications_open/
```

Run from the repository root; about 20 seconds on one core. Every output reports all three rules side by side; the
option sets the column `status_selected` and the output folder.

The published K1 aggregates support a conservative bound for two comparisons. A fresh
`analysis/sensitivity/khan_k1_brier.R` run also writes the underlying fold values. To use them,
pass `--k1-fold-file=analysis/sensitivity/results/khan_k1_brier_fold_pfi.csv`. The resulting
sensitivity analysis has its own output directory with the suffix `_k1_exact`.

## Rules

- Covered comparisons: a comparison without a ratio margin of at least 2 (order; top-k, including top-1; the
  applications contain no smaller stated ratio) between two single predictors
  with pairwise R^2 of at least .16 (the R^2 of `analysis/shared/interval_rule.R`). Comparisons with a group and LOCO
  comparisons are not covered (factor 3); cross-fitted intervals are outside both rules.
- `ratio` evaluates PFI(a) − 2 PFI(b) and PFI(b) − 2 PFI(a) with tripled standard errors. Exactly one
  lower limit must clear the margin, and the leading mean PFI must be positive and exceed the other mean.
  A qualifying forward comparison supports the order and a qualifying reverse comparison contradicts it.
  All other cases remain open. The `open` comparison leaves every covered order open, while `none` uses
  the order's own interval with the factor of three.
- Intervals: SHILD and K1, corrected resampled t interval of the fold values with the status of `csdg_check()`; PISA,
  Rubin's rules across the 10 plausible values with the within-imputation standard error multiplied by the factor of
  the interval rule and Barnard-Rubin degrees of freedom (complete-data df 4), with the fold-level interval alongside.
- K1: the published aggregates omit the other items’ fold values. The estimate of self-rated health minus twice an item is
  exact; its standard error lies between the bounds that the stored aggregates allow (from the identity
  Var(A2 - 2X) = 2 Var(A2 - X) - Var(A2) + 2 Var(X)); the conservative interval uses the upper bound, and
  `comparisons.csv` gives the fold-level SD of the item above which the ratio comparison would be open.
- Robustness factor: the largest factor of the standard error at which a supported or contradicted status still holds
  (fold-level intervals in closed form; Rubin intervals by a grid of step 0.001 from 1 to 30 refined by root finding,
  because the Barnard-Rubin degrees of freedom depend on the factor).

## Files

| File | Content |
|---|---|
| `comparisons.csv` | Every covered comparison: application, claim, sample or source, learner, the two predictors, pair R^2, its own interval (factor 3), the forward and reverse ratio intervals (factor 3) and their statuses, the smallest relevant difference, and the status under each rule (`status_none`, `status_open`, `status_ratio`) |
| `claims.csv` | Claims, per-learner statuses, and properties (G2 content, G6a models) under each rule, with the comparisons that are not supported under the final rule |
| `model_agreement.csv` | PISA model agreement (initial learners, complete family as one unit): per learner and unit, how many units it leads and how many lead it (supported comparisons), under each rule |
| `robustness_factors.csv` | For each status that decides a claim or that the final rule changes: pair R^2, whether the pair has R^2 >= .16, the factor of the rule, the interval, and the largest factor at which the status holds (for the decisive open comparisons, the factor below which they would be supported) |
| `tie_rule_applications.txt`, `sessionInfo.txt` | Printed results; R session information |
