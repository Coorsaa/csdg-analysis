# SHILD construct claim with a latent-variable predictor

Written by `analysis/shild/construct_claim.R --part=latent`. The part assesses "XGBoost relies mainly on self-rated
health and neuroticism" with neuroticism entered as one latent-variable predictor (the default of Table S8 for a
ranking of constructs) in place of the six items `D2`, `D4`, `D6`, `D8`, `D10`, `D16`. The results of the other parts
in `analysis/shild/results/round6_construct/` are unchanged. All files are aggregates over folds, units, item pairs, or
models; no respondent-level values, factor scores, fitted models, or row identifiers are written.

## Running

```sh
Rscript analysis/shild/construct_claim.R --part=latent
```

Run the script from the repository root on one core with `mlr3autoiml` 0.4.1.
The original estimates used `lavaan` 0.7-3 and `semTools` 0.5-10. The script
reads the folds of `paper_artifacts/current/shild/private/tables/shild_fold_assignment.csv` (if present) and, from
`analysis/shild/results/round6_construct/`, the held-out log loss of the item model (`pfi_context.csv`, reproduced by a
refit) and the PFI ranking of the item model (`pfi_summary.csv`, `pfi_summary_precise.csv`).

## Design

In each of the 10 training folds of `--part=pfi`, the keying model of the record (one factor for the six items, residual
covariance between the reverse-keyed items `D4` and `D10`; ordinal items, WLSMV, delta parameterization, factor
variance 1) is fitted to the training rows with complete item data. The six items are replaced, for training and test
rows, by one EAP factor score: the posterior mean of the factor under the fitted model with a standard normal prior,
with the residual covariance of `D4` and `D10` in the likelihood (bivariate normal probabilities of the pair) and missing
items left out of the likelihood (grid integration over -6 to 6 in steps of 0.05). The lavaan default for ordinal items,
empirical Bayes modal (EBM) scores, is reported as a check (`local_fit_summary.csv`). XGBoost with the fixed settings of
Statement (a) is refitted on the score and the 21 other items. The score is the first step of the learner, so the joint
permutation of the six items in held-out PFI permutes the score; folds, fit seed, and permutation seeds are those of
`--part=pfi` (20 permutations per unit and fold; 500 under the Monte Carlo rule). The properties of G2 and G5 are those
of `--part=pfi`, with the score in place of the six-item group; the smallest relevant difference and minimum importance
are 1% of the improvement of the score model. The factor of the interval rule uses the tie-rule R^2 of the score with
the other item, the largest over the 10 fold scores (`score_pair_r2.csv`).

## Files

| File | Content |
|---|---|
| `pfi_fold.csv`, `pfi_fold_precise.csv` | Held-out PFI per `fold` and `unit` in the score model (`neuroticism` = the score; the single items, which for the six neuroticism items act through the score; `neuroticism_without_D2`, `conscientiousness`), without and with the Monte Carlo step: `pfi`, `mc_se`, `n_permutations`, `n_assessment` |
| `pfi_summary.csv`, `pfi_summary_precise.csv` | Per unit over the folds, as in `round6_construct/` |
| `claim_comparisons.csv`, `claim_comparisons_precise.csv` | The 40 margins (`A2` or the score minus twice one of the 20 other items) with interval, factor (`se_factor`), pairwise R^2, Monte Carlo quantities, and `status`, as in `round6_construct/` |
| `claim_minimum_importance.csv`, `claim_minimum_importance_precise.csv` | Mean PFI of `A2` and the score against the minimum importance |
| `claim_stability.csv`, `claim_stability_precise.csv` | Per fold: the two leading units, the largest other item, ratios, margins, and `class` |
| `claim_pfi_status.csv` | Status of stability, folds holding, the Monte Carlo step, the status of the content and minimum-importance properties, and their combination (`assessment_G2_G5`) |
| `latent_context.csv` | Held-out log loss of the score model, the item model, and the model without predictors; improvements; the score model minus the item model with corrected intervals (standard error doubled and undoubled); the PFI of the score against that of the six items in the item model; the share of `D2`; the score minus `A2` |
| `fold_losses.csv` | Held-out log loss per fold of both models and of the model without predictors |
| `added_items_losses.csv` | Context: the score model with `D2`, and with `D2` and `D16`, added as items beside the score (held-out log loss only): mean loss, difference from the item model and from the score model with corrected intervals (standard error doubled), folds worse than the item model, and the share of the gap between the score model and the item model that the added items close |
| `keying_model_folds.csv` | The keying model in each training fold: fit indices, residual covariance and correlation of `D4` and `D10`, loadings, and the residual polychoric correlations above .10 |
| `score_pair_r2.csv` | Tie-rule R^2 of the score with `A2` and each of the 20 other items (largest and smallest over the folds), and the R^2 of the six-item group in the item model |
| `local_fit_residuals.csv`, `local_fit_summary.csv` | Residual polychoric correlations of the keying model and the one-factor model in the analytic sample (16,935 respondents with complete item data): all 15 pairs; counts above .10 and .05, the largest, CRMR, and fit indices; correlations of the EAP score with the EBM score and the sum score |
| `mimic_direct_effects.csv` | MIMIC check (keying model, theta parameterization): direct effects of being dissatisfied on `D2` and `D16` and the path to the factor, per variant of covariates of the factor (and of the two items): estimate, SE, z, p, 95% interval, the effect in SD of the item's latent response given the covariates (`estimate_sd`, `lower_sd`, `upper_sd`), `std_nox`, the status against the margin of 0.20 SD, and fit indices. Covariates: `A2` and the two leading other items of the item model's PFI ranking (`round6_construct/pfi_summary.csv`), then the next two; categorical covariates as indicator columns, levels with fewer than 50 respondents pooled (into the most frequent level if the pool has fewer than 50); complete cases |
| `sessionInfo.txt` | R session information |
