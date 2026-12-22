# SHILD: a claim that names a construct

Written by `analysis/shild/construct_claim.R`. The script assesses the construct reading of Statement (a), "XGBoost
relies mainly on self-rated health and neuroticism," with neuroticism measured by the six neuroticism items among the
27 predictors (`D2`, `D4`, `D6`, `D8`, `D10`, `D16`), permuted jointly. All files are aggregates over items, groups,
folds, subsamples, or models; no respondent-level values, fitted models, or row identifiers are written.

## Running

```sh
Rscript analysis/shild/construct_claim.R --part=all --workers=2
```

Run the script from the repository root with `mlr3autoiml` 0.4.1. The original estimates used
`lavaan` 0.7-3 and `semTools` 0.5-10. The parts are
`--part=psychometrics` (the personality battery, factor models, omega, measurement invariance, intercept shifts),
`--part=pfi` (held-out PFI of XGBoost and the properties of the claim), `--part=comparisons` (the 40 margins
recomputed from `pfi_fold.csv` and `pfi_fold_precise.csv`, in seconds), and `--part=record` (the claim record from the
tables of the other parts); `--part=all` runs psychometrics, pfi, and record in this order. `--bootstrap` (default 500) and
`--subsamples` (default 100) set the number of bootstrap resamples for omega and of balanced subsamples. The script reads
the SHILD data and the data dictionary in `data/SHILD/archive/`, checks the folds against the stored fold assignment in
`paper_artifacts/current/shild/private/tables/`, and checks the single-item PFI against
`analysis/shild/results/package_check/importance_xgboost.csv` (same fits, folds, and permutation seeds). It takes about
15 minutes with the two main parts run side by side on one worker each.

`--part=latent` (not part of `--part=all`) assesses the same claim with neuroticism entered as one latent-variable
predictor: in each training fold, the keying model is fitted to the training rows, the six items are replaced by one EAP
factor score, and XGBoost is refitted; it also reports the held-out log loss of this model against the item model, the
residual polychoric correlations of the keying model, and a MIMIC check of the direct effects of the outcome on `D2`
and `D16`. Its results and their description are in `analysis/shild/results/round6_construct_latent/`; the files of this
folder are unchanged by it.

## Criteria

The criteria were fixed before the script was first run. Measurement and data (G0b) is supported if (a) wording,
response format, scoring, and recoding are documented; (b) outcome coding and population are documented; (c) the items
are documented indicators of neuroticism (c1), a one-factor model fits (c2: scaled CFI at least .95, SRMR at most .08,
RMSEA and the upper limit of its 90% interval at most .08; WLSMV on polychoric correlations), and the items relate to
the outcome only through their common factor (c3: scalar invariance across satisfied and dissatisfied respondents,
judged on the medians of 100 balanced subsamples); (d) categorical omega is at least .70 (95% bootstrap interval, 500
resamples); and (e) metric invariance holds across sex and across the age groups 16-34, 35-49, and 50-64. An invariance
step is supported if scaled CFI falls by at most .010 and scaled RMSEA rises by at most .015 against the preceding model,
contradicted if both limits are exceeded, and open otherwise. Procedure (G2): each of self-rated health (`A2`) and the
neuroticism group has, on average over the 10 folds, at least twice the PFI of each of the 20 other items; the corrected
resampled t interval of each margin (named unit minus twice the other item), with the standard error doubled (tripled
if the item and `A2` or a member of the group predict each other with a pairwise R^2 of at least .16;
`--interval-factor=uniform` doubles it for every margin, as the criterion was first fixed), lies above the smallest
relevant difference (1% of the improvement of XGBoost over the model without predictors, 0.00106),
and the mean lies beyond Monte Carlo error; each mean PFI reaches the minimum importance (also 0.00106) beyond Monte
Carlo error. If a Monte Carlo standard error exceeds one tenth of the doubled sampling standard error, the units whose
Monte Carlo variance dominates that estimate are permuted 500 times per fold and the properties are evaluated again.
Stability (G5): with the two leading units selected anew in each fold, `A2` and the group lead with the factor 2 in at
least 9 of 10 folds.

## Files

Fit indices. `psychometric_models.csv`, `invariance.csv`, and `outcome_subsamples.csv` share these columns: `model`
(`neuroticism_6`: one factor for the six items; `neuroticism_6_keying`: the same with a residual covariance between the
reverse-keyed items `D4` and `D10`; `neuroticism_8`: all eight neuroticism items of the battery; `conscientiousness_3`:
the three conscientiousness items among the predictors), `grouping`, `step`, `n` (respondents with complete item data),
`n_groups`, `converged`, `chisq_scaled`, `df`, `pvalue_scaled`, `cfi` and `tli` (scaled), `rmsea` (scaled) with
`rmsea_lower` and `rmsea_upper` (90% interval), `srmr`, and `cfi_robust` and `rmsea_robust` (where lavaan reports them).
Invariance rows add `delta_cfi` and `delta_rmsea` (change against the model named in `versus`) and `step_status`.

| File | Content |
|---|---|
| `battery_items.csv` | The personality battery `D1`-`D17`: `trait`, `bfi_item` (position of the item in the Big Five Inventory), `reverse_keyed`, `label` (English label of the data dictionary), `predictor` (among the 27 predictors), `n_valid` and `n_missing` (codes 1-5 and other codes in the analytic sample), `share_always` to `share_never` (shares of the five response categories) |
| `polychoric_neuroticism.csv` | Polychoric correlations of the six neuroticism items (scored so that higher values mean more neuroticism) |
| `psychometric_models.csv` | Single-group factor models with the fit indices above and `structure_status` (criterion c2: supported if every limit is met, contradicted if CFI or SRMR misses its limit or the lower limit of the RMSEA interval exceeds .08, open otherwise; the three-item model has no degrees of freedom) |
| `psychometric_loadings.csv` | Standardized loadings (`std_loading`, `se`) per `model`, `factor`, and `item` |
| `psychometric_keying_covariance.csv` | Standardized residual covariance of `D4` and `D10` in `neuroticism_6_keying` (`std_estimate`, `se`) |
| `reliability.csv` | `coefficient` (categorical omega for the observed sum score, Green & Yang, 2009; omega of the latent responses; coefficient alpha), `estimate`, `lower` and `upper` (95% percentile bootstrap interval, only for the decisive row), `n_bootstrap` (converged resamples), `decisive` (the coefficient that decides criterion d) |
| `invariance.csv` | Invariance steps (configural, thresholds, metric, scalar; strict for the outcome) of `neuroticism_6` across `sex`, `age_group`, `mode` (the two modes of data collection), and `outcome` in the full analytic sample (`sample`); for the outcome also the summary of the balanced subsamples per step: `n_subsamples`, `n_per_subsample` (respondents in both classes), `median_cfi`, `median_rmsea`, `delta_cfi` and `delta_rmsea` (medians), their 5% and 95% quantiles (`delta_cfi_q05` to `delta_rmsea_q95`), `share_steps_meeting_criteria`, `share_steps_violating_both`, `n_failed` (subsamples whose models failed), `max_attempts` |
| `invariance_group_sizes.csv` | Respondents with complete item data per `grouping` and `group` |
| `outcome_subsamples.csv` | Each of the 100 balanced subsamples (all dissatisfied respondents with complete item data and as many satisfied respondents drawn at random): `subsample`, `attempts` (draws until every response category of every item occurs in both classes), `failed`, and the fit indices of each invariance step |
| `outcome_intercept_shifts.csv` | Per item, the partial scalar model with that item's intercept free among the dissatisfied (theta parameterization): `std_loading_satisfied`, `factor_mean_dissatisfied` (factor mean of the dissatisfied; satisfied mean 0 and variance 1), `shift_factor_sd` (difference in the item's latent response implied by the factor mean), `shift_dif_sd` and `shift_dif_se_sd` (difference beyond the factor and its standard error), all in standard deviations of the latent response among the satisfied; `cfi`, `rmsea`, their changes against the full scalar model, and `factor_mean_dissatisfied_scalar` (factor mean under the full scalar model) |
| `pfi_fold.csv` | Held-out PFI per `fold` and `unit` (the 27 items singly; `neuroticism`, the six items jointly; `neuroticism_without_D2`; `conscientiousness`, `D11`, `D15`, `D17` jointly): `pfi`, `mc_se` (Monte Carlo standard error), `n_permutations` (20), `n_assessment` (held-out respondents) |
| `pfi_fold_precise.csv` | The same for `A2`, the neuroticism group, and the 20 other items after the Monte Carlo step, with 500 permutations for the neuroticism group |
| `pfi_summary.csv`, `pfi_summary_precise.csv` | Per unit over the folds: `mean_pfi`, `sd_folds`, `se` (corrected resampled standard error), `lower` and `upper` (95% interval with the standard error doubled), `lower_undoubled` and `upper_undoubled`, `mc_se`, `min_fold`, `max_fold`, `positive_folds`, `relative_to_improvement`, `n_permutations` |
| `claim_comparisons.csv`, `claim_comparisons_precise.csv` | The 40 margins of the claim (`named`: `A2` or `neuroticism`; `other`: one of the 20 other items): `estimate` (mean of named minus twice other), `se`, `se_doubled`, `lower`, `upper`, `lower_undoubled`, `upper_undoubled`, `mc_se`, `mc_threshold` (t quantile times `mc_se`), `precision_ratio` (`mc_se` divided by one tenth of `se_doubled`), `mc_share_named` (share of the Monte Carlo variance from the named unit), `n_permutations_named`, `n_permutations_other`, `status`, `pair_r2` (pairwise R^2 of the other item with `A2`, or its largest with a member of the group), `se_factor` (factor of the standard error in `lower` and `upper`); without and with the Monte Carlo step |
| `claim_minimum_importance.csv`, `claim_minimum_importance_precise.csv` | Mean PFI of `A2` and the group against the minimum importance: `mean_pfi`, `minimum_importance`, `mc_se`, `mc_threshold`, `se_doubled`, `lower`, `upper`, `precision_ratio`, `n_permutations`, `status` |
| `claim_stability.csv`, `claim_stability_precise.csv` | Per fold: the two leading units (`first`, `second`), `largest_other`, the PFI of `A2`, the group, and the largest other item, their ratios to the largest other item, the margins (unit minus twice the largest other item), and `class` (holds, fails, or undecided) |
| `claim_pfi_status.csv` | `stability_status`, `folds_holding`, `precision_rule_triggered`, `units_with_500_permutations`, and the largest precision ratio with 20 permutations (`max_precision_ratio_20`) and after the Monte Carlo step (`max_precision_ratio`) |
| `pfi_context.csv` | Context quantities (`quantity`, `value`): the share of the group's PFI carried by depressiveness (`D2`) alone, over all folds and per fold; the group minus `A2` with its interval and the number of folds with the group larger; held-out log loss of XGBoost and of the model without predictors, the improvement, and the smallest relevant difference |
| `dependence.csv` | Dependence screen: R^2 of each predictor's indicator columns on those of the other 26 items (`r2_other_26`) and, for the group members, on the 21 items outside the group (`r2_outside_group`), with the strongest single partner outside the group (`partner_outside`, `partner_outside_r2`) and `n_complete` |
| `claim_record.csv` | The claim record: `field` (claim, scope, origin, each required property, context, assessment), `criterion`, `observation`, `status` |
| `construct_claim.txt` | Printed claim record |
| `sessionInfo.txt` | R session information |

## Results reported in the article

- The measurement evidence comes from `psychometric_models.csv` and `psychometric_loadings.csv` (one-factor fit and
  loadings), `reliability.csv` (categorical omega with its bootstrap interval, and the omega of the conscientiousness
  items as context), `invariance.csv` (metric invariance across sex and age groups, the full-sample steps across the
  outcome classes, and the balanced-subsample medians with the share of subsamples in which both limits are exceeded),
  and `outcome_intercept_shifts.csv` (the intercept shift of depressiveness beyond the factor, its standard error, and
  the factor-implied shift). The size of the balanced subsamples comes from `outcome_subsamples.csv`; the item wording,
  keying, and response format from `battery_items.csv`.
- The explanation evidence comes from `pfi_summary_precise.csv` (mean PFI of self-rated health and the group, and of the
  largest other item), `claim_comparisons_precise.csv` (the weakest margins with their intervals), `claim_pfi_status.csv`
  (the Monte Carlo ratios before and after the 500-permutation step), `claim_stability_precise.csv` (10 of 10 folds, the
  smallest ratios, and the folds in which the group ranks first), and `dependence.csv` (the R^2 values of the procedure
  property).
- The context comes from `pfi_context.csv` (held-out log losses, the share of the group's PFI carried by depressiveness,
  and the comparison of the group with self-rated health) and `pfi_summary.csv` (the five other neuroticism items
  permuted jointly).
- The statuses and the assessment come from `claim_record.csv`.
