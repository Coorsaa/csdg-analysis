# SHILD construct claim: fit in the balanced subsamples, a second baseline, and an effect-size margin

Written by `analysis/shild/construct_margins.R`, which adds checks of measurement and data (G0b) to the construct claim
"XGBoost relies mainly on self-rated health and neuroticism" (the six neuroticism items `D2`, `D4`, `D6`, `D8`, `D10`,
`D16`). The results of `analysis/shild/construct_claim.R` in `analysis/shild/results/round6_construct/` are unchanged.
All files are aggregates (fit indices, parameter estimates, statuses); no respondent-level values or row identifiers are
written.

## Running

```sh
Rscript analysis/shild/construct_margins.R --workers=1
```

Run from the repository root with `lavaan` 0.7-3 and `semTools` 0.5-10. The script reads the SHILD data in
`data/SHILD/archive/` and the configural fits of `analysis/shild/results/round6_construct/outcome_subsamples.csv`, which
it reproduces (same subsamples, seeds, and redraw rule). `--subsamples` (default 100) and `--mode-subsamples` (default
50) set the numbers of balanced subsamples. It takes about 8 minutes with one worker.

## Criteria

Models: `one_factor` (one factor for the six items) and `keying` (the same with a residual covariance between the
reverse-keyed items `D4` and `D10`, the prespecified fallback of criterion c2). Both are fitted with WLSMV on the ordinal
items in the theta parameterization with the identification of Wu and Estabrook (2016). Structure (c2): supported if
scaled CFI is at least .95, SRMR at most .08, and RMSEA and the upper limit of its 90% interval at most .08; contradicted
if CFI or SRMR misses its limit or the lower limit of the RMSEA interval exceeds .08; open otherwise. Invariance steps:
supported if scaled CFI falls by at most .010 and scaled RMSEA rises by at most .015 against the preceding step,
contradicted if both limits are exceeded, open otherwise. Effect-size margin for (c3): the intercept shift of an item's
latent response beyond the factor among the dissatisfied, in standard deviations of that latent response among the
satisfied, in the full analytic sample. Anchors are selected sequentially: starting from the scalar model, the item whose
freed intercept shows the largest absolute shift is freed if its 95% interval lies beyond 0.20 SD in absolute value, and
this repeats until no constrained item does; each item's shift is then estimated with the other items as anchors. (c3)
is contradicted if an item's shift exceeds 0.20 SD with its 95% interval, supported if every item's interval lies within
plus or minus 0.20 SD, and open otherwise.

## Files

| File | Content |
|---|---|
| `outcome_subsamples_two_baselines.csv` | Each of the 100 balanced subsamples of the outcome comparison (1,022 dissatisfied and 1,022 satisfied respondents) for both models and the steps configural, thresholds, metric, scalar: `n`, `converged`, `chisq_scaled`, `df`, `cfi`, `tli`, `rmsea` with `rmsea_lower` and `rmsea_upper` (90% interval), `srmr`, `delta_cfi` and `delta_rmsea` (change against the step in `versus`), `step_status`, and `structure_status` (configural rows, criterion c2) |
| `outcome_subsample_summary.csv` | Per model and step over the subsamples: medians of the fit indices, the range of RMSEA and the shares of subsamples in which the configural model is supported or contradicted under c2 (configural rows); medians of `delta_cfi` and `delta_rmsea`, the shares of subsamples meeting both limits or exceeding both, and the step status from the medians (other rows) |
| `outcome_full_sample.csv` | The same steps for both models in the full analytic sample (16,935 respondents with complete item data) |
| `intercept_shifts_one_at_a_time.csv` | Per model and item, the shift with only that item's intercept free: `shift_sd`, `se_sd`, `lower` and `upper` (95% interval), `shift_factor_sd` (difference implied by the factor mean), `factor_mean_dissatisfied` |
| `intercept_shifts_sequential_path.csv` | The sequential selection: per model and `round`, the items freed before, the item with the largest shift, its estimate and interval, and whether the interval lies beyond the margin |
| `intercept_shifts_final.csv` | Per model and item, the shift with the selected items freed (`freed_items`) and the item itself free, with interval and `status` (beyond the margin, within the margin, open) |
| `margin_verdict.csv` | Per model: the margin, the items beyond it, the items open, and the status of c3 |
| `mode_invariance.csv` | Invariance across the two modes of data collection: full analytic sample for both models, and the summary of 50 balanced subsamples (3,311 respondents per mode) for the keying model |
| `mode_subsamples.csv` | Each balanced mode subsample: fit indices and statuses per step |
| `group_sizes.csv` | Respondents with complete item data per outcome class and mode |
| `reproduction_check.csv` | Largest absolute difference between the configural fits of the one-factor model and those stored by `construct_claim.R` |
| `construct_margins.txt`, `sessionInfo.txt` | Printed results; R session information |
