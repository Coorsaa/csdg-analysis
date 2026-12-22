# SHILD construct claim: Holm adjustment, margin sensitivity, and ordinal d_MACS

Written by `analysis/shild/construct_invariance_effects.R` for the construct claim "XGBoost relies mainly on
self-rated health and neuroticism" (Supplement B, criteria c3 and e). The results of `construct_margins.R` and
`construct_group_shifts.R` in `analysis/shild/results/round6_construct_margins/` are unchanged. All files are
aggregates (parameter estimates, effect sizes, observed item means and SDs per outcome class); no respondent-level
values or row identifiers are written.

## Running

```sh
Rscript analysis/shild/construct_invariance_effects.R --part=all     # or --part=holm (no data) or --part=dmacs
```

Run from the repository root. `--part=holm` reads only `round6_construct_margins/` (seconds). `--part=dmacs` reads
the SHILD data in `data/SHILD/archive/`, refits the final partial scalar keying model of criterion (c3) with `lavaan`
0.7-3 and `semTools` 0.5-10 (WLSMV, theta parameterization, identification of Wu and Estabrook, 2016), and checks that
it reproduces the stored latent shifts of `D2` and `D16`; it takes under a minute.

## Rules

- Holm family: the 24 effects that can contradict measurement and data (G0b) for this claim, from the keying model with
  anchors selected sequentially: across the outcome classes (criterion c3) the six intercept shifts and six loading
  differences, and across the two survey modes (criterion e) the same twelve. Sex and the age groups are predictors of
  the learner (context) and are not in the family; `holm_variants.csv` gives the family per grouping and the family
  with the 36 sex and age effects added.
- Per effect, the one-sided test that it lies beyond the margin of 0.20 SD in the direction of its estimate,
  p = 1 - Phi((|est| - 0.20) / SE), at level .025 (the two-sided 95% interval rule), with Holm's step-down procedure.
  The Holm-adjusted inner limit is est -+ z(1 - .025 / (24 - i + 1)) SE at rank i. The adjustment applies to
  "contradicted"; "supported" requires every 95% interval within the margin (an intersection-union rule).
- Margin sensitivity: on a grid of margins from 0.10 to 0.70 SD (step 0.0001), the family's p-values are recomputed and
  (c3) and (e) judged under Holm and without adjustment.
- Ordinal d_MACS (Nye & Drasgow, 2011; signed version: Nye et al., 2019): the model-implied expected item score
  (categories 1 to 5, scored toward neuroticism) of the dissatisfied minus that of the satisfied at the same factor
  value, averaged (signed) or root-mean-squared (unsigned) over the factor distribution of the dissatisfied in the
  fitted model, divided by the pooled within-class SD of the observed item. Intervals: delta method and 5,000 Monte
  Carlo draws from the estimated sampling distribution of the model parameters (the pooled SD treated as fixed).
  The simulation uses the symmetric square root of the covariance matrix so that the signs assigned to
  eigenvectors do not affect the draws.

## Files

| File | Content |
|---|---|
| `holm_invariance_family.csv` | The 24 effects: criterion, grouping, parameter, item, estimate, SE, 95% limits, z and one-sided p beyond the margin, Holm rank, threshold, adjusted p, adjusted inner limit, decision |
| `holm_variants.csv` | Effects beyond the margin under Holm per grouping (12 effects each) and with the sex and age effects added (60) |
| `margin_sensitivity.csv` | For (c3) and (e): the margin below which the criterion is contradicted under Holm and without adjustment, and the margin from which it is supported |
| `one_at_a_time_check.csv` | Intercept shifts with one item free at a time (one-factor and keying models), from `intercept_shifts_one_at_a_time.csv`, with z beyond the margin |
| `dmacs_ordinal.csv` | Signed and unsigned ordinal d_MACS with delta-method and Monte Carlo intervals: `D2` and `D16` in the final model, the four anchors, and the sensitivity model with the studied item's thresholds and loading free |
| `dmacs_margin_translation.csv` | d_MACS of a latent intercept shift of exactly -0.20 and +0.20 SD for `D2` and `D16` |
| `dmacs_item_parameters.csv`, `dmacs_observed_item_moments.csv` | Item parameters per outcome class in the final model; observed item means and SDs per outcome class and pooled |
| `construct_invariance_effects_holm.txt`, `construct_invariance_effects_dmacs.txt`, `sessionInfo.txt` | Printed results; R session information |
