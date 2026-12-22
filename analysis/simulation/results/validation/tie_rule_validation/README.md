# Validation of the final tie rule

An out-of-sample check of the final tie rule of `mlr3autoiml`, planned in [the tie-rule plan](../../../validation_plan_tie_rule.md)
(written before any tuning, truth, or replication run). Within a pair of predictors with pairwise R^2 >= .16 in the
analysis data, a comparison without a ratio margin of at least 2 is decided by the twofold ratio comparisons with the
standard error tripled (supported, contradicted, or open). The designs, pair correlations, claims, and seeds set no
rule, and the rules were not changed after the results.

## Design

- 20 standard normal predictors, independent except X1 and X2; y = Xb + e; error standard deviation for a population
  R^2 of .5.
- TieA: correlation of X1 and X2 .55 (R^2 .30), b = (1, 1, 0.5, 0.25, 0.25, 0, ..., 0); an exact tie of X1 and X2.
- TieB: as TieA with correlation .71 (R^2 .50).
- Lead: as TieA with b1 tuned so that the learner's PFI(X1) is three times its PFI(X2) at the training size of a fit
  (b1 = 2.232 for the random forest, 1.695 for XGBoost at n = 1,000, 1.655 at n = 5,000; true ratios 3.00, 3.04, and
  2.98). The error standard deviation is that of b1 = sqrt(3), so the population R^2 is .58 for the random forest
  and .49 for XGBoost.
- Claims: X1 over X2 (O12), X2 over X1 (O21), X1 the most important predictor (T1, top-1 against the 19 others), and
  X2 the most important predictor (T2). All four are false in TieA and TieB; O12 and T1 are true and O21 and T2 false
  in Lead.
- Learners: XGBoost (100 rounds, maximum depth 3, learning rate 0.1) at n = 1,000 and 5,000; random forest (ranger,
  500 trees, mtry 4, minimum node size 5) at n = 1,000. 10-fold cross-validation, 20 permutations per fold and
  predictor, 500 when the Monte Carlo rule calls for them. 300 replications per cell.

## Results

These are the results as run. The escalation step was corrected after them; the corrected results are in the next
section and in `corrected_escalation/`.

Share met by the defaults with the final tie rule (Wilson 95% interval), 300 analyses per cell:

| Cell | O12 | O21 | T1 | T2 |
|---|---|---|---|---|
| TieA, random forest | 0 [0, .013] | 0 | 0 | 0 |
| TieA, XGBoost n = 1,000 | 0 | 0 | 0 | 0 |
| TieA, XGBoost n = 5,000 | 0 | 0 | 0 | 0 |
| TieB, random forest | 0 | 0 | 0 | 0 |
| TieB, XGBoost n = 1,000 | 0 | 0 | 0 | 0 |
| TieB, XGBoost n = 5,000 | 0 | 0 | 0 | 0 |
| Lead, random forest | power .243 [.198, .295] | 0 | power .243 [.198, .295] | 0 |
| Lead, XGBoost n = 1,000 | power .160 [.123, .206] | 0 | power .160 [.123, .206] | 0 |
| Lead, XGBoost n = 5,000 | power .570 [.513, .625] | 0 | power .570 [.513, .625] | 0 |

- All 30 false claims are at or below .025 (0 of 300 each; Wilson upper limit .013). In the tie designs, the ratio
  decision contradicted no claim. Decided by its own interval with the standard error tripled (no tie rule), the
  comparison within the pair would have let .010 to .043 of the false claims through in TieA and .020 to .133 in TieB
  (XGBoost at n = 1,000 and 5,000: .087 to .133).
- In Lead, the ratio decision supported the true claims in .243, .160, and .570 of the analyses and contradicted the
  false reversed claims in the same analyses. Without the tie rule, the true claims were met in .990, .877, and 1 of
  the analyses: the ratio decision costs power for a true ratio of 3.
- Variance ratio (mean corrected variance / empirical variance) of the ratio comparison X1 - 2 X2: .06 to .20 in the
  tie designs and .11 to .24 in Lead; of X1 - X2: .035 to .14 in the tie designs. In every analysis the pair had sample
  R^2 >= .16.
- Verification against the package (replications 1 and 2 of every cell, with and without the Monte Carlo rule, at
  fixed numbers of permutations; the four claims and an order claim outside the pair, `O_far`): 720 of 720 statuses
  agreed (content, minimum importance, stability, assessment), including supported and contradicted ratio decisions
  in Lead. This verification did not exercise the escalation step (next section).

## Correction of the escalation step (made after the results)

The Monte Carlo rule calls for 500 permutations per fold when a decisive comparison fails it. In the script, the call
came only from a claim's own comparisons: a ratio comparison of the tie rule that the Monte Carlo rule alone kept from
being supported left the claim open with 20 permutations, whereas the package flags such a comparison (`ratio_mc`) and
calls for 500 permutations. The trigger now also fires then (in `check_claim()` of `workflow_simulation_round6.R`); the
exception is kept (no further permutations when a precise comparison already contradicts the content). Nothing else
changed.

Only the analyses with such a ratio comparison change. They were identified from the stored results (not escalated,
own content not contradicted, ratio decision open with the Monte Carlo rule but supported without it) and recomputed
with the same seeds; two other replications per cell were recomputed as a check and were unchanged. Recomputed
analyses: 23 (Lead, random forest), 16 (Lead, XGBoost n = 1,000), and 74 (Lead, XGBoost n = 5,000); none in TieA or
TieB.

| Cell | As run: O12 and T1 | Corrected: O12 and T1 | Escalated (O12), as run / corrected |
|---|---|---|---|
| Lead, random forest | .243 [.198, .295] | **.313 [.263, .368]** (94/300) | .66 / .74 |
| Lead, XGBoost n = 1,000 | .160 [.123, .206] | **.210 [.168, .260]** (63/300) | .55 / .60 |
| Lead, XGBoost n = 5,000 | .570 [.513, .625] | **.813 [.765, .853]** (244/300) | .50 / .75 |

- Of the recomputed analyses, 21 of 23, 15 of 16, and 73 of 74 were supported after 500 permutations.
- The false claims are unchanged: 0 of 300 in every cell and claim, including TieA and TieB (no analysis there had a
  ratio comparison open only by the Monte Carlo rule).
- The shares contradicted for the reversed claims of Lead are unchanged (.243, .160, .570): a reversed claim's own
  comparison is contradicted precisely, so the kept exception leaves it at 20 permutations, and its ratio decision
  stays open where the ratio comparison is imprecise. The package has no such exception (next section).
- Variance ratios are unchanged (they use the 20-permutation estimates).
- Verification of the escalation step against the package (`verify_escalation.R`; replications 1 and 2 of the three
  Lead cells and two recomputed replications of the random-forest and of the XGBoost cell at n = 1,000, 10 analyses):
  with 20 permutations, the script's trigger from a ratio comparison open only by the Monte Carlo rule agreed with the
  package's flag `ratio_mc` in 40 of 40 claims (24 flagged); with 500 permutations, content, minimum importance,
  stability, and assessment agreed in 160 of 160 statuses (`corrected_escalation/ood_verification_escalation.csv`).

## The escalation step against the plan's wording and the package's call

After the correction, the script calls for 500 permutations per fold when (i) a comparison of the claim fails the
Monte Carlo rule, including the claim's own comparison within the pair, which decides nothing under the tie rule, or
(ii) a ratio comparison of the tie rule would be supported but is open only by the Monte Carlo rule; it calls for none
when a precise comparison of the claim already contradicts its content (the script's exception). `mlr3autoiml`
calls for them only on deciding comparisons: within a pair through (ii) (flag `ratio_mc`, for the ratio comparison or
its mirror), and outside pairs when a deciding comparison fails the Monte Carlo rule (here the comparisons of a top-1
claim with the 18 predictors outside the pair); it has no exception. The plan's wording, 500 permutations whenever the
Monte Carlo standard error exceeds one tenth of the doubled standard error, also covers a ratio comparison that fails
the Monte Carlo rule and falls short of support. `escalation_sensitivity.R` measures both differences from the stored
analyses (`corrected_escalation/escalation_sensitivity.csv` and `corrected_escalation/escalation_package_call.csv`).

**Against the plan's wording.** The ratio comparison that would support a claim is X1 - 2 X2 for O12 and T1 and
X2 - 2 X1 for O21 and T2. Its closeness to support, with 20 permutations, is (estimate - delta) / (3 t se), with delta
the smallest relevant difference (1% of the improvement), t = qt(.975, 9), and se its corrected standard error: the
estimate's distance from delta in half-widths of the interval of the rule, so that closeness 1 is the support
boundary. The comparison is supported when its closeness is at least 1 and its estimate also exceeds its Monte Carlo
threshold, qt(.975, 19) times its Monte Carlo standard error; no comparison short of support had a closeness of 1 or
more. Near support: closeness of at least .7.

| Lead cell | Not escalated, ratio comparison imprecise and short of support | By closeness: < .5, .5 to .7, .7 to .8, .8 to .9, .9 to .95, .95 to 1 | Near support | Expected additional supported | Upper bound |
|---|---|---|---|---|---|
| random forest | 47 | 8, 24, 5, 4, 4, 2 | 15 | 3.7 (.012) | 47 (.157) |
| XGBoost n = 1,000 | 49 | 20, 13, 5, 5, 4, 2 | 16 | 3.6 (.012) | 49 (.163) |
| XGBoost n = 5,000 | 19 | 4, 3, 5, 3, 2, 2 | 12 | 2.5 (.008) | 19 (.063) |

- The counts are the same for O12 and T1 (the same analyses); shares of the 300 analyses in parentheses.
- Expected additional supported comparisons: the count in each closeness bin times the share supported with 500
  permutations among the escalated analyses with the same 20-permutation profile (ratio comparison imprecise and short
  of support, same bin), pooled over the cells with the same learner and n, each analysis and ratio comparison counted
  once. Below closeness .7, no escalated analysis became supported (0 of 1,067, 1,644, and 1,743); from .7 to 1, by
  bin, 1/20, 3/19, 6/15, and 3/5 did (random forest), 1/17, 1/14, 2/5, and 2/3 (XGBoost n = 1,000), and 0/5, 1/2, 0/3,
  and 1/2 (n = 5,000). Pooled over all 13 cells of both validations: 3.4, 3.5, and 2.6. Near support, the escalated
  analyses with the same profile had mean Monte Carlo ratios (Monte Carlo standard error over the doubled standard
  error) of .133, .143, and .118, against .121, .116, and .117 for the non-escalated ones. With more Monte Carlo
  error, 500 permutations shrink the standard error more, so these shares tend to overstate the conversion of the
  non-escalated analyses.
- In all of these analyses, the minimum importance and stability were supported, and for T1 also every comparison
  with a predictor outside the pair (`other_properties_supported`), so each additional supported comparison would be
  an additional met claim: the power at the lead may be understated by about .01 (expected .008 to .012; at most .063
  to .163 if every one of them were supported).
- At the ties, no analysis of TieA or TieB lay near support. Per cell and claim, 1 to 14 analyses were not escalated
  with an imprecise ratio comparison short of support, all with closeness below .5, where no escalated analysis
  became supported: the expected additional false claims met are 0 (upper bound 14 of 300, .047). The reversed claims
  of Lead had 0 to 2 such analyses per cell, all below .5.

**Against the package's call.** Under the package's call, an analysis has its 500-permutation statuses if the call
escalates it and its 20-permutation statuses otherwise. Where the script escalated an analysis that the call would
not, the 20-permutation statuses are recomputed from the stored comparisons: the content exactly, the minimum
importance and stability through bounds, which were conclusive in every analysis with the content supported. Where the
call escalates an analysis that the script did not (its exception), the 500-permutation decision within the pair is
that of another claim of the same analysis that the script escalated (the same permutations); the 65 analyses that no
other claim resolves (T2 at Lead, 21, 22, and 21 per cell, and one T1 in TieA with XGBoost at n = 1,000) were
recomputed with the seeds of the run (`--recompute-dir`), which reproduced every stored status of these analyses and
of one escalated control analysis per cell.

| Lead cell | Claim | Escalated: script / package | Met: as reported | Met: package's call | Contradicted: as reported / package's call |
|---|---|---|---|---|---|
| random forest | O12 | .74 / .30 | .313 [.263, .368] | .270 [.223, .323] | 0 / 0 |
| | T1 | .74 / .43 | .313 [.263, .368] | .283 [.235, .337] | 0 / 0 |
| | O21 | .66 / .30 | 0 | 0 | .243 / .270 |
| | T2 | .67 / .51 | 0 | 0 | .243 / .300 |
| XGBoost n = 1,000 | O12 | .60 / .17 | .210 [.168, .260] | .190 [.150, .238] | 0 / 0 |
| | T1 | .62 / .37 | .210 [.168, .260] | .207 [.165, .256] | 0 / 0 |
| | O21 | .55 / .17 | 0 | 0 | .160 / .190 |
| | T2 | .59 / .42 | 0 | 0 | .160 / .207 |
| XGBoost n = 5,000 | O12 | .75 / .66 | .813 [.765, .853] | .803 [.755, .844] | 0 / 0 |
| | T1 | .75 / .68 | .813 [.765, .853] | .803 [.755, .844] | 0 / 0 |
| | O21 | .50 / .66 | 0 | 0 | .570 / .803 |
| | T2 | .50 / .75 | 0 | 0 | .570 / .810 |

- The script escalated 132, 128, and 26 analyses of O12 that the package would not (94, 77, and 20 of T1); in 13, 6,
  and 3 of them O12 was met with 500 permutations although its ratio comparison fell short of support with 20 (9, 1,
  and 3 for T1). These escalations came from the claim's own comparison X1 - X2, which decides nothing under the tie
  rule. No claim met under the package's call was unmet as reported.
- The reversed claims are contradicted more often under the package's call. The script's exception leaves a reversed
  claim at 20 permutations once its own comparison is contradicted precisely, so its ratio decision stays open where
  the ratio comparison of the true direction, X1 - 2 X2, fails the Monte Carlo rule; the package escalates these
  analyses through `ratio_mc` on that mirrored comparison, and for T2 also through a failing comparison of X2 with a
  predictor outside the pair.
- At the ties, every escalation by the script came from the claims' own comparisons; (ii) never fired. The package
  would escalate none of the order claims and .14 to .34 of the top-1 claims (comparisons with predictors outside the
  pair). Every false claim was met in 0 of 300 analyses under both, and none was contradicted.

## Deviations from the plan

None in the designs, claims, learners, sample sizes, replications, seeds, or measures. Two faults in the new code were
fixed during the runs; neither enters any replication:

1. The start-up check of `out_of_design_simulation.R` (`check_shortcut()`, which compares the loss matrix with direct
   prediction) had no effect value for Lead and stopped the first attempt to run the XGBoost cells before any
   replication. The check now uses b1 = sqrt(3) for Lead.
2. The aggregation stopped on comparisons without a true value (the ratio comparisons of TieA and TieB, which by plan
   have no truth runs). It now leaves their factor needed empty.

Two deviations concern the escalation step:

3. After the results, the escalation step was corrected (section "Correction of the escalation step"): the power at
   the lead rose from .243, .160, and .570 to .313, .210, and .813, and the false claims stayed at 0 of 300.
4. The corrected step still differs from the plan's wording and from the package's call (section "The escalation step
   against the plan's wording and the package's call"). Against the plan's wording, the power at the lead may be
   understated by about .01 (expected .008 to .012), and no false-claim share depends on it. Against the package's
   call, the script's step met the true claims .003 to .043 more often and contradicted the reversed claims .027 to
   .233 (O21) and .047 to .240 (T2) less often; the false claims were met in 0 of 300 analyses under both.

## Files

| File | Content |
|---|---|
| `tie_rule_validation_claims.csv` | Per cell and claim: truth, true margin, share with sample R^2 >= .16 in the pair, share escalated to 500 permutations, met under the final rule with Wilson interval (power for true claims), class of a false claim, contradicted and supported by the ratio decision within the pair, and met with that comparison decided by its own interval |
| `tie_rule_validation_comparisons.csv` | Per cell: X1 - X2, X1 - 2 X2, X2 - 2 X1, and X1 - X3: mean estimate, empirical standard deviation, mean corrected standard error, and variance ratio with bootstrap 95% interval |
| `tie_rule_validation_truth.csv` | Lead: tuned b1, true PFI of X1 to X6, and the true ratio PFI(X1) / PFI(X2) with its Monte Carlo standard error |
| `tie_rule_validation_verification.csv` | Agreement of the script with the package by cell, claim, and property |
| `ood_*.csv` | The tables of `out_of_design_simulation.R` for the nine cells (`ood_claims.csv` with the columns `all_defaults_final_*`, `pair_contradicted_*`, and `pair_supported_*`; `ood_verification.csv` per analysis) |
| `ood_tuning.csv` | Secant steps of the tuning of b1 in Lead |
| `corrected_escalation/` | The same tables with the corrected escalation step (the nine cells, with the recomputed analyses), and `ood_verification_escalation.csv` (verification of the escalation step against the package, `verify_escalation.R`) |
| `corrected_escalation/escalation_sensitivity.csv` | Against the plan's wording (`escalation_sensitivity.R`), per cell and claim: the ratio comparison that would support the claim; analyses escalated by the script's step, with that comparison imprecise, and with it supported with 20 permutations; analyses not escalated although it was imprecise and short of support (`not_escalated_short`, `_rate`; `exempt`: of these, under the script's exception), by closeness bin (`not_escalated_<bin>`), near support (`near_support`; `near_support_cell`: distinct analyses of the cell), with the other properties of the claim supported (`other_properties_supported`), and with the comparison computed with 500 permutations for another claim of the analysis (`observed_500`, `observed_500_supported`); mean Monte Carlo ratios (Monte Carlo standard error over the doubled standard error); the escalated analyses with the same profile and those supported with 500 permutations, pooled over the cells with the same learner and n (`pool_escalated_<bin>`, `pool_supported_500_<bin>`) and over all 13 cells (`all_*`); the expected additional supported comparisons (`expected_additional`, `_rate`; `expected_additional_all_cells`) and the upper bound (`upper_bound`, `_rate`) |
| `corrected_escalation/escalation_package_call.csv` | Against the package's call, per cell and claim: analyses escalated under the script's step and under the package's call (counts and shares), by one of them only (`script_only`, `package_only`, the latter resolved from another claim or recomputed), met and contradicted under both (Wilson 95% intervals), and the claims met under only one of them (`met_script_only`, of these with the ratio comparison short of support with 20 permutations `met_script_only_short_20`; `met_package_only`) |
| `corrected_escalation/sessionInfo_escalation_sensitivity.txt` | Session information of `escalation_sensitivity.R` |
| `ood_runtime.csv`, `sessionInfo.txt`, `sessionInfo_verify.txt` | Minutes per cell (with the workers of its run) and session information |

## Reproducing this study

The [simulation driver](../../../run_simulations.R)
uses mlr3autoiml 0.4.0. From the analysis repository root, run the following commands in separate modes.

```sh
Rscript analysis/simulation/run_simulations.R --mode=summary --work-dir=../simulation-runs
Rscript analysis/simulation/run_simulations.R --mode=verify --work-dir=../simulation-runs
Rscript analysis/simulation/run_simulations.R --mode=full --work-dir=../simulation-runs --workers=4
```

The full run uses the corrected simulation schedule and creates both caches required by
`escalation_sensitivity.R`. The [simulation guide](../../../README.md) explains the separate output directories.
The runtimes below describe the original runs.

Runtime with 3 or 4 workers: tuning 34 minutes, true values 22 minutes, about 85 to 99 minutes per random-forest
cell, 4.5 minutes per XGBoost cell at n = 1,000, and 36 to 54 minutes at n = 5,000. `escalation_sensitivity.R`
(one worker): about 31 minutes, 20 of them for recomputing 22 random-forest analyses; about 1 minute once the
recomputed analyses are in `--recompute-dir`.
