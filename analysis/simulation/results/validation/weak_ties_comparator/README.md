# Weak ties and a conservative comparator for the standard-error multiplier

Planned in [the weak-tie and comparator plan](../../../validation_plan_weak_ties_comparator.md), written before any run of these cells. The rules are the
final defaults of `mlr3autoiml`, with the escalation step of the simulation script after its correction (500
permutations also when the Monte Carlo rule alone keeps a ratio comparison of the tie rule from being supported,
`ratio_mc`; its differences from
the plan's wording and from the package's call are under Deviations from the plan). They were frozen: no rule was
changed after the results.

## Part 1: weak ties

The tied pair X3, X4 at ranks 3 and 4: 20 standard normal predictors, independent except X3 and X4 (correlation .55,
R^2 .30, in WeakA; .71, R^2 .50, in WeakB); b = (1, 0.6, 0.3, 0.3, 0.25, 0, ..., 0); population R^2 .5. Claims X3 over
X4 (O34) and X4 over X3 (O43), both false (an exact tie). XGBoost at n = 1,000 and 5,000; 300 replications per cell.
The pair's PFI was about 0.17, 2.4 to 3.0 times the standard deviation of its estimate at n = 1,000 and 5.8 to 6.6
times at n = 5,000.

| Cell | O34 | O43 | Contradicted | Without the tie rule | Variance ratio of X3 - 2 X4 |
|---|---|---|---|---|---|
| WeakA, XGBoost n = 1,000 | 0 [0, .013] | 0 [0, .013] | 0; 0 | .003; 0 | .216 [.187, .256] |
| WeakA, XGBoost n = 5,000 | 0 [0, .013] | 0 [0, .013] | 0; 0 | .017; .010 | .129 [.109, .156] |
| WeakB, XGBoost n = 1,000 | .010 [.003, .029] | .007 [.002, .024] | .007; .010 | .033; .030 | .122 [.105, .146] |
| WeakB, XGBoost n = 5,000 | 0 [0, .013] | 0 [0, .013] | 0; 0 | .050; .040 | .086 [.075, .103] |

- All 8 false claims at or below .025. In every analysis, the pair had sample R^2 >= .16.
- "Without the tie rule": met with the comparison within the pair decided by its own interval, the standard error
  tripled. Escalation to 500 permutations by the script's step: .68 (WeakA, 1,000), .90 (WeakA, 5,000), .82 (WeakB,
  1,000), .96 (WeakB, 5,000); under the package's call 0, 0, .017, and 0, with the same shares met and contradicted
  (Deviations from the plan).
- Verification against the package (replications 1 and 2 of every cell, with and without the Monte Carlo rule): 192
  of 192 statuses agreed (`ood_verification.csv`).

## Part 2: conservative comparator for the multiplier

The conservative Z test of Nadeau and Bengio (2003), adapted to PFI comparisons, as a comparator (not a rule). Per
analysis: J = 15 random splits into halves; in each half, 10-fold cross-validation and PFI with 20 permutations (no
Monte Carlo rule in the halves); sigma^2 = (1 / (2 J)) sum_j (mu_j1 - mu_j2)^2 for each comparison; interval:
full-sample estimate +/- 1.96 sigma, with the smallest relevant difference and the status rules of the defaults and no
factor. The full-sample analyses are those of the original cells (paired: same samples, folds, fits, and
permutations); only the half splits are new.

| Cell | Claim | Analyses | Defaults | Comparator |
|---|---|---|---|---|
| P, XGBoost n = 1,000 | relies mainly on X1 and X3 (boundary) | 300 | .017 [.007, .038] (5) | .013 [.005, .034] (4) |
| P, XGBoost n = 5,000 | relies mainly on X1 and X3 (boundary) | 200 | **.130 [.090, .184] (26), exceeds** | .010 [.003, .036] (2) |
| Lead, XGBoost n = 5,000 | X1 over X2 and X1 the most important (true) | 300 | power .813 [.765, .853] | power .613 [.557, .667] |
| Lead, XGBoost n = 5,000 | the reversed claims (false) | 300 | 0 [0, .013]; contradicted .570 | 0 [0, .013]; contradicted .610 |

Implied factor, sigma over the corrected standard error of the full-sample comparison (median; 10th, 25th, 75th, and
90th percentiles over analyses):

| Cell | Binding comparison X1 - 2 X2 | All comparisons of the claim |
|---|---|---|
| P, XGBoost n = 1,000 | 5.42 (3.36, 4.40, 6.64, 8.51) | 2.59 (1.74, 2.09, 3.26, 4.16) |
| P, XGBoost n = 5,000 | 6.96 (4.52, 5.75, 8.93, 11.07) | 2.87 (1.95, 2.29, 3.60, 4.73) |
| Lead, XGBoost n = 5,000 | 4.54 (3.25, 3.78, 5.83, 7.20) | 3.61 (2.14, 2.79, 4.70, 6.34); the two ratio comparisons |

- The comparator keeps the boundary claim of P at or below .025 at both n, where the defaults exceed .025 at n = 5,000
  (in the same 200 analyses .130; in all 300 analyses of the original cell .123 [.091, .165]). Its multiplier adapts:
  about 2.6 to 2.9 times the corrected standard error over all comparisons, close to the factors of the interval rule,
  and 4.5 to 7 times for the comparison of a correlated pair, where the corrected standard error falls short most.
  These are ratios of standard errors (sigma over the corrected standard error). Multiplied by 1.96 / t(.975, 9) =
  1.96 / 2.26 = 0.87, they are in the units of the interval rule's factor: 2.2 to 2.5 over all comparisons of P's
  claim, 4.7 and 6.0 for the binding comparison of P, and 3.9 at the lead.
- Cost: power at Lead .613 against .813 for the defaults (-.20), and 31 cross-validations per analysis, 30 of them on
  half-samples: 39, 323, and 117 seconds per analysis with the comparator, the full-sample analysis included (P at
  1,000 and 5,000; Lead with the PFI of X1 and X2 only in the halves). The runtimes of the original cells
  (`ood_runtime.csv` of their folders) record one worker for every cell, so they do not give a comparable time per
  analysis for the defaults alone.
- The defaults' share contradicted of Lead's reversed claims, .570, comes from the script's escalation step: its
  exception computes no further permutations once a reversed claim's own comparison is contradicted precisely, so the
  ratio decision stays open where the ratio comparison of the true direction fails the Monte Carlo rule. Under the
  call of `mlr3autoiml`, which escalates these analyses, the defaults contradicted .803 of the reversed order
  claims and .810 of the reversed top-1 claims, more than the comparator (.610), and their power was .803 [.755,
  .844] (`../tie_rule_validation/corrected_escalation/escalation_package_call.csv`).
- Pairing: the full-sample analyses equal those of the original cells (checked per analysis), except 3 of the 300 P
  analyses at n = 1,000, where the stored cell, run under the earlier uniform factor, had not escalated to 500
  permutations; the current rules escalate them, and none is met either way (5 of 300 met, as reported).

## Deviations from the plan

None in the designs, claims, learners, sample sizes, replications, seeds, or measures. The weak pair's PFI was about
0.17 (the plan expected about 0.13), 2.4 to 3.0 times its sampling standard deviation at n = 1,000 (plan: about twice)
and 5.8 to 6.6 times at n = 5,000 (plan: four to five times).

The escalation step deviates from the plan's wording and from the package's call. The cells ran with the simulation
script's step after its correction, which was made after the results of `../../../validation_plan_tie_rule.md` and
before these runs (`../tie_rule_validation/README.md`). That step calls for 500 permutations per fold when (i) a
comparison of the claim fails the Monte Carlo rule, including the claim's own comparison within the pair, which
decides nothing under the tie rule, or (ii) a ratio comparison of the tie rule would be supported but is open only by
the Monte Carlo rule, and for none when a precise comparison of the claim already contradicts its content.
`mlr3autoiml` calls for them only on deciding comparisons, within a pair through (ii) (flag `ratio_mc`). The plan
describes the Monte Carlo rule as calling for 500 permutations "also when only a ratio comparison of the tie rule fails
it", which also covers a ratio comparison that fails the Monte Carlo rule and falls short of support. Consequences
(`escalation_sensitivity.R`, with the definitions of `../tie_rule_validation/README.md`):

- Against the plan's wording (`escalation_sensitivity.csv`): per cell and claim, 4 to 18 analyses were not escalated
  although the ratio comparison failed the Monte Carlo rule and fell short of support with 20 permutations. One lay
  near support (closeness of at least .7: WeakA at n = 1,000, X4 over X3, closeness .7 to .8), none in the other cells.
  The expected additional false claims met are at most 0.06 of 300 analyses (WeakA at n = 1,000, X4 over X3), and the
  upper bound, all such analyses, is at most 18 of 300 (.060).
- Against the package's call (`escalation_package_call.csv`): the package would escalate 5 analyses of each claim in
  WeakB at n = 1,000 and none in the other cells. The 3 and 2 claims met there are among them: their ratio comparisons
  were held back only by the Monte Carlo rule, so both steps escalate them. The shares met and contradicted are the
  same under both.

## Files

| File | Content |
|---|---|
| `weak_ties_claims.csv`, `weak_ties_comparisons.csv`, `weak_ties_verification.csv` | Weak ties: per cell and claim (shares met with Wilson intervals, class, contradicted, met without the tie rule, escalation), the comparisons with variance ratios, and the verification (from `tie_rule_validation_summary.R --prefix=weak_ties`) |
| `ood_*.csv`, `sessionInfo*.txt` | The tables of `out_of_design_simulation.R` for the four weak-tie cells and its verification |
| `escalation_sensitivity.csv`, `escalation_package_call.csv`, `sessionInfo_escalation_sensitivity.txt` | The escalation step of the four weak-tie cells against the plan's wording and against the package's call (`escalation_sensitivity.R`; columns as in `../tie_rule_validation/README.md`) |
| `comparator_claims.csv` | Comparator: per cell and claim, met by the defaults and by the comparator in the same analyses (Wilson intervals, classes, power), contradicted, and the seconds per analysis |
| `comparator_factors.csv` | Implied factor (median and quantiles) for the binding comparison and for all comparisons of the claim |

## Reproducing this study

The [simulation driver](../../../run_simulations.R)
uses mlr3autoiml 0.4.1. From the analysis repository root, run the following commands in separate modes.

```sh
Rscript analysis/simulation/run_simulations.R --mode=summary --work-dir=../simulation-runs
Rscript analysis/simulation/run_simulations.R --mode=verify --work-dir=../simulation-runs
Rscript analysis/simulation/run_simulations.R --mode=full --work-dir=../simulation-runs --workers=4
```

The full run uses the corrected simulation schedule and creates both caches required by
`escalation_sensitivity.R`. The [simulation guide](../../../README.md) explains the separate output directories.
The runtimes below describe the original runs.

`escalation_sensitivity.R` writes the tables of both validations (here and in
`../tie_rule_validation/corrected_escalation/`); it needs both caches, because its conversion shares pool the cells
with the same learner and n.

Runtime: weak ties 1.5 minutes per cell at n = 1,000 and 10.7 minutes at n = 5,000 (3 workers); comparator, P at
n = 1,000 1.6 hours (2 workers), P at n = 5,000 about 3.1 hours (two processes with 3 workers, 100 replications each),
Lead 2.5 hours (4 workers).
