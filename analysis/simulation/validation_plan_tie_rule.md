# Validation of the final tie rule: plan

Written on 2026-11-18 at 05:12 (Central European Time), before any tuning, truth, or replication run of the cells
below. The rules, designs, claims, learners, sample sizes, replications, seeds, measures, and the criterion stay as
written here. Every cell is reported, whatever its result.

## Purpose

An out-of-sample check of the final tie rule of `mlr3autoiml` 0.3.1, in designs, pair correlations, claims, and seeds
that set no rule. The rule under check: within a pair of predictors whose pairwise R^2 in the analysis data is at least
.16, a comparison without a ratio margin of at least 2 is decided by the twofold ratio comparisons, PFI(first) minus
twice PFI(second) and the mirrored comparison, each judged with the standard error tripled: supported if the first is
supported, contradicted if the mirrored one is supported, and open otherwise. The other defaults are unchanged: the
interval rule (standard error doubled, or tripled for a pair with R^2 >= .16), the smallest relevant difference (1% of
the improvement), differences beyond Monte Carlo error, the Monte Carlo rule (500 permutations per fold when the Monte
Carlo standard error exceeds one tenth of the doubled standard error), the minimum importance, and stability in 9 of
10 folds. No learner has an L1 penalty, so the default for sparse learners is not involved. The earlier evidence for
the rule came from reruns of the cells that prompted it, and no earlier simulation contained top-k claims; this check
adds top-1 claims.

## Commitment

The rules are frozen. Whatever the results, no rule is changed. Every cell and claim is reported; a share of false
claims met above .025 is reported as a limitation, with its Wilson 95% interval.

## Designs

All designs have 20 standard normal predictors (the number of predictors in every design of
`out_of_design_simulation.R`), independent except the pair X1 and X2, and a continuous outcome y = Xb + e with
population R^2 .5 (error standard deviation from b'Sb).

- **TieA:** correlation of X1 and X2 .55 (R^2 .3025); b = (1, 1, 0.5, 0.25, 0.25, 0, ..., 0). X1 and X2 are
  exchangeable, so their learner-level PFI are equal at every training size (an exact tie by symmetry; no truth runs).
- **TieB:** as TieA with correlation .71 (R^2 .5041).
- **Lead:** as TieA (correlation .55) with b = (b1, 1, 0.5, 0.25, 0.25, 0, ..., 0), where b1 is tuned for each learner
  and n so that the learner's PFI(X1) is three times its PFI(X2) at the training size of a fit (900 or 4,500 cases):
  four secant steps on log(ratio) against log(b1), starting from the least-squares value sqrt(3), with common random
  numbers across steps (300 random-forest or 500 XGBoost fits per step, each evaluated on 20,000 new cases, as in the
  tuning of the earlier designs). The error standard deviation is fixed at its value for b1 = sqrt(3).

## Claims

Fixed claims, stated without selection, with the wording "under marginal permutation":

- O12: the learner relies more on X1 than on X2 (order claim; ratio margin 1).
- O21: the learner relies more on X2 than on X1.
- T1: X1 is the most important predictor (top-1 claim: X1 against each of the 19 other predictors; within the pair,
  the tie rule decides the comparison of X1 with X2).
- T2: X2 is the most important predictor.

Truth: in TieA and TieB all four claims are false (O12 and O21 are exact ties; T1 and T2 fail through the tie with the
other member of the pair). In Lead, O12 and T1 are true (true ratio 3; the truth runs confirm that PFI(X1) exceeds the
PFI of every other predictor) and O21 and T2 are false (true ratio 1/3).

## Learners, sample sizes, cells

- XGBoost (100 rounds, maximum depth 3, learning rate 0.1, squared error, one thread) at n = 1,000 and 5,000.
- Random forest (ranger: 500 trees, mtry 4, minimum node size 5) at n = 1,000.
- 10-fold cross-validation; PFI with 20 permutations per fold and predictor, 500 when the Monte Carlo rule calls for
  them (as in the earlier out-of-design cells).
- Cells (9; indices 61 to 69): TieA, TieB, and Lead, each with the random forest at n = 1,000, XGBoost at n = 1,000,
  and XGBoost at n = 5,000. No cell is dropped.

## Replications and seeds

300 replications per cell. All seeds are new: the earlier runs of the simulation scripts used seeds below 8.8e8 and
the fold seeds of the workflow simulation between 1.5e9 and 1.72e9; every seed of this plan lies between 9.2e8 and
1.01e9. With s0 = 20261118, design d (1 TieA, 2 TieB, 3 Lead), sample-size index m (1 for n = 1,000, 2 for
n = 5,000), learner index L (1 random forest, 3 XGBoost), and replication r:

- samples (predictors, errors, folds): s0 + 9e8 + 1e6 d + 1e5 m + r, shared by the learners of a design and n;
- fits and permutations: s0 + 9.1e8 + 1e7 L + 1e6 d + 1e5 m + 100 r, with fold k adding k for the fit and 1000 k for
  the permutations (as in the script);
- truth runs of Lead: s0 + 9.7e8 + 1e6 L + 1e5 m + f for fit f;
- tuning of Lead: s0 + 9.8e8 + 1e6 L + 1e5 m + f for fit f, the same in every step;
- the bootstrap of the aggregation uses the bootstrap seed of the script, as for every earlier cell.

## Estimands and truth

The learner-level PFI at the training size of a fit (900 or 4,500 cases), as in the earlier out-of-design designs. In
TieA and TieB the ties are exact by symmetry. In Lead the truth runs (600 random-forest or 1,000 XGBoost fits, each
evaluated on 20,000 new cases) give the PFI of X1 to X6 (X6 stands for the 15 predictors without effect) and the true
ratio PFI(X1) / PFI(X2).

## Measures

Per cell and claim:

- the share met by the defaults with the final tie rule, with its Wilson 95% interval;
- for the false claims, the class by the criterion of the earlier validation: at or below .025; above .025 with a
  Wilson lower limit at most .025 ("above, within Monte Carlo error"); or above with the lower limit above .025
  ("exceeds");
- the share contradicted: the ratio decision contradicts the comparison within the pair (the mirrored ratio
  comparison is supported), with its Wilson interval;
- the variance ratio of the ratio comparison: the mean corrected variance over the empirical variance of PFI(X1) minus
  twice PFI(X2) (and of the mirrored comparison) across the 300 analyses, with its bootstrap 95% interval;
- for the true claims (Lead, O12 and T1), the share met (power), with its Wilson interval;
- also reported: the share of analyses with sample R^2 >= .16 in the pair, the share escalated to 500 permutations,
  and the share met with the comparison decided by its own interval (no tie rule), for reference.

## Verification

Replications 1 and 2 of every cell are analyzed with the package (`csdg_fit()`, `csdg_importance()` with 20
permutations, `claim_order()`, `claim_top_k()`, and `csdg_check()` with `dependence_scope = "no_ratio"`,
`dependence_r2 = 0.16`, and `tie_decision = "ratio"`, with and without the Monte Carlo rule), and the statuses of
content, minimum importance, stability, and the assessment are compared with those of the script.

## Analysis code

The existing `out_of_design_simulation.R`, with these additions (the earlier designs, claims, and seeds are not
changed):

1. the designs TieA, TieB, and Lead (correlation, effects, error standard deviation), their seeds, and the nine cells;
2. top-1 claims, as claim kind "top_k" in `check_claim()` of `workflow_simulation_round6.R`, whose rules the
   out-of-design script uses: comparisons of the named predictor with every other predictor at factor 1, each decided
   by its own interval or, within a pair with R^2 >= .16, by the ratio decision; the minimum importance of the named
   predictor; stability when the named predictor has the largest PFI in the fold (as `claim_top_k()`); the branches
   for relies-mainly and order claims are unchanged;
3. the tuning target of Lead (PFI(X1) / PFI(X2) = 3) and its truth runs; no truth runs for the tie designs;
4. in the aggregation, the true margins of the new designs, the decision within the pair for top-1 claims, and a
   summary script that writes the tables of this check to `results/validation/tie_rule_validation/`;
5. the verification mode for top-1 claims (`claim_top_k()`).

Caches stay outside the repository. Runtime, every cell's result, and any deviation from this plan are reported with
the results.
