# Validation simulation of the frozen defaults: plan

Fixed on 2026-11-17 at 13:42, before any main run of the cells below. Only tuning and truth runs, which set the
boundary, had run.
From the first main run on, the rule, the cells, the claims, the estimands, the performance measures, the
replications, the seeds, and the criterion stay as written here. Every cell is reported, whatever its result. The plan
is not registered.

## Aims

1. Check the frozen defaults of `mlr3autoiml` 0.3.1 in designs that set no rule. The factor 3 and the cutoff
   R² >= .16 of the interval rule were set on the out-of-design cells D, T, and P at n = 1,000 with equicorrelated
   predictors (Supplement L.4), so their rates there are in-sample.
2. Separate the pairwise correlation of the compared predictors from the general correlation, fill the gap between
   R² .09 and .25, add the random forest with uncorrelated predictors, and vary n.
3. Show how the factor needed and the ratio of corrected to empirical variance change with n.
4. For a fixed total sample, compare one analysis of the whole sample with the two-sample routes.

## The frozen rule

The defaults of `csdg_check()` in `mlr3autoiml` 0.3.1, as implemented in `workflow_simulation_round6.R` and verified
there against the package:

- Content: the two-sided 95% corrected resampled t interval (Nadeau and Bengio, 2003) of each comparison, with its
  standard error doubled (`se_factor = 2`), or tripled (`se_factor_dependent = 3`) for two predictors whose squared
  correlation in the analysis data is at least .16 (`se_factor_r2 = 0.16`). The interval must exceed a smallest
  relevant difference of 1% of the improvement.
- Monte Carlo rule: 20 permutations per fold and predictor. 500 are used when the Monte Carlo standard error of a
  comparison exceeds one tenth of its doubled standard error, unless a precise comparison already contradicts the
  claim.
- Minimum importance: 1% of the improvement.
- Stability: the claim holds in at least 9 of 10 folds; a shortfall leaves stability open.
- Tie rule: `dependence_scope = "order"`, `dependence_r2 = 0.5`. The comparison of an order claim between two
  predictors with R² >= .50 is open unless the interval contradicts it.
- A claim is met if its content, minimum importance, and stability are supported, with measurement and data judged
  supported.

The graded factor is set per comparison from the sample R². In the new designs, the comparisons of one claim can
therefore fall on both sides of .16. The statuses are computed per comparison, and the cells store all comparisons
(`--store-comparisons`).

## Part A: out-of-design designs (`out_of_design_simulation.R`)

Continuous outcome `y = X b + e`, with 20 standard normal predictors and an error variance that gives a population R²
of .5. Squared-error loss, held-out PFI under marginal permutation, and 10-fold cross-validation. Learners with fixed
settings, as in L.4:
- a random forest (ranger: 500 trees, mtry 4, minimum node size 5);
- the lasso (glmnet, `lambda.min` from an inner 10-fold cross-validation);
- XGBoost (100 rounds, maximum depth 3, learning rate 0.1).

### Designs

- **D-type designs:** `b = (1, 1, bC, 0, ..., 0)`, with `bC` tuned per learner, design, and n so that
  PFI(X1) = PFI(X2) = 2 PFI(X3) at the training size of a fit (0.9 n).
  - D0: correlation 0.
  - D35: pairwise correlation .35 (R² .12, below the cutoff).
  - D45: pairwise correlation .45 (R² .20, above it).
  - Dpair: pairwise correlation .5 except X1 and X2, which have correlation .2 (R² .04). The matrix is positive
    definite (smallest eigenvalue .5).
  - D: pairwise correlation .5.
- **T:** `b = (1, 1, 1, 1, 0, ..., 0)`, pairwise correlation .5, except X1 and X2 (correlation .6, R² .36) and X3 and
  X4 (correlation .8, R² .64).

### Claims

Each claim is fixed in one direction at its boundary, so a valid rule meets it in at most .025 of the analyses.
- **D-type designs:**
  - "The learner relies mainly on X1 and X2" (factor 2; true margin about 1);
  - "relies more on X1 than on X2" and "on X2 than on X1": a tie of distinct predictors, exact by symmetry.
- **T:** the ties X1 against X2 and X3 against X4, each in both directions.

### Cells

300 replications each. Every cell is new; none was used to set a rule.

| Item | Cells |
|---|---|
| A1 | D0 with the random forest, n = 1,000 |
| A2 | D35 and D45 with all three learners, n = 1,000 |
| A3 | Dpair with all three learners, n = 1,000 |
| A4 | D and T with all three learners, n = 300 |
| A5 | D and T with the lasso and XGBoost, n = 5,000; T with the random forest, n = 5,000, if its timing is at most 3 hours at the available workers (D with the random forest at n = 5,000 needs about 5 hours at 12 workers and is not run) |
| A5, n trend | D and T with the lasso and XGBoost, n = 20,000 |

At n = 20,000 the test folds have 2,000 cases. The same 500 permutations per fold and predictor are then evaluated
directly, not through the loss matrix. This is the same estimator: the loss matrix only precomputes the m² values
that the permutations sample. For the random forest and XGBoost, the 480 further permutations are computed only when
the Monte Carlo rule calls for them. Their values do not depend on whether they are computed.

### Estimands (truth)

As in L.4, at the training size of a fit (0.9 n):
- Random forest and XGBoost: the learner-level PFI, from fits on independent samples, each evaluated on 20,000
  independent test cases. The random forest averages 600 fits; XGBoost averages 1,000.
- Lasso: the population PFI of each fitted model, `2 beta_j^2 + 2 beta_j (Sigma (b - beta))_j`, averaged over 4,000
  fits (1,000 at n = 20,000).
- Ties are exact by symmetry. The true margin of the relies-mainly claim is reported with its Monte Carlo standard
  error.
- Tuning of `bC`: four secant steps with common random numbers, from 1/sqrt(2). Tuning fits: random forest 300,
  lasso 2,000 (500 at n = 20,000), XGBoost 500.

### Performance measures, per cell and claim

- **Primary:** the share met under the defaults with the tie rule (`all_defaults_rule`), with Monte Carlo standard
  error and Wilson 95% interval.
- **Secondary:**
  - the shares of the interval beyond 0 undoubled, doubled, and at the factors of the interval rule;
  - the content property;
  - the defaults without the tie rule;
  - the shares of analyses with factor 3 and with mixed factors.
- **Factor needed:** for a share of .025 at the boundary, the 97.5% quantile over replications of the largest common
  factor at which the interval clears 0. Reported with bootstrap standard error and distribution-free 95% interval;
  per comparison, also a bootstrap percentile interval.
- **Variance ratio:** the ratio of corrected to empirical variance of each decisive comparison, with a bootstrap 95%
  interval over replications; rho is its square root.
- **A6, two-sample routes for fixed claims:** for a fixed claim assessed without selection in two independent
  samples, the share met in both is the square of the single-sample share. The Monte Carlo standard error is from the
  delta method, and for a share of 0 the upper limit is the squared Wilson upper limit. Reported for (i) the defaults
  and (ii) the defaults without doubling, which are the comparator of the workflow simulation (factor 1 on the checks
  of the defaults, with minimum importance, stability, Monte Carlo rule, and tie rule; met exactly when the largest
  common factor `c_met` is at least 1). Reported for all L.4 cells and all new cells.
- **A7, sparse-learner fallback:** `dependence_scope = "all"` with `dependence_r2 = .16`. Every comparison between
  predictors with R² >= .16 is open, so a claim is met when it is met under the defaults and every comparison has
  R² < .16. Computed from the cache for the lasso cells, and for all cells.
- **Alternative tie rule:** `dependence_scope = "order"` with `dependence_r2 = .16`. An order claim whose pair has
  R² >= .16 is open. Computed from the cache.
- **n trend:**
  - Claims: the D tie (R² .25), the T tie (R² .36), and the D relies-mainly claim.
  - Learners and sample sizes: the lasso and XGBoost at n = 300, 1,000 (L.4 cells), 5,000, and 20,000; the random
    forest at 300 and 1,000, and T at 5,000 if run.
  - Reported: the factor needed and the variance ratio.

## Part B: fixed total sample (`workflow_simulation_round6.R --design-set=validation`)

XGBoost with a binary outcome and the scenarios S1, S2, and S3 of the workflow simulation, with claims selected in an
exploratory sample. 500 replications per cell; each replication has an exploratory and an independent sample of size n.

- **New cells:** S1 and S2 at n = 500 and 2,500; S3 at n = 1,000 and 2,500, and at n = 5,000 only if time allows after
  everything else. Truth at the training size of a fit, as in the workflow simulation.
- **Totals:** for N = 1,000 and 5,000, the whole sample is the exploratory sample of the cell n = N (reported cells for
  S1 and S2; new cells for S3). The halves are the two samples of the cell n = N/2 (S3 at N = 1,000: the reported cell
  n = 500).
- **Procedures for each N:**
  - the defaults in the whole sample;
  - select-then-test with the halves;
  - the defaults required in both halves;
  - the defaults without doubling required in both halves.
- **Measures:** power (share of true stated claims met), and the share of false and of boundary stated claims met, with
  Wilson limits for 0, by scenario and claim type, as in Tables S37 to S39.

## Criterion

For every boundary claim in Part A, and for the false and boundary claims in Part B, the share met by the defaults is
compared with the nominal .025. Each cell and claim falls in one of three classes:
- at or below the nominal rate: estimate at most .025;
- above, within Monte Carlo error: estimate above .025, Wilson 95% lower limit at most .025;
- exceeds: Wilson 95% lower limit above .025.

The defaults hold in a cell unless it falls in the class "exceeds". The results report the class of every cell and the
number of cells in each class.

## Replications and seeds

- **Part A:** 300 replications per cell. The seeds are as in `out_of_design_simulation.R`:
  - samples: `20261118 + 100000 * sample index + replication`. The sample index is that of the design at n = 1,000
    (D 1, T 2, P 3, D0 4, D35 5, D45 6, Dpair 7), and 8 to 13 for D and T at n = 300, 5,000, and 20,000;
  - fits and permutations of cells 13 to 37: `20261118 + 4e8 + 1e7 * learner + 1e5 * sample index + 100 *
    replication`;
  - truth: `20261118 + 7e7 + 1e6 * cell index`;
  - tuning of cells 13 to 37: `20261118 + 2.6e8 + 1e7 * (sample index - 4) + 1e6 * learner`;
  - D0 with the random forest is cell 10 of the script and uses the formulas of the L.4 cells (fits and permutations
    `20261118 + 1e7 * learner + 1e6 * 4 + 100 * replication`, tuning `20261118 + 2.5e8 + 1e6 * learner`).
- **Part B:** 500 replications per cell. The seeds follow `workflow_simulation_round6.R`, where n = 2,500 takes
  position 5 of the sample sizes.

## Verification

- **Part A:** for replications 1 and 2 of the new cells (n <= 5,000, and the lasso and XGBoost at n = 20,000 if time
  allows), `--mode=verify` compares the script's statuses with `csdg_check()` of `mlr3autoiml` 0.3.1, which has the
  graded factor as its default.
- **Part B:** the workflow code is unchanged and verified; only n changes.

## Outputs

Aggregates only:
- `results/validation/out_of_design/`;
- `results/validation/workflow/`;
- the Part B summary in `results/validation/fixed_total_sample.csv`.

The section "Validation simulation" of `README.md` describes them.

## Addendum (2026-11-17, 16:33; extended 16:36)

Addendum, written after the validation and before the results of the added cells P_xgboost and P_lasso at n = 5,000:
these cells test the exemption of relies-mainly and top-k claims from the tie rule. Whatever their result, no further
rule is changed; a share above .025 is reported as a limitation of the exemption with its size and Monte Carlo
interval.

Extension (16:36), written before any of the following cells had results: the added cells D35_xgboost, D35_lasso,
Dpair_xgboost, and Dpair_lasso at n = 5,000 check the factor 2 for pairs with R^2 < .16 at a large n (the ties of D35,
R^2 .12, and of Dpair, R^2 .04). The commitment above covers them as well: whatever their result, no further rule is
changed, and a share above .025 is reported as a limitation, with its size and Monte Carlo interval.

Second extension (16:52), written before any of the following cells had started: D14, Design D with pairwise
correlation .374 (tie R^2 .14, just below the cutoff, judged with factor 2), with XGBoost and the lasso at n = 1,000
and 5,000; the lasso at n = 20,000 for D35, Dpair, and D14; and a tuned XGBoost for the ties of D0 (R^2 0) and Dpair
(R^2 .04) at n = 1,000, with random search inside each outer training fold (10 configurations, 3-fold inner
cross-validation, refit on the outer training fold; ranges of the tuning checks of the applications: nrounds 50 to
500, capped at 500, eta .01 to .3 and min_child_weight 1 to 50 on the log scale, max_depth 2 to 8, subsample and
colsample_bytree .5 to 1). The ties are exact by symmetry, so these two cells need no truth runs; they use the
effect bC of the fixed XGBoost cells. The commitment above covers these cells as well.

At the time of writing (16:33 for the P cells, 16:36 for the D35 and Dpair cells), none of these six cells had started
or finished: no tuning, truth, or replication of them had run. They run with the defaults adopted after the validation
(tie rule at R^2 >= .16), with the designs, claims, estimands (truth and tuning at the training size of a fit),
measures, and criterion of Part A, 300 replications each, and the seeds of `out_of_design_simulation.R` (cells 38 to
43, sample indices 14 to 16).

Correction (16:42): the second extension above was written at 16:40, not at 16:52 as its first line says (a typing
error). At 16:40 none of its cells had started: no tuning, truth, or replication of them had run.

## Note on the changes after the addendum (2026-11-18, written after all results)

The rules were changed after the addendum, against its commitment, on review of their logic. Supplement L.5 of the
article lists every change. In order:
- 2026-11-17, after the addendum and before any result of the added cells: the tie rule was extended from order
  claims to the comparisons of top-k claims and to the equivalence revision (no cell contains such claims); the
  simulation code was made to apply the precedence rule that the article already stated (no reported share changed);
  confirmation by the defaults without doubling, required in both samples, was dropped from the recommendations.
- 2026-11-17, after the results of P_xgboost and P_lasso at n = 5,000: within a pair with R^2 >= .16, a comparison
  without a ratio margin is decided by the twofold ratio comparison with the standard error tripled (open otherwise).
  It was prompted by a logical inconsistency (a met relies-mainly claim could leave its top-k claim open), not by a
  result. The added cells D14, the tuned XGBoost, the lasso at n = 20,000, and Dpair at n = 5,000 ran with it.
- 2026-11-18: within such a pair, a comparison with a ratio margin below 2 is decided in the same way. No cell
  contains such a margin.
The addendum's phrase "written after the validation" refers to the planned cells that had finished by then: the cells
of the random forest and of XGBoost at n = 20,000 were restarted at 17:03 and finished after the addendum and after the
first three changes listed here (results at 19:15); they checked the rule then in force (tie rule at R^2 >= .16, open),
under which all 12 of their claims that it could fail were at or below .025, as were the 22 under the frozen rule.
None of these changes altered a share met in an added cell: the shares under the rule of the addendum and under the
ratio decision agree in every added cell. The final rule differs from them only for the lasso, through the
sparse-learner setting (A7 above), which leaves the claims of the lasso within correlated pairs open, among them the
claim of P_lasso at n = 5,000 (met in .247 without it).

Note added on 2026-11-18, after the runs of a separate check: the final tie rule was checked out of sample under its
own plan, `validation_plan_tie_rule.md`, written before any of its runs; the results are in
`results/validation/tie_rule_validation/`. No rule was changed.

Note added on 2026-11-18, after all runs: the article lists a seventh change, made after all results of this plan.
Its Recommendations 2 and 3 add two rules for applications that no simulation applies. Beyond about 1,000 cases, a
decisive comparison within a correlated pair is treated as open when its holding factor lies below the factor needed
in a similar simulated design; this was written while `validation_plan_tie_rule.md` ran. After its results and before
`validation_plan_weak_ties_comparator.md`, a clause for statuses outside the calibrated range and the rule that ordered
items enter as numeric scores were added. Neither rule changes a reported share or status.
After the results of `validation_plan_tie_rule.md`, an error in the escalation step of the simulation code was
corrected and the affected analyses were recomputed with the same seeds; in the reruns at true ties, it changed only
the lasso's ratio decision without the sparse-learner setting at the tie with R^2 .64 of Design T (n = 300, a cell of
this plan: .020 to .023 in one direction; n = 1,000, a cell of the earlier simulation: .043 to .047), outside the
final rule (see `README.md` in this folder, section "Validation simulation (`validation_plan.md`)", bullet "Main
results"). A second plan,
`validation_plan_weak_ties_comparator.md`, written before any of its runs, added ties of weaker predictors and a
conservative comparator.
