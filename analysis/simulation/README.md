# Simulations for Figure 4 and Supplement C

The [evidence index](../../supplement/article_evidence_index.csv) links each analysis to its tables.
Use [run_simulations.R](run_simulations.R) from the root of `csdg-analysis`. The suffix `_round6`
keeps the paths used in the dated plans. There is one implementation of each study.

## Running the analyses

To check the reported counts and redraw Figure 4 from the archived tables, install `data.table` and run

```sh
Rscript analysis/simulation/run_simulations.R --mode=summary --work-dir=../simulation-runs
```

For fresh simulations and package checks, install **mlr3autoiml 0.4.1** and the study dependencies.
The reference environment uses R 4.5.1, data.table 1.18.2.1, mlr3 1.6.0, mlr3learners 0.12.0,
xgboost 1.7.11.1, ranger 0.17.0 and glmnet 4.1-10. Keep mlr3learners and xgboost compatible.


```sh
Rscript analysis/simulation/run_simulations.R --mode=smoke --work-dir=../simulation-runs --workers=2
Rscript analysis/simulation/run_simulations.R --mode=verify --work-dir=../simulation-runs
Rscript analysis/simulation/run_simulations.R --mode=full --work-dir=../simulation-runs --workers=4
```

Each command runs independently. The driver copies the scripts into a separate directory for each mode.
For example, a new full run writes to `../simulation-runs/full/analysis/simulation/results/`.
The driver leaves this archive intact. Use a writable location with room for the replication caches.
One worker is the default and works on Windows. Parallel runs use forked workers on macOS or Linux.

| Mode | Inputs and outputs |
|---|---|
| `summary` | Uses stored aggregates. Regenerates 11 tables, compares them with the archive and checks the article's counts, including the original and descriptive classifications of the 65 eligible comparisons. |
| `smoke` | Generates small samples, runs all three simulation scripts, and compares selected decisions with the package. Includes a test for the historical discrepancy described below. |
| `verify` | Uses the recorded tuned effects and generates new samples for package comparisons. Checks the classification and regression workflows, repeated cross-validation, correlated predictors and the 20- and 500-permutation decisions. This can take hours. |
| `full` | Recreates the tuning histories, reference fits, replications, caches, summaries and figure from the design and seeds. Includes the fixed-sample comparison, the escalation sensitivity analysis and the repeated-split comparator. Allow several days. |

The simulation loops implement the calculations directly for speed. The verification modes call the package
on the same folds and compare its decisions with the simulation functions. With the same code and settings,
repeating the full command can reuse completed cell batches. Tuning and some other steps run again.
Use a fresh work directory when changing settings, software or code. Different numerical libraries can
affect fitted trees and decisions near a threshold.

## Reading the results

The tables in [results](results/) contain the study aggregates. The `summary` command regenerates key tables
from those aggregates. The `full` command starts with simulated data, and `verify` compares decisions with
the supplied package. The three dated plans retain their original wording to document timing.

| Analysis | Main files within `results/` |
|---|---|
| Known reference values under least squares | [criteria_round6/criteria_boundary.csv](results/criteria_round6/criteria_boundary.csv) and [criteria_rates.csv](results/criteria_round6/criteria_rates.csv) |
| Selected orders and twofold leads | [workflow_round6/workflow_operating_characteristics.csv](results/workflow_round6/workflow_operating_characteristics.csv) and [workflow_truth_summary.csv](results/workflow_round6/workflow_truth_summary.csv) |
| Figure 4 | [workflow_simulation_main_data.csv](results/workflow_round6/workflow_simulation_main_data.csv), plotted by [render_workflow_simulation.R](render_workflow_simulation.R) |
| Planning and fixed total sample size | [planning/planning_power.csv](results/planning/planning_power.csv) and [validation/fixed_total_sample.csv](results/validation/fixed_total_sample.csv) |
| Initial calibration designs | [out_of_design](results/out_of_design/) and [xgboost_and_design_p](results/out_of_design/xgboost_and_design_p/) |
| Planned and added comparisons | [validation/validation_cells.csv](results/validation/validation_cells.csv), [planned_interval_counts.csv](results/validation/planned_interval_counts.csv) and [validation_n_trend.csv](results/validation/validation_n_trend.csv) |
| Tied leaders and a threefold lead | [Corrected simulation decisions](results/validation/tie_rule_validation/corrected_escalation/tie_rule_validation_claims.csv) and [package schedule](results/validation/tie_rule_validation/corrected_escalation/escalation_package_call.csv) |
| Weaker ties and matched repeated splits | [Weak ties](results/validation/weak_ties_comparator/weak_ties_claims.csv) and [comparator](results/validation/weak_ties_comparator/comparator_claims.csv) |
| Additional analyses | [Tie decisions](results/validation/tie_ratio/) and [unwidened contrasts and variance ratios](results/validation/reanalysis/) |

### What the columns mean

In the workflow tables, `O` denotes the proposed order of the two highest-ranked predictors.
`R` asks whether each is at least twice as important as each remaining predictor.
The suffix `_fixed` identifies comparisons specified before selection. The `explore` stage applies
the rule to the sample that suggested the claim. The `both` stage also uses an independent sample.
For the pooled counts select `S1+S2`, `K10`, `n = 0`, `O`, `explore` and the quantities
`among_true` and `among_false`. The rows at each actual sample size give the points in Figure 4.

| Rule | Interpretation |
|---|---|
| `point` | Reporting from point estimates |
| `careful_practice` | Unwidened corrected interval against zero |
| `interval_doubled` | Contrast rule with the relevance margin, dependence check and permutation precision |
| `csdg` | Full rule for a claim specifying marginal permutation |
| `csdg_default_wording` | Full rule including the extrapolation screen for broader wording |
| `select_then_test` | Selection by point estimates in one sample and application of the contrast rule in another |

The corrected variance for K folds is `(1/K + n_test/n_train) s²`. With repeated cross-validation
the main analysis uses this same expression and K − 1 degrees of freedom (`rcv_k`). The sensitivity
analysis replaces `1/K` with `1/(rK)` for r repetitions (`bouckaert_frank`). Both use the variance of
the rK fold estimates. The `role` and `variance` columns distinguish the two analyses.

The standard error multiplier is two and rises to three when the pair's sample R² reaches .16.
For a closely related pair, the order rule checks the two mirrored twofold contrasts. For sparse learners
the default leaves each affected comparison open. The minimum importance and relevance margin are each
1% of the learner's improvement over the baseline. The rule requires recurrence in at least 90% of fits.

The column `factor_needed` in the regression studies uses the 97.5th percentile of the largest common
multiplier that clears zero across all comparisons in a claim. The column `factor_needed_delta`
incorporates the relevance margin and the permutation error check. Use the latter to compare with a
holding factor calculated with the margin. These empirical quantities depend on the design.

### Design and calibration

[The least-squares study](criteria_simulation_round6.R) uses eight normal predictors with pairwise
correlation .30, 10 shuffles per fold and 2,000 replications at each of 1,000 and 5,000 cases.
We varied the coefficients around population PFI boundaries. Under independent replacement, the finite-sample
least-squares increment of about 0.00065 at 900 training cases cancels for the order contrast and enters the
twofold contrast with a minus sign (Supplement C). These results and the initial XGBoost designs informed the
multiplier of two.
[The workflow study](workflow_simulation_round6.R) fits boosted trees to a binary outcome with ten predictors.
The initial ranking uses 20 shuffles per predictor and fold. The selected pair and order stay fixed when
the precision check requests 500 shuffles. Reference values come from 100 independent training samples,
or 400 for the near-boundary designs, with 20,000 test cases per fit. The two exchangeable predictors
in S2 receive their mean reference value. The boundary designs use the rounded effects fixed after tuning.
The driver retains the reported replication counts for the expensive cells.

[The regression studies](out_of_design_simulation.R) use 20 predictors and squared-error loss.
The initial D, T, D0 and P designs informed the multiplier of three and the cutoff of .16.
Their performance on these designs is therefore calibration evidence. Later designs used new seeds.
Some folds in different replications shared permutation seeds, so Wilson intervals approximate
Monte Carlo uncertainty.

## Validation simulation (`validation_plan.md`)

The [first plan](validation_plan.md) was recorded on November 17, 2026 at 13:42, after tuning and
reference estimation and before the main validation runs. The three plans were kept in the analysis
repository without independent registration. Their original wording, addenda, times and references to
older section numbers are retained. Supplement C now covers these studies.

- **Main results.** The original tie rule blocked declarations in 14 of 79 planned comparisons.
  Among the remaining 65, 60 estimated rates were at or below .025, three were above with a lower
  Wilson limit at or below .025, and two had lower limits above .025. Both exceedances came from
  opposite directions of one lasso tie. The descriptive comparison of entire intervals gives
  35 below, 28 including and two above .025. [The counting script](summarize_planned_intervals.R)
  uses the `frozen_` columns for both classifications.
- **Timing and changes.** Some planned random forest and large-sample XGBoost cells finished after
  the addendum. The rules changed despite the commitment in that addendum. The plan records the
  sequence, including the extension to top-k claims, the precedence of the dependence check,
  the change to confirmation guidance, adoption of the ratio decision after seeing results for
  P at 5,000 cases, and the extension to ratio margins below two. Later guidance on calibration limits
  and ordered items did not change the simulated decisions. The `final_` columns describe the revised
  procedure. The added cells and the revised procedure must be distinguished from the planned test.
- **Sample sizes.** Part A omitted the time-contingent T cell with random forest at 5,000 cases.
  Part B omitted the optional S3 whole-sample run at 5,000 cases. The full driver uses the observed
  cell list, including all added designs. The [fixed-total analysis](validation_workflow.R) compares
  one full sample with a split into equally sized exploration and confirmation samples.
- **Related predictors.** Some historical caches predated the ratio decision. Their order claims were
  recomputed using the original folds and seeds. The separate pair-only tables document those runs.
  New runs compute both directions in the same pass. The correction to the permutation trigger changed
  the lasso's ratio decision at the T tie with R² = .64 from .020 to .023 in one direction at 300 cases
  and from .043 to .047 at 1,000 cases. The sparse-learner default leaves those comparisons open.

### Later checks and corrections

The [tie-rule plan](validation_plan_tie_rule.md) was recorded on November 18 at 05:12 Central European
Time before tuning, reference estimation or replication. The [weak-tie and comparator plan](validation_plan_weak_ties_comparator.md)
followed at 09:29 before those runs. An unrelated timing check informed the replication counts.
The [tie study record](results/validation/tie_rule_validation/README.md) and
[weak-tie study record](results/validation/weak_ties_comparator/README.md) document the deviations,
timing and results in detail.

After the tie study, the simulation trigger was corrected to request 500 permutations when Monte Carlo
error alone blocked an otherwise supported ratio comparison. The affected analyses were recomputed
with their original seeds. The correction affected 23, 16 and 74 analyses of a true lead, respectively,
and no exact ties in that study. The original results remain in `tie_rule_validation/`. New runs write
to `corrected_escalation/`. The simulation and package schedules still differ in which comparisons
can request more permutations and whether a precise contradiction stops the request.
[The sensitivity analysis](escalation_sensitivity.R) evaluates both schedules on the same draws.
[The repeated-split comparator](conservative_z_comparator.R) uses the corrected simulation schedule
for both procedures and the first 200 replications of P at 5,000 cases.

In the binary workflow, the five cells containing dependent selected pairs were recomputed with the
ratio decision. Three additional escalations in the confirmation sample left assessments unchanged.
After correcting the trigger, five potentially affected replications were revisited. The correction
changed escalation counts in two cells and left the main declaration rates unchanged. A separate change
to the stability criterion left a shortfall open. The historical analyses recomputed that status from
fold counts without changing which claims were met.

### Checks made during consolidation

The historical verification under `dependence_scope = "all"` agreed on 11,132 of 11,136 statuses and
on every declaration. In replication 2 of S2 at 5,000 cases, a comparison outside a related pair
contradicted a claim. The original simulation left the entire claim open. The current implementation
leaves only the affected comparisons open. The smoke test includes this replication and compares
both stages, wordings and precision settings with the package.

The [planning table](results/planning/planning_power.csv) was reaggregated from the existing study tables.
At 300 cases this updated three order counts among true proposals. The S1 exploratory
`interval_undoubled` count changed from 62 to 64 of 341. The S2 and S3 `select_then_test` counts
changed from 12 to 13 of 354 and from 17 to 18 of 348. These secondary comparisons do not enter
the reported CSDG and unwidened-interval counts. The [pair-specific rows](results/planning/planning_power_by_pair.csv)
are separate historical estimates. A fresh full run regenerates them from its own replication caches.
