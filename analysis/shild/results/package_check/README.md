# SHILD importance checks with mlr3autoiml 0.4.1

The two claims ask whether XGBoost relies mainly on self-rated health (A2) and depressed mood (D2),
and whether its importance for A2 exceeds that for D2. Run the check from the compendium root after
the primary analysis.

```sh
Rscript analysis/shild/package_check.R --workers=4
```

`importance_design.R` reconstructs the 16,971 respondents, the 27 predictors and the ten stratified
folds. The script verifies the held-out assignments against the primary run, refits XGBoost and
computes permutation importance with seed 20260714. These draws differ from the two sets of ten
permutations pooled in the primary analysis. For the article's primary draws and its recalculation
of all 50 comparisons after increasing precision, see `../round6/pfi_escalation_summary.csv`.

## Reading the results

The two assessment directories and the files named `check_*.csv` document the initial 20 permutations
per item and fold. `check_statement_a_interval_rule.csv` isolates the interval criterion. The other
checks also require the Monte Carlo standard error to be at most one tenth of the doubled sampling
standard error. The interval uses three times the corrected standard error for pairs with
pairwise R² of at least .16 and twice that error otherwise. The minimum importance and the smallest
relevant difference are both 1% of the improvement in log loss over the model without predictors.

For statement (a), each focal item must exceed twice the importance of every one of the 25 remaining items.
All 50 comparisons pass the interval criterion. Two have insufficient Monte Carlo precision,
so the initial assessment remains unresolved. With 500 permutations of D2, D8 and E17 per fold,
both comparisons meet the precision requirement and the exploratory claim is met.
`precision_rule_next_step.csv` shows the two updated comparisons. `precision_rule_summary.csv`
records the assessment at each step.

The order claim remains unresolved. Using 500 permutations per fold gives an A2 minus D2 difference
of 0.01032 with a corrected 95% interval of [−0.00754, 0.02818]. The 20 additional permutation draws,
the pooled 440-permutation check and the bootstrap of held-out cases are in `stronger_claim_*.csv`.
The bootstrap conditions on each fitted model.

`assessment_summary.csv` summarizes the checks. `package_check.txt` gives the detailed report.
`importance_xgboost.csv`, `statement_a_comparisons.csv` and `stronger_claim_precise_folds.csv`
also serve as reference tables for the other SHILD scripts. `sessionInfo.txt` records the software.
