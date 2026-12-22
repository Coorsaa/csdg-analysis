# Weak ties and a conservative comparator for the standard-error multiplier: plan

Written on 2026-11-18 at 09:29 (Central European Time), before any run of the cells below. The rules, designs, claims,
learners, sample sizes, replications, seeds, measures, and the criterion stay as written here. Every cell is reported,
whatever its result. The only run before this plan was a timing check on unrelated data (seed 1) that set the
replication counts below.

## Rules

The final defaults of `mlr3autoiml` 0.3.1: the interval rule (corrected resampled t interval with the standard error
doubled, or tripled for a pair with R^2 >= .16), the smallest relevant difference (1% of the improvement), differences
beyond Monte Carlo error, the Monte Carlo rule (500 permutations per fold when the Monte Carlo standard error exceeds
one tenth of the doubled standard error, also when only a ratio comparison of the tie rule fails it), the minimum
importance, stability in 9 of 10 folds, and the tie rule (within a pair with R^2 >= .16, a comparison without a ratio
margin of at least 2 is decided by the twofold ratio comparisons with the standard error tripled). The rules are
frozen: whatever the results, no rule is changed. Every cell is reported; a share of false claims met above .025 is
reported as a limitation with its Wilson 95% interval.

## Part 1: weak ties

Every earlier tie joined the two strongest predictors, where the twofold margin protects most. Here the tied pair has
ranks 3 and 4.

- **Designs.** 20 standard normal predictors, independent except X3 and X4; y = Xb + e with
  b = (1, 0.6, 0.3, 0.3, 0.25, 0, ..., 0) and population R^2 .5 (error standard deviation 1.3044 and 1.3154).
  WeakA: correlation of X3 and X4 .55 (R^2 .3025); WeakB: .71 (R^2 .5041). X3 and X4 are exchangeable, so their
  learner-level PFI are equal (an exact tie by symmetry; no truth runs).
- **Why b3 = b4 = 0.3.** In the earlier designs with XGBoost, an independent predictor with effect 0.25 had PFI about
  0.09 with a sampling standard deviation of 0.06 at n = 1,000 (ratio 1.6) and 0.10 with 0.025 at n = 5,000 (4.0); one
  with effect 0.5 had 0.41 with 0.12 (3.4) and 0.45 with 0.054 (8.3). With effect 0.3 inside a correlated pair, the
  pair's PFI is about 0.13, about twice its sampling standard deviation at n = 1,000 and four to five times at
  n = 5,000, so the ratio comparison PFI(X3) - 2 PFI(X4) (about -0.13) lies within about two standard deviations of
  0 at n = 1,000: the margin of the tie rule protects little. X1 (1) and X2 (0.6) lead, and X5 (0.25) ranks 5.
- **Claims** (fixed, wording "under marginal permutation"): X3 over X4 (O34) and X4 over X3 (O43), both false.
- **Learner and n:** XGBoost (100 rounds, maximum depth 3, learning rate 0.1) at n = 1,000 and 5,000; four cells
  (WeakA and WeakB at each n). 10-fold cross-validation; PFI of X3 and X4 with 20 permutations per fold, 500 when the
  Monte Carlo rule calls for them. 300 replications per cell.
- **Measures:** per cell and claim, the share met with its Wilson 95% interval and its class (at or below .025; above,
  within Monte Carlo error, if the Wilson lower limit is at most .025; exceeds otherwise); the share contradicted by
  the ratio decision; the variance ratio (mean corrected variance / empirical variance) of PFI(X3) - 2 PFI(X4), with
  its bootstrap 95% interval; the share with sample R^2 >= .16 in the pair; the share escalated to 500 permutations;
  and, for reference, the share met with the comparison decided by its own interval (no tie rule).

## Part 2: a conservative comparator for the multiplier

The conservative Z test of Nadeau and Bengio (2003), adapted to the PFI comparisons, as a comparator for the doubled
and tripled corrected interval. It is reported as a comparator, not adopted as a rule.

- **Per analysis:** J = 15 random splits of the n cases into two halves of n/2. In each half, the estimator of the main
  analysis: 10-fold cross-validation (folds drawn at random within the half), the same learner, and PFI with 20
  permutations per fold; each comparison's estimate mu is the fold-averaged PFI difference (first minus factor times
  second). For each comparison, sigma^2 = (1 / (2 J)) sum_j (mu_j1 - mu_j2)^2. The comparator's interval is the
  full-sample estimate plus or minus z_.975 sigma (z_.975 = 1.96), with the smallest relevant difference and the
  status rules of the defaults (supported if the point estimate is beyond its Monte Carlo threshold and the lower
  limit clears the smallest relevant difference; contradicted in the mirror case; open otherwise) and no factor. The
  full-sample estimates are those of the defaults, after their Monte Carlo rule (20 or 500 permutations); minimum
  importance and stability are those of the defaults; met means all three supported.
- **Monte Carlo rule in the halves:** not applied (20 permutations). The half-sample estimates enter only sigma; their
  Monte Carlo variance adds to (mu_j1 - mu_j2)^2 and makes sigma slightly larger (the conservative direction), and
  500 permutations in 30 halves per analysis would multiply the runtime.
- **Cells, paired with the original cells** (the same samples, folds, fits, and permutations for the full-sample
  analysis; only the half splits are new):
  - P with XGBoost at n = 1,000 (the boundary relies-mainly claim "relies mainly on X1 and X3", where the defaults met
    .017): all comparisons of the claim (X1 and X3 against each other predictor, factor 2) by the comparator;
  - P with XGBoost at n = 5,000 (where the defaults met .123): the same;
  - Lead of the tie-rule validation with XGBoost at n = 5,000 (true ratio 3): the two ratio comparisons within the
    pair (PFI(X1) - 2 PFI(X2) and the mirror) by the comparator, for the claims X1 over X2 and X1 as the most important
    predictor (power) and their reversals (false); the other comparisons of the top-1 claim as in the defaults.
- **Replications:** 300 for P at n = 1,000 and for Lead at n = 5,000 (the halves of Lead need only the PFI of X1 and
  X2); **200 for P at n = 5,000** (replications 1 to 200 of the original cell). The timing check gave 7.7 seconds per
  half-sample analysis of all 20 predictors at n/2 = 2,500, so one analysis of P at n = 5,000 takes about 260 seconds
  and 300 replications about 21 worker-hours, more than about 3 hours with the workers available for this cell.
- **Measures:** per cell and claim, the share met by the comparator with its Wilson 95% interval and, for false and
  boundary claims, its class; next to it the share met by the defaults in the same analyses; the implied factor of
  each comparison, sigma over the corrected standard error of the full-sample analysis (median, 10th, 25th, 75th, and
  90th percentiles over analyses, for the binding comparison and over all comparisons of the claim); for Lead, the
  power of the comparator and of the defaults and the share contradicted for the reversed claims; and the cost (the
  comparator fits the learner 31 times per analysis instead of once; runtime per analysis).

## Seeds

All new seeds are disjoint from the seeds of every earlier run (below 1.01e9, and 1.5e9 to 1.72e9 for the fold seeds
of the workflow simulation). With s0 = 20261118:

- weak-tie samples: s0 + 1.02e9 + 1e6 d + 1e5 m + r (d = 1 WeakA, 2 WeakB; m = 1 for n = 1,000, 2 for n = 5,000;
  replication r);
- weak-tie fits and permutations: s0 + 1.03e9 + 1e7 L + 1e6 d + 1e5 m + 100 r (L = 3, XGBoost), with fold k adding k
  for the fit and 1000 k for the permutations;
- comparator halves: for cell c (1 P at n = 1,000, 2 P at n = 5,000, 3 Lead at n = 5,000), replication r, split j, and
  half h, the base b = s0 + 1.1e9 + 1e8 (c - 1) + 330000 (r - 1) + 11000 (2 (j - 1) + h - 1): the split of pair j uses
  b(h = 1) + 500, the folds of half h use b + 600, and its fits and permutations use b + k and b + 1000 k for fold k
  (all seeds between 1.12e9 and 1.42e9).

## Analysis code

`out_of_design_simulation.R` with the designs WeakA and WeakB (correlation, effects, error standard deviation, claims,
the PFI of X3 and X4 only, seeds, and the cells with indices 71 to 74), and a new script for the comparator,
`conservative_z_comparator.R`, which uses the definitions of `out_of_design_simulation.R` for the samples, the
full-sample analysis, and the rules, and adds the half splits and the comparator's interval. Verification of the
weak-tie cells against the package (replications 1 and 2, as in the earlier verification). Results in
`results/validation/weak_ties_comparator/`, with a README that lists any deviation from this plan; caches outside the
repository.
