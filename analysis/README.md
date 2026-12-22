# Reproducing the SHILD and PISA analyses

Run commands from the compendium root in a working copy. The application scripts use `mlr3autoiml` 0.4.0.
The scripts write session reports alongside the results when you run them. The distribution includes
the aggregate tables and figures. Rebuilding summaries replaces the corresponding files in your working copy.

## Checking the published numbers

To recompute the assessments from the supplied tables without reading any respondent or student records, run

```sh
Rscript setup.R
Rscript analysis/run_applications.R --stage=summaries
```

This command applies the five PISA criteria to both samples, repeats the comparison without Spain,
recomputes the interval and tuning comparisons, checks pooling across plausible values and renders
the grouped PISA contrasts, individual rankings and country-exclusion comparison. It redraws the SHILD
item comparisons, evaluates the stored SHILD Brier-score comparisons,
checks the tie rule in both applications and derives the additional numbers reported in the article.
The last step reads two SHILD tables from the primary upload or, in a clean copy, from
`baseline_evidence/STUDY_RESULTS/SHILD/tables/`.

## Rebuilding from study data

Install the dependencies with `Rscript setup.R` and prepare both study inputs as described in the
repository README. Check the installation, input files and learner interfaces before fitting models.
The optional quick run exercises both study scripts on reduced settings. Its outputs are unsuitable
for reporting.

```sh
Rscript analysis/preflight.R
CSDG_QUICK=1 CSDG_RUN_ID=smoke Rscript analysis/run_all.R
```

For a complete run, start in a fresh working copy with no `paper_artifacts/current/` directory.
Use a new run identifier and keep checkpoints in a private directory outside the compendium.
Fit the primary models before running the application analyses, which include nested tuning and refits.
The final command checks both ranking claims using permutation scores from xplainfi.

```sh
CSDG_QUICK=0 CSDG_ANALYSIS_SEED=20260714 CSDG_RUN_ID=publication \
  Rscript analysis/run_all.R
export CSDG_PRIVATE_DIR="$(mktemp -d)"
Rscript analysis/run_applications.R --stage=all --workers=2
Rscript analysis/shild/xplainfi_check.R
```

`run_all.R` runs the preflight, SHILD, PISA, evidence synthesis and delivery audit. It refuses to
replace an existing primary run. Each study has separate private and upload directories under
`paper_artifacts/current/`. The primary delivery archive is
`paper_artifacts/current/delivery/CSDG_publication_results_upload.zip`. Its eligibility check covers
preprocessing verification and the audit of public outputs. The application extensions run later
and write their own aggregate files under `analysis/`. Keep private objects, case identifiers,
predictions and checkpoints out of any public archive.

`run_applications.R --plan` prints the ordered commands without starting analyses.
Use `--stage=shild` or `--stage=pisa` to run a single application. After both stages, use
`--stage=summaries` for the combined checks. SHILD requires the private primary study and evidence
outputs. The PISA extension reads the prepared data directly. Use the same private directory to resume
an interrupted run with unchanged inputs and settings. If `CSDG_PRIVATE_DIR` is unset, the runner
uses a temporary directory for that session. The default is one worker. Some scripts cap parallel
jobs or use several threads per learner. Use a single worker on Windows.

## How the analyses fit together

- `shild/analysis.R` and `pisa/analysis.R` fit preprocessing inside each training fold. Their original
  claim cards select diagnostic checks. The article's claims have separate criteria and assessments.
  The primary PISA study evaluates all ten reading plausible values and includes a leave-one-country-out
  stress test. The ALE bootstrap refits the fixed learner after sampling SHILD respondents or PISA
  schools within countries. Its intervals are pointwise and conditional on the learner specification.
- `evidence_synthesis.R` takes the verified primary outputs and evaluates local fidelity for 300 SHILD
  cases. It separates variation in the perturbations from variation in the surrogate partitions.
  `targeted/run.R` uses the same fitted predictors for the paired comparisons on 100 cases and the
  convergence check on 30 of them.
- `shild/claim_extensions.R` supplies the primary importance estimates, refits with items omitted,
  conditional permutations, nested item selection and local checks. `shild/package_check.R` checks
  the two importance claims with a separate permutation draw on the same folds. Its initial
  assessments use 20 permutations. The subsequent precision check uses 500 for the affected items.
  `shild/round6_checks.R` applies the article's rules to the primary draws, repeats cross-validation,
  checks alternative learners and evaluates leave-one-covariate-out importance. The construct scripts
  then examine measurement, group differences and the latent-variable specification.
- `pisa/ses_reanalysis.R` evaluates an exploratory sample and a second sample of different students
  from the same countries. The two samples can share schools. `pisa/confirmatory_claims.md` and
  `pisa/prespecification_push_log.json` preserve the criteria and their timing between stages.
  `pisa/evaluate_confirmatory.R` applies those criteria. The interval, tuning and country-exclusion
  checks are subsequent analyses. The earlier tuning budget is retained as the comparator for the
  100-evaluation search.
- `shared/interval_rule.R` defines the comparison-specific multipliers and the tie rule.
  The historical K1 comparison uses the bound available from its original aggregates. A full rebuild
  also saves the fold values needed for an exact sensitivity analysis. Its tables go to
  `sensitivity/results/tie_rule_applications_k1_exact/`, separately from the published calculation.

`protocol.yml` documents the primary settings and interpretation limits. `preprocessing_review.md`
records the coauthors' verification of the analytic cuts and preprocessing on 2026-09-09.
The primary controls are `CSDG_ANALYSIS_SEED` (20260714), `CSDG_QUICK` (0), `CSDG_THREADS` (1),
`CSDG_ALE_BOOTSTRAP_WORKERS` (4) and `CSDG_RUN_ID`. Set `CSDG_ALE_BOOTSTRAP_WORKERS=1` on Windows.
For separate evidence runs, set `CSDG_SHILD_PARENT` and `CSDG_PISA_PARENT` to the study pairs and
`CSDG_G4_WORKERS` to the desired number of local-fidelity workers, up to six.

## Verification

```sh
for test in analysis/tests/*.R; do Rscript "$test" || exit 1; done
Rscript analysis/build_delivery.R --self-test
```
