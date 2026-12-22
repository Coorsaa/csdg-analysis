# CSDG analyses

Analysis code, public aggregate results, figure sources, and the computational supplement of the article
*Which Conclusions Does an Explanation Support? Claim-Scoped Diagnostic Gates for Interpretable Machine Learning
in Psychology* (see [Citation](#citation)). The repository reproduces the SHILD
and PISA applications, the controlled examples, and the simulations of the decision criteria and of the workflow. The workflow itself is implemented in the R package
[`mlr3autoiml`](https://github.com/coorsaa/mlr3autoiml).

All tables and figures in the repository are aggregates. Data files, fitted models, predictions, and case-level
results are not included (see [Data](#data)).

## Read the article evidence

The [claim register](supplement/article_claim_records.csv) gives all 19 decisions, their criteria, timing, and deciding observations. The [evidence index](supplement/article_evidence_index.csv) links each analysis to its scripts and aggregate tables.

| Article or supplement | Starting point |
|---|---|
| Figure 1, SHILD claim record | See the [final check of all 50 comparisons](analysis/shild/results/round6/pfi_escalation_summary.csv) and [individual contrasts](analysis/shild/results/round6/pfi_escalation_comparisons.csv). |
| Figure 2, SHILD item ranking and paired comparisons | [Item means](analysis/shild/results/claim_extensions/importance_item_means.csv), [twofold contrasts](analysis/shild/results/round6/pfi_escalation_comparisons.csv) and [direct comparison](analysis/shild/results/round6/pfi_stronger_claim_summary.csv) |
| Figure 3, PISA socioeconomic indices | [Figure source data](analysis/pisa/results/ses_reanalysis/exploratory/pisa_ses_figure_source.csv) |
| Figure 4, true and false order claims | [Counts and intervals](analysis/simulation/results/workflow_round6/workflow_simulation_main_data.csv) |
| Figure S1, PISA predictor ranks | [Importance estimates for each plausible value](analysis/pisa/results/ses_reanalysis/exploratory/pfi_summary.csv) |
| Figure S2, PISA country exclusion | [School and country holdout errors for all ten plausible values](baseline_evidence/STUDY_RESULTS/PISA/tables/pisa_loco_country_pv_comparison.csv) |
| Supplement A, form, criteria and reliability | [Editable claim record](supplement/claim_record_template.csv) and [controlled comparisons](analysis/targeted/results/controlled) |
| Supplement B, applications | [SHILD measurement](analysis/shild/results/round6_construct_effects), [PISA planned decisions](analysis/pisa/results/ses_reanalysis/confirmatory_assessment.csv), [later interval assessments](analysis/pisa/results/posthoc_intervals/claim_status.csv), [final dependence checks](analysis/sensitivity/results/tie_rule_applications) |
| Supplement C, simulations and calibration | [Written plan](analysis/simulation/validation_plan.md), [65 planned comparisons summarized two ways](analysis/simulation/results/validation/planned_interval_counts.csv), [package-matched power](analysis/simulation/results/validation/tie_rule_validation/corrected_escalation/escalation_package_call.csv) |
| Supplement D, reproduction | [Evidence index](supplement/article_evidence_index.csv), [SHILD dictionary](supplement/shild_predictor_dictionary.csv), [PISA dictionary](supplement/pisa_predictor_dictionary.csv), [country counts](supplement/pisa_country_counts.csv) |

## Reproduce the results

The code archive includes a single R source package, `mlr3autoiml_0.4.1.tar.gz`. Keep it beside this directory.
Run the commands below from this directory in a fresh copy of the archive. A new run can replace the aggregate
tables and figures in that copy.

### Check the evidence with base R

```sh
Rscript verify.R
```

This checks the evidence paths for all 19 claims and the direction of 555 dependence comparisons. It verifies
the SHILD contrasts, measurement results and independent permutation check, the five planned PISA assessments,
exploratory ranks and all 320 country comparisons. It also checks the counts behind Figure 4, the least-squares
reference, the D14 tie and both summaries of the 65 calibration comparisons. It requires no survey files.

### Redraw the figures

From the compendium root, the following commands use only the supplied aggregate results.
Only the socioeconomic and ranking figures require the data.table package. The other scripts use base R.

```sh
Rscript analysis/shild/figure_shild.R
Rscript analysis/pisa/render_ses_figure.R
Rscript analysis/pisa/render_country_exclusion.R
Rscript analysis/simulation/render_workflow_simulation.R
```

For Figure S2, the primary PISA script fits XGBoost ten times per country, once per plausible value,
and compares predictions for the same students with those from school-grouped cross-validation.
The renderer uses the primary upload table when present and the supplied aggregate table otherwise.
The change in RMSE is computed within each country and plausible value before averaging.

### Set up the analysis environment

Use R 4.5.1 and a separate library for this project. The following shell commands create a library beside the
compendium and select it for the current terminal session. In a new terminal, set `R_LIBS` again.

```sh
mkdir -p ../study-library
export R_LIBS="$(cd ../study-library && pwd)"
Rscript setup.R
Rscript setup.R --check
```

The installer uses CRAN and the supplied source archive. Building archived packages such as XGBoost can
require a C++ compiler, Fortran, and OpenMP support. Run `Rscript setup.R --survey` to include the readers for
the raw survey files. The setup script pins the mlr3 interfaces, XGBoost, and xplainfi. For exact comparisons,
see the computing environment in [the simulation guide](analysis/simulation/README.md).
The package works without xplainfi for analyses that compute importance directly.

### Regenerate summaries and figures without survey data

```sh
Rscript analysis/run_applications.R --stage=summaries
Rscript analysis/simulation/run_simulations.R --mode=summary --work-dir=../simulation-runs
python3 supplement/build_supplement.py --verify
```

The simulation guide describes the short `smoke` checks and the `full` and `verify` runs. The full simulations
can take several days. The distributed tables contain aggregate study results. The commands above reproduce
the reported summaries from them. Dated plans are preserved as written to identify which criteria preceded the
analyses. Software references in those plans document their timing. All executable checks use the supplied package.

### Reuse a permutation analysis

After preparing SHILD, `Rscript analysis/shild/xplainfi_check.R` fits the ten models once, imports
5,400 held-out loss differences through `as_csdg_importance()`, and calculates a second set of scores
from the same models with independent shuffles. [Feature means](analysis/shild/results/xplainfi/importance.csv)
include the Monte Carlo standard error of each difference. The [assessments](analysis/shild/results/xplainfi/claims.csv)
refer to the first 20 shuffles per item and fold. The [precision check](analysis/shild/results/package_check/precision_rule_summary.csv)
records the additional shuffles when the native estimates need them. The two runs use the same respondents,
so agreement checks the procedure without providing independent confirmation of a claim.

## Data

- **PISA 2018** is public. The OECD PISA 2018 database is available at
  <https://www.oecd.org/en/data/datasets/pisa-2018-database.html>. `analysis/pisa/preprocess_PISA_v2.R`, the
  coauthors' extraction script, reads the student and school questionnaire files (SPSS format,
  `CY07_MSU_STU_QQQ.sav` and `CY07_MSU_SCH_QQQ.sav`, placed in `data/PISA/raw/`) and writes the 32-country extract
  (260,641 students) and its variable table to `data/PISA/`:

  ```sh
  Rscript analysis/pisa/preprocess_PISA_v2.R
  ```

  The PISA analyses need only the two CSV files in `data/PISA/` to draw the samples of 1,500 students per country.
  The header of `analysis/pisa/preprocess_PISA_v2.R` lists the SHA-256 checksums for the extract
  (`pisa2018_reading_compactv2.csv`) and its variable table (`pisa2018_reading_compactv2_manifest.csv`).
  The primary analysis records checksums for both files and the extraction script supplied in `analysis/pisa/`.
  It also records checksums for any of these optional reference documents present in `data/PISA/` —
  `PISA2018_CODEBOOK.xlsx`, `STUDENTS questionnaire PISA 2018 main.pdf` and `Skalenhandbuch_PISA2018_openaccess.pdf`.
- **SHILD**: the analyses use the public release of the SHILD 2012 survey data on Dryad (CC0;
  <https://doi.org/10.5061/dryad.qd2nj>), which Khan et al. (2024) also used. Download `SHILD2012_cens_eng_16-64.dta`
  from Dryad (the site may ask you to sign in; MD5 of the file: `78fa4126cdfaf49616856c1e74b94a06`) and convert it into
  the input files of the SHILD scripts (needs the R package haven):
  `Rscript analysis/shild/prepare_dryad_input.R <path to SHILD2012_cens_eng_16-64.dta>`. The script writes
  `data/SHILD/archive/Danish_SHILD_draft_data.csv` (SHA-256 `31b5d7352d50f4f5364f1ba89971ed8edc8871250d5c2ca8fca7baab0972d71c`
  for the file the analyses used) and copies the variable dictionary `analysis/shild/inputs/Danish_SHILD_dictionnary.csv`
  (columns `variable`, `label`, `use`, and `study_selection`) next to it. `analysis/shild/recode_tables/` documents how
  the analyses recode the release (variable specification, value and sentinel recodes, and domain checks).
- Fitted models, predictions, and case-level results of the study runs are written to `paper_artifacts/`. Case-level
  tables of `analysis/shild/claim_extensions.R` and the held-out predictions of `analysis/pisa/ses_reanalysis.R` are
  written only to the directory given by `CSDG_PRIVATE_DIR`. The SHILD extensions that compute case-level results write to a
  directory outside the repository:
  `Rscript analysis/targeted/run.R --mode=protected_extension --authorized-workspace=<dir> --private-output=<dir outside the repository>`.

`data/`, `paper_artifacts/`, `private/`, and all `.rds` files are excluded by `.gitignore` and must never be
committed.

## Refit the studies

Prepare both samples as described above. For the primary fits and application checks, run

```sh
mkdir -p ../study-private
export CSDG_PRIVATE_DIR="$(cd ../study-private && pwd)"
Rscript analysis/preflight.R
Rscript analysis/run_all.R
Rscript analysis/run_applications.R --stage=all --workers=2
Rscript analysis/shild/xplainfi_check.R
```

Use a fresh private directory for each full run. The [study guide](analysis/README.md) describes separate runs,
input checks, and reduced tests. Append `--plan` to the applications command to list each step without fitting
models. To regenerate the simulations independently, use

```sh
Rscript analysis/simulation/run_simulations.R --mode=full --work-dir=../simulation-runs --workers=4
```

The decision criteria for the second PISA sample appear in [the written plan](analysis/pisa/confirmatory_claims.md).
We recorded the five point-estimate criteria before analyzing that sample. The interval assessments are exploratory.

## Tests

```sh
for f in analysis/tests/*.R; do Rscript "$f"; done
Rscript analysis/targeted/test_targeted_extensions.R
```

The tests use synthetic data or public aggregates and do not require restricted data.

## Citation

If you use this code, please cite the article and the repository (see `CITATION.cff`):

- Coors, S., Vetter, C. S., Hauck, J., Bischl, B., & Hilbert, S. (2026). *Which conclusions does an explanation
  support? Claim-Scoped Diagnostic Gates for interpretable machine learning in psychology* [Unpublished manuscript].
- Coors, S., Vetter, C. S., Hauck, J., Bischl, B., & Hilbert, S. (2026). *Analyses for "Which Conclusions Does an
  Explanation Support?" (CSDG)* (Version 1.1.1) [Computer software]. Supplemental material accompanying the article.

## License

The code is licensed under the GNU Lesser General Public License, version 3 (LGPL-3; see `LICENSE`), like the
companion package `mlr3autoiml`. The aggregate result tables and figures (CSV, PDF, and PNG files, including the
computational supplement) are released under the Creative Commons Attribution 4.0 International license (CC BY 4.0;
see `LICENSE-CC-BY-4.0.txt`). The PISA and SHILD data are not part of the repository and remain under the terms of
their providers.
