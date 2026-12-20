# Analysis code — Prognostic validity of Disability and Pain Intensity by clinical examination at Three-Month Follow-Up in Participants with Acute Neck Pain

[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.22673331.svg)](https://doi.org/10.5281/zenodo.22673331)

## December 2026 revision

Use [run.R](revision_2026-12/run.R) for the revised analyses and
[tables.R](revision_2026-12/tables.R) to format Tables 3–6 and supplementary
Tables S1–S4. The scripts in the repository root are for the earlier analysis.

The scripts require a separately authorised local copy of the study workbook.
The first sheet must contain the original variable names used in the scripts.
No participant data are distributed here. Keep the workbook and both output
directories outside this repository. Use new directory names for each run.

From the repository root, with R and the packages listed below installed, run

```sh
Rscript --vanilla revision_2026-12/run.R /path/to/workbook.xlsx /path/to/new-results
Rscript --vanilla revision_2026-12/tables.R /path/to/new-results /path/to/new-tables
```

The analysis uses readxl, dplyr, VIM, leaps, pmsampsize and Hmisc. The optional
Word export requires officer and flextable. The analysis records the R session
in the results directory. It uses seed 42 and 2,000 bootstrap resamples for
internal validation of the six models. Imputation takes place before resampling.
The separate 500-resample calculation checks the earlier implementation.

The output includes counts for observed follow-up outcomes and for complete
records. These definitions differ. Review the denominators and category
definitions before using the descriptive summaries. Keep results local,
especially summaries of small groups.

The version-specific DOI below refers to the original release. To identify a
revision run, record the Git commit with `git rev-parse HEAD`.

## Citation

Archived on Zenodo. Concept DOI (all versions): https://doi.org/10.5281/zenodo.22673331
Version v1.0.0 DOI: https://doi.org/10.5281/zenodo.22673332

## Earlier analysis (v1.0.0)

- `Petra_longneck_update_260612.R` — the full analysis pipeline: variable derivation,
  descriptive tables, missingness handling (rows with >30% missing values excluded,
  n = 156 → 152), kNN imputation (VIM), best-subset regression with BIC selection for all
  outcome models, and the bootstrap internal validation (Harrell optimism correction,
  B = 500, seed 42).
- `no_baseline_reselection.R` — helper for the models without the baseline outcome
  (re-selection of the best subset among the remaining candidates).
- `generate_manuscript_tables.R` — runs the pipeline once and exports the manuscript
  regression tables and the internal-validation table as .docx/.html (written to `./results/`).

### Data for the earlier scripts

The individual participant data (`longneckPetra.xlsx`) are **not** included in this
repository. The scripts expect the file in the working directory. Data may be obtained
from the corresponding author upon reasonable request.

### Running the earlier scripts

```sh
Rscript --vanilla Petra_longneck_update_260612.R    # full pipeline
Rscript --vanilla generate_manuscript_tables.R      # pipeline + publication-ready tables
```

R packages are loaded via `pacman` at the top of the main script. See `sessionInfo` output
produced by the runs for exact versions.
