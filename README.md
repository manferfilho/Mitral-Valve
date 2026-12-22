# Catheter ablation for atrial fibrillation in patients with mechanical mitral valve prostheses

Data and code for the systematic review

> **Outcomes of Percutaneous Catheter Ablation for Atrial Fibrillation in Patients with Mechanical Mitral Valve Prostheses: A Systematic Review and Meta-Analysis**

The protocol is registered in PROSPERO (CRD420261324697). The reference of the article will be added here when it is published.

## What is here

| Path | Content |
|---|---|
| `data/extraction/` | The data extraction forms of the 15 included studies: 14 forms, from the design of the studies to the outcome counts and the risk-of-bias answers. Each form is a CSV file; `extraction_forms.xlsx` holds all of them in one workbook. The forms with counts give the page of the report where each count was read. See [`data/README.md`](data/README.md). |
| `data/analysis_sets.csv`, `data/entrapment_exploratory_sets.csv` | The studies that enter each analysis. |
| `data/prisma_flow_counts.csv` | The counts of the PRISMA flow diagram. |
| `code/` | R code of the analyses and of the figures. |
| `output/` | The tables that the code writes. |
| `docs/reported_numbers.csv` | For 875 numbers printed in the article and its Supplement (version of December 2026): where the number is printed, and the output file, row and column it comes from. |
| `run_all.R` | Runs everything, in order. |

Not in this repository: the figure files, which the code draws when it is run, and the report-level record of study selection, which is available from the corresponding author on request. The full texts of the included studies and the files exported from the bibliographic databases are not redistributed.

## How to run

1. Install R and the packages `metafor`, `lme4` and `meta`.
2. Open `Mitral-Valve.Rproj` in RStudio, or start R in the folder that holds `run_all.R`.
3. Run `source("run_all.R", encoding = "UTF-8")`.

The run takes less than a minute. It writes the tables to `output/` and the figures to `output/figures/` (PNG, PDF and TIFF). The files in `data/` are read and never changed.

The analyses of the article were run in R 4.5.2 on Windows 11 with metafor 5.0-1, lme4 1.1-38 and meta 8.5-0. The files in `output/` come from a run of this repository's code on 22 December 2026 with the same versions, on Linux.

### What the code checks

The last script compares the 875 numbers listed in `docs/reported_numbers.csv` with the output files, after rounding each result to the printed number of decimals. The column `row` names a row of the output file by its key columns, separated by ` | `; the key columns are listed at the top of the script. In the run of 22 December 2026 all of them agreed. With other versions of R or of the packages a result can change in its last digit. The script then lists the numbers that differ; the run does not stop.

## The scripts

| Script | What it does |
|---|---|
| `functions.R` | Functions used by the other scripts: reading the forms, exact limits, the pooled model, the prediction interval and the profile-likelihood interval |
| `01_prosthesis_groups.R` | Repeat ablation, tamponade or pericardial effusion needing intervention, stroke or TIA, and catheter entrapment in the prosthesis groups: pooled proportions, exact limits and sensitivity analyses |
| `02_comparison_with_controls.R` | Repeat ablation in prosthesis groups versus controls: risk ratio, alternative intervals, leave-one-out analyses and risk differences. Counts of safety events in both groups |
| `03_exact_intervals.R` | Exact confidence intervals of the results on freedom from atrial arrhythmia, study by study |
| `04_forest_plots.R` | Figure 2 and Supplementary Figures S2, S3 and S4 |
| `05_risk_of_bias_figure.R` | Supplementary Figure S1 |
| `06_prisma_flow.R` | Figure 1 |
| `07_check_reported_numbers.R` | The check described above |

The models and the calculations are those of the scripts used for the article. For this repository the scripts were brought together in fewer files, their input workbooks were replaced by the forms in `data/`, and file paths, internal working notes and superseded analyses were removed. The results were compared with the output files of the article's runs: 861 values, with a largest difference of 0.002 percentage points (the upper prediction limit of a sensitivity analysis).

## Terms used in the data and in the output files

| Term | Meaning |
|---|---|
| prosthesis group | The patients of a report who represent patients with a mechanical mitral valve. The number who really had one is given in form 01 |
| standard, mixed, words only | How a study is used. Standard: at least 80% of the group had a mechanical mitral valve. Mixed (Almorad 2022, Scacciavillani 2025): fewer than 80%, so only the patients with a mechanical mitral valve were counted, and only for safety outcomes. Words only: described in words, adds no count to a pooled result |
| both reports | Bai 2014 and Lakkireddy 2011 probably share patients, so each outcome was taken from only one of them. These sensitivity analyses keep both |
| lower concern | Results without concerns about how patients were included, how events were found and whether every patient was followed |
| inferred zero | A zero counted because the report states that no event occurred in a whole group, or lists all its complications without it |
| exact limits | Clopper-Pearson limits: two-sided 95% (`exact_lower`, `exact_upper`) and one-sided 95% (`exact_one_sided_upper`) |
| Rule of Three | 3 divided by the number of patients: an upper limit for the risk when no event was seen |
| logit GLMM | Random-effects logistic model fitted by maximum likelihood (`metafor::rma.glmm`) |
| modified Hartung-Knapp-Sidik-Jonkman | The wider interval of the risk ratio; its variance factor q is not allowed below 1 |

In the output files, proportions, their limits and I² are percentages. Tau² is on the scale of the model: logit for proportions, logarithm for risk ratios, difference of proportions for risk differences. An empty cell means that the value was not calculated.

## Authors

The contributions of each author are given in the article and its Supplement.

## License

The code is released under the MIT License ([`LICENSE`](LICENSE)). The files in `data/`, `output/` and `docs/` are released under the Creative Commons Attribution 4.0 International License ([`LICENSE-DATA.md`](LICENSE-DATA.md)).

## Questions

Please open an issue in this repository.
