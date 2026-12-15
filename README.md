# Replication code: Stability or surge?

Code and output for the paper **"Stability or surge? A fuzzy-set configurational analysis of entrepreneurial ecosystem homeostasis and productive entrepreneurship in Australian regions"**.

This repository is anonymised for double-blind peer review.

## Contents

| File | What it holds |
| --- | --- |
| `00_common.R` | Shared set-up: loads the data, transforms and calibrates the variables (Section 3.4) and defines the helper that returns truth tables and solutions |
| `01_main_fsQCA.R` | Main analysis: Tables 2–6, A.1–A.5 and A.11 |
| `02_robustness_calibration_threshold.R` | Alternative calibration and consistency threshold: Tables A.8–A.9 (Section 4.4) |
| `03_robustness_unicorn.R` | Unicorn presence: Table A.10 |
| `04_robustness_frequency2.R` | Frequency threshold of two cases: Tables A.6–A.7 |
| `05_robustness_twodigit_UV.R` | Unrelated variety from two-digit industries (Section 4.4, footnote 1) |
| `06_absence_of_outcomes.R` | Sufficiency for the absence of each outcome: Table A.12 |
| `output_01_main_analysis.txt` | Full R console output of the main analysis: descriptive statistics, correlations, necessity tests, truth tables, and complex, parsimonious (all 40 tied models) and intermediate solutions (Tables 2–6, A.1–A.5) |
| `output_02_robustness_checks.txt` | Full R console transcript of the robustness checks: alternative calibration and 0.90 consistency threshold (Tables A.8–A.9), unicorn presence (Table A.10) and frequency threshold of two (Tables A.6–A.7) |

## About the output files

The output files are the R console output of the original runs (R 4.5.3, QCA 3.25). For this repository, table and section labels were updated to the paper's numbering and local file paths were removed. No numbers or results were changed.

## Software

R 4.5.3 with the package QCA 3.25 (Dusa, 2019). Script 05 also uses readxl, dplyr, stringr and janitor.

## Data

The scripts read `FSQCA_data.csv` from the working directory. It has one row per SA4 region (N = 88), with these columns in raw, untransformed values:

- `SA4.region`
- outcomes: `Homeostasis`, `Productive.entrepreneurship`, `Unicorns`
- conditions: `Intermediaries`, `Finance`, `Digital.infrastructure`, `Physical.infrastructure`, `Talent`, `Demand`, `Culture`, `New.knowledge`, `Networks`

Table 1 of the paper lists the indicators and sources.

The data file is **not included**. It contains values derived from licensed Crunchbase and CB Insights data, which cannot be redistributed. The public indicators come from the Australian government sources listed in Table 1. The derived SA4-level data matrix is available from the corresponding author on reasonable request, subject to the data providers' licence terms.

## How to run

1. Install R and the packages listed above.
2. Put `FSQCA_data.csv` in the `` folder. Script 05 also needs a `data/` folder inside `` holding `UV_ANZSIC_2021.xlsx`, `homeostasis_2023_fsqca.xlsx` and a copy of `FSQCA_data.csv`.
3. Set `` as the working directory and run scripts 01–06 in any order. Each one sources `00_common.R`.
4. Each script prints its results and writes them to text files in the working directory.

## Key settings (Section 3.4)

| Step | Setting |
| --- | --- |
| Transformation | Conditions: z-score, exponentiate, divide by the sample mean, cap at 5. Outcomes: divide by the sample mean, cap at 5. |
| Calibration | Direct method with anchors at the 25th (full non-membership), 50th (crossover) and 75th (full membership) percentiles; 0.001 added to scores below 1 |
| Necessity | Consistency > 0.90 and coverage > 0.50 |
| Sufficiency | Frequency ≥ 3; raw consistency ≥ 0.80 (homeostasis) and ≥ 0.85 (productive entrepreneurship); PRI ≥ 0.65 |
| Minimisation | CCubes; intermediate solution with directional expectations that the presence of every condition contributes to the outcome; core conditions identified from the parsimonious solution |

## Figures

Figs. 1 and 2 map the regions listed for each recipe in Tables 5 and 6, using ABS ASGS Edition 3 SA4 boundaries. They involve no further analysis.

## Licence

MIT (see `LICENSE`).
