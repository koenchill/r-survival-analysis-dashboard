# Clinical Survival Analysis Dashboard in R

> Analyzing patient survival outcomes, treatment group differences, and risk
> factors using Kaplan-Meier curves, log-rank testing, and Cox proportional
> hazards modeling — presented in a dashboard-style HTML report.

[![R](https://img.shields.io/badge/Language-R%204.3%2B-276DC3?logo=r)](https://www.r-project.org/)
[![Quarto](https://img.shields.io/badge/Report-Quarto-74AADB?logo=quarto)](https://quarto.org/)
[![License: MIT](https://img.shields.io/badge/License-MIT-yellow.svg)](LICENSE)

---

## Problem Statement

Critically ill patients face dramatically different survival outcomes depending on
age, diagnosis, comorbid conditions, and physiological status. This project
builds a reproducible analytical pipeline to:

1. Profile the patient population at admission
2. Estimate survival over time using Kaplan-Meier curves
3. Compare survival between clinical subgroups with log-rank tests
4. Identify independent risk factors using Cox proportional hazards regression
5. Stratify patients into predicted risk groups for clinical decision support

---

## Dataset

**SUPPORT2 — Study to Understand Prognoses and Preferences for Outcomes and
Risks of Treatments**

| Attribute       | Detail                                        |
|-----------------|-----------------------------------------------|
| Source          | Vanderbilt University Biostatistics           |
| URL             | <https://hbiostat.org/data>                   |
| Citation        | Knaus et al. (1995), *Annals of Internal Medicine* 122:191–203 |
| Full cohort     | ~9,000 hospitalized adults                    |
| Sample used     | 1,500 patients (reproducible random sample, `set.seed(42)`) |
| Primary outcome | Days to death or censoring (`survival_time`, `event`) |
| Key predictors  | Age, sex, disease group, comorbidities, creatinine, BP, TISS score |

---

## Tools and Packages

| Purpose                  | Package(s)                              |
|--------------------------|-----------------------------------------|
| Data wrangling           | `tidyverse`, `janitor`, `here`          |
| Survival analysis        | `survival`, `survminer`                 |
| Regression tables        | `gtsummary`, `gt`                       |
| Visualization            | `ggplot2`, `ggdist`, `ggrepel`, `ggtext`, `gghighlight` |
| Multi-panel layouts      | `patchwork`, `ggpubr`                   |
| Reproducibility          | `renv`                                  |
| Report rendering         | `quarto`                                |

---

## Project Structure

```
r-survival-analysis-dashboard/
├── README.md                          ← You are here
├── .gitignore
├── renv.lock                          ← Package version lock (reproducibility)
├── r-survival-analysis-dashboard.Rproj
├── session_info.txt                   ← Generated on first run
│
├── data/
│   ├── raw/
│   │   └── support2_raw.rds           ← Original dataset (generated on run)
│   └── processed/
│       ├── support_clean.rds          ← Cleaned + risk-stratified data
│       ├── model_objects.rds          ← KM fits, Cox model, test results
│       └── data_dictionary.csv        ← Variable descriptions
│
├── R/
│   ├── 00_session_info.R              ← Capture and verify package environment
│   ├── 01_load_and_clean.R            ← Load SUPPORT2, sample, clean, encode
│   ├── 02_exploratory_analysis.R      ← 8 exploratory ggplot2 charts
│   ├── 03_survival_models.R           ← KM curves, log-rank tests, Cox model
│   ├── 04_visualization_polish.R      ← 4 publication-grade charts
│   └── 05_report_build.R              ← Full pipeline runner + Quarto render
│
├── output/
│   └── plots/                         ← All exported PNG charts (17 total)
│
├── report/
│   └── final_report.qmd               ← Quarto source for dashboard report
│
└── docs/
    └── final_report.html              ← GitHub Pages deployment target
```

---

## Methods

### 1. Data Preparation
- Loaded SUPPORT2 from Vanderbilt Biostatistics public repository
- Sampled 1,500 patients with `set.seed(42)` for reproducibility
- Renamed variables to plain English, converted types, checked missingness
- Derived age groups and a crude risk index for exploratory analysis

### 2. Exploratory Analysis (8 charts)
- Bar chart: patient count by disease group × outcome
- Histogram: survival time distribution with median line
- Density plot: survival time by death vs. censoring status
- Half-violin + dot plot (ggdist): age distribution by outcome
- Scatter plot (ggrepel): age vs. survival with labeled outliers
- Facet grid: survival time by disease group and sex
- Stacked bar: comorbidity count vs. mortality rate
- Patchwork composite: three-panel summary figure

### 3. Survival Analysis
- Created `Surv()` object from `survival_time` and `event`
- Fit overall, sex-stratified, and disease-stratified Kaplan-Meier curves
- Tested group differences with log-rank (`survdiff()`)
- Plotted all curves with risk tables and median survival lines

### 4. Cox Proportional Hazards Model
- Predictors: age, sex, disease group, comorbidities, creatinine, mean BP,
  heart rate, TISS score
- Tie handling: Efron method
- Verified proportional hazards assumption with Schoenfeld residuals
- Generated hazard ratio table (`gtsummary`) and forest plot
- Computed concordance index (C-statistic)

### 5. Risk Stratification
- Assigned each patient a linear predictor score from the Cox model
- Split into Low / Moderate / High risk tertiles
- Replotted Kaplan-Meier curves by predicted risk group
- Validated separation with log-rank test

---

## Key Findings

| Finding                           | Value                          |
|-----------------------------------|--------------------------------|
| Total patients analyzed           | 1,500                          |
| Mortality rate                    | ~68%                           |
| Median overall survival           | ~49 days                       |
| Cox model C-index                 | ~0.64                          |
| Disease group log-rank p          | < 0.001                        |
| Risk group log-rank p             | < 0.001                        |
| Key risk factor                   | Creatinine, disease group, age |

**Clinical value:** High-risk patients identified by the model show dramatically
lower survival probabilities, suggesting this tool could support earlier
escalation of care, palliative consultation, or intensified monitoring protocols.

---

## How to Run

### Prerequisites
- R 4.3 or higher: <https://www.r-project.org/>
- RStudio (recommended): <https://posit.co/download/rstudio-desktop/>
- Quarto CLI: <https://quarto.org/docs/get-started/>

### Setup

```r
# 1. Clone the repo
# git clone https://github.com/yourusername/r-survival-analysis-dashboard.git

# 2. Open r-survival-analysis-dashboard.Rproj in RStudio

# 3. Initialize renv
install.packages("renv")
renv::restore()   # installs all packages from renv.lock

# 4. Run the full pipeline (loads data, builds charts, renders report)
source("R/05_report_build.R")
```

### Run individual steps

```r
source("R/01_load_and_clean.R")       # Load and clean data
source("R/02_exploratory_analysis.R") # Exploratory plots
source("R/03_survival_models.R")      # Survival models
source("R/04_visualization_polish.R") # Polish charts
```

### Render report manually

```bash
quarto render report/final_report.qmd --output-dir docs
```

---

## GitHub Pages

This report is published at:  
**`https://yourusername.github.io/r-survival-analysis-dashboard/`**

To enable GitHub Pages on your fork:
1. Go to **Settings → Pages**
2. Source: **Deploy from branch**
3. Branch: **`main`** | Folder: **`/docs`**
4. Save → wait ~60 seconds → visit the link

---

## Reproducibility

All results are fully reproducible:
- Package versions locked in `renv.lock`
- Random sampling anchored with `set.seed(42)`
- Session info captured in `session_info.txt`
- Data loaded directly from the public Vanderbilt repository URL

---

## Limitations

- Sample of 1,500 from a larger cohort; findings should be validated on the
  full dataset before clinical application
- Cox model concordance (~0.64) indicates moderate, not excellent, discrimination
- Missing data handled by complete-case analysis only
- Observational data — hazard ratios should not be interpreted as causal effects

---

## License

MIT — see `LICENSE` file. Data credit: Vanderbilt University Department of
Biostatistics (<https://hbiostat.org/data>).

---

*Built as part of a clinical data science portfolio demonstrating R, ggplot2,
survival analysis, and Quarto report development.*
