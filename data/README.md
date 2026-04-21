# Data Directory

This directory contains raw and processed data files.

## /raw
- `support2_raw.rds` — Original SUPPORT2 dataset as loaded from Vanderbilt (generated on first run of `R/01_load_and_clean.R`)

## /processed
- `support_clean.rds` — Cleaned, renamed, and risk-stratified dataset (1,500 patients)
- `model_objects.rds` — Serialized KM fits, Cox model, and test statistics
- `data_dictionary.csv` — Plain-English variable descriptions

## Note on raw data
The raw data file is not committed to version control if it exceeds GitHub's 100MB limit.
It is regenerated automatically when you run:

```r
source("R/01_load_and_clean.R")
```

Data credit: Vanderbilt University Department of Biostatistics — https://hbiostat.org/data
