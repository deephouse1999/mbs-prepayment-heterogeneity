# Borrower Heterogeneity in Agency MBS Prepayment

R code for the paper

> Yoon, Jeonghwan (2026). *Borrower Heterogeneity in Agency MBS Prepayment: A Clustering and Survival Analysis.* SSRN Abstract ID 7824158.
> https://papers.ssrn.com/sol3/papers.cfm?abstract_id=7824158

The script segments about 390,000 fixed-rate mortgages acquired by Fannie Mae in 2014 Q3 into clusters with k-means, then compares prepayment across clusters with Kaplan-Meier curves, a Cox proportional hazards model and a log-logistic parametric model with time-varying covariates.

## Files

| File | Purpose |
|---|---|
| `prepayment_clustering_survival.R` | The whole analysis, run top to bottom |

The R Markdown file that assembled the manuscript is not included.

## Data

No data is distributed here. All inputs are public and must be downloaded by the user.

| Input | Source | Expected location |
|---|---|---|
| Fannie Mae Single-Family Loan Performance Data, 2014 Q3 | https://datadynamics.fanniemae.com/data-dynamics/#/downloadLoanData/Single-Family (free registration) | `data/raw/2014Q3.fst` |
| FHFA House Price Index, all-transactions, state level | https://www.fhfa.gov/data/hpi | `data/aux/us_hpi.csv` |
| Freddie Mac Primary Mortgage Market Survey, 30-year fixed rate | https://www.freddiemac.com/pmms | `data/aux/us30yr_mortgage_rat.xlsx` |

Notes on preparing the inputs:

- **Loan performance file.** The script reads the quarter as an `fst` file with named columns (`loan_id`, `act_period`, `orig_rate`, `orig_upb`, `orig_date`, `oltv`, `dti`, `cscore_b`, `zb_dte`, `zero_bal_code`, ...). Fannie Mae distributes the quarter as a pipe-delimited text file without a header. That conversion was done with the R code Fannie Mae provides alongside the data on Data Dynamics, with the result written to `fst`; it is not reproduced in this repository. Field definitions are in Fannie Mae's file layout and glossary: https://capitalmarkets.fanniemae.com/resources/file/credit-risk/pdf/crt-file-layout-and-glossary.pdf
- **House price index.** `us_hpi.csv` needs the columns `hpi_type`, `hpi_flavor`, `place_id`, `yr`, `period`, `index_nsa`. The script keeps rows with a two-letter `place_id`, `hpi_type == 'traditional'` and an all-transactions `hpi_flavor`, and interpolates the quarterly index to monthly with `zoo::na.spline`.
- **Mortgage rate.** `us30yr_mortgage_rat.xlsx` needs two columns: `basis_dy` (date) and `us_rat` (rate in percent). Weekly observations are averaged by month.

## Folder layout

```
.
├── prepayment_clustering_survival.R
├── data/
│   ├── raw/        2014Q3.fst
│   ├── aux/        us_hpi.csv, us30yr_mortgage_rat.xlsx
│   └── processed/  created by the script
└── output/         created by the script
```

Run the script with the repository root as the working directory.

## What the script does

1. Reads the loan performance file, converts dates and keeps the first and last record of each loan.
2. Classifies terminations (zero balance code `01` is treated as voluntary prepayment), estimates borrower income from the payment and DTI, and collateral value from the balance and LTV.
3. Drops loans with missing key fields, involuntary terminations, and loans in GU, PR and VI.
4. Standardises six features (rate, balance, LTV, DTI, estimated income, estimated collateral value) and chooses the number of clusters by the silhouette coefficient on a 10% sample of each cluster.
5. Fits Kaplan-Meier curves and a Cox model by cluster.
6. Expands the data to loan-months, attaches the refinancing incentive and the state house price change (both lagged one month), and fits log-logistic models for the full sample and for each cluster.
7. Saves result tables to `output/tormd.rds` and figures to `output/`.

## Requirements

R with: `data.table`, `dplyr`, `tidyverse`, `janitor`, `lubridate`, `zoo`, `fst`, `readxl`, `cluster`, `survival`, `survminer`, `flexsurv`, `broom`, `ggsci`, `ggpubr`, `flextable`, `officer`, `scales`, `plotly`, `DT`, `gridExtra`, `vroom`, `rvest`. The script installs missing packages from the first block.

The loan-month expansion is memory-intensive.

## Known limitations

- **Cluster labels are not reproducible run to run.** `kmeans()` is called without a fixed seed (a seed is set only for the silhouette sample). Cluster numbers, and possibly a small share of assignments, can differ from those reported in the paper. Identify clusters by their mean characteristics rather than by number.
- This public version differs from the script used for the paper in housekeeping only: local absolute paths were replaced with relative ones, a plotting theme that lived in a separate helper file was inlined, and two references to objects that did not exist under those names were corrected. It has not been re-run end to end after these edits.

## Contact

Jeonghwan Yoon, jeonghwan.yoon.kr@gmail.com

The views expressed are those of the author and do not necessarily reflect those of the Korea Housing Finance Corporation.
