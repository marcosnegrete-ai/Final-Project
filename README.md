# STAT 156 Final Project

## Project Overview

This project reproduces and extends selected findings from
Bertrand and Mullainathan (2004), "Are Emily and Greg More
Employable Than Lakisha and Jamal?"

We reproduce the original study's Table 1 and Table 4,
Panel A, and conduct three additional causal inference
analyses: Lin's regression adjustment, AIPW estimation,
and heterogeneous treatment effects by resume quality.

## Data

- Original dataset: `Stat 156 Project Data.csv`
- Cleaned dataset: `data/cleaned_data_with_adid.csv`
- Observations: 4,870
- Retained variables: 17
- Job advertisement clusters: 1,323

## Reproducing the Results

Run the following commands from the repository root.

Required R packages: `sandwich` and `lmtest`.

```bash
Rscript code/prepare_data_with_adid.R
Rscript code/create_dataset_summary.R
Rscript code/table1_replication.R
Rscript code/table1_balance_check.R
Rscript code/table1_cluster_robust.R
Rscript code/lin_regression_adjustment.R
Rscript code/aipw_table1.R
Rscript code/table4_panelA_replication.R
Rscript code/table4_hte_reanalysis.R
Rscript code/table4_robustness_balance.R
```

Run the Lin script before AIPW because the AIPW script
uses the saved Lin comparison results.

## Results

Output tables are saved in `results/tables/`.

Main findings:

- Unadjusted callback advantage: 3.20 percentage points.
- Lin-adjusted ATE: 3.10 percentage points.
- AIPW ATE: 3.11 percentage points.
- Racial-name callback gap, low-quality resumes: 2.31 pp.
- Racial-name callback gap, high-quality resumes: 4.09 pp.

The estimated HTE interaction is not statistically
significant at the 5% level in either specification.

## Statistical Inference

Standard errors for the main regression analyses
are clustered by job advertisement.

## Reference

Bertrand, M., and Mullainathan, S. (2004).
"Are Emily and Greg More Employable Than Lakisha and Jamal?
A Field Experiment on Labor Market Discrimination."
American Economic Review, 94(4), 991-1013.
