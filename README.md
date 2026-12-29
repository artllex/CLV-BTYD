# Customer Lifetime Value (CLV) · Buy Till You Die (BTYD)

How often will customers buy again when there is no explicit cancellation event? This archive explores the repeat-purchase component of customer lifetime value in R. It contains 22 scripts and five R Markdown notebooks, preserved as originally written.

## Reading guide

- [BTYDplus model](BTYDplus%20model.Rmd) and [2024 analysis](BTYD%20final%202024.Rmd) show the experiment setup and cohort workflow.
- [Cohort construction](cohort.R) prepares observation windows and covariates.
- [BG/NBD](btyd%20BGNBD.R), [Pareto/NBD](btyd%20PNBD.R), [BG/BB](btyd%20BGBB.R) and variants explore different assumptions about purchasing and inactivity.
- [Validation](btyd%20valid.R) compares frequency distributions. The files with est, pred and valid suffixes separate estimation, prediction and validation.
- [Parameter smoothing](combine%20parameters.R) uses natural cubic splines.

## Reproducibility

The original paths and comments are preserved. The R code parses in R 4.6.1 with a Polish UTF-8 locale. The experiments have not been rerun. The original data and five sourced scripts are absent from this archive.

- `boot.R`
- `dataset input parameters.R`
- `get parametrized dataset.R`
- `intro plots.R`
- `audio alarm.R`

Review local source paths before running individual scripts. These are historical experiments, with multiple versions of the same analysis.
