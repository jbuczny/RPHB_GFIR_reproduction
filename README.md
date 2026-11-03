# Reproduction of Maduneme (2024), "Some slice of climate anxiety … is good"

*Journal of Health Communication, 29*(sup1), 45–56. <https://doi.org/10.1080/10810730.2024.2354370>

This folder rebuilds the article's analyses in R from the OSF data, the PDF and the online supplement. No code was shared, so the analysis specification was worked out from the published numbers and is checked cell by cell against them.

## How to run

1.  Install the packages (once): `install.packages(c("here", "jsonlite", "robustbase", "VIM", "apaTables", "ggplot2", "flextable", "officer", "effects", "ggeffects"))`.
2.  Open `GFIR_reproduction.Rproj` (or `setwd()` to this folder).
3.  Run `source("2 Code/00_run_all.R")`. On the first run it downloads the source material into `1 Source data` (see below). It then rewrites everything in `3 Output`, which takes about 10 seconds.

## Source material

The data and the supplement are not stored in this repository. `2 Code/download_sources.R` downloads them from where they are published:

- **Data:** `climatechange_students_collective_efficacy.csv` from the `data` folder of the OSF project linked in the article's Data Availability Statement: <https://osf.io/pndaw/?view_only=19e04c842d8645a5be77619845b6aaa2>. The script checks the file against OSF's own checksum and against the version this reproduction was built on (MD5 `25d020dde12760698935642e7ed56037`).
- **Supplement:** `uhcm_a_2354370_sm6461.docx` from Taylor & Francis: <https://www.tandfonline.com/action/downloadSupplement?doi=10.1080%2F10810730.2024.2354370&file=uhcm_a_2354370_sm6461.docx>. Taylor & Francis may block scripted downloads. No script reads this file, so if the download fails the pipeline continues and prints how to save it from a browser.

Files already present with the expected checksum are not downloaded again; `options(gfir.force_download = TRUE)` forces a fresh download. The result of each check is written to `3 Output/logs/source_files.csv`.

## Structure

```         
1 Source data/          data and supplement, downloaded by download_sources.R (not in the repository)
2 Code/
  00_run_all.R          master script: package check, runs download_sources.R and 01-06, overall comparison
  download_sources.R    downloads the data (OSF) and the supplement (Taylor & Francis); checks checksums
  functions.R           paths, lmrob wrapper, formatting, comparison helpers
  01_data_imputation.R  mean imputation (scale scores) + KNN (frequency of media use); supplement checks
  02_table_A1_demographics.R
  03_table_A2_correlations.R
  04_tables_A3_A5_robust_regressions.R
  05_figure_1.R
  06_sensitivity_knn.R  how much the unreported KNN settings matter
  published/            values transcribed from the article + digitised Figure 1
3 Output/
  data/                 imputed data, data audit
  tables/               Tables A1-A5 (.docx in article layout, .csv full precision)
  figures/              figure_1.png/.pdf, figure_1_check_vs_published.png
  comparison/           published vs reproduced, cell by cell (start with comparison_summary.csv)
  logs/                 lmrob summaries, sessionInfo, package citations, source-file checksums
```

## Results in brief

| Item | Reproduced exactly |
|------------------------------------|------------------------------------|
| Table A1 | 25/25 counts; 23/25 percentages (2 hand-edited cells) |
| Table A2 | 50/57; all 40 cells without the KNN-imputed variable |
| Tables A3–A5 | 39/51. Of the rest: 2 rows swapped in the article, 1 copy error, 5 depend on the KNN settings, 4 are off by 0.001 |
| Figure 1 | within ±0.006 of the digitised published curve |

What it took to reproduce the article, and what the reproduction found:

- Covariates were not imputed (n = 394 in covariate models).
- In Tables A3/A4 the outcome is centred and political affiliation is centred.
- `lmrob()` defaults (MM-estimator) were used.
- In Table A5 the "Female = 1" row is the raw 1–6 gender code; the text's H2 fit statistics come from the correctly coded model.
- Figure 1 is drawn from OLS, not the robust model.
