# Predicting corporate bankruptcy from financial ratios

R code behind our final report for **AI and Big Data Analytics** (Radboud University, minor Digital Experts & Business Analysts, 2026-2027).

**Research question:** *Are companies with lower profits more likely to go bankrupt than others?*

We use the [Taiwanese Bankruptcy Prediction](https://doi.org/10.24432/C5004D) dataset (UCI Machine Learning Repository): 6,819 firms listed on the Taiwan Stock Exchange between 1999 and 2009, with 95 financial ratios and a bankrupt/not-bankrupt label. Only 220 firms (3.2%) went bankrupt.

## Main results

| Method | What it shows |
|---|---|
| Exploratory analysis | Bankrupt firms have lower profitability (ROA 0.49 vs 0.56) and a higher debt ratio (0.19 vs 0.11) than firms still in business. |
| K-means clustering (k = 4) | A *Distressed* cluster with low profit and high debt holds 13% of all firms but 72% of all bankruptcies. |
| Naive Bayes classifier | On an unseen test set it catches 32 of 44 bankrupt firms (73% recall), with 91% specificity and an AUC of 0.92. |

The full interpretation and business recommendations are in the report.

## Repository structure

```
R/
  00_setup.R                 shared colours and save helpers for every figure
  01_data_preparation.R      import, checks, cleaning, standardising -> data/*.rds
  02_exploratory_analysis.R  Figure 1, Figures A1-A3
  03_kmeans_clustering.R     Figure 2, Figures A4-A7, Table A1
  04_naive_bayes.R           Figure 3, Figures A8-A9, Table A2
data/
  data.csv                   raw dataset (UCI)
  column_name_lookup.csv     original column names -> short snake_case names
figures/                     every figure in the report, made by the scripts above
deliverables/                the Word report and the PowerPoint presentation
archive/scripts/             earlier exercises, not part of the final report (not maintained)
```

The script numbers follow Appendix B of the report: Lab 1-2 is `01`, Lab 3 is `02`, Lab 4 is `03` and Lab 5 is `04`.

## How to run

1. Open `AIBD.Rproj` in RStudio, so the working directory is the project folder.
2. Install the packages once:
   ```r
   install.packages(c("tidyverse", "factoextra", "cluster", "e1071", "pROC"))
   ```
3. Run the scripts in order:
   ```r
   source("R/01_data_preparation.R")     # writes data/data_clean.rds and data/data_clean_scaled.rds
   source("R/02_exploratory_analysis.R")
   source("R/03_kmeans_clustering.R")
   source("R/04_naive_bayes.R")
   ```

Every figure is saved to `figures/`. Random seeds are fixed (`42` for k-means, `123` for the train/test split), so the numbers match the report exactly. Tested with R 4.5.1.

## Data cleaning in short

- **Missing values:** there are none, so all 6,819 firms are kept and nothing is imputed.
- **Net Income Flag:** dropped, because it has the same value for every firm.
- **Near-duplicates:** 17 ratios that correlate |r| > 0.95 with a ratio we keep are dropped.
- **Corrupted ratios:** 8 ratios with thousands of values in the billions, instead of the documented 0-1 range, are dropped.
- **Data-entry errors:** in the ratios we keep, the few remaining values above 1 are replaced by that ratio's median.
- **Standardising:** for modelling, every ratio is rescaled to mean 0 and standard deviation 1.

## Colour scheme

Every figure uses the same colours: grey for firms still in business or a reference value, and red for bankrupt firms or the risk signal. One blue highlight marks the *Strong* cluster in the cluster plots. The colours are defined once, in `R/00_setup.R`.

## Authors

Pepijn van der Linden, Danny Ma and Rimski Logtens.
