# Economic Decline and Internal Armed Conflict

**STAT 139 Final Project** Zaid Al-Ississ, Aram Bagdasarian, Kseniia Burdiuzha

We study whether economic deterioration is related to internal armed conflict across countries from 1990 to 2024. Using one observation per country per year, we ask three questions:

1. **Hypothesis 1.** Is real GDP per capita growth lower in years with an active internal conflict? (OLS with country-clustered standard errors)
2. **Hypothesis 2.** Is lower growth in year *t* associated with higher odds of a new internal conflict in year *t*+1? (Ordinary logistic regression and logistic regression with a country random intercept)
3. **Hypothesis 3.** Do GDP per capita and its growth improve predictions of conflict onset in later years that the model did not see? (Out-of-sample comparison with a country bootstrap)

All results describe associations, not causal effects.

---

## How to reproduce our results

**Requirements:** R (we used 4.4.1) and RStudio. LaTeX is needed only to render the notebooks to PDF.

1. Clone or download this repository.
2. Open **`finalproj_139.Rproj`** in RStudio. This sets the working directory to the project folder, which every script assumes.
3. Install the packages once, in the RStudio Console:

   ```r
   install.packages(c("dplyr", "tidyr", "ggplot2", "scales", "car", "lme4", "rmarkdown", "knitr", "sandwich", "lmtest"))
   # Only if you do not already have LaTeX:
   install.packages("tinytex"); tinytex::install_tinytex()
   ```

4. Run everything:

   ```r
   source("run_all.R")
   ```

This takes under a minute. It rebuilds every table and figure in `outputs/` from the raw data in `data/` and renders the notebooks in `notebooks/` to PDF. **No data are downloaded.** The bootstrap uses a fixed seed, so the numbers match ours exactly.

You can also run any single step on its own, for example `source("scripts/06_hypothesis3.R")`, or open a notebook and knit it. Later steps read files written by earlier ones, so run the scripts in number order, or run `run_all.R` once first.

---

## What is in this repository

```
finalproj_139/
├── README.md
├── finalproj_139.Rproj        Open this in RStudio
├── run_all.R                  Runs the full analysis from start to finish
├── data/                      Raw input data (unchanged from the sources)
├── scripts/                   Analysis scripts, numbered in the order they run
├── notebooks/                 R Markdown notebooks and their rendered PDFs
└── outputs/                   Every table (.csv) and figure the scripts produce
    ├── eda/                   Economic summaries, quality checks, missingness
    ├── prediction/            Onset panel, onset rates, preliminary models
    ├── graphs/                Revised EDA figures and bootstrap intervals
    ├── vdem/                  Cleaned V-Dem data and merge audit
    ├── history/               Panel for proposed adjusted models
    ├── h1/                    Unadjusted OLS, diagnostics and figures
    └── h3/                    Hypothesis 3 tests, robustness, and calibration
```

### Analysis pipeline

| Step | File | What it does | Main outputs |
|---|---|---|---|
| 1 | `scripts/01_eda_simple.R` | Reads the World Bank files, removes regional and income-group aggregates, reshapes to one row per country-year, computes GDP per capita growth and the downturn indicator, and summarizes every variable and its missingness. | `outputs/eda/` |
| 2 | `scripts/02_conflict_prediction.R` | Matches World Bank countries to UCDP country codes, builds the **onset panel** (country-years at peace in *t*−1 and *t*, paired with onset in *t*+1), compares onset rates after a decline versus no decline, and fits the preliminary logistic models. | `outputs/prediction/eligible_panel.csv`, `onset_rates.csv`, `model_performance.csv` |
| 3 | `scripts/03_improve_graphs.R` | Draws the growth and inflation histograms and estimates a 95% interval for the onset-rate difference by resampling whole countries. | `outputs/graphs/` |
| 4 | `scripts/04_vdem_clean.R` | Cleans the V-Dem indices and merges them into the onset panel, recording every row that is dropped. | `outputs/vdem/panel_with_vdem.csv`, `merge_counts.csv` |
| 5 | `scripts/05_conflict_history_eda.R` | Builds the **growth panel** (all country-years, with active conflict and counts of conflict years 1–5, 6–10, and 11–15 years earlier) for proposed adjusted models. | `outputs/history/growth_panel.csv` |
| 6 | `scripts/06_hypothesis3.R` | **Hypothesis 3.** Trains a baseline and an economic logistic model on 1990–2013, scores them on 2014–2023 with log loss and Brier score, tests the improvement with a country bootstrap, and checks other training cutoffs and calibration. | `outputs/h3/` |
| 7 | `scripts/07_hypothesis1.R` | Unadjusted OLS, country-clustered tests, diagnostics, winsorization and figures. Requires outputs from steps 2 and 4. | `outputs/h1/` |
| – | `notebooks/logistic_model.Rmd` | **Hypothesis 2.** Ordinary and random-intercept logistic regressions for next-year onset, with checks of linearity in the log-odds, multicollinearity, and influential observations. | `notebooks/logistic_model.pdf` |
| – | `notebooks/report.Rmd` | Exploratory data analysis report (sample construction, variable summaries, missingness, and the proposed models). Reads the saved outputs. | `notebooks/report.pdf` |
| – | `notebooks/project.Rmd` | Initial data loading and checks for 20 Latin American countries, the project's original regional focus. Not needed for the final results. | (renders locally) |

### Two analysis samples

The research questions require different samples, so we build two samples.


- **Growth panel (Hypothesis 1).** Script 07 uses 6,494 observations in 192 countries, including 1,002 active-conflict years. To reproduce the reported sample, it retains Ethiopia in 1990–1993 and excludes Serbia in 2007, unlike script 05. It requires neither V-Dem controls nor 15 years of history. In `tests.csv`, all intervals are two-sided. The active mean has a lower-tail test. The variance comparison uses country clustering, while the conventional Breusch–Pagan test assumes independence.
- **Onset panel (Hypotheses 2 and 3).** A country-year is included only if the country had no active internal conflict in *t*−1 or *t*, because a new conflict cannot begin while one is already under way. Predictors from year *t* are paired with onset in year *t*+1. This gives 5,266 country-years, of which 5,159 have observed growth. Requiring complete V-Dem data leaves 4,542. About 2% are followed by an onset.

**Additional history sample for proposed adjusted models.** Countries with fewer than 15 years of prior conflict records are excluded to ensure the history windows are complete. This yields 5,416 country-years across 171 countries, 957 of which have active internal conflict.

---

## Data

All datasets are included in `data/`, so nothing needs to be downloaded. `data/sources.csv` and `data/prediction_sources.csv` record each file's source URL, version, and MD5 checksum. `data/download_data.R` shows how the World Bank, UCDP/PRIO, and V-Dem files were obtained.

| File | Contents | Source and version | License |
|---|---|---|---|
| `gdp_per_capita.csv` | Real GDP per capita, constant 2015 US dollars | [World Bank WDI](https://data.worldbank.org/indicator/NY.GDP.PCAP.KD), `NY.GDP.PCAP.KD` | CC BY 4.0 |
| `population.csv` | Total population | [World Bank WDI](https://data.worldbank.org/indicator/SP.POP.TOTL), `SP.POP.TOTL` | CC BY 4.0 |
| `inflation.csv` | Consumer price inflation, annual % | [World Bank WDI](https://data.worldbank.org/indicator/FP.CPI.TOTL.ZG), `FP.CPI.TOTL.ZG` | CC BY 4.0 |
| `ucdp.csv` | One row per active armed conflict per year, 1946–2025 | [UCDP/PRIO Armed Conflict Dataset](https://ucdp.uu.se/downloads/) v26.1 | CC BY 4.0 |
| `ucdp_country_onset_25_1.csv` | One row per country per year, with active internal conflict and onset indicators | [UCDP Intrastate Country Level Onset Dataset](https://ucdp.uu.se/downloads/) v25.1 | CC BY 4.0 |
| `countrycode_reference.csv` | Lookup table matching Gleditsch–Ward country numbers to ISO codes | [countrycode](https://cran.r-project.org/package=countrycode) R package v1.9.0 | GPL-3 |
| `vdem.RData` | Democracy and governance indices for each country-year | [V-Dem](https://v-dem.net/data/) v16 | CC BY-SA 4.0 |

**Notes on the data**

- World Bank CSVs have four metadata lines before the header, which the scripts skip.
- UCDP and the World Bank use different country codes. They are matched through `countrycode_reference.csv`, with explicit fixes and with years around state breakups (such as the Soviet Union and Yugoslavia) excluded. Every match and exclusion is saved in `outputs/prediction/country_matches.csv` and `unmatched_country_years.csv`.
- Missing values are kept as missing. They are never treated as zero growth or as a year of peace.
- Inflation has extreme values, up to 23,773% (DR Congo, 1994). They are real and are kept in the data. Figures that trim them say so in their captions.

## References

- World Bank. *World Development Indicators*. Retrieved November 2026.
- Davies, S., Pettersson, T., & Öberg, M. (2026). Organized violence 1989–2025, and violent political protests. *Journal of Peace Research*.
- Gleditsch, N. P., Wallensteen, P., Eriksson, M., Sollenberg, M., & Strand, H. (2002). Armed conflict 1946–2001: A new dataset. *Journal of Peace Research*, 39(5), 615–637.
- Coppedge, M., et al. (2026). *V-Dem Dataset v16*. Varieties of Democracy Project.
- Arel-Bundock, V., Enevoldsen, N., & Yetman, C. (2018). countrycode: An R package to convert country names and country codes. *Journal of Open Source Software*, 3(28), 848.
