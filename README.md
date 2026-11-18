# Economic development and internal armed conflict

This STAT 139 final project investigates whether economic deterioration helps predict the onset of internal armed conflict in the following year. The project currently includes exploratory data analysis, a matched country-year dataset, preliminary logistic regression models, and revised graphs.

## Research question and hypotheses

**Can economic deterioration improve predictions of internal armed conflict beginning in the following year?**

- **Hypothesis 1.** Lower real GDP per capita growth is associated with higher next-year conflict-onset risk. In the economic logistic model, the null hypothesis is that the growth coefficient equals zero. The directional alternative is that it is negative.
- **Hypothesis 2.** Adding GDP per capita and economic growth improves predictions on later test years compared with a baseline using population and previous conflict history.

The analysis studies associations and predictive performance. A causal interpretation would require additional research design.

## Run the project in RStudio

1. Open `stat139.Rproj` from this folder.
2. If needed, install the packages once in the Console.

```r
install.packages(c("dplyr", "tidyr", "ggplot2"))
```

3. Run the following commands in order from the project root.

```r
source("conflict_prediction.R")
source("improve_graphs.R")
```

Both scripts automatically run `eda_simple.R` to prepare the economic table. To run only the original EDA, use `source("eda_simple.R")`. Open any script in the editor to read its numbered sections and run selected lines with Command + Return on a Mac.

The scripts read the local files in `data/`. They create their output folders and regenerate tables and figures when run. The current workflow uses R scripts and does not require rendering an R Markdown report.

## Main files and outputs

| File or folder | Purpose |
|---|---|
| `stat139.Rproj` | Opens the project in RStudio with this folder as its working directory |
| `eda_simple.R` | Imports and reshapes WDI data, removes regional aggregates, calculates growth, and creates descriptive tables and initial graphs |
| `conflict_prediction.R` | Matches economic and conflict records, constructs the eligible prediction sample, compares onset rates, and fits and evaluates preliminary models |
| `improve_graphs.R` | Creates revised economic histograms and onset-rate plots with country-bootstrap uncertainty intervals |
| `data/` | Local source datasets and country-code reference |
| `outputs_simple/` | Continuous and categorical summaries, quality checks, extreme inflation observations, missingness, and original EDA figures |
| `outputs_prediction/` | Country matching audits, eligible country-year panel, onset rates, model coefficients, test predictions, and performance scores |
| `outputs_graphs/` | Revised figures, onset-rate intervals, and the estimated rate difference |
| `report.Rmd` | Earlier preliminary report source retained in the folder. Its scope predates the current prediction analysis |

Start with `outputs_simple/continuous_summary.csv`, `outputs_prediction/onset_rates.csv`, `outputs_prediction/model_performance.csv`, and `outputs_graphs/onset_comparison.png`.

## Data sources

| Local file | Source and contents |
|---|---|
| `data/gdp_per_capita.csv` | World Bank WDI, real GDP per capita in constant 2015 US dollars, indicator `NY.GDP.PCAP.KD` |
| `data/population.csv` | World Bank WDI, total population, indicator `SP.POP.TOTL` |
| `data/inflation.csv` | World Bank WDI, annual consumer price inflation in percent, indicator `FP.CPI.TOTL.ZG` |
| `data/ucdp.csv` | UCDP/PRIO Armed Conflict Dataset v26.1, used for the initial conflict-record EDA |
| `data/ucdp_country_onset_25_1.csv` | UCDP Intrastate Country Level Onset Dataset v25.1, used for prediction outcomes and conflict history |
| `data/countrycode_reference.csv` | Reduced reference from the countrycode R package v1.9.0, used to match Gleditsch-Ward country numbers to ISO codes |
| `data/sources.csv` and `data/prediction_sources.csv` | Source and provenance logs |

The prediction script supplements the reference with explicit code mappings and documents exclusions around selected state transitions. UCDP abbreviations and World Bank ISO codes are different, so they must not be matched directly.

Sources and definitions are available from the [World Bank](https://data.worldbank.org/), [UCDP download center](https://ucdp.uu.se/downloads/), [UCDP onset codebook](https://ucdp.uu.se/downloads/onset/ucdp-codebook-onset-251.pdf), and [countrycode package](https://cran.r-project.org/package=countrycode).

## Observations and sample construction

The economic EDA covers 1990–2024 and contains 7,595 economy-year observations after excluding regional, income, and lending-group aggregates. An **economy-year** is one economy observed in one year, such as Peru in 1990. This initial sample includes territories as well as countries. The original UCDP EDA instead describes active conflict-years, so its row counts have a different denominator.

The prediction sample uses economic conditions in year t to predict an internal-conflict onset in year t+1. It includes internal and internationalized internal conflict. Predictor years run from 1990 through 2023, and outcomes run through 2024, matching the coverage of the onset dataset.

Countries must have no active internal conflict in t or t−1 and have consecutive UCDP observations for t−1, t, and t+1. The following year's official `onset2` indicator supplies the outcome. Country-years without a valid economic match are excluded and saved in an audit. Some transition years are also excluded to avoid matching predecessor states to current economic series.

The matched eligible panel contains 5,266 country-years. Of these, 5,159 have observed GDP growth and enter the descriptive decline comparison. The prediction dataset uses UCDP v25.1 consistently. Initial conflict summaries use v26.1, so the two releases' counts should not be assumed identical.

## Preliminary models

Two logistic regressions predict next-year onset probability.

- **Baseline model** uses log population and an indicator for previously observed internal conflict.
- **Economic model** adds log real GDP per capita and annual GDP per capita growth.

Both models use the same complete observations. Training predictor years are 1990–2013, and test predictor years are 2014–2023. A constant probability equal to the training onset rate provides an additional benchmark. Brier score and log loss evaluate the probabilities on later test years, with lower scores indicating better performance.

Inflation is summarized in the EDA but is omitted from these initial models because of its missing values and extreme observations. Prior conflict history refers to observed UCDP history since 1946.

## Current results

The descriptive comparison gives a next-year onset rate of 2.10% after economic decline (28 onsets in 1,333 country-years) and 1.83% after no decline (70 in 3,826). The difference is about 0.27 percentage points. Its 95% country-bootstrap interval, based on 1,000 draws, runs from approximately −0.61 to +1.31 percentage points and includes zero.

The economic model has lower test Brier score and log loss than the population-and-history baseline in the current split. The test contains 1,530 complete country-years and 24 onsets, so these results remain preliminary. Improvement from adding GDP level and growth together does not isolate the predictive contribution of growth alone.

These figures describe the currently saved outputs. Rerunning the scripts after changing data, exclusions, or dates may change them.

## Reading the revised graphs

- `gdp_growth.png` and `inflation.png` show observations between each variable's first and 99th percentiles. Their subtitles count the observations outside those views. These display choices do not remove extremes from the analysis data.
- `inflation_full_range.png` includes all observed inflation values on an asinh-transformed horizontal scale. The tick labels show the original percentages, but equal distances do not represent equal percentage-point changes.
- `onset_comparison.png` shows observed rates, sample counts, and 95% intervals from resampling whole countries. Resampling countries preserves dependence between observations from the same country.

On the economic histograms, the vertical axis counts country-year or economy-year observations within each bar's range. It does not count distinct countries. The onset comparison's vertical axis shows the percentage of eligible observations followed by onset.

## Limitations and remaining work

Missing economic values, country matching, and state-transition exclusions restrict the sample. Extreme inflation and growth values need source checks before any additional transformations or exclusions. Historical economic figures are revised and published with delays, so the current exercise uses retrospective data.

Conflict onsets are rare. Extend predictive evaluation with calibration, precision–recall measures, and additional time splits before drawing final conclusions. Formal coefficient tests should account for repeated observations within countries. The original late-1970s and early-1980s country examples fall outside the current analysis window.
