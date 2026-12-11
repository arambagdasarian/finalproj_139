# EDA: EARLIER CONFLICT HISTORY AND THE SAMPLE FOR HYPOTHESES 1 AND 1b
# This describes the data needed for the growth-and-conflict hypotheses. It
# builds the country-year table and summarizes it. It does not fit any model.
# Run scripts/02_conflict_prediction.R and scripts/04_vdem_clean.R first. They create the country
# matches and the cleaned V-Dem table that this script reads.

# 1. RUN OUR ECONOMIC DATA PREPARATION --------------------------------------
source("scripts/01_eda_simple.R")
library(dplyr)
library(tidyr)
dir.create("outputs/history", recursive = TRUE, showWarnings = FALSE)

# 2. READ THE CONFLICT, MATCH, AND V-DEM TABLES -------------------------------
# Active conflict comes from the UCDP onset file, as in scripts/02_conflict_prediction.R.
# An empty conflict_ids field means no active internal conflict that year.
onset <- read.csv("data/ucdp_country_onset_25_1.csv") %>%
  mutate(active_internal = as.integer(
    !is.na(conflict_ids) & trimws(conflict_ids) != "")) %>%
  select(gwno_a, ucdp_country = name, year, active_internal) %>%
  arrange(gwno_a, year)

# Reuse the audited UCDP-to-World Bank matches saved by scripts/02_conflict_prediction.R.
matches <- read.csv("outputs/prediction/country_matches.csv") %>%
  select(gwno_a, country_code)
vdem_clean <- read.csv("outputs/vdem/vdem_clean.csv") %>%
  select(country_code, year, v2x_polyarchy)

# 3. COUNT CONFLICT YEARS IN EARLIER WINDOWS --------------------------------
# Compute history from the whole UCDP record (from 1946), BEFORE restricting
# to 1990-2024, so a year in the 1990s can look back 15 years.
# The running total needs consecutive years within each country.
stopifnot(all(unlist(tapply(onset$year, onset$gwno_a, diff)) == 1))

# Years t-1 to t-5, t-6 to t-10, and t-11 to t-15 do not overlap. Each count
# is between 0 and 5. The windows are missing unless 15 prior years exist, so a
# short history is never treated as 'no conflict'.
history <- onset %>%
  group_by(gwno_a) %>%
  mutate(
    running_total = cumsum(active_internal),
    prior_years_observed = year - min(year),
    # Before a country's first record the running total is 0, so lag() fills
    # with 0. This matters for a country with exactly 15 prior years.
    conflict_years_1_to_5 = lag(running_total, 1, default = 0L) -
      lag(running_total, 6, default = 0L),
    conflict_years_6_to_10 = lag(running_total, 6, default = 0L) -
      lag(running_total, 11, default = 0L),
    conflict_years_11_to_15 = lag(running_total, 11, default = 0L) -
      lag(running_total, 16, default = 0L),
    across(starts_with("conflict_years_"),
           ~ ifelse(prior_years_observed >= 15, .x, NA_integer_))
  ) %>%
  ungroup() %>%
  select(-running_total)

# Spot check: a year's windows must add up to the conflict years in the 15
# years before it, for a country with a full history.
check <- history %>% filter(gwno_a == 700, year == 2010)   # Afghanistan
stopifnot(check$conflict_years_1_to_5 + check$conflict_years_6_to_10 +
          check$conflict_years_11_to_15 ==
          sum(onset$active_internal[onset$gwno_a == 700 &
                                    onset$year %in% 1995:2009]))

# 4. MATCH TO THE ECONOMIC AND V-DEM DATA -----------------------------------
# Same state-transition exclusions as scripts/02_conflict_prediction.R, so a predecessor
# state is never matched to the successor's economic series. These remove
# country-years. The conflict history behind the remaining years still comes
# from UCDP's continuous country code, so a successor state such as Russia
# looks back at the earlier state's record. We note this as a limitation.
matched <- history %>%
  filter(year >= 1990, year <= 2024) %>%
  left_join(matches, by = "gwno_a") %>%
  filter(
    !(gwno_a == 345 & year < 2007), # Yugoslavia/Serbia and Montenegro
    !(gwno_a == 365 & year < 1993), # Soviet Union/Russian Federation
    !(gwno_a == 260 & year < 1992), # German reunification
    !(gwno_a == 678 & year < 1992), # Yemeni unification
    !(gwno_a == 530 & year < 1994), # Eritrean independence
    !(gwno_a == 625 & year < 2013)  # South Sudanese independence
  ) %>%
  left_join(select(economy, country_code, year, country, gdp_per_capita,
                   previous_gdp, population, gdp_growth_pct),
            by = c("country_code", "year")) %>%
  left_join(vdem_clean, by = c("country_code", "year")) %>%
  mutate(log_gdp_lag = log(previous_gdp), log_population = log(population))
stopifnot(!anyDuplicated(matched[, c("gwno_a", "year")]))

# 5. COUNT WHAT EACH STEP LOSES ---------------------------------------------
# Each step removes the rows that fail it, in order. Missing values are never
# treated as zero growth or as peace.
step_matched <- matched %>% filter(!is.na(country))
step_history <- step_matched %>% filter(!is.na(conflict_years_1_to_5))
step_growth <- step_history %>%
  filter(!is.na(gdp_growth_pct), !is.na(log_gdp_lag), !is.na(log_population))
step_vdem <- step_growth %>% filter(!is.na(v2x_polyarchy))

sample_counts <- data.frame(
  description = c(
    "UCDP country-years 1990-2024, after state-transition exclusions",
    "Without a World Bank economy match",
    "With a World Bank economy match",
    "Fewer than 15 prior years of UCDP records",
    "With a full 15-year conflict history",
    "Missing GDP growth, lagged GDP, or population",
    "Missing V-Dem electoral democracy index",
    "Ready for the linear models (Hypotheses 1 and 1b)",
    "Countries ready for the linear models",
    "Ready rows with active internal conflict in year t"),
  n = c(nrow(matched),
        sum(is.na(matched$country)),
        nrow(step_matched),
        nrow(step_matched) - nrow(step_history),
        nrow(step_history),
        nrow(step_history) - nrow(step_growth),
        nrow(step_growth) - nrow(step_vdem),
        nrow(step_vdem),
        n_distinct(step_vdem$gwno_a),
        sum(step_vdem$active_internal == 1))
)
print(sample_counts)

# 6. SUMMARIZE THE CONFLICT HISTORY VARIABLES -------------------------------
# Summaries use every matched country-year, so n_missing shows how many have
# too short a history. Missingness is calculated BEFORE removing missing values.
history_variables <- c("conflict_years_1_to_5", "conflict_years_6_to_10",
                       "conflict_years_11_to_15")
window_summary <- step_matched %>%
  select(active_internal, all_of(history_variables)) %>%
  pivot_longer(everything(), names_to = "variable", values_to = "value") %>%
  group_by(variable) %>%
  summarise(
    n_missing = sum(is.na(value)),
    n_nonmissing = sum(!is.na(value)),
    missing_percent = 100 * mean(is.na(value)),
    mean = mean(value, na.rm = TRUE),
    median = median(value, na.rm = TRUE),
    sd = sd(value, na.rm = TRUE),
    IQR = IQR(value, na.rm = TRUE),
    minimum = min(value, na.rm = TRUE),
    maximum = max(value, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(match(variable, c("active_internal", history_variables)))
print(window_summary, width = Inf)

# Each window is a count from 0 to 5, so also show how many country-years fall
# at each count. Level counts exclude missing values.
window_levels <- step_matched %>%
  select(all_of(history_variables)) %>%
  pivot_longer(everything(), names_to = "variable", values_to = "level") %>%
  group_by(variable) %>%
  mutate(n_missing = sum(is.na(level)), n_nonmissing = sum(!is.na(level))) %>%
  filter(!is.na(level)) %>%
  count(variable, level, n_missing, n_nonmissing, name = "n_at_level") %>%
  mutate(percent_of_nonmissing = 100 * n_at_level / n_nonmissing) %>%
  select(variable, level, n_at_level, n_missing, n_nonmissing,
         percent_of_nonmissing) %>%
  arrange(match(variable, history_variables), level)
print(window_levels, n = Inf)

# 7. CHECK HOW MUCH THE WINDOWS OVERLAP -------------------------------------
# Conflict persists, so the windows are related to each other and to conflict
# in year t. Strong correlations make separate coefficients imprecise later.
correlations <- as.data.frame(round(cor(
  step_vdem[, c("active_internal", history_variables)]), 3))
correlations <- cbind(variable = rownames(correlations), correlations)
print(correlations)

# 8. LIST COUNTRIES WITH A SHORT HISTORY ------------------------------------
short_history <- step_matched %>%
  filter(is.na(conflict_years_1_to_5)) %>%
  group_by(country_code, country) %>%
  summarise(first_year = min(year), last_year = max(year),
            country_years_lost = n(), .groups = "drop") %>%
  arrange(desc(country_years_lost))
print(short_history, n = 15)

# 9. SAVE THE TABLES AND THE COUNTRY-YEAR TABLE -----------------------------
# growth_panel.csv is the table the linear models will use, with one row per
# country-year, after the steps above. It is data preparation, not a model.
growth_panel <- step_vdem %>%
  select(gwno_a, ucdp_country, country_code, country, year, gdp_growth_pct,
         active_internal, all_of(history_variables), log_gdp_lag,
         log_population, v2x_polyarchy)
write.csv(sample_counts, "outputs/history/sample_counts.csv", row.names = FALSE)
write.csv(window_summary, "outputs/history/window_summary.csv", row.names = FALSE)
write.csv(window_levels, "outputs/history/window_levels.csv", row.names = FALSE)
write.csv(correlations, "outputs/history/window_correlations.csv", row.names = FALSE)
write.csv(short_history, "outputs/history/short_history_countries.csv", row.names = FALSE)
write.csv(growth_panel, "outputs/history/growth_panel.csv", row.names = FALSE)

message("Finished. Open outputs/history for the tables and the country-year panel.")
