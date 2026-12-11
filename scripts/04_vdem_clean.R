# CLEAN THE V-DEM DATA
# This follows the same steps as scripts/01_eda_simple.R: load, restrict the years,
# check quality, audit the country matches, summarize, and save the tables.

# 1. RUN OUR ECONOMIC DATA PREPARATION --------------------------------------
# We need the economy table to check that V-Dem countries match World Bank codes.
source("scripts/01_eda_simple.R")
library(dplyr)
library(tidyr)
dir.create("outputs/vdem", recursive = TRUE, showWarnings = FALSE)

# 2. READ THE V-DEM DATA ----------------------------------------------------
# The file holds one big data frame called vdem: one row per country-year,
# 4,618 columns, 1789-2025. We keep only the columns we plan to use.
load("data/vdem.RData")

# Indices run from 0 to 1 (higher = more of the concept), except v2x_regime,
# which is a category coded 0-3.
#   v2x_polyarchy    electoral democracy
#   v2x_libdem       liberal democracy
#   v2x_regime       regime type (0 closed autocracy, 1 electoral autocracy,
#                    2 electoral democracy, 3 liberal democracy)
#   v2x_civlib       civil liberties
#   v2x_clphy        physical violence (higher = fewer violations)
#   v2x_corr         political corruption (higher = more corruption)
#   v2x_jucon        judicial constraints on the executive
#   v2x_ex_military  executive's ties to the military
#   v2x_neopat       neopatrimonial rule
vdem_variables <- c("v2x_polyarchy", "v2x_libdem", "v2x_regime", "v2x_civlib",
                    "v2x_clphy", "v2x_corr", "v2x_jucon", "v2x_ex_military",
                    "v2x_neopat")
stopifnot(all(vdem_variables %in% names(vdem)))

# 3. SELECT, RENAME, AND RESTRICT THE YEARS ---------------------------------
# V-Dem's country_text_id uses the same three-letter style as the World Bank
# country code, so we can match on BOTH country_code and year like in
# scripts/01_eda_simple.R. The matches are audited in section 6.
# The window is 1990-2024, matching the economic data.
vdem_clean <- as_tibble(vdem) %>%
  select(country = country_name, country_code = country_text_id,
         year, all_of(vdem_variables)) %>%
  filter(year >= 1990, year <= 2024) %>%
  arrange(country_code, year)

# Regime type is a category with numeric codes, so label it as a factor.
vdem_clean <- vdem_clean %>%
  mutate(regime_type = factor(v2x_regime, levels = 0:3,
    labels = c("Closed autocracy", "Electoral autocracy",
               "Electoral democracy", "Liberal democracy")))

# 4. BASIC DATA QUALITY CHECKS ----------------------------------------------
# Check for duplicated country-years. A result of zero is expected.
sum(duplicated(vdem_clean[, c("country_code", "year")]))

# The indices should lie between 0 and 1. Count anything outside that range.
index_variables <- setdiff(vdem_variables, "v2x_regime")
quality_checks <- vdem_clean %>%
  summarise(
    total_country_years = n(),
    countries = n_distinct(country_code),
    duplicated_country_years = sum(duplicated(cbind(country_code, year))),
    indices_outside_0_1 = sum(unlist(across(all_of(index_variables),
                                            ~ .x < 0 | .x > 1)), na.rm = TRUE),
    complete_vdem_rows = sum(complete.cases(across(all_of(vdem_variables))))
  )
print(quality_checks, width = Inf)

# 5. SUMMARIZE THE VARIABLES --------------------------------------------------
# Missingness is calculated BEFORE removing missing values.
continuous_table <- vdem_clean %>%
  select(all_of(index_variables)) %>%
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
  )
print(continuous_table, width = Inf)

regime_table <- vdem_clean %>%
  count(regime_type, name = "n_country_years") %>%
  mutate(percent = 100 * n_country_years / sum(n_country_years))
print(regime_table)

# 6. AUDIT THE MATCH TO THE WORLD BANK ECONOMIES ----------------------------
# V-Dem includes entities with no World Bank economy (for example Taiwan and
# the historical states in 1990). Some World Bank economies, mostly small
# territories, are missing from V-Dem. Neither side is dropped yet; we record
# who does not match so the merge can treat them on purpose.
vdem_not_in_economy <- vdem_clean %>%
  filter(!country_code %in% economy$country_code) %>%
  group_by(country_code, country) %>%
  summarise(first_year = min(year), last_year = max(year), .groups = "drop")
economy_not_in_vdem <- economy %>%
  filter(!country_code %in% vdem_clean$country_code) %>%
  group_by(country_code, country) %>%
  summarise(first_year = min(year), last_year = max(year), .groups = "drop")
print(vdem_not_in_economy)
print(economy_not_in_vdem, n = Inf)

# 7. MERGE V-DEM INTO THE PREDICTION PANEL ----------------------------------
# Run scripts/02_conflict_prediction.R first if eligible_panel.csv does not exist.
# Each panel row is a country's conditions in year t paired with the onset
# outcome in t+1. Matching V-Dem on the SAME year t keeps every predictor at
# t or earlier, so no future information enters.
panel <- read.csv("outputs/prediction/eligible_panel.csv")
stopifnot(!anyDuplicated(vdem_clean[, c("country_code", "year")]))

panel_vdem <- panel %>%
  left_join(select(vdem_clean, -country), by = c("country_code", "year"))
stopifnot(nrow(panel_vdem) == nrow(panel))   # the join must not add rows

# Keep an audit of what the merge loses before dropping anything.
# A row has no V-Dem record if the whole set of indices is missing.
panel_vdem <- panel_vdem %>%
  mutate(vdem_matched = !is.na(v2x_polyarchy) | !is.na(v2x_libdem) |
                        !is.na(v2x_civlib),
         vdem_complete = complete.cases(across(all_of(vdem_variables))))

merge_counts <- data.frame(
  description = c("Eligible panel country-years", "No V-Dem record",
                  "V-Dem record with some missing values",
                  "Complete V-Dem values", "Next-year onsets, all rows",
                  "Next-year onsets, complete V-Dem rows"),
  n = c(nrow(panel_vdem), sum(!panel_vdem$vdem_matched),
        sum(panel_vdem$vdem_matched & !panel_vdem$vdem_complete),
        sum(panel_vdem$vdem_complete), sum(panel_vdem$onset_next_year),
        sum(panel_vdem$onset_next_year[panel_vdem$vdem_complete]))
)
print(merge_counts)

dropped_rows <- panel_vdem %>%
  filter(!vdem_complete) %>%
  select(country, country_code, year, onset_next_year, vdem_matched)

# The final panel keeps only rows with complete V-Dem values, so every model
# fitted on it uses the same rows. The flags were only needed for the audit.
panel_final <- panel_vdem %>%
  filter(vdem_complete) %>%
  select(-vdem_matched, -vdem_complete)

# 8. SUMMARY TABLES FOR THE FINAL PANEL -------------------------------------
# These describe the data we actually model: one row per country-year, with
# conditions in year t and the onset outcome in t+1. They differ from the tables
# above, which describe the full source files before the eligibility rules.
# Missingness is calculated BEFORE removing missing values.
panel_continuous_variables <- c("gdp_per_capita", "gdp_growth_pct", "population",
                                "inflation_pct", index_variables)

panel_continuous_table <- panel_final %>%
  select(all_of(panel_continuous_variables)) %>%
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
  arrange(match(variable, panel_continuous_variables))
print(panel_continuous_table, width = Inf)

# The 0/1 outcome and history indicator are categories, not measurements, so
# they get labeled levels. Missing and nonmissing totals repeat across the
# levels of each variable, and level counts exclude missing values.
panel_categories <- panel_final %>%
  transmute(
    next_year_onset = ifelse(onset_next_year == 1, "Onset", "No onset"),
    prior_internal_conflict = ifelse(prior_internal_conflict == 1,
                                     "Prior conflict", "No prior conflict"),
    downturn,
    regime_type = as.character(regime_type)
  ) %>%
  pivot_longer(everything(), names_to = "variable", values_to = "level")

panel_category_totals <- panel_categories %>%
  group_by(variable) %>%
  summarise(n_missing = sum(is.na(level)),
            n_nonmissing = sum(!is.na(level)), .groups = "drop")

panel_categorical_table <- panel_categories %>%
  filter(!is.na(level)) %>%
  count(variable, level, name = "n_at_level") %>%
  left_join(panel_category_totals, by = "variable") %>%
  mutate(percent_of_nonmissing = 100 * n_at_level / n_nonmissing)
print(panel_categorical_table, n = Inf)

# 9. SAVE THE CLEANED DATA AND TABLES ---------------------------------------
# panel_with_vdem.csv has complete V-Dem rows only. The rows removed are
# listed in dropped_rows.csv.
write.csv(panel_continuous_table, "outputs/vdem/panel_continuous_summary.csv",
          row.names = FALSE)
write.csv(panel_categorical_table, "outputs/vdem/panel_categorical_summary.csv",
          row.names = FALSE)
write.csv(panel_final, "outputs/vdem/panel_with_vdem.csv", row.names = FALSE)
write.csv(merge_counts, "outputs/vdem/merge_counts.csv", row.names = FALSE)
write.csv(dropped_rows, "outputs/vdem/dropped_rows.csv", row.names = FALSE)
write.csv(vdem_clean, "outputs/vdem/vdem_clean.csv", row.names = FALSE)
write.csv(continuous_table, "outputs/vdem/continuous_summary.csv", row.names = FALSE)
write.csv(regime_table, "outputs/vdem/regime_summary.csv", row.names = FALSE)
write.csv(quality_checks, "outputs/vdem/quality_checks.csv", row.names = FALSE)
write.csv(vdem_not_in_economy, "outputs/vdem/vdem_not_in_economy.csv", row.names = FALSE)
write.csv(economy_not_in_vdem, "outputs/vdem/economy_not_in_vdem.csv", row.names = FALSE)

message("Finished. Open outputs/vdem for the cleaned data and tables.")
