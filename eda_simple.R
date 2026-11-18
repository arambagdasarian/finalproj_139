# PRELIMINARY EDA: ECONOMIC CONDITIONS AND ARMED CONFLICT

# 1. LOAD PACKAGES ----------------------------------------------------------
library(dplyr)
library(tidyr)

# 2. READ THE DATA ---------------------------------------------------------
# The earlier script placed copies of your downloads in the data folder.
# Working inside stat139.Rproj makes these relative paths work.
gdp <- read.csv("data/gdp_per_capita.csv", skip = 4, check.names = FALSE)
population <- read.csv("data/population.csv", skip = 4, check.names = FALSE)
inflation <- read.csv("data/inflation.csv", skip = 4, check.names = FALSE)

# Some UCDP code fields contain multiple codes. Read them as text first.
conflict <- read.csv("data/ucdp.csv", colClasses = "character", na.strings = "")
conflict$year <- as.integer(conflict$year)

head(gdp[, 1:7])
head(conflict[, c("location", "year", "type_of_conflict", "intensity_level")])

# 3. RESHAPE EACH ECONOMIC FILE --------------------------------------------
# Before: one row per economy, one column per year.
# After: one row per economy-year, with a column holding the measurement.
gdp_long <- gdp %>%
  select(`Country Name`, `Country Code`, `1960`:`2025`) %>%
  pivot_longer(`1960`:`2025`, names_to = "year", values_to = "gdp_per_capita") %>%
  rename(country = `Country Name`, country_code = `Country Code`) %>%
  mutate(year = as.integer(year), gdp_per_capita = as.numeric(gdp_per_capita))

population_long <- population %>%
  select(`Country Code`, `1960`:`2025`) %>%
  pivot_longer(`1960`:`2025`, names_to = "year", values_to = "population") %>%
  rename(country_code = `Country Code`) %>%
  mutate(year = as.integer(year), population = as.numeric(population))

inflation_long <- inflation %>%
  select(`Country Code`, `1960`:`2025`) %>%
  pivot_longer(`1960`:`2025`, names_to = "year", values_to = "inflation_pct") %>%
  rename(country_code = `Country Code`) %>%
  mutate(year = as.integer(year), inflation_pct = as.numeric(inflation_pct))

# 4. COMBINE ECONOMIC VARIABLES --------------------------------------------
# Match by BOTH country code and year. Country names alone can be ambiguous.
economy <- gdp_long %>%
  left_join(population_long, by = c("country_code", "year")) %>%
  left_join(inflation_long, by = c("country_code", "year"))

# Remove regional, income, and lending-group totals in these exports.
# Individual economies and territories remain for this preliminary EDA.
aggregate_codes <- c(
  "AFE", "AFW", "ARB", "CEB", "CSS", "EAP", "EAR", "EAS", "ECA", "ECS",
  "EMU", "EUU", "FCV", "HIC", "HPC", "IBD", "IBT", "IDA", "IDB", "IDX",
  "INX", "LAC", "LCN", "LDC", "LIC", "LMC", "LMY", "LTE", "MEA", "MIC",
  "MNA", "NAC", "OED", "OSS", "PRE", "PSS", "PST", "SAS", "SSA", "SSF",
  "SST", "TEA", "TEC", "TLA", "TMN", "TSA", "TSS", "UMC", "WLD"
)
economy <- economy %>% filter(!country_code %in% aggregate_codes)

# Check for duplicated economy-years. A result of zero is expected.
sum(duplicated(economy[, c("country_code", "year")]))

# 5. CALCULATE GDP PER CAPITA GROWTH ----------------------------------------
# Growth = 100 * (current GDP / previous GDP - 1).
# group_by keeps the previous observation within the same economy.
# arrange puts the years in order; lag takes the previous year's value.
# Missing or nonpositive GDP levels produce missing growth.
economy <- economy %>%
  arrange(country_code, year) %>%
  group_by(country_code) %>%
  mutate(
    previous_gdp = lag(gdp_per_capita),
    gdp_growth_pct = if_else(
      gdp_per_capita > 0 & previous_gdp > 0,
      100 * (gdp_per_capita / previous_gdp - 1),
      NA_real_
    )
  ) %>%
  ungroup()

# Provisional EDA window. Growth in 1990 can still use GDP from 1989.
# This period does not show the earlier crisis episodes discussed in the chat.
economy <- economy %>% filter(year >= 1990, year <= 2024)
conflict_recent <- conflict %>% filter(year >= 1990, year <= 2024)

# 6. CREATE CATEGORICAL VARIABLES ------------------------------------------
economy <- economy %>%
  mutate(downturn = case_when(
    is.na(gdp_growth_pct) ~ NA_character_,
    gdp_growth_pct < 0 ~ "Decline",
    gdp_growth_pct >= 0 ~ "No decline"
  ))

# Numeric UCDP codes represent categories, not continuous measurements.
conflict_recent <- conflict_recent %>%
  mutate(
    conflict_type = factor(type_of_conflict, levels = c("1", "2", "3", "4"),
      labels = c("Extrasystemic", "Interstate", "Internal", "Internationalized internal")),
    intensity = factor(intensity_level, levels = c("1", "2"),
      labels = c("Minor armed conflict", "War")),
    incompatibility_category = factor(incompatibility, levels = c("1", "2", "3"),
      labels = c("Territory", "Government", "Government and territory"))
  )

# 7. CONTINUOUS VARIABLE SUMMARY TABLE -------------------------------------
# Put the four measurements in one value column so one summary operation
# can calculate the same statistics for each variable.
# Missingness is calculated BEFORE removing missing values.
continuous_table <- economy %>%
  select(gdp_per_capita, gdp_growth_pct, population, inflation_pct) %>%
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

# Units: GDP per capita = constant 2015 US dollars; population = persons;
# GDP growth and inflation = annual percent change.
# These are equally weighted economy-year summaries, not global averages.

# 8. CATEGORICAL VARIABLE SUMMARY TABLES -----------------------------------
# These tables keep the two observational units separate:
#   economic data: economy-years, including peaceful years;
#   UCDP data: active conflict-years, with potentially several per country.
# Missing and nonmissing totals repeat across each variable's level rows.

economic_categories <- economy %>%
  select(country, downturn) %>%
  pivot_longer(everything(), names_to = "variable", values_to = "level")

economic_category_totals <- economic_categories %>%
  group_by(variable) %>%
  summarise(n_missing = sum(is.na(level)),
            n_nonmissing = sum(!is.na(level)), .groups = "drop")

economic_category_counts <- economic_categories %>%
  filter(!is.na(level)) %>%
  count(variable, level, name = "n_at_level")

economic_categorical_table <- economic_category_counts %>%
  left_join(economic_category_totals, by = "variable")

conflict_categories <- conflict_recent %>%
  transmute(
    location,
    conflict_type = as.character(conflict_type),
    intensity = as.character(intensity),
    incompatibility_category = as.character(incompatibility_category)
  ) %>%
  pivot_longer(everything(), names_to = "variable", values_to = "level")

conflict_category_totals <- conflict_categories %>%
  group_by(variable) %>%
  summarise(n_missing = sum(is.na(level)),
            n_nonmissing = sum(!is.na(level)), .groups = "drop")

conflict_category_counts <- conflict_categories %>%
  filter(!is.na(level)) %>%
  count(variable, level, name = "n_at_level")

conflict_categorical_table <- conflict_category_counts %>%
  left_join(conflict_category_totals, by = "variable")

print(economic_categorical_table %>% filter(variable == "downturn"))
print(conflict_categorical_table %>% filter(variable != "location"), n = Inf)
# Full country/location lists are in the exported tables below.

# 9. BASIC DATA QUALITY CHECKS --------------------------------------------
# How many rows have every economic measurement available?
quality_checks <- economy %>%
  summarise(
    total_economy_years = n(),
    complete_economic_rows = sum(complete.cases(
      gdp_per_capita, gdp_growth_pct, population, inflation_pct)),
    nonpositive_gdp = sum(gdp_per_capita <= 0, na.rm = TRUE),
    nonpositive_population = sum(population <= 0, na.rm = TRUE)
  )
print(quality_checks, width = Inf)

# List extreme inflation values for investigation. Keep them in the data.
# Hyperinflation can be real, and negative inflation can also be valid.
extreme_inflation <- economy %>%
  filter(!is.na(inflation_pct)) %>%
  arrange(desc(abs(inflation_pct))) %>%
  select(country, year, inflation_pct) %>%
  slice_head(n = 10)
print(extreme_inflation)

# 10. SIMPLE GRAPHS --------------------------------------------------------
# Save plots to a separate folder so the earlier outputs are preserved.
dir.create("outputs_simple", showWarnings = FALSE)

png("outputs_simple/economic_distributions.png", width = 1200, height = 600)
par(mfrow = c(1, 2))
hist(economy$gdp_growth_pct, breaks = 50,
     main = "GDP per capita growth", xlab = "Annual growth (%)", col = "lightblue")
hist(economy$inflation_pct, breaks = 50,
     main = "Inflation, including extreme values", xlab = "Annual inflation (%)", col = "tan")
dev.off()

# Compare missingness over time for each economic variable.
missing_by_year <- economy %>%
  group_by(year) %>%
  summarise(
    gdp = 100 * mean(is.na(gdp_per_capita)),
    growth = 100 * mean(is.na(gdp_growth_pct)),
    population = 100 * mean(is.na(population)),
    inflation = 100 * mean(is.na(inflation_pct)),
    .groups = "drop"
  )

png("outputs_simple/missingness.png", width = 1000, height = 650)
matplot(missing_by_year$year, missing_by_year[, -1], type = "l", lty = 1,
        col = 1:4, xlab = "Year", ylab = "Missing observations (%)")
legend("topright", legend = names(missing_by_year)[-1], col = 1:4, lty = 1)
dev.off()

# 11. SAVE THE TABLES ------------------------------------------------------
write.csv(continuous_table, "outputs_simple/continuous_summary.csv", row.names = FALSE)
write.csv(economic_categorical_table,
          "outputs_simple/economic_categorical_summary.csv", row.names = FALSE)
write.csv(conflict_categorical_table,
          "outputs_simple/conflict_categorical_summary.csv", row.names = FALSE)
write.csv(quality_checks, "outputs_simple/quality_checks.csv", row.names = FALSE)
write.csv(extreme_inflation, "outputs_simple/extreme_inflation.csv", row.names = FALSE)
write.csv(missing_by_year, "outputs_simple/missing_by_year.csv", row.names = FALSE)

# 12. HYPOTHESES AND PROPOSED MODELS ----------------------------------------
# A hypothesis is a testable statement about a relationship or parameter.
#
# Research question:
# Can economic deterioration help predict internal armed conflict onset
# in the following year?
#
# Hypothesis 1:
# H0: The GDP growth coefficient in the economic logistic model is zero.
# H1: The GDP growth coefficient is negative: lower growth predicts higher risk.
#
# Hypothesis 2:
# Adding GDP level and growth improves prediction on later held-out years
# compared with a baseline using population and previous conflict history.
# Compare held-out log loss, Brier score, and precision-recall measures.
#
# These are proposed models. The required merged dataset is not built yet.
# Before fitting, we must match historical country codes/state membership,
# collapse UCDP types 3 and 4 to country-years, and add verified peaceful years.
# Define onset as active internal conflict in t+1 after no internal conflict
# in t and t-1. Only eligible country-years enter the prediction sample.
# Use the full conflict history to create prior_internal_conflict.
# All predictors must refer to t or earlier, and the outcome to t+1.
#
# Baseline logistic regression:
# baseline <- glm(onset_next_year ~ log_population + prior_internal_conflict,
#                 data = train_common, family = binomial())
#
# Economic logistic regression:
# economic_model <- glm(onset_next_year ~ log_population + prior_internal_conflict +
#                         log_gdp_per_capita + gdp_growth_pct,
#                       data = train_common, family = binomial())
#
# Fit both on the SAME training observations to compare fairly.
# Split by time, with earlier years for training and later years for testing.
# Use country-clustered inference or a country bootstrap for hypothesis tests.
# Inflation is optional because missing values may reduce the sample greatly.
# Predictive associations do not establish that economic decline causes war.
# The economic and conflict tables above have different denominators and
# cannot be directly compared as if each row represented a country-year.

message("Finished. Open outputs_simple for the tables and graphs.")
