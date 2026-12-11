# ECONOMIC DECLINE AND NEXT-YEAR INTERNAL CONFLICT
# This builds on scripts/01_eda_simple.R, with a country-year conflict dataset.

# 1. RUN OUR ECONOMIC DATA PREPARATION --------------------------------------
source("scripts/01_eda_simple.R")
library(dplyr)
dir.create("outputs/prediction", recursive = TRUE, showWarnings = FALSE)

# 2. READ THE COUNTRY-LEVEL CONFLICT DATA -----------------------------------
onset <- read.csv("data/ucdp_country_onset_25_1.csv")
codes <- read.csv("data/countrycode_reference.csv")

# UCDP's three-letter abbreviations are NOT World Bank ISO codes.
# For example, UCDP AUS means Austria, whereas ISO AUS means Australia.
# Match the numeric Gleditsch-Ward code to the ISO reference instead.
codes <- codes %>%
  select(gwno_a = gwn, country_code = iso3c) %>%
  filter(!is.na(gwno_a))

# The reference lacks some small states and uses different succession codes.
# These explicit mappings supplement it. They are saved for review below.
extra_codes <- data.frame(
  gwno_a = c(345, 816, 678, 347, 54, 55, 56, 57, 58, 60, 221, 223,
             331, 232, 403, 591, 935, 970, 971, 972, 973, 983, 986, 987, 990),
  country_code = c("SRB", "VNM", "YEM", "XKX", "DMA", "GRD", "LCA", "VCT",
    "ATG", "KNA", "MCO", "LIE", "SMR", "AND", "STP", "SYC", "VUT", "KIR",
    "NRU", "TON", "TUV", "MHL", "PLW", "FSM", "WSM")
)
codes <- codes %>% filter(!gwno_a %in% extra_codes$gwno_a) %>% bind_rows(extra_codes)
stopifnot(!anyDuplicated(codes$gwno_a))

# Audit all matches, including excluded historical states and Taiwan/Vatican,
# which have no corresponding economy in these World Bank files.
country_matches <- onset %>%
  distinct(gwno_a, name) %>%
  left_join(codes, by = "gwno_a") %>%
  left_join(distinct(economy, country_code, country), by = "country_code")
write.csv(country_matches, "outputs/prediction/country_matches.csv", row.names = FALSE)
print(country_matches %>% filter(is.na(country)))

# 3. IDENTIFY ACTIVE CONFLICT AND PRIOR CONFLICT ---------------------------
# In this dataset conflict_ids lists active conflicts in a country-year.
# An empty field means no active internal conflict. Types 3 and 4 are included.
# Derive history BEFORE restricting the years or matching economic data.
# Lagging the cumulative history prevents future information entering predictors.
onset <- onset %>%
  mutate(active_internal = as.integer(
    !is.na(conflict_ids) & trimws(conflict_ids) != "")) %>%
  arrange(gwno_a, year) %>%
  group_by(gwno_a) %>%
  mutate(
    previous_year = lag(year),
    next_year = lead(year),
    active_previous_year = lag(active_internal),
    active_next_year = lead(active_internal),
    onset_next_year = lead(onset2),
    prior_internal_conflict = lag(cummax(active_internal), default = 0L)
  ) %>%
  ungroup()

# 4. KEEP YEARS ELIGIBLE FOR A NEW ONSET ------------------------------------
# For predictor year t, require no internal conflict in t or t-1.
# The outcome is whether conflict begins in t+1.
# Consecutive years in UCDP also verify membership in the country-year frame.
# At country entry there is insufficient within-state history for this rule.
eligible <- onset %>%
  filter(
    year >= 1990, year <= 2023,
    previous_year == year - 1, next_year == year + 1,
    active_internal == 0, active_previous_year == 0
  ) %>%
  left_join(codes, by = "gwno_a")

# For eligible years, next-year activity must agree with official onset2.
stopifnot(all(eligible$onset_next_year == eligible$active_next_year))

# Avoid mapping predecessor states to the current state's economic series.
# Conservative buffers also remove years spanning major boundary changes.
# These choices narrow the sample and should be mentioned in the write-up.
eligible <- eligible %>%
  filter(
    !(gwno_a == 345 & year < 2007), # Yugoslavia/Serbia and Montenegro
    !(gwno_a == 365 & year < 1993), # Soviet Union/Russian Federation
    !(gwno_a == 260 & year < 1992), # German reunification
    !(gwno_a == 678 & year < 1992), # Yemeni unification
    !(gwno_a == 530 & year < 1994), # Eritrean independence
    !(gwno_a == 625 & year < 2013)  # South Sudanese independence
  )

# 5. MATCH ECONOMIC CONDITIONS IN t TO CONFLICT OUTCOME IN t+1 --------------
# Start from eligible UCDP years, rather than assuming all WDI territories
# are states. Keep unmatched rows in an audit before excluding them.
panel <- eligible %>%
  select(gwno_a, ucdp_country = name, country_code, year,
         onset_next_year, prior_internal_conflict) %>%
  left_join(economy, by = c("country_code", "year"))

unmatched <- panel %>% filter(is.na(country))
write.csv(unmatched, "outputs/prediction/unmatched_country_years.csv", row.names = FALSE)

panel <- panel %>% filter(!is.na(country))
stopifnot(!anyDuplicated(panel[, c("gwno_a", "year")] ))
write.csv(panel, "outputs/prediction/eligible_panel.csv", row.names = FALSE)

# Inspect example rows. Each row is one country's economic conditions in t,
# paired with the internal-conflict onset outcome for t+1.
print(panel %>% select(country, year, gdp_growth_pct, downturn, onset_next_year) %>% head(12))

# 6. COMPARE ONSET RATES AFTER DECLINE AND NO DECLINE -----------------------
# Exclude missing growth from this comparison, and count that exclusion.
sample_counts <- data.frame(
  description = c("Eligible matched country-years", "Missing GDP growth",
                  "Observed GDP growth", "Next-year onsets with observed growth"),
  n = c(nrow(panel), sum(is.na(panel$gdp_growth_pct)),
        sum(!is.na(panel$gdp_growth_pct)),
        sum(panel$onset_next_year[!is.na(panel$gdp_growth_pct)]))
)
print(sample_counts)

onset_rates <- panel %>%
  filter(!is.na(downturn)) %>%
  group_by(downturn) %>%
  summarise(
    country_years = n(),
    next_year_onsets = sum(onset_next_year),
    onset_rate_percent = 100 * mean(onset_next_year),
    .groups = "drop"
  )
print(onset_rates)
write.csv(sample_counts, "outputs/prediction/sample_counts.csv", row.names = FALSE)
write.csv(onset_rates, "outputs/prediction/onset_rates.csv", row.names = FALSE)

png("outputs/prediction/onset_rates.png", width = 1000, height = 650)
barplot(onset_rates$onset_rate_percent, names.arg = onset_rates$downturn,
        col = c("salmon", "steelblue"),
        ylab = "Next-year internal conflict onset (%)",
        main = "Observed onset rates by current economic conditions")
dev.off()

# 7. FIT TWO PRELIMINARY PREDICTIVE MODELS ----------------------------------
# Use the SAME complete observations for both models.
# Inflation is optional and omitted here because it has more missing values.
# Logarithms reduce the large scale differences in income and population.
model_data <- panel %>%
  filter(gdp_per_capita > 0, population > 0, !is.na(gdp_growth_pct)) %>%
  mutate(log_population = log(population),
         log_gdp_per_capita = log(gdp_per_capita))

# Earlier years train the models; later years evaluate fixed predictions.
# No model choices should be tuned using the test outcomes.
train <- model_data %>% filter(year <= 2013)
test <- model_data %>% filter(year >= 2014)
stopifnot(nrow(train) > 0, nrow(test) > 0,
          length(unique(train$onset_next_year)) == 2)

baseline <- glm(onset_next_year ~ log_population + prior_internal_conflict,
                data = train, family = binomial())
economic_model <- glm(onset_next_year ~ log_population + prior_internal_conflict +
                        log_gdp_per_capita + gdp_growth_pct,
                      data = train, family = binomial())

# Positive coefficients increase predicted log odds; negative ones decrease it.
# The ordinary p-values in summary() do not account for country clustering.
# This stage evaluates predictions, not a formal causal or clustered test.
print(coef(baseline))
print(coef(economic_model))

# 8. EVALUATE PREDICTIONS ON LATER YEARS ------------------------------------
test$baseline_probability <- predict(baseline, newdata = test, type = "response")
test$economic_probability <- predict(economic_model, newdata = test, type = "response")
# An additional benchmark predicts the training onset rate for everyone.
test$constant_probability <- mean(train$onset_next_year)

# Brier score = average squared difference between probability and outcome.
# Log loss penalizes confident incorrect predictions more strongly.
# Smaller values are better. Both are evaluated on the same test rows.
# Clip probabilities only to keep log(0) from producing infinite values.
p_baseline <- pmin(pmax(test$baseline_probability, 0.000001), 0.999999)
p_economic <- pmin(pmax(test$economic_probability, 0.000001), 0.999999)
p_constant <- pmin(pmax(test$constant_probability, 0.000001), 0.999999)
y <- test$onset_next_year

performance <- data.frame(
  model = c("Constant training rate", "Population and conflict history", "Add economic variables"),
  test_country_years = nrow(test),
  test_onsets = sum(y),
  brier_score = c(mean((p_constant - y)^2), mean((p_baseline - y)^2), mean((p_economic - y)^2)),
  log_loss = c(
    -mean(y * log(p_constant) + (1 - y) * log(1 - p_constant)),
    -mean(y * log(p_baseline) + (1 - y) * log(1 - p_baseline)),
    -mean(y * log(p_economic) + (1 - y) * log(1 - p_economic)))
)
print(performance)
write.csv(performance, "outputs/prediction/model_performance.csv", row.names = FALSE)
write.csv(test, "outputs/prediction/test_predictions.csv", row.names = FALSE)
write.csv(data.frame(term = names(coef(economic_model)), coefficient = coef(economic_model)),
          "outputs/prediction/economic_model_coefficients.csv", row.names = FALSE)

# Interpretation limits:
# - These rates and models describe association, not economic causes of war.
# - Onsets are rare; assess precision-recall and calibration before finalizing.
# - A single split gives uncertain performance, especially with few test events.
# - Historical WDI figures are revised and published with delays.
# - Prior conflict means observed history since 1946, not all earlier history.
# - Missing economies, boundary exclusions, and missing predictors restrict
#   the population to which these results apply.
message("Finished. Start with outputs/prediction/onset_rates.csv and model_performance.csv.")
