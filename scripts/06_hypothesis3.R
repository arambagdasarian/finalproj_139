# HYPOTHESIS 3: DO ECONOMIC VARIABLES IMPROVE OUT-OF-SAMPLE PREDICTION?
# H0: adding log GDP per capita and GDP growth does not lower held-out
#     log loss compared with the population + conflict-history baseline.
# H1: the economic model has lower held-out log loss.
# Uses the eligible panel built by scripts/02_conflict_prediction.R.
# Coefficient tests for growth (H2) are in logistic_model.Rmd.

# 1. SETUP ------------------------------------------------------------------
library(dplyr)
library(ggplot2)
dir.create("outputs/h3", recursive = TRUE, showWarnings = FALSE)
set.seed(139)

model_data <- read.csv("outputs/prediction/eligible_panel.csv") |>
  filter(gdp_per_capita > 0, population > 0, !is.na(gdp_growth_pct)) |>
  mutate(log_population = log(population),
         log_gdp_per_capita = log(gdp_per_capita))

baseline_formula <- onset_next_year ~ log_population + prior_internal_conflict
gdp_formula      <- onset_next_year ~ log_population + prior_internal_conflict + log_gdp_per_capita
economic_formula <- onset_next_year ~ log_population + prior_internal_conflict +
  log_gdp_per_capita + gdp_growth_pct

# Log loss for each row (smaller is better)
row_log_loss <- function(p, y) {
  p <- pmin(pmax(p, 1e-6), 1 - 1e-6)
  -(y * log(p) + (1 - y) * log(1 - p))
}

# 2. MAIN SPLIT: TRAIN 1990-2013, TEST 2014-2023 ----------------------------
train <- filter(model_data, year <= 2013)
test  <- filter(model_data, year >= 2014)

baseline <- glm(baseline_formula, data = train, family = binomial())
economic <- glm(economic_formula, data = train, family = binomial())

test <- test |>
  mutate(p_baseline = predict(baseline, test, type = "response"),
         p_economic = predict(economic, test, type = "response"),
         loss_baseline = row_log_loss(p_baseline, onset_next_year),
         loss_economic = row_log_loss(p_economic, onset_next_year),
         brier_baseline = (p_baseline - onset_next_year)^2,
         brier_economic = (p_economic - onset_next_year)^2)

# Improvement = baseline loss minus economic loss (positive favors economic model)
observed <- c(log_loss = mean(test$loss_baseline - test$loss_economic),
              brier = mean(test$brier_baseline - test$brier_economic))

# 3. COUNTRY BOOTSTRAP OF THE IMPROVEMENT -----------------------------------
# Years from the same country are related, so resample whole test countries.
# The fitted models are held fixed; this captures test-sample uncertainty.
by_country <- test |>
  group_by(country_code) |>
  summarise(n = n(),
            log_loss_diff = sum(loss_baseline - loss_economic),
            brier_diff = sum(brier_baseline - brier_economic))

boot <- replicate(5000, {
  s <- by_country[sample(nrow(by_country), replace = TRUE), ]
  c(log_loss = sum(s$log_loss_diff) / sum(s$n), brier = sum(s$brier_diff) / sum(s$n))
})

h3_test <- data.frame(
  metric = c("Log loss", "Brier score"),
  baseline = c(mean(test$loss_baseline), mean(test$brier_baseline)),
  economic = c(mean(test$loss_economic), mean(test$brier_economic)),
  improvement = observed,
  ci_lower = apply(boot, 1, quantile, 0.025),
  ci_upper = apply(boot, 1, quantile, 0.975),
  # One-sided bootstrap p-value: share of resamples with no improvement
  p_one_sided = apply(boot, 1, function(b) mean(b <= 0))
)
print(h3_test)

# 4. ROBUSTNESS: OTHER TRAIN/TEST SPLITS ------------------------------------
# With few test onsets, one split can be misleading.
split_results <- lapply(c(2005, 2009, 2013, 2017), function(cutoff) {
  tr <- filter(model_data, year <= cutoff)
  te <- filter(model_data, year > cutoff)
  fits <- list(baseline = glm(baseline_formula, data = tr, family = binomial()),
               gdp_only = glm(gdp_formula, data = tr, family = binomial()),
               economic = glm(economic_formula, data = tr, family = binomial()))
  loss <- sapply(fits, function(f)
    mean(row_log_loss(predict(f, te, type = "response"), te$onset_next_year)))
  data.frame(train_through = cutoff, test_rows = nrow(te), test_onsets = sum(te$onset_next_year),
             baseline = loss["baseline"], gdp_only = loss["gdp_only"], economic = loss["economic"],
             improvement_economic = loss["baseline"] - loss["economic"],
             improvement_from_growth = loss["gdp_only"] - loss["economic"])
})
split_results <- bind_rows(split_results)
rownames(split_results) <- NULL
print(split_results)

# 5. CALIBRATION ON THE TEST YEARS ------------------------------------------
# Compare predicted and observed onset rates within groups of predicted risk.
calibration <- test |>
  mutate(risk_group = ntile(p_economic, 5)) |>
  group_by(risk_group) |>
  summarise(country_years = n(), onsets = sum(onset_next_year),
            mean_predicted = 100 * mean(p_economic),
            observed = 100 * mean(onset_next_year))
print(calibration)

boot_plot <- ggplot(data.frame(improvement = boot["log_loss", ]), aes(improvement)) +
  geom_histogram(bins = 50, fill = "steelblue", colour = "white") +
  geom_vline(xintercept = 0, linetype = "dashed") +
  geom_vline(xintercept = observed["log_loss"], colour = "firebrick") +
  labs(x = "Improvement in held-out log loss (baseline minus economic model)",
       y = "Bootstrap resamples") +
  theme_minimal()
ggsave("outputs/h3/bootstrap_improvement.pdf", boot_plot, width = 7, height = 4)

# 6. SAVE --------------------------------------------------------------------
write.csv(h3_test, "outputs/h3/h3_test.csv", row.names = FALSE)
write.csv(split_results, "outputs/h3/split_robustness.csv", row.names = FALSE)
write.csv(calibration, "outputs/h3/calibration.csv", row.names = FALSE)
