# CLEARER EDA GRAPHS
# Run from your RStudio project with source("scripts/03_improve_graphs.R").
# Run scripts/02_conflict_prediction.R first if eligible_panel.csv does not exist.
# All changes here concern presentation. The source data are retained.

# 1. LOAD THE ECONOMIC TABLE AND MATCHED CONFLICT PANEL ----------------------
source("scripts/01_eda_simple.R")
library(ggplot2)
panel <- read.csv("outputs/prediction/eligible_panel.csv")
dir.create("outputs/graphs", recursive = TRUE, showWarnings = FALSE)
theme_set(theme_minimal(base_size = 13))

# 2. SHOW THE CENTRAL DISTRIBUTIONS WITH EXPLICIT TAIL COUNTS ---------------
# The original histogram bins were too wide because of extreme observations.
# Show the middle 98% for each variable in this figure only.
# The subtitle states how many observed values fall outside each view.
# Quantile limits are visual choices, not data-cleaning or model exclusions.
growth_limits <- quantile(economy$gdp_growth_pct, c(0.01, 0.99), na.rm = TRUE)
inflation_limits <- quantile(economy$inflation_pct, c(0.01, 0.99), na.rm = TRUE)

growth_tail <- sum(economy$gdp_growth_pct < growth_limits[1] |
                   economy$gdp_growth_pct > growth_limits[2], na.rm = TRUE)
inflation_tail <- sum(economy$inflation_pct < inflation_limits[1] |
                      economy$inflation_pct > inflation_limits[2], na.rm = TRUE)

growth_view <- economy %>%
  filter(gdp_growth_pct >= growth_limits[1], gdp_growth_pct <= growth_limits[2])
inflation_view <- economy %>%
  filter(inflation_pct >= inflation_limits[1], inflation_pct <= inflation_limits[2])

growth_plot <- ggplot(growth_view, aes(gdp_growth_pct)) +
  geom_histogram(bins = 35, fill = "#347C98", color = "white") +
  geom_vline(xintercept = 0, linetype = "dashed") +
  labs(title = "Most years have modest GDP per capita growth",
       subtitle = paste("Middle 98% of observed economy-years;", growth_tail,
                        "tail observations outside this view"),
       x = "Annual real GDP per capita growth (%)", y = "Number of country-year observations",
       caption = "WDI, 1990–2024. Missing growth values excluded from the plot. Extreme values remain in the data.")
ggsave("outputs/graphs/gdp_growth.png", growth_plot, width = 10, height = 6, dpi = 160)

inflation_plot <- ggplot(inflation_view, aes(inflation_pct)) +
  geom_histogram(bins = 40, fill = "#BD8142", color = "white") +
  geom_vline(xintercept = median(economy$inflation_pct, na.rm = TRUE), linetype = "dashed") +
  labs(title = "Inflation is concentrated at the low end, with a long upper tail",
       subtitle = paste("Middle 98% of observed economy-years;", inflation_tail,
                        "tail observations outside this view"),
       x = "Annual consumer price inflation (%)", y = "Number of country-year observations",
       caption = "WDI, 1990–2024. Dashed line is the full-sample median. Missing values excluded; tails retained in data.")
ggsave("outputs/graphs/inflation.png", inflation_plot, width = 10, height = 6, dpi = 160)

# 3. SHOW ALL INFLATION OBSERVATIONS ON A COMPRESSED SCALE ------------------
# asinh compresses extreme values and supports negative inflation and zero.
# Tick labels below show the original percentages for interpretation.
inflation_ticks <- c(-10, 0, 5, 20, 100, 1000, 10000)
inflation_full <- ggplot(economy %>% filter(!is.na(inflation_pct)), aes(asinh(inflation_pct))) +
  geom_histogram(bins = 45, fill = "#BD8142", color = "white") +
  scale_x_continuous(breaks = asinh(inflation_ticks), labels = inflation_ticks) +
  labs(title = "The full inflation distribution includes rare extreme episodes",
       subtitle = "All observed values shown; horizontal scale uses asinh(inflation)",
       x = "Inflation (%) on a compressed, nonlinear scale", y = "Number of country-year observations",
       caption = "Equal distances on this axis do not represent equal percentage-point changes. No observed values removed.")
ggsave("outputs/graphs/inflation_full_range.png", inflation_full, width = 10, height = 6, dpi = 160)

# 4. COMPARE ONSET RATES WITH COUNTRY-LEVEL BOOTSTRAP UNCERTAINTY -----------
# Repeated years from the same country are related. Resample whole countries,
# rather than treating every country-year as an independent observation.
# For each draw, recompute both rates. The middle 95% of the resulting
# rates gives a percentile bootstrap interval.
observed <- panel %>% filter(!is.na(downturn))
rates <- observed %>% group_by(downturn) %>%
  summarise(n = n(), onsets = sum(onset_next_year),
            rate = 100 * mean(onset_next_year), .groups = "drop")

# Sum observations within each country and economic category first.
country_counts <- observed %>% group_by(gwno_a, downturn) %>%
  summarise(n = n(), onsets = sum(onset_next_year), .groups = "drop")
countries <- unique(observed$gwno_a)
set.seed(139)
bootstrap_rates <- data.frame()
for (draw in 1:1000) {
  sampled_countries <- sample(countries, length(countries), replace = TRUE)
  weights <- data.frame(gwno_a = sampled_countries) %>% count(gwno_a, name = "weight")
  draw_rates <- country_counts %>% inner_join(weights, by = "gwno_a") %>%
    group_by(downturn) %>%
    summarise(rate = 100 * sum(onsets * weight) / sum(n * weight), .groups = "drop")
  draw_rates$draw <- draw
  bootstrap_rates <- bind_rows(bootstrap_rates, draw_rates)
}
intervals <- bootstrap_rates %>% group_by(downturn) %>%
  summarise(lower = quantile(rate, 0.025), upper = quantile(rate, 0.975), .groups = "drop")
rates <- left_join(rates, intervals, by = "downturn")
rates$label <- sprintf("%.2f%%\n%d onsets / %s country-years", rates$rate,
                       rates$onsets, format(rates$n, big.mark = ",", trim = TRUE))

rate_plot <- ggplot(rates, aes(downturn, rate)) +
  geom_errorbar(aes(ymin = lower, ymax = upper), width = 0.12, color = "#347C98", linewidth = 0.8) +
  geom_point(size = 4, color = "#347C98") +
  geom_text(aes(y = upper + 0.3, label = label), size = 4, lineheight = 1.15) +
  scale_y_continuous(limits = c(0, max(rates$upper) + 1),
                     labels = function(x) paste0(x, "%")) +
  labs(title = "Next-year internal conflict onset rates are similar across the two groups",
       subtitle = "Eligible country-years with two preceding inactive years; predictors 1990–2023",
       x = "GDP per capita in the predictor year", y = "Observed next-year onset rate",
       caption = "Lines show 95% country-bootstrap intervals (1,000 draws). Descriptive association; missing growth excluded.")
ggsave("outputs/graphs/onset_comparison.png", rate_plot, width = 10, height = 7, dpi = 160)

# Estimate the difference directly. Overlapping group intervals alone do not
# provide a formal test of whether the two rates differ.
rate_difference <- bootstrap_rates %>%
  tidyr::pivot_wider(names_from = downturn, values_from = rate) %>%
  mutate(difference = Decline - `No decline`)
difference_summary <- data.frame(
  estimate_percentage_points = rates$rate[rates$downturn == "Decline"] -
    rates$rate[rates$downturn == "No decline"],
  lower = quantile(rate_difference$difference, 0.025),
  upper = quantile(rate_difference$difference, 0.975)
)
print(rates)
print(difference_summary)
write.csv(rates, "outputs/graphs/onset_rates_with_intervals.csv", row.names = FALSE)
write.csv(difference_summary, "outputs/graphs/rate_difference.csv", row.names = FALSE)
message("Finished. Open outputs/graphs for the revised figures.")
