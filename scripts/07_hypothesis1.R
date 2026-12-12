# Hypothesis 1. Run from the project root after scripts 02 and 04.
library(dplyr)
out <- "outputs/h1"
dir.create(out, recursive = TRUE, showWarnings = FALSE)
save_table <- function(x, name) write.csv(x, file.path(out, name), row.names = FALSE)

gdp <- read.csv("data/gdp_per_capita.csv", skip = 4, check.names = FALSE) %>%
  select(country_code = `Country Code`, country = `Country Name`, `1989`:`2024`) %>%
  tidyr::pivot_longer(`1989`:`2024`, names_to = "year", values_to = "level") %>%
  mutate(year = as.integer(year)) %>%
  arrange(country_code, year) %>%
  group_by(country_code) %>%
  mutate(previous = lag(level), gdp_growth_pct = 100 * (level / previous - 1)) %>%
  ungroup() %>%
  filter(previous > 0, level > 0, is.finite(gdp_growth_pct))

# Preserve the reported H1 sample. Unlike script 05, retain Ethiopia in
# 1990-93 and start Serbia in 2008. No lagged conflict or V-Dem controls.
matches <- read.csv("outputs/prediction/country_matches.csv") %>%
  select(gwno_a, country_code)
growth <- read.csv("data/ucdp_country_onset_25_1.csv") %>%
  filter(between(year, 1990, 2024),
         !(gwno_a == 345 & year < 2008), !(gwno_a == 365 & year < 1993),
         !(gwno_a == 260 & year < 1992), !(gwno_a == 678 & year < 1992),
         !(gwno_a == 625 & year < 2013)) %>%
  mutate(active_internal = as.integer(!is.na(conflict_ids) & trimws(conflict_ids) != "")) %>%
  inner_join(matches, by = "gwno_a") %>%
  inner_join(gdp, by = c("country_code", "year")) %>%
  select(country_code, country, year, active_internal, gdp_growth_pct) %>%
  arrange(country_code, year)
stopifnot(!anyDuplicated(growth[c("country_code", "year")]),
          nrow(growth) == 6494, n_distinct(growth$country_code) == 192,
          sum(growth$active_internal) == 1002)
save_table(growth, "growth_by_conflict.csv")

# HC1 covariance, degrees of freedom based on countries in each test.
test <- function(fit, dat, term, label, lower = FALSE) {
  stopifnot(nobs(fit) == nrow(dat))
  df <- n_distinct(dat$country_code) - 1
  V <- sandwich::vcovCL(fit, cluster = dat$country_code, type = "HC1")
  b <- unname(coef(fit)[term])
  se <- sqrt(unname(V[term, term]))
  t <- b / se
  data.frame(test = label, n = nobs(fit), estimate = b, se = se, t = t,
             p = if (lower) pt(t, df) else 2 * pt(-abs(t), df),
             alternative = if (lower) "less" else "two-sided",
             low95 = b - qt(.975, df) * se, high95 = b + qt(.975, df) * se)
}
raw <- lm(gdp_growth_pct ~ active_internal, growth)
active <- filter(growth, active_internal == 1)
limits <- quantile(growth$gdp_growth_pct, c(.01, .99))
growth$capped <- pmin(pmax(growth$gdp_growth_pct, limits[1]), limits[2])
winsor <- lm(capped ~ active_internal, growth)
results <- rbind(
  test(raw, growth, "active_internal", "Original"),
  test(lm(gdp_growth_pct ~ 1, active), active, "(Intercept)", "Active mean", TRUE),
  test(winsor, growth, "active_internal", "Winsorized"))
print(results)
save_table(results, "tests.csv")
save_table(data.frame(lower = limits[1], upper = limits[2]), "limits.csv")

growth$squared <- residuals(raw)^2
variance <- test(lm(squared ~ active_internal, growth), growth,
                 "active_internal", "Difference in mean squared residuals")
variance$bp_p <- unname(lmtest::bptest(raw)$p.value)
save_table(variance, "variance.csv")
cd <- cooks.distance(raw)
influence <- data.frame(growth[c("country_code", "year")], index = seq_along(cd),
                        cooks_distance = cd, flagged = cd > 4 / length(cd))
save_table(arrange(influence, desc(cooks_distance)), "influence.csv")

figure <- function(name, width, height, draw) {
  pdf(file.path(out, paste0(name, ".pdf")), width = width, height = height)
  on.exit(dev.off())
  par(mar = c(4.2, 4.4, 2, 1), las = 1)
  force(draw)
}
blue <- "#32658A"
figure("growth_by_conflict", 7, 4, {
  boxplot(gdp_growth_pct ~ active_internal, growth, names = c("No active conflict", "Active conflict"),
          ylab = "Real GDP per capita growth (%)", xlab = "", col = c("grey85", blue), cex = .45)
  abline(h = 0, lty = 2)
})
figure("h1_growth_difference_fixed", 7, 2.3, {
  x <- results[1, ]
  par(mar = c(3.5, 1, .5, 1))
  plot(x$estimate, 1, xlim = range(0, x$low95, x$high95), ylim = c(.8, 1.2),
       yaxt = "n", ylab = "", xlab = "Growth difference, active minus inactive (percentage points)",
       bty = "n", pch = 19, col = blue)
  abline(v = 0, lty = 2)
  arrows(x$low95, 1, x$high95, 1, angle = 90, code = 3, length = .08, col = blue)
  text(x$estimate, 1, sprintf("%.2f", x$estimate), pos = 3)
})
figure("residual_diagnostics", 10, 4.5, {
  par(mfrow = c(1, 2))
  plot(raw, which = c(1, 2), id.n = 0, pch = 16, cex = .5,
       col = adjustcolor(blue, alpha.f = .35))
})
figure("cooks_distance", 8, 4, {
  plot(cd, type = "h", xlab = "Observation index", ylab = "Cook's distance", col = blue)
  abline(h = 4 / length(cd), col = "red", lty = 2)
})
panel <- read.csv("outputs/vdem/panel_with_vdem.csv")
figure("population_distributions", 10, 4.5, {
  par(mfrow = c(1, 2))
  hist(panel$population / 1e6, main = "Population", xlab = "Population (millions)",
       ylab = "Country-years", col = "lightblue", border = "white")
  hist(log(panel$population), main = "Log population", xlab = "Natural log of population",
       ylab = "Country-years", col = "lightblue", border = "white")
})
figure("next_year_onset", 6, 3.7, {
  counts <- table(factor(panel$onset_next_year, levels = 0:1))
  pct <- 100 * as.numeric(counts) / sum(counts)
  mid <- barplot(pct, names.arg = c("No onset", "Onset"), ylim = c(0, 113),
                 ylab = "Eligible country-years (%)", col = c("grey75", blue), border = NA)
  text(mid, pct, sprintf("%s (%.1f%%)", prettyNum(as.numeric(counts), big.mark = ","), pct), pos = 3)
})
