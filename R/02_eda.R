# =============================================================================
# CA1 DEP - Script 02: Exploratory Data Analysis (EDA)
# Looks at variation (single variables) and covariation (pairs of variables)
# and hunts for unusual patterns, guided by four supporting questions:
#   Q1. How has the share of renewables in electricity changed 2000-2022,
#       and does the trend differ by continent?
#   Q2. Do richer countries use more energy per person?
#   Q3. Does a cleaner electricity mix actually lower carbon intensity,
#       and which sources drive it?
#   Q4. Which countries behave unusually (outliers / sudden shifts)?
# Input : data/energy_clean.csv (created by 01_data_preparation.R)
# =============================================================================

library(dplyr)
library(tidyr)
library(ggplot2)
library(readr)

energy <- read_csv("data/energy_clean.csv", show_col_types = FALSE)
theme_set(theme_minimal(base_size = 11))
continent_cols <- c(Africa = "#e07b39", Americas = "#3b6ea5", Asia = "#c0392b",
                    Europe = "#2e8b57", Oceania = "#8e44ad")

# ---- Variation: distributions of key variables ------------------------------
energy |>
  select(log_gdp_pc, log_energy_pc, carbon_intensity_elec,
         renewables_share_elec, coal_share_elec, solar_share_elec) |>
  summary() |>
  print()

p_hist <- energy |>
  select(`log10 energy per capita` = log_energy_pc,
         `Renewables share of electricity (%)` = renewables_share_elec,
         `Carbon intensity (gCO2/kWh)` = carbon_intensity_elec,
         `Solar share of electricity (%)` = solar_share_elec) |>
  pivot_longer(everything()) |>
  ggplot(aes(value)) +
  geom_histogram(bins = 40, fill = "#3b6ea5", colour = "white") +
  facet_wrap(~ name, scales = "free") +
  labs(title = "Variation of key attributes (all country-years)", x = NULL, y = "Count")
ggsave("outputs/figures/03_distributions.png", p_hist, width = 8, height = 5, dpi = 300)
# Note: renewables share is BIMODAL (many countries near 0% and a cluster near
# 100% - hydro-dominated grids), and solar is extremely right-skewed.

# ---- Q1: renewables share over time by continent ------------------------------
q1 <- energy |>
  group_by(continent, year) |>
  summarise(median_renew = median(renewables_share_elec),
            median_solar_wind = median(solar_share_elec + wind_share_elec),
            .groups = "drop")

p_q1 <- ggplot(q1, aes(year, median_solar_wind, colour = continent)) +
  geom_line(linewidth = 1.1) +
  scale_colour_manual(values = continent_cols) +
  labs(title = "Q1. Median wind + solar share of electricity by continent",
       x = NULL, y = "% of electricity", colour = NULL)
ggsave("outputs/figures/04_q1_wind_solar_trend.png", p_q1, width = 7, height = 4, dpi = 300)

q1 |> filter(year %in% c(2000, 2022)) |> print()

# ---- Q2: wealth vs energy use -------------------------------------------------
latest <- energy |> filter(year == 2022)
r_q2 <- cor(latest$log_gdp_pc, latest$log_energy_pc)
cat(sprintf("Q2: correlation log GDP pc vs log energy pc (2022): r = %.2f\n", r_q2))

# Residuals from a simple log-log fit: countries far above the line use much
# more energy than their wealth predicts (unusual pattern).
fit <- lm(log_energy_pc ~ log_gdp_pc, data = latest)
latest$resid <- resid(fit)
unusual <- latest |> slice_max(abs(resid), n = 8)
print(unusual |> select(country, gdp_per_capita, energy_per_capita, resid))

p_q2 <- ggplot(latest, aes(gdp_per_capita, energy_per_capita)) +
  geom_point(aes(colour = continent), alpha = .8, size = 2) +
  geom_smooth(method = "lm", se = FALSE, colour = "grey30", linetype = "dashed") +
  geom_text(data = unusual, aes(label = country), size = 3, vjust = -0.8,
            check_overlap = TRUE) +
  scale_x_log10(labels = scales::comma) + scale_y_log10(labels = scales::comma) +
  scale_colour_manual(values = continent_cols) +
  labs(title = sprintf("Q2. Wealth vs energy use, 2022 (log-log, r = %.2f)", r_q2),
       x = "GDP per capita (int.-$, log)", y = "Energy per capita (kWh, log)",
       colour = NULL)
ggsave("outputs/figures/05_q2_gdp_energy.png", p_q2, width = 7, height = 5, dpi = 300)

# ---- Q3: covariation between mix and carbon intensity -----------------------
mix_vars <- c("coal_share_elec", "gas_share_elec", "oil_share_elec",
              "nuclear_share_elec", "hydro_share_elec", "wind_share_elec",
              "solar_share_elec", "other_renew_share_elec",
              "carbon_intensity_elec", "log_gdp_pc", "log_energy_pc",
              "log_elec_pc", "net_imports_share")
cor_mat <- cor(energy[, mix_vars])
print(round(cor_mat["carbon_intensity_elec", ], 2))

p_corr <- as.data.frame(as.table(cor_mat)) |>
  ggplot(aes(Var1, Var2, fill = Freq)) +
  geom_tile(colour = "white") +
  geom_text(aes(label = sprintf("%.2f", Freq)), size = 2.4) +
  scale_fill_gradient2(low = "#3b6ea5", mid = "white", high = "#c0392b",
                       limits = c(-1, 1), name = "r") +
  labs(title = "Q3. Correlation matrix (Pearson)", x = NULL, y = NULL) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
ggsave("outputs/figures/06_q3_correlation.png", p_corr, width = 8, height = 7, dpi = 300)

p_q3 <- ggplot(energy, aes(coal_share_elec, carbon_intensity_elec)) +
  geom_point(aes(colour = continent), alpha = .35, size = 1) +
  geom_smooth(method = "loess", colour = "black", se = FALSE) +
  scale_colour_manual(values = continent_cols) +
  labs(title = "Q3. Coal share drives carbon intensity of electricity",
       x = "Coal share of electricity (%)", y = "gCO2e per kWh", colour = NULL)
ggsave("outputs/figures/07_q3_coal_intensity.png", p_q3, width = 7, height = 4.5, dpi = 300)

p_box_cont <- ggplot(energy, aes(continent, carbon_intensity_elec, fill = continent)) +
  geom_boxplot(show.legend = FALSE, outlier.alpha = .3) +
  scale_fill_manual(values = continent_cols) +
  labs(title = "Carbon intensity of electricity by continent (2000-2022)",
       x = NULL, y = "gCO2e per kWh")
ggsave("outputs/figures/08_intensity_by_continent.png", p_box_cont, width = 7, height = 4, dpi = 300)

# ---- Q4: unusual patterns -----------------------------------------------------
# (a) Biggest change in renewables share 2000 -> 2022 (both directions).
change <- energy |>
  filter(year %in% c(2000, 2022)) |>
  select(country, year, renewables_share_elec) |>
  pivot_wider(names_from = year, values_from = renewables_share_elec,
              names_prefix = "y") |>
  drop_na() |>
  mutate(change = y2022 - y2000) |>
  arrange(desc(change))
cat("Largest increases in renewables share 2000-2022:\n");  print(head(change, 8))
cat("Largest decreases in renewables share 2000-2022:\n");  print(tail(change, 8))

# (b) Sudden year-on-year jumps in carbon intensity (> 3 SD of all jumps):
#     often a new plant, a drought hitting hydro, or a data revision.
jumps <- energy |>
  arrange(country, year) |>
  group_by(country) |>
  mutate(d_intensity = carbon_intensity_elec - lag(carbon_intensity_elec)) |>
  ungroup() |>
  filter(!is.na(d_intensity))
thr <- 3 * sd(jumps$d_intensity)
cat(sprintf("Year-on-year intensity jumps beyond +/- %.0f g/kWh: %d\n",
            thr, sum(abs(jumps$d_intensity) > thr)))
jumps |> filter(abs(d_intensity) > thr) |>
  arrange(desc(abs(d_intensity))) |>
  select(country, year, carbon_intensity_elec, d_intensity) |>
  head(10) |> print()
