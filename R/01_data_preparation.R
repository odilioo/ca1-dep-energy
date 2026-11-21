# =============================================================================
# CA1 - Data Exploration & Preparation (DEP)
# Domain : Energy
# Topic  : How do national electricity mixes, energy use and wealth relate,
#          and how has the global electricity transition evolved 2000-2022?
# Script : 01_data_preparation.R
#          Loads the raw Our World in Data (OWID) energy dataset, characterises
#          it (size / attributes / missing values / outliers), cleans it and
#          saves a tidy analysis-ready file (data/energy_clean.csv).
# Source : Our World in Data (2025) Energy dataset.
#          https://github.com/owid/energy-data
# =============================================================================

# ---- 0. Packages -------------------------------------------------------------
# install.packages(c("dplyr", "tidyr", "ggplot2", "readr", "zoo", "countrycode"))
library(dplyr)        # data manipulation (filter, mutate, group_by ...)
library(tidyr)        # reshaping (pivot_longer)
library(ggplot2)      # plotting
library(readr)        # fast CSV reading/writing
library(zoo)          # na.approx() for linear interpolation of time series
library(countrycode)  # maps ISO-3 country codes to continents

dir.create("outputs/figures", recursive = TRUE, showWarnings = FALSE)

# ---- 1. Load raw data --------------------------------------------------------
# Download once from the OWID GitHub repository if the file is not present.
raw_path <- "data/owid-energy-data.csv"
if (!file.exists(raw_path)) {
  download.file(
    "https://raw.githubusercontent.com/owid/energy-data/master/owid-energy-data.csv",
    raw_path, mode = "wb")
}
raw <- read_csv(raw_path, show_col_types = FALSE)

# ---- 2. Characterise the RAW dataset ----------------------------------------
cat("Raw dataset:", nrow(raw), "rows x", ncol(raw), "columns\n")
cat("Years covered:", min(raw$year), "-", max(raw$year), "\n")
cat("Distinct 'country' entries:", n_distinct(raw$country), "\n")

# The 'country' column mixes real countries with aggregates such as "World",
# "Europe", "High-income countries" or "Africa (EI)". Aggregates either have
# no ISO code or an ISO code starting with "OWID_". They must be removed,
# otherwise they would double count and distort every statistic.
aggregates <- raw |>
  filter(is.na(iso_code) | startsWith(iso_code, "OWID")) |>
  distinct(country)
cat("Aggregate (non-country) entries removed:", nrow(aggregates), "\n")

# ---- 3. Select scope: real countries, years 2000-2022 ------------------------
# Before 2000 most electricity-mix columns are largely empty (Ember data starts
# ~2000) and GDP stops at 2022, so 2000-2022 is the window where the key
# attributes overlap.
energy <- raw |>
  filter(!is.na(iso_code), !startsWith(iso_code, "OWID"),
         year >= 2000, year <= 2022)

# ---- 4. Select and derive attributes -----------------------------------------
# The raw file has 130 columns, many of them redundant (the same quantity in
# TWh, per capita, % change ...). Keep one comparable, per-capita or share
# version of each concept so countries of very different size are comparable.
energy <- energy |>
  transmute(
    country, iso_code, year, population,
    gdp_per_capita          = gdp / population,          # derived: wealth
    energy_per_capita,                                   # kWh per person (all primary energy)
    elec_per_capita         = per_capita_electricity,    # kWh per person (electricity)
    carbon_intensity_elec,                               # gCO2e per kWh of electricity
    coal_share_elec, gas_share_elec, oil_share_elec,     # % of electricity by source
    nuclear_share_elec, hydro_share_elec,
    wind_share_elec, solar_share_elec,
    renewables_share_elec,
    net_imports_share       = net_elec_imports_share_demand  # % of demand imported
  ) |>
  # Remaining renewables (bioenergy, geothermal, tidal) so the mix sums to ~100%
  mutate(other_renew_share_elec = pmax(renewables_share_elec - hydro_share_elec -
                                         wind_share_elec - solar_share_elec, 0))

cat("Scoped dataset:", nrow(energy), "rows x", ncol(energy), "columns\n")

# ---- 5. Missing values -------------------------------------------------------
missing_tbl <- energy |>
  summarise(across(everything(), ~ mean(is.na(.)) * 100)) |>
  pivot_longer(everything(), names_to = "variable", values_to = "pct_missing") |>
  arrange(desc(pct_missing))
print(missing_tbl, n = Inf)

p_missing <- ggplot(missing_tbl, aes(reorder(variable, pct_missing), pct_missing)) +
  geom_col(fill = "#3b6ea5") +
  coord_flip() +
  labs(title = "Missing values per attribute (before cleaning)",
       x = NULL, y = "% missing") +
  theme_minimal(base_size = 11)
ggsave("outputs/figures/01_missing_values.png", p_missing, width = 7, height = 5, dpi = 300)

# Strategy:
#  (a) Short gaps inside a country's time series are filled by LINEAR
#      INTERPOLATION within that country (energy indicators change smoothly
#      year to year, so this is far more realistic than a global mean).
#      maxgap = 3 stops us inventing long stretches of data; rule = 2 carries
#      the nearest observed value to the edges of the series.
#  (b) Rows that are still incomplete afterwards (countries with no data at all
#      for an attribute, e.g. tiny territories with no GDP) are dropped.
num_vars <- energy |> select(-country, -iso_code, -year) |> names()

interp <- function(x) {
  if (sum(!is.na(x)) < 2) return(x)          # cannot interpolate from <2 points
  zoo::na.approx(x, maxgap = 3, rule = 2, na.rm = FALSE)
}

energy_imputed <- energy |>
  arrange(country, year) |>
  group_by(country) |>
  mutate(across(all_of(num_vars), interp)) |>
  ungroup()

cells_before <- sum(is.na(energy))
cells_after  <- sum(is.na(energy_imputed))
cat("Missing cells before interpolation:", cells_before,
    "| after:", cells_after, "\n")

energy_clean <- energy_imputed |> drop_na()
cat("Rows after dropping still-incomplete rows:", nrow(energy_clean),
    "(", n_distinct(energy_clean$country), "countries )\n")

# ---- 6. Add a categorical attribute: continent -------------------------------
# countrycode maps ISO-3 codes to continents. Kosovo (XKX) is not an official
# ISO code, so it is matched manually.
energy_clean <- energy_clean |>
  mutate(continent = countrycode(iso_code, "iso3c", "continent",
                                 custom_match = c(XKX = "Europe"))) |>
  filter(!is.na(continent))

# ---- 7. Outliers -------------------------------------------------------------
# Tukey's IQR rule: a value is flagged if it lies below Q1 - 1.5*IQR or above
# Q3 + 1.5*IQR.
iqr_flag <- function(x) {
  q <- quantile(x, c(.25, .75)); i <- diff(q)
  x < q[1] - 1.5 * i | x > q[2] + 1.5 * i
}
outlier_tbl <- energy_clean |>
  summarise(across(all_of(num_vars), ~ sum(iqr_flag(.)))) |>
  pivot_longer(everything(), names_to = "variable", values_to = "n_outliers") |>
  mutate(pct = round(100 * n_outliers / nrow(energy_clean), 1)) |>
  arrange(desc(n_outliers))
print(outlier_tbl, n = Inf)

# Who are the extreme energy users?
energy_clean |>
  filter(year == 2022) |>
  slice_max(energy_per_capita, n = 8) |>
  select(country, energy_per_capita, gdp_per_capita) |>
  print()

# Decision: outliers here are REAL countries (e.g. Qatar, Iceland, Trinidad &
# Tobago, Singapore) not measurement errors - removing them would delete the
# most interesting cases. Instead, the strongly right-skewed magnitude
# variables are LOG-TRANSFORMED, which compresses the extremes and makes the
# distributions roughly symmetric for correlation analysis and PCA.
energy_clean <- energy_clean |>
  mutate(log_gdp_pc    = log10(gdp_per_capita),
         log_energy_pc = log10(energy_per_capita),
         log_elec_pc   = log10(elec_per_capita))

p_box <- energy_clean |>
  select(energy_per_capita, log_energy_pc) |>
  pivot_longer(everything()) |>
  ggplot(aes(name, value)) +
  geom_boxplot(fill = "#f2b134", outlier.colour = "#c0392b") +
  facet_wrap(~ name, scales = "free") +
  labs(title = "Energy use per capita: raw vs log10 (outliers in red)",
       x = NULL, y = NULL) +
  theme_minimal(base_size = 11) + theme(axis.text.x = element_blank())
ggsave("outputs/figures/02_outliers_log.png", p_box, width = 7, height = 4, dpi = 300)

# ---- 8. Save -----------------------------------------------------------------
cat("FINAL clean dataset:", nrow(energy_clean), "rows x",
    ncol(energy_clean), "columns\n")
write_csv(energy_clean, "data/energy_clean.csv")
