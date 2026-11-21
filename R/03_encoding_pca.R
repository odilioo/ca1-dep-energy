# =============================================================================
# CA1 DEP - Script 03: Encoding schemes + Principal Component Analysis (PCA)
#  Part A - Encoding categorical data
#    * One-hot encoding  : continent (NOMINAL - no natural order)
#    * Ordinal/label enc.: income band (ORDERED - low < ... < high)
#    * Label encoding    : dominant electricity source (nominal, many levels;
#                          compact integer code, e.g. for tree-based models)
#  Part B - PCA on the standardised numeric attributes, then interpretation
# Input : data/energy_clean.csv
# =============================================================================

library(dplyr)
library(tidyr)
library(ggplot2)
library(readr)

energy <- read_csv("data/energy_clean.csv", show_col_types = FALSE)
theme_set(theme_minimal(base_size = 11))
continent_cols <- c(Africa = "#e07b39", Americas = "#3b6ea5", Asia = "#c0392b",
                    Europe = "#2e8b57", Oceania = "#8e44ad")

# ======================= PART A: ENCODING ====================================

# --- A1. One-hot encoding of continent ---------------------------------------
# model.matrix() creates one 0/1 column per level; "- 1" removes the intercept
# so ALL five levels get a column (full one-hot rather than dummy coding).
onehot <- model.matrix(~ continent - 1, data = energy)
colnames(onehot) <- sub("continent", "is_", colnames(onehot))
energy <- bind_cols(energy, as_tibble(onehot))
print(head(energy |> select(country, continent, starts_with("is_"))))

# --- A2. Ordinal (label) encoding of income band ------------------------------
# GDP per capita is cut at its quartiles into four ORDERED bands, then coded
# 1-4. The integer order is meaningful here, so ordinal encoding is valid.
q <- quantile(energy$gdp_per_capita, c(0, .25, .5, .75, 1))
energy <- energy |>
  mutate(income_band = cut(gdp_per_capita, breaks = q, include.lowest = TRUE,
                           labels = c("Low", "Lower-mid", "Upper-mid", "High")),
         income_code = as.integer(income_band))
print(table(energy$income_band, energy$income_code))

# --- A3. Label encoding of dominant electricity source ------------------------
# For each country-year, find which source has the largest share. Label
# encoding gives each category an arbitrary integer: compact, but the numbers
# carry NO order, so it should not be fed to distance-based methods like PCA.
src_cols <- c(Coal = "coal_share_elec", Gas = "gas_share_elec",
              Oil = "oil_share_elec", Nuclear = "nuclear_share_elec",
              Hydro = "hydro_share_elec", Wind = "wind_share_elec",
              Solar = "solar_share_elec", `Other renew.` = "other_renew_share_elec")
energy$dominant_source <- names(src_cols)[max.col(as.matrix(energy[, src_cols]),
                                                  ties.method = "first")]
energy <- energy |>
  mutate(dominant_source = factor(dominant_source),
         dominant_code   = as.integer(dominant_source))
print(energy |> count(dominant_source, dominant_code, sort = TRUE))

write_csv(energy, "data/energy_encoded.csv")

# ======================= PART B: PCA =========================================
# Features: numeric indicators of wealth, energy use and electricity mix.
# Excluded on purpose:
#  - renewables_share_elec : it is the sum of hydro + wind + solar + other
#    (perfectly redundant)
#  - raw (unlogged) magnitudes : replaced by their log versions (skew)
#  - encoded categoricals : one-hot/label codes are not continuous; they are
#    used afterwards to INTERPRET the components instead.
pca_vars <- c("log_gdp_pc", "log_energy_pc", "log_elec_pc",
              "carbon_intensity_elec", "coal_share_elec", "gas_share_elec",
              "oil_share_elec", "nuclear_share_elec", "hydro_share_elec",
              "wind_share_elec", "solar_share_elec", "other_renew_share_elec",
              "net_imports_share")

# scale. = TRUE standardises every variable to mean 0 / SD 1. Essential here:
# carbon intensity runs to ~1000 while log GDP is ~3-5; without scaling the
# large-range variables would dominate the components.
pca <- prcomp(energy[, pca_vars], center = TRUE, scale. = TRUE)

# --- B1. Variance explained / component selection -----------------------------
var_tbl <- tibble(
  PC         = factor(paste0("PC", seq_along(pca$sdev)),
                      levels = paste0("PC", seq_along(pca$sdev))),
  eigenvalue = pca$sdev^2,
  prop       = pca$sdev^2 / sum(pca$sdev^2),
  cumulative = cumsum(prop))
print(var_tbl, n = Inf)

k_kaiser <- sum(var_tbl$eigenvalue > 1)                  # Kaiser rule
k_80     <- which(var_tbl$cumulative >= 0.80)[1]         # 80% variance rule
cat("Components with eigenvalue > 1 (Kaiser):", k_kaiser, "\n")
cat("Components needed for >= 80% variance:", k_80, "\n")

p_scree <- ggplot(var_tbl, aes(PC, prop)) +
  geom_col(fill = "#3b6ea5") +
  geom_line(aes(y = cumulative, group = 1), colour = "#c0392b") +
  geom_point(aes(y = cumulative), colour = "#c0392b") +
  geom_hline(yintercept = .8, linetype = "dashed", colour = "grey40") +
  scale_y_continuous(labels = scales::percent) +
  labs(title = "Scree plot: variance explained (bars) and cumulative (line)",
       x = NULL, y = NULL)
ggsave("outputs/figures/09_pca_scree.png", p_scree, width = 7, height = 4, dpi = 300)

# --- B2. Loadings: what does each component mean? -----------------------------
loadings <- as.data.frame(pca$rotation[, 1:4]) |>
  mutate(variable = rownames(pca$rotation))
print(loadings |> mutate(across(where(is.numeric), ~ round(., 2))))

p_load <- loadings |>
  pivot_longer(PC1:PC4, names_to = "PC", values_to = "loading") |>
  ggplot(aes(PC, variable, fill = loading)) +
  geom_tile(colour = "white") +
  geom_text(aes(label = sprintf("%.2f", loading)), size = 3) +
  scale_fill_gradient2(low = "#3b6ea5", mid = "white", high = "#c0392b") +
  labs(title = "PCA loadings (first four components)", x = NULL, y = NULL)
ggsave("outputs/figures/10_pca_loadings.png", p_load, width = 6, height = 6, dpi = 300)

# --- B3. Biplot: countries in PC1-PC2 space, coloured by continent ------------
scores <- bind_cols(energy |> select(country, year, continent, income_band,
                                     dominant_source, starts_with("is_")),
                    as_tibble(pca$x[, 1:4]))
arrow_scale <- 5
arrows <- loadings |> mutate(PC1 = PC1 * arrow_scale, PC2 = PC2 * arrow_scale)

p_biplot <- ggplot(scores |> filter(year == 2022), aes(PC1, PC2)) +
  geom_point(aes(colour = continent), size = 2, alpha = .8) +
  geom_segment(data = arrows, aes(x = 0, y = 0, xend = PC1, yend = PC2),
               arrow = arrow(length = unit(.15, "cm")), colour = "grey30") +
  geom_text(data = arrows, aes(label = variable), size = 2.6, colour = "grey20",
            vjust = -0.4) +
  scale_colour_manual(values = continent_cols) +
  labs(title = "PCA biplot, 2022 (points = countries, arrows = loadings)",
       x = sprintf("PC1 (%.0f%%)", 100 * var_tbl$prop[1]),
       y = sprintf("PC2 (%.0f%%)", 100 * var_tbl$prop[2]), colour = NULL)
ggsave("outputs/figures/11_pca_biplot.png", p_biplot, width = 8, height = 6, dpi = 300)

# --- B4. Link components back to the ENCODED categories ------------------------
# Correlation of each one-hot continent column / the ordinal income code
# with the component scores shows which groups each PC separates.
link <- cor(cbind(scores |> select(starts_with("is_")),
                  income_code = energy$income_code),
            scores |> select(PC1:PC4))
print(round(link, 2))

# Mean PC scores by dominant source (label-encoded category)
scores |> group_by(dominant_source) |>
  summarise(n = n(), across(PC1:PC3, ~ round(mean(.), 2))) |>
  arrange(PC1) |> print()

# --- B5. How do countries move through PC space over time? --------------------
p_time <- scores |>
  group_by(continent, year) |>
  summarise(PC2 = mean(PC2), .groups = "drop") |>
  ggplot(aes(year, PC2, colour = continent)) +
  geom_line(linewidth = 1.1) +
  scale_colour_manual(values = continent_cols) +
  labs(title = "Mean PC2 score by continent over time", x = NULL,
       y = "Mean PC2 score", colour = NULL)
ggsave("outputs/figures/12_pca_time.png", p_time, width = 7, height = 4, dpi = 300)
