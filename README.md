# Wealth, Energy Use and the Electricity Transition

**CA1 – Data Exploration & Preparation (DEP) · BSc (Hons) 4th Year · CCT College Dublin**
**Domain:** Energy · **Language:** R

Author: *your name – student number*

---

## Overview
Electricity generation is the largest source of energy-related CO₂ emissions, and countries are decarbonising at very different speeds. This project explores how a country's **wealth**, its **energy use** and the **mix of sources in its electricity** relate to each other across 159 countries from 2000 to 2022. It also uses Principal Component Analysis to find the main dimensions that separate national energy systems.

### Research questions
| # | Question |
|---|---|
| Q1 | How has the renewables (wind + solar) share of electricity changed by continent? |
| Q2 | Do richer countries use more energy per person? |
| Q3 | Which sources drive the carbon intensity of electricity? |
| Q4 | Which countries show unusual levels or sudden shifts? |

---

## Dataset
| | |
|---|---|
| **Source** | Our World in Data – *Data on energy* ([github.com/owid/energy-data](https://github.com/owid/energy-data)) |
| **Compiled from** | Energy Institute Statistical Review of World Energy, Ember, World Bank |
| **Licence** | CC BY 4.0 |
| **Raw size** | 23,377 rows × 130 columns (1900–2025, 314 entities) |
| **Clean size** | **3,554 rows × 22 columns** (159 countries, 2000–2022) |

### Attributes used
| Attribute | Description | Type |
|---|---|---|
| `country`, `iso_code`, `year` | identifiers | categorical / integer |
| `continent` | derived with `countrycode` | categorical (nominal) |
| `population` | number of people | numeric |
| `gdp_per_capita` | GDP ÷ population (int.-$) – *derived* | numeric |
| `energy_per_capita` | primary energy use per person (kWh) | numeric |
| `elec_per_capita` | electricity generation per person (kWh) | numeric |
| `carbon_intensity_elec` | gCO₂e emitted per kWh of electricity | numeric |
| `coal/gas/oil/nuclear/hydro/wind/solar_share_elec` | % of electricity from each source | numeric |
| `other_renew_share_elec` | bioenergy, geothermal, etc. – *derived* | numeric |
| `renewables_share_elec` | total renewables % of electricity | numeric |
| `net_imports_share` | % of electricity demand imported | numeric |
| `log_gdp_pc`, `log_energy_pc`, `log_elec_pc` | log₁₀ transforms of skewed magnitudes | numeric |

---

## Methodology

### 1. Data preparation – [`R/01_data_preparation.R`](R/01_data_preparation.R)
- **Scope:** removed 94 aggregate entities ("World", "Europe", "High-income countries") using the ISO code, and kept the years 2000–2022, where the electricity-mix and GDP data overlap.
- **Feature selection:** reduced 130 redundant columns to one per-capita or share version of each concept, and derived GDP per capita.
- **Missing values:** filled short gaps (≤ 3 years) with linear interpolation within each country (`zoo::na.approx`), then dropped rows that were still incomplete.
- **Outliers:** detected with Tukey's IQR rule. The outliers are real countries (Qatar, Iceland, Bahrain), so they were **kept**, and the skewed variables were **log₁₀-transformed**.

### 2. Exploratory data analysis – [`R/02_eda.R`](R/02_eda.R)
- Distributions of the key variables (variation)
- Trends by continent, a log-log wealth-vs-energy regression, a correlation matrix (covariation)
- Residual analysis, change between 2000 and 2022, and year-on-year jumps beyond 3 SD (unusual patterns)

### 3. Encoding & PCA – [`R/03_encoding_pca.R`](R/03_encoding_pca.R)
- **One-hot encoding:** continent (nominal)
- **Ordinal encoding:** income band from GDP quartiles (Low → High)
- **Label encoding:** dominant electricity source
- **PCA** on 13 standardised numeric features: scree plot, Kaiser rule, loadings, biplot, and links between the components and the encoded categories

---

## Key findings
- **Q1:** The median wind + solar share rose to **14% in Europe** and **16% in Oceania** by 2022, but only **~2% in Africa and Asia**.

  ![Q1](outputs/figures/04_q1_wind_solar_trend.png)

- **Q2:** Wealth and energy use are tightly linked (**r = 0.94**, log-log, 2022). Fossil-fuel producers such as Trinidad & Tobago, Turkmenistan and Bahrain use far more energy than their GDP predicts.

  ![Q2](outputs/figures/05_q2_gdp_energy.png)

- **Q3:** Carbon intensity rises with coal (r = 0.42) and falls with hydro (r = −0.81), but barely relates to wealth (r = 0.14). Being rich does not make a grid clean.
- **Q4:** Sierra Leone (+84 points) and Denmark (+65) had the biggest renewables gains from 2000 to 2022. Several hydro-based African grids (Congo, Tanzania, Ghana) moved towards fossil fuels.

---

## Repository structure
```
ca1-dep-energy/
├── data/
│   ├── owid-energy-data.csv     # raw dataset
│   └── energy_clean.csv         # cleaned dataset (output of script 01)
├── R/
│   ├── 01_data_preparation.R
│   ├── 02_eda.R
│   └── 03_encoding_pca.R
├── outputs/figures/             # all plots (PNG, 300 dpi)
└── README.md
```

## How to run
Requires **R ≥ 4.1**. Open the project folder in RStudio (as the working directory) and run:

```r
install.packages(c("dplyr", "tidyr", "ggplot2", "readr", "zoo", "countrycode", "scales"))

source("R/01_data_preparation.R")   # -> data/energy_clean.csv + figures 01-02
source("R/02_eda.R")                # -> figures 03-08
source("R/03_encoding_pca.R")       # -> data/energy_encoded.csv + figures 09-12
```

---

## References
- Our World in Data (2026) *Data on energy by Our World in Data* [Dataset]. Available at: https://github.com/owid/energy-data (Accessed: 21 November 2026).
- Ritchie, H., Rosado, P. and Roser, M. (2023) 'Energy', *Our World in Data*. Available at: https://ourworldindata.org/energy.
- Arel-Bundock, V., Enevoldsen, N. and Yetman, C.J. (2018) 'countrycode: An R package to convert country names and country codes', *Journal of Open Source Software*, 3(28), p. 848.
- Jolliffe, I.T. and Cadima, J. (2016) 'Principal component analysis: a review and recent developments', *Phil. Trans. R. Soc. A*, 374(2065), 20150202.
- Tukey, J.W. (1977) *Exploratory data analysis*. Reading, MA: Addison-Wesley.
- R Core Team (2025) *R: A language and environment for statistical computing*. Vienna: R Foundation for Statistical Computing.
