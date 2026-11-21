# CA1 DEP – Wealth, Energy Use and the Electricity Transition (Energy domain)

Data Exploration & Preparation project in R using the Our World in Data energy dataset.

**Dataset source:** https://github.com/owid/energy-data (file `owid-energy-data.csv`)

## How to run
Open the folder in RStudio (set it as the working directory) and run the scripts in order:

```r
install.packages(c("dplyr", "tidyr", "ggplot2", "readr", "zoo", "countrycode", "scales"))
source("R/01_data_preparation.R")  # load, characterise, clean  -> data/energy_clean.csv
source("R/02_eda.R")               # variation, covariation, unusual patterns
source("R/03_encoding_pca.R")      # one-hot / ordinal / label encoding + PCA
```

All figures are saved to `outputs/figures/`.

## Structure
| Path | Content |
|---|---|
| `data/owid-energy-data.csv` | raw dataset (23,377 × 130) |
| `data/energy_clean.csv` | cleaned dataset (3,554 × 22) |
| `data/energy_encoded.csv` | cleaned + encoded columns |
| `R/` | analysis scripts |
| `outputs/figures/` | plots used in the poster |
| `poster_text.md` | poster text draft + Harvard references |
