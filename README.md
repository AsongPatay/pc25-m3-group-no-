
# Rice Supply Analytics: PC25 Milestone 3 (Group <No.>)

Industry Analytics & Predictive Dashboard for the Philippine rice sector (agriculture).

**Members:** Gaetos, Francis Jerick R.; Javier, Natalie; Gonzales, Bea; Suarez, Princess; Umandal, James

## Question
Where do palay yields fall short, what is associated with higher yields, and where is the retail price of regular milled rice going over the next 12 months? The full problem statement and research questions are in `report.Rmd`.

## Datasets
| id | what | source |
|---|---|---|
| D1 | Palay volume and area harvested by province, quarter and ecosystem, 2018 to 2024 | PSA OpenSTAT |
| D2 | Monthly rainfall and temperature at each province centroid | NASA POWER |
| D3 | National monthly retail price of regular milled rice | PSA |
| D4 | Same palay tables for 2010 to 2016 (validation) | PSA OpenSTAT |
| D5 | Province coordinates (lookup) | GADM |

Exact URLs, access dates, row counts and licences are in `data/data_inventory.csv`. Variable descriptions are in `data/data_dictionary.csv`.

## Folder layout
- `data/raw/` original downloads (never edited)
- `data/processed/` cleaned and joined data, cleaning log, saved key results
- `scripts/` R scripts: `00_download.R`, `01_cleaning.R`, `02_inventory.R`, `03_data_dictionary.R`, plus `helpers.R` and `prep_functions.R`
- `report_sections/` one R Markdown file per part of the report
- `report.Rmd` the report (includes everything in `report_sections/`)
- `figures/`, `slides/`

## How to run
**Knit the report (RStudio or Posit Cloud).** The cleaned data and results are already in `data/processed/`, so nothing has to be downloaded.
1. Clone this repo as a new project (in Posit Cloud: New Project > New Project from Git Repository).
2. Install the packages once, in the Console: `install.packages(c("tidyverse", "janitor", "knitr", "rmarkdown", "car", "lmtest", "sandwich", "effectsize", "emmeans", "caret", "pROC", "forecast", "ggcorrplot", "flexdashboard", "plotly", "DT", "here"))`
3. Open `report.Rmd` and click Knit.

**Rebuild the data from scratch (optional, needs internet).** In R run `library(here)`, then `source("scripts/00_download.R")`, `source("scripts/01_cleaning.R")`, `source("scripts/02_inventory.R")` and `source("scripts/03_data_dictionary.R")`. The download script needs the packages `pxweb`, `geodata`, `terra` and `nasapower`. The group worked in Google Colab (R runtime), where the scripts were written by the notebook.

All analysis uses `set.seed(2027)` and alpha = 0.05.

## AI use
See the AI use statement in the appendix of `report.Rmd`.

