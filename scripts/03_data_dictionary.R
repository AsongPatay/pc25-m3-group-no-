
# scripts/03_data_dictionary.R   writes data/data_dictionary.csv (variable, type, unit, description, source)
library(tidyverse)
psa <- "PSA OpenSTAT"; nasa <- "NASA POWER"; gadm <- "GADM 4.1"; derived <- "Derived in 01_cleaning.R"
dict <- tribble(
  ~dataset, ~variable, ~unit, ~description, ~source,
  "analysis_data", "ecosystem", "category", "Palay ecosystem: Irrigated Palay or Rainfed Palay", psa,
  "analysis_data", "province", "category", "Province name (upper case, matched to the GADM list)", psa,
  "analysis_data", "year", "year", "Calendar year of the quarter", psa,
  "analysis_data", "quarter", "category", "Calendar quarter, Q1 (Jan-Mar) to Q4 (Oct-Dec)", psa,
  "analysis_data", "production_mt", "metric tons", "Volume of palay production in the province, ecosystem and quarter", psa,
  "analysis_data", "area_ha", "hectares", "Area harvested in the province, ecosystem and quarter", psa,
  "analysis_data", "yield_t_ha", "tons per hectare", "Production divided by area harvested", derived,
  "analysis_data", "yield_outlier", "TRUE/FALSE", "TRUE if yield is outside the IQR fences (Q1 - 1.5 IQR, Q3 + 1.5 IQR); rows are kept", derived,
  "analysis_data", "rain_mm_day", "mm per day", "Mean daily rainfall over the quarter at the province centroid (PRECTOTCORR)", nasa,
  "analysis_data", "rain_mm_quarter", "mm", "Total rainfall over the quarter (daily mean times days in each month, summed)", derived,
  "analysis_data", "temp_c", "degrees Celsius", "Mean air temperature at 2 m over the quarter at the province centroid (T2M)", nasa,
  "d4_validation", "(same variables as analysis_data)", "", "Same structure for 2010-2016, used to check that results hold in another period", psa,
  "d3_timeseries", "date", "date", "First day of the month", psa,
  "d3_timeseries", "price_php_kg", "PHP per kg", "National average retail price of regular milled rice", psa,
  "d5_province_coords", "province", "category", "Province name from GADM level 1", gadm,
  "d5_province_coords", "lat", "degrees", "Latitude of the province centroid", gadm,
  "d5_province_coords", "lon", "degrees", "Longitude of the province centroid", gadm)
# Add the type column from the real files, and warn about any variable that is not described
st <- read_csv(here("data/processed/dataset_structure.csv"), show_col_types = FALSE) |>
  mutate(dataset = case_when(str_detect(dataset, "^analysis") ~ "analysis_data", TRUE ~ dataset)) |> distinct(dataset, variable, type)
dict <- left_join(dict, st, by = c("dataset", "variable")) |>
  mutate(type = coalesce(type, case_when(variable %in% c("lat", "lon") ~ "numeric", dataset == "d5_province_coords" ~ "character", TRUE ~ "")))
missing_desc <- anti_join(filter(st, dataset %in% c("analysis_data", "d3_timeseries")), dict, by = c("dataset", "variable"))
if (nrow(missing_desc) > 0) { message("Variables with no description (add them above):"); print(missing_desc) }
dict |> select(dataset, variable, type, unit, description, source) |> write_csv(here("data/data_dictionary.csv"))
print(read_csv(here("data/data_dictionary.csv"), show_col_types = FALSE), n = 30)

