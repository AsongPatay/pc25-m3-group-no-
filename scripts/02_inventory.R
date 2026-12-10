
# scripts/02_inventory.R   run after 00 and 01; writes data/data_inventory.csv
library(tidyverse)
psa <- "Official public statistics; PSA terms of use apply"
d3_url <- if (file.exists(here("data/raw/d3_source.txt"))) readLines(here("data/raw/d3_source.txt"), n = 1) else "https://psa.gov.ph/updates-palay-rice-and-corn-prices"
inv <- tribble(
  ~id, ~name, ~publisher, ~url, ~file, ~unit_of_observation, ~join_key, ~role, ~license,
  "D1a", "Palay volume of production 2018-2024", "Philippine Statistics Authority", "https://openstat.psa.gov.ph/PXWeb/pxweb/en/DB/DB__2E__CS/0012E4EVCP0.px", "d1_palay_volume.csv", "province-quarter-ecosystem", "province+year+quarter", "Primary", psa,
  "D1b", "Palay area harvested 2018-2024", "Philippine Statistics Authority", "https://openstat.psa.gov.ph/PXWeb/pxweb/en/DB/DB__2E__CS/0022E4EAHC0.px", "d1_palay_area.csv", "province-quarter-ecosystem", "province+year+quarter", "Primary", psa,
  "D2", "Monthly rainfall and temperature by province", "NASA POWER", "https://power.larc.nasa.gov/", "d2_nasa_power_monthly.csv", "province-month", "province+year+quarter", "Supplementary", "CC BY 4.0",
  "D3", "Monthly retail price of regular milled rice (national)", "Philippine Statistics Authority", d3_url, "d3_rice_price.csv", "month", "date", "Time series", psa,
  "D4a", "Palay volume of production 2010-2016", "Philippine Statistics Authority", "https://openstat.psa.gov.ph/PXWeb/pxweb/en/DB/DB__2E__CS/0012E4EVCP0.px", "d4_palay_volume.csv", "province-quarter-ecosystem", "province+year+quarter", "Validation", psa,
  "D4b", "Palay area harvested 2010-2016", "Philippine Statistics Authority", "https://openstat.psa.gov.ph/PXWeb/pxweb/en/DB/DB__2E__CS/0022E4EAHC0.px", "d4_palay_area.csv", "province-quarter-ecosystem", "province+year+quarter", "Validation", psa,
  "D5", "Province coordinates (level 1 boundaries)", "GADM", "https://gadm.org/download_country.html", "d5_province_coords.csv", "province", "province", "Lookup", "Free for academic and non-commercial use (gadm.org/license.html)")
nr <- function(f) nrow(read_csv(here("data/raw", f), show_col_types = FALSE))
nc <- function(f) ncol(read_csv(here("data/raw", f), show_col_types = FALSE))
inv |>
  mutate(date_accessed = as.character(Sys.Date()), rows = map_int(file, nr), cols = map_int(file, nc)) |>
  select(id, name, publisher, url, date_accessed, rows, cols, unit_of_observation, join_key, role, license) |>
  write_csv(here("data/data_inventory.csv"))
print(read_csv(here("data/data_inventory.csv"), show_col_types = FALSE) |> select(id, name, rows, cols, role))

