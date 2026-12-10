
# scripts/01_cleaning.R   Part A: cleaning and joining (works offline from data/raw)
library(tidyverse); library(janitor); library(lubridate)
source(here("scripts/prep_functions.R")); source(here("scripts/helpers.R"))
set.seed(2027)
dir.create(here("data/processed"), showWarnings = FALSE, recursive = TRUE)

# ---- 0. Cleaning log helper ----
cleaning_log <- tibble(step = character(), rows_before = integer(), rows_after = integer(), reason = character())
log_step <- function(step, before, after, reason) {
  cleaning_log <<- add_row(cleaning_log, step = step, rows_before = as.integer(before),
                           rows_after = as.integer(after), reason = reason)
}

# ---- 1. Import raw files (raw files are never edited) ----
# PSA tables mark missing values with symbols such as ".." or "-"
na_codes <- c("", "NA", "..", "...", "-", "x")
read_raw <- function(f) read_csv(here("data/raw", f), na = na_codes, show_col_types = FALSE) |> clean_names()
d1_vol  <- read_raw("d1_palay_volume.csv");  d1_area <- read_raw("d1_palay_area.csv")
d4_vol  <- read_raw("d4_palay_volume.csv");  d4_area <- read_raw("d4_palay_area.csv")
d3      <- read_raw("d3_rice_price.csv")
coords  <- read_raw("d5_province_coords.csv")
raw_d2  <- read_raw("d2_nasa_power_monthly.csv")
for (nm in c("d1_vol", "d1_area", "d3")) { cat("\n==", nm, "==\n"); glimpse(get(nm)) }

# ---- 2. Standardise keys so joins match ----
clean_keys <- function(df) {
  df |> mutate(province  = norm_province(province),
               ecosystem = str_to_title(str_squish(ecosystem)),
               year      = as.integer(year),
               quarter   = str_to_upper(str_squish(quarter)))
}
d1_vol <- clean_keys(d1_vol); d1_area <- clean_keys(d1_area)
d4_vol <- clean_keys(d4_vol); d4_area <- clean_keys(d4_area)
coords_k <- coords |> mutate(province = norm_province(province)) |> distinct(province, .keep_all = TRUE) |> expand_alias()
cat("\nEcosystems in D1:", paste(unique(d1_vol$ecosystem), collapse = " | "), "\n")

# ---- 3. Missing values (report before deciding) ----
na_report <- bind_rows(
  tibble(dataset = "D1 volume", variable = names(d1_vol),  n_missing = colSums(is.na(d1_vol)),  n = nrow(d1_vol)),
  tibble(dataset = "D1 area",   variable = names(d1_area), n_missing = colSums(is.na(d1_area)), n = nrow(d1_area)),
  tibble(dataset = "D3 price",  variable = names(d3),      n_missing = colSums(is.na(d3)),      n = nrow(d3))
) |> mutate(pct_missing = round(100 * n_missing / n, 1))
write_csv(na_report, here("data/processed/na_report.csv"))
print(na_report, n = 50)

# ---- 4. Duplicates ----
n0 <- nrow(d1_vol);  d1_vol  <- distinct(d1_vol);  log_step("Remove duplicate rows (D1 volume)", n0, nrow(d1_vol),  "Exact duplicate records")
n0 <- nrow(d1_area); d1_area <- distinct(d1_area); log_step("Remove duplicate rows (D1 area)",   n0, nrow(d1_area), "Exact duplicate records")
d4_vol <- distinct(d4_vol); d4_area <- distinct(d4_area)

# ---- 5. Join volume + area, derive yield ----
key <- c("province", "ecosystem", "year", "quarter")
check_unique <- function(df, label) {
  dup <- df |> count(across(all_of(key))) |> filter(n > 1)
  if (nrow(dup) > 0) { print(head(dup, 10)); stop("Join key is not unique in ", label, ". Look at the rows printed above.") }
}
build_palay <- function(vol, area, label) {
  check_unique(vol, paste(label, "volume")); check_unique(area, paste(label, "area"))
  miss <- anti_join(vol, area, by = key)                       # volume rows with no area row
  cat(label, ": volume rows without a matching area row:", nrow(miss), "\n")
  left_join(vol, select(area, -geo_level), by = key) |>
    mutate(production_mt = parse_number(as.character(production_mt)),
           area_ha       = parse_number(as.character(area_ha)),
           yield_t_ha    = production_mt / area_ha)
}
d1 <- build_palay(d1_vol, d1_area, "D1")
d4 <- build_palay(d4_vol, d4_area, "D4")
log_step("Join D1 volume + area, derive yield", nrow(d1_vol), nrow(d1), "yield = production / area harvested")

# ---- 6. Keep provinces only (drops region and national rows) ----
unmatched <- d1 |> anti_join(coords_k, by = "province") |> distinct(province, geo_level) |> arrange(desc(geo_level), province)
suspects  <- if (any(unmatched$geo_level >= 3)) filter(unmatched, geo_level >= 3) else unmatched
cat("\nPSA names with no match in the D5 province list (region and national rows are expected here):\n")
print(unmatched, n = 60)
write_csv(unmatched, here("data/processed/unmatched_provinces.csv"))
n_ok <- n_distinct(semi_join(d1, coords_k, by = "province")$province)
cat("\nProvinces matched:", n_ok, "\n")
if (n_ok < 60) stop("Only ", n_ok, " provinces matched. Add the missing spellings to psa_to_gadm in scripts/prep_functions.R. ",
                    "Check these names:\n", paste(head(suspects$province, 30), collapse = ", "))
n0 <- nrow(d1); d1 <- semi_join(d1, coords_k, by = "province")
log_step("Keep province rows only (match to D5 list)", n0, nrow(d1), "Drop region and national totals")
d4 <- semi_join(d4, coords_k, by = "province")

# ---- 7. Rows with no production or no area cannot give a yield, so drop them ----
usable <- function(df) filter(df, !is.na(yield_t_ha), is.finite(yield_t_ha), production_mt >= 0, area_ha > 0)
n0 <- nrow(d1); d1 <- usable(d1)
log_step("Drop rows with missing production or zero area", n0, nrow(d1), "Yield cannot be computed")
n0 <- nrow(d4); d4 <- usable(d4)
d1 <- select(d1, -geo_level); d4 <- select(d4, -geo_level)

# ---- 8. Outliers: IQR rule (flag, then decide) ----
flag_iqr <- function(x) { q <- quantile(x, c(.25, .75), na.rm = TRUE); i <- diff(q); x < q[1] - 1.5 * i | x > q[2] + 1.5 * i }
d1 <- d1 |> mutate(yield_outlier = flag_iqr(yield_t_ha))
d4 <- d4 |> mutate(yield_outlier = flag_iqr(yield_t_ha))
q <- quantile(d1$yield_t_ha, c(.25, .75)); iqr <- diff(q)
message("Yield outliers flagged in D1: ", sum(d1$yield_outlier), " of ", nrow(d1),
        " (fences ", round(q[1] - 1.5 * iqr, 2), " to ", round(q[2] + 1.5 * iqr, 2), " t/ha)")
message("Rows with yield above 12 t/ha (check these by hand): ", sum(d1$yield_t_ha > 12))
log_step("Flag yield outliers with the IQR rule (kept, not removed)", nrow(d1), nrow(d1),
         "Values are real PSA estimates; the yield_outlier flag lets analysts test with and without them")
save_result("n_outliers", sum(d1$yield_outlier)); save_result("outlier_low", round(q[1] - 1.5 * iqr, 2)); save_result("outlier_high", round(q[2] + 1.5 * iqr, 2))

# ---- 9. D2 weather: monthly to quarterly, then join to D1 and D4 ----
# NASA POWER now gives one row per province, year and parameter with a column per month: make it long
if ("parameter" %in% names(raw_d2)) {
  raw_d2 <- raw_d2 |>
    select(province, year, parameter, jan:dec) |>
    pivot_longer(jan:dec, names_to = "month", values_to = "value") |>
    mutate(mm = match(month, str_to_lower(month.abb)), parameter = str_to_lower(parameter)) |>
    select(-month) |>
    pivot_wider(names_from = parameter, values_from = value)
}
d2 <- raw_d2 |>
  mutate(across(c(prectotcorr, t2m), \(x) na_if(x, -999))) |>
  filter(mm %in% 1:12) |>                                              # drop annual rows
  mutate(quarter  = paste0("Q", ceiling(mm / 3)),
         rain_mm  = prectotcorr * days_in_month(make_date(year, mm, 1))) |>
  group_by(province = norm_province(province), year = as.integer(year), quarter) |>
  summarise(rain_mm_day = mean(prectotcorr, na.rm = TRUE), rain_mm_quarter = sum(rain_mm, na.rm = TRUE),
            temp_c = mean(t2m, na.rm = TRUE), .groups = "drop") |>
  expand_alias()
wkey <- c("province", "year", "quarter")
join_weather <- function(df, label) {
  n0 <- nrow(df); out <- left_join(df, d2, by = wkey)
  stopifnot(nrow(out) == n0)                                           # rows must not multiply
  cat(label, ": rows with no weather match:", sum(is.na(out$temp_c)), "\n")
  print(anti_join(df, d2, by = wkey) |> count(province))
  out
}
n0 <- nrow(d1); analysis <- join_weather(d1, "D1")
log_step("Left join D1 with D2 (weather)", n0, nrow(analysis), "Add rainfall and temperature")
d4 <- join_weather(d4, "D4")

# ---- 10. D3 as a monthly series ----
d3 <- d3 |> mutate(date = ymd(date), price_php_kg = parse_number(as.character(price_php_kg))) |> arrange(date)
n0 <- nrow(d3); d3 <- filter(d3, !is.na(date), !is.na(price_php_kg))
log_step("Drop D3 months with no price", n0, nrow(d3), "A time series needs a value for every month")
# ts() needs consecutive months: if there are gaps, keep the longest unbroken run (the latest one if tied)
ym     <- as.integer(format(d3$date, "%Y")) * 12 + as.integer(format(d3$date, "%m"))
run_id <- cumsum(c(TRUE, diff(ym) != 1))
if (max(run_id) > 1) {
  run_len <- table(run_id); best <- max(as.integer(names(run_len)[run_len == max(run_len)]))
  warning("D3 has missing months. Keeping the longest unbroken run (", max(run_len), " months).")
  n0 <- nrow(d3); d3 <- d3[run_id == best, ]
  log_step("Keep the longest unbroken run of D3 months", n0, nrow(d3), "ts() needs consecutive months")
}
d3 <- select(d3, date, price_php_kg)
if (nrow(d3) < 48) stop("D3 has only ", nrow(d3), " consecutive months; at least 48 are required. Add more months to d3_rice_price.csv.")

# ---- 11. Save ----
write_csv(analysis,     here("data/processed/analysis_data.csv"))
write_csv(d4,           here("data/processed/d4_validation.csv"))
write_csv(d3,           here("data/processed/d3_timeseries.csv"))
write_csv(cleaning_log, here("data/processed/cleaning_log.csv"))
structure_tbl <- bind_rows(
  imap_dfr(analysis, \(x, v) tibble(dataset = "analysis_data (D1+D2)", variable = v, type = class(x)[1])),
  imap_dfr(d4,       \(x, v) tibble(dataset = "d4_validation",         variable = v, type = class(x)[1])),
  imap_dfr(d3,       \(x, v) tibble(dataset = "d3_timeseries",         variable = v, type = class(x)[1])))
write_csv(structure_tbl, here("data/processed/dataset_structure.csv"))
save_result("n_rows", nrow(analysis)); save_result("n_provinces", n_distinct(analysis$province))
save_result("year_first", min(analysis$year)); save_result("year_last", max(analysis$year))
save_result("n_rows_d4", nrow(d4)); save_result("d3_months", nrow(d3))
save_result("d3_first", format(min(d3$date), "%B %Y")); save_result("d3_last", format(max(d3$date), "%B %Y"))
save_result("yield_median", round(median(analysis$yield_t_ha), 2))

# ---- 12. Requirement check (D1 needs >= 300 rows, >= 8 variables, >= 3 numeric, >= 2 categorical) ----
num <- sum(map_lgl(analysis, is.numeric)); cat_n <- sum(map_lgl(analysis, \(x) is.character(x) || is.factor(x)))
cat("\n---- D1 requirement check ----\n")
cat("Rows:", nrow(analysis), if (nrow(analysis) >= 300) "OK" else "TOO FEW", "\n")
cat("Variables:", ncol(analysis), "| numeric:", num, "| categorical:", cat_n,
    if (ncol(analysis) >= 8 && num >= 3 && cat_n >= 2) "OK" else "CHECK", "\n")
cat("D3 months:", nrow(d3), if (nrow(d3) >= 48) "OK" else "TOO FEW", "\n")
print(cleaning_log)

