
# scripts/00_download.R   run once (needs internet). Re-running skips files that already exist.
# Set FORCE_DOWNLOAD <- TRUE before sourcing to download everything again.
library(tidyverse); library(janitor); library(lubridate); library(pxweb)
library(geodata); library(terra); library(nasapower)
source(here("scripts/prep_functions.R"))
if (!exists("FORCE_DOWNLOAD")) FORCE_DOWNLOAD <- FALSE
dir.create(here("data/raw"), showWarnings = FALSE, recursive = TRUE)
need <- function(f) FORCE_DOWNLOAD || !file.exists(here("data/raw", f))

base     <- "https://openstat.psa.gov.ph/PXWeb/api/v1/en/DB/2E/CS"
vol_url  <- file.path(base, "0012E4EVCP0.px")   # palay and corn: volume of production
area_url <- file.path(base, "0022E4EAHC0.px")   # palay and corn: area harvested

# ---- Download a PxWeb table in small pieces (the API allows at most 1,000 values per request) ----
# Each request = one year x a slice of geolocations x everything else. Only 2010 to 2024 is pulled.
pull_px <- function(url, from = 2010, to = 2024, max_cells = 900) {
  vars  <- pxweb_get(url)$variables
  codes <- map_chr(vars, "code")
  vals  <- map(vars, ~ as.character(unlist(.x$values)));    names(vals) <- codes
  texts <- map(vars, ~ as.character(unlist(.x$valueTexts)))
  vlab  <- tolower(map_chr(vars, "text"))
  i_yr  <- which(str_detect(vlab, "year"))[1]
  i_geo <- which(str_detect(vlab, "geolocation|location"))[1]
  yr_num <- suppressWarnings(as.integer(texts[[i_yr]]))
  years  <- vals[[i_yr]][!is.na(yr_num) & yr_num >= from & yr_num <= to]
  per_geo   <- prod(lengths(vals[-c(i_yr, i_geo)]))          # cells for one year and one geolocation
  per_batch <- max(1, floor(max_cells / per_geo))            # how many geolocations fit in one request
  geo_groups <- split(vals[[i_geo]], ceiling(seq_along(vals[[i_geo]]) / per_batch))
  message("  ", length(years), " years x ", length(geo_groups), " slices = ", length(years) * length(geo_groups), " requests")
  get_one <- function(q) {
    for (k in 1:3) {
      Sys.sleep(1.2)                                         # PSA allows 10 requests per 10 seconds
      out <- tryCatch(pxweb_get_data(url, pxweb_query(q), column.name.type = "text",
                                     variable.value.type = "text") |> as_tibble(),
                      error = function(e) e)
      if (!inherits(out, "error")) return(out)
      message("  retrying after: ", conditionMessage(out)); Sys.sleep(12)
    }
    stop(conditionMessage(out))
  }
  res <- list()
  for (y in years) {
    for (g in seq_along(geo_groups)) {
      q <- vals; q[[i_yr]] <- y; q[[i_geo]] <- geo_groups[[g]]
      res[[length(res) + 1]] <- get_one(q)
    }
    message("  done year ", texts[[i_yr]][match(y, vals[[i_yr]])])
  }
  bind_rows(res)
}

# ---- D1 and D4: PSA palay volume and area (same tables, different years) ----
if (need("d1_palay_volume.csv")) {
  message("Downloading PSA palay volume and area (about 5 to 10 minutes)...")
  raw_vol  <- pull_px(vol_url)
  raw_area <- pull_px(area_url)
  write_csv(raw_vol,  here("data/raw/psa_palay_volume_2010_2024_untouched.csv"))
  write_csv(raw_area, here("data/raw/psa_palay_area_2010_2024_untouched.csv"))
  vol  <- tidy_palay(raw_vol,  "production_mt")
  area <- tidy_palay(raw_area, "area_ha")
  message("Ecosystems kept: ", paste(unique(vol$ecosystem), collapse = " | "))
  between_years <- function(df, a, b) filter(df, as.integer(year) >= a, as.integer(year) <= b)
  # Values are not changed; only the years are split. Region and national rows stay here and are
  # dropped in 01_cleaning.R by matching to the D5 province list.
  write_csv(between_years(vol,  2018, 2024), here("data/raw/d1_palay_volume.csv"))
  write_csv(between_years(area, 2018, 2024), here("data/raw/d1_palay_area.csv"))
  write_csv(between_years(vol,  2010, 2016), here("data/raw/d4_palay_volume.csv"))
  write_csv(between_years(area, 2010, 2016), here("data/raw/d4_palay_area.csv"))
} else message("D1 and D4 already downloaded (skipped)")

# ---- D5: province coordinates (GADM level 1 = provinces) ----
if (need("d5_province_coords.csv")) {
  ph   <- gadm("PHL", level = 1, path = here("data/raw"))
  cent <- crds(centroids(ph))
  write_csv(tibble(province = ph$NAME_1, lat = cent[, 2], lon = cent[, 1]),
            here("data/raw/d5_province_coords.csv"))
} else message("D5 already downloaded (skipped)")

# ---- D2: monthly rainfall and temperature per province centroid (NASA POWER) ----
if (need("d2_nasa_power_monthly.csv")) {
  message("Downloading NASA POWER weather for each province (about 5 to 10 minutes)...")
  co <- read_csv(here("data/raw/d5_province_coords.csv"), show_col_types = FALSE)
  one <- function(prov, lat, lon) {
    get_power(community = "ag", pars = c("PRECTOTCORR", "T2M"), lonlat = c(lon, lat),
              dates = c(2010, 2024), temporal_api = "monthly") |>
      clean_names() |> mutate(province = prov)
  }
  safe_one <- possibly(one, otherwise = NULL)
  run <- function(d) pmap(list(d$province, d$lat, d$lon), \(p, la, lo) { Sys.sleep(0.3); safe_one(p, la, lo) })
  res <- run(co)
  bad <- map_lgl(res, is.null)
  if (any(bad)) { message("Retrying ", sum(bad), " province(s) that failed"); res[bad] <- run(co[bad, ]) }
  bad <- map_lgl(res, is.null)
  if (mean(bad) > 0.1) stop("NASA POWER failed for too many provinces: ", paste(co$province[bad], collapse = ", "))
  if (any(bad)) message("Still missing weather for: ", paste(co$province[bad], collapse = ", "))
  write_csv(bind_rows(res), here("data/raw/d2_nasa_power_monthly.csv"))   # untouched pull
} else message("D2 already downloaded (skipped)")

# ---- D3: national monthly retail price of regular milled rice (PSA retail price survey) ----
pull_d3 <- function() {
  urls <- c("https://openstat.psa.gov.ph/PXWeb/api/v1/en/DB/2M/2018/0042M4ARA01.px",
            "https://openstat.psa.gov.ph/PXWeb/api/v1/en/DB/2M/2018NEW/0042M4ARN01.px")
  for (u in urls) {
    got <- tryCatch({
      vars  <- pxweb_get(u)$variables
      codes <- map_chr(vars, "code"); texts <- str_to_lower(map_chr(vars, "text"))
      idx   <- function(w) which(str_detect(texts, w))[1]
      i_geo <- idx("geolocation|location"); i_com <- idx("commodity"); i_per <- idx("period")
      stopifnot(!is.na(i_geo), !is.na(i_com), !is.na(i_per))
      vals  <- function(i) as.character(unlist(vars[[i]]$values))
      vtext <- function(i) as.character(unlist(vars[[i]]$valueTexts))
      q <- map(seq_along(vars), vals); names(q) <- codes
      q[[i_geo]] <- vals(i_geo)[str_detect(vtext(i_geo), regex("^\\s*\\.*\\s*philippines\\s*$", TRUE))]
      is_rmr <- str_detect(vtext(i_com), regex("regular", TRUE)) & str_detect(vtext(i_com), regex("milled", TRUE))
      q[[i_com]] <- vals(i_com)[is_rmr][1]
      q[[i_per]] <- vals(i_per)[!str_detect(vtext(i_per), regex("annual", TRUE))]
      stopifnot(length(q[[i_geo]]) == 1, !is.na(q[[i_com]]))
      message("D3 commodity used: ", vtext(i_com)[is_rmr][1])
      raw <- pxweb_get_data(u, pxweb_query(q), column.name.type = "text",
                            variable.value.type = "text") |> as_tibble()
      list(raw = raw, url = u)
    }, error = function(e) { message("D3 table failed (", basename(u), "): ", conditionMessage(e)); NULL })
    if (!is.null(got)) return(got)
  }
  NULL
}
if (need("d3_rice_price.csv")) {
  got <- pull_d3()
  if (is.null(got)) {
    warning("D3 could not be downloaded automatically. Build d3_rice_price.csv by hand (section 3b).")
  } else {
    write_csv(got$raw, here("data/raw/psa_retail_price_regular_milled_untouched.csv"))
    d3_auto <- tidy_d3(got$raw)
    write_csv(d3_auto, here("data/raw/d3_rice_price.csv"))
    writeLines(sub("/api/v1/en/DB/2M/", "/pxweb/en/DB/DB__2M__", got$url), here("data/raw/d3_source.txt"))
    message("D3 saved: ", nrow(d3_auto), " months, ", format(min(d3_auto$date)), " to ", format(max(d3_auto$date)))
  }
} else message("D3 already in place (skipped)")

