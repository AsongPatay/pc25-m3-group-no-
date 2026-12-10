
# scripts/prep_functions.R   cleaning functions shared by 00_download.R and 01_cleaning.R (no internet needed)
suppressPackageStartupMessages({ library(tidyverse); library(janitor); library(lubridate) })

# PSA marks the geography hierarchy with leading dots: "PHILIPPINES", "..Region I", "....Abra"
strip_geo <- function(x) str_squish(str_remove(x, "^\\s*\\.+"))
geo_level <- function(x) nchar(str_remove_all(str_extract(x, "^\\s*\\.*"), "\\s"))
norm_province <- function(x) {
  x |> strip_geo() |> str_remove_all("\\([^)]*\\)") |> str_squish() |> str_to_upper()
}

# Province names that differ between PSA (left) and GADM (right). Both sides are upper case.
# One-to-many cases (a province that was split) are handled by copying the coordinates.
psa_to_gadm <- c(
  "DAVAO DE ORO"            = "COMPOSTELA VALLEY",
  "MAGUINDANAO DEL NORTE"   = "MAGUINDANAO",
  "MAGUINDANAO DEL SUR"     = "MAGUINDANAO",
  "NORTH COTABATO"          = "COTABATO",
  "COTABATO"                = "NORTH COTABATO",
  "WESTERN SAMAR"           = "SAMAR",
  "METRO MANILA"            = "METROPOLITAN MANILA",
  "NATIONAL CAPITAL REGION" = "METROPOLITAN MANILA",
  "DINAGAT ISLAND"          = "DINAGAT ISLANDS"
)
# Add a copy of the rows of a table (keyed by `province`) under every PSA alias name
expand_alias <- function(df) {
  extra <- imap_dfr(psa_to_gadm, \(g, p) {
    if (p %in% df$province || !(g %in% df$province)) return(NULL)
    df |> filter(province == g) |> mutate(province = p)
  })
  bind_rows(df, extra)
}

parse_quarter <- function(x) {
  p <- str_to_lower(str_squish(x))
  p <- str_replace_all(p, c("first" = "1", "second" = "2", "third" = "3", "fourth" = "4"))
  is_q <- str_detect(p, "quarter|qtr|^q\\s?[1-4]") & !str_detect(p, "semester|annual|year")
  if_else(is_q, paste0("Q", str_extract(p, "[1-4]")), NA_character_)
}
keep_palay_ecosystem <- function(x) {
  s <- str_to_lower(x)
  str_detect(s, "irrigated|rainfed") & !str_detect(s, "corn")
}

# Turn a raw PSA PxWeb palay table into: ecosystem, province, year, quarter, <value_name>, geo_level
tidy_palay <- function(df, value_name) {
  df <- clean_names(df); nm <- names(df)
  pick <- function(rx) {
    m <- nm[str_detect(nm, rx)]
    if (length(m) < 1) stop("No column matches '", rx, "'. Columns are: ", paste(nm, collapse = ", "))
    m[1]
  }
  tibble(ecosystem = df[[pick("ecosystem")]], province = df[[pick("geolocation")]],
         year = df[[pick("^year")]], period = df[[pick("period")]], value = df[[nm[length(nm)]]]) |>
    filter(keep_palay_ecosystem(ecosystem)) |>          # irrigated + rainfed palay only (no corn, no palay total)
    mutate(geo_level = geo_level(province), quarter = parse_quarter(period)) |>
    filter(!is.na(quarter)) |>                          # drops semester and annual rows
    select(ecosystem, province, year, quarter, value, geo_level) |>
    rename(!!value_name := value)
}

# Turn the raw PSA monthly retail price pull into: date, price_php_kg
tidy_d3 <- function(df) {
  df <- clean_names(df); nm <- names(df)
  col <- function(rx) nm[str_detect(nm, rx)][1]
  tibble(period = df[[col("period")]], year = df[[col("^year")]], value = df[[nm[length(nm)]]]) |>
    mutate(month = match(str_sub(str_to_lower(str_squish(period)), 1, 3), str_to_lower(month.abb))) |>
    filter(!is.na(month)) |>                            # drops the "Annual" rows
    mutate(date = make_date(as.integer(year), month, 1),
           price_php_kg = parse_number(as.character(value))) |>
    filter(!is.na(price_php_kg)) |> arrange(date) |> select(date, price_php_kg)
}

