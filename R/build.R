# R/build.R
# Functions that turn the frozen raw files in data_raw/ into the
# region x day analysis table. Used by analysis/01_build_data.Rmd and
# analysis/06_sensitivity.Rmd, so both build the data the same way.

library(tidyverse)
library(lubridate)

# ---- Constants -------------------------------------------------------------

STUDY_START <- ymd("2017-01-01")   # first day with PM2.5 and FIRMS data
STUDY_END   <- ymd("2024-12-31")
TEST_YEAR   <- 2024                # untouched until analysis/04_final_test.Rmd
SG_LAT      <- 1.35                # reference point for fire distances
SG_LON      <- 103.82

# MSS station used for each PM2.5 region (S109 replaces S100 for the north)
STATION_REGION <- c(S24 = "east", S44 = "west", S109 = "north",
                    S116 = "south", S111 = "central")

# ---- Helpers ---------------------------------------------------------------

haversine_km <- function(lat, lon, lat0 = SG_LAT, lon0 = SG_LON) {
  r <- pi / 180
  a <- sin((lat - lat0) * r / 2)^2 +
    cos(lat0 * r) * cos(lat * r) * sin((lon - lon0) * r / 2)^2
  6371 * 2 * asin(sqrt(a))
}

monsoon_season <- function(month) {
  case_when(month %in% c(12, 1, 2, 3) ~ "NE",
            month %in% 6:9            ~ "SW",
            TRUE                      ~ "inter")
}

# Fire features are named n_<zone> or frp_<zone> (plus _roll3 / _roll7),
# where zone is w_near, e_mid, ..., or "all". Matching the zone prefix keeps
# unrelated columns that start with "n_" (such as n_hours) out of the set.
fire_columns <- function(df) {
  str_subset(names(df), "^(n|frp)_((w|e)_(near|mid|far)|all)")
}

# ---- PM2.5 (NEA, data.gov.sg) ----------------------------------------------

# Hourly readings, one row per region-hour. Duplicated hours keep the latest update.
build_pm_long <- function(dir) {
  list.files(dir, pattern = "\\.csv$", full.names = TRUE) |>
    map_dfr(\(f) read_csv(f, col_types = cols(.default = col_character()))) |>
    transmute(region,
              ts   = with_tz(ymd_hms(timestamp), "Asia/Singapore"),
              upd  = ymd_hms(update_timestamp),
              pm25 = as.numeric(pm25_one_hourly)) |>
    mutate(date = as_date(ts)) |>
    arrange(region, ts, desc(upd)) |>
    distinct(region, ts, .keep_all = TRUE)
}

# Daily mean, kept only when at least `min_hours` hourly readings exist.
build_pm_daily <- function(pm_long, min_hours = 18) {
  pm_long |>
    group_by(region, date) |>
    summarise(n_hours = sum(!is.na(pm25)),
              pm25    = if_else(n_hours >= min_hours, mean(pm25, na.rm = TRUE), NA_real_),
              .groups = "drop")
}

# ---- Fire detections (NASA FIRMS) ------------------------------------------

# Daily detection counts (n_) and summed fire radiative power (frp_) per zone.
# Zones: west (< 106E, Sumatra side) or east (Borneo side), crossed with
# distance from Singapore (< 500 km, 500-1000 km, > 1000 km).
build_fire_daily <- function(path, product = c("viirs", "modis"),
                             keep_low = FALSE, zones = TRUE) {
  product <- match.arg(product)
  fire <- read_csv(path, col_types = cols(acq_time = col_character(),
                                          confidence = col_character()))

  if (!keep_low) {
    fire <- if (product == "viirs") {
      filter(fire, confidence != "l")                 # VIIRS: l / n / h
    } else {
      filter(fire, as.numeric(confidence) >= 30)      # MODIS: 0-100
    }
  }
  fire <- filter(fire, type == 0)                     # presumed vegetation fires

  fire |>
    mutate(ts_utc = ymd_hm(paste(acq_date, str_pad(acq_time, 4, pad = "0")), tz = "UTC"),
           date   = as_date(with_tz(ts_utc, "Asia/Singapore")),
           zone   = if (zones) {
             paste(if_else(longitude < 106, "w", "e"),
                   cut(haversine_km(latitude, longitude), c(0, 500, 1000, Inf),
                       labels = c("near", "mid", "far")),
                   sep = "_")
           } else "all") |>
    filter(between(date, STUDY_START, STUDY_END)) |>
    group_by(date, zone) |>
    summarise(n = n(), frp = sum(frp), .groups = "drop") |>
    pivot_wider(names_from = zone, values_from = c(n, frp), values_fill = 0) |>
    # Days inside the download window with no detections are true zeros.
    # Days before it (Dec 2016) are left missing, not zero.
    complete(date = seq(STUDY_START, STUDY_END, by = "day")) |>
    mutate(across(-date, \(x) replace_na(x, 0)))
}

# ---- Weather (MSS daily station records) -----------------------------------

# TRUE for a real MSS CSV; FALSE for empty files or HTML error pages.
is_mss_csv <- function(f) {
  file.size(f) > 0 &&
    str_detect(readLines(f, n = 1, warn = FALSE, encoding = "latin1"), "Station")
}

# Lower-case, underscore-separated column names (replaces janitor::clean_names).
clean_col_names <- function(x) {
  x |>
    iconv("latin1", "ASCII", sub = "") |>
    str_to_lower() |>
    str_replace_all("[^a-z0-9]+", "_") |>
    str_remove_all("^_|_$")
}

read_mss_file <- function(f) {
  d <- read_csv(f, col_types = cols(.default = col_character()),
                locale = locale(encoding = "latin1"),
                na = c("", "-", "—", "NA"))
  names(d) <- clean_col_names(names(d))

  # Headers vary slightly between years, so match columns by pattern
  pick <- function(pattern) {
    col <- str_subset(names(d), pattern)[1]
    if (is.na(col)) rep(NA_character_, nrow(d)) else d[[col]]
  }

  tibble(station   = str_extract(basename(f), "^S\\d+"),
         date      = make_date(as.integer(d$year), as.integer(d$month), as.integer(d$day)),
         rain      = parse_number(pick("^daily_rainfall_total")),
         temp_mean = parse_number(pick("^mean_temp")),
         temp_max  = parse_number(pick("^max.*temp")),
         wind_mean = parse_number(pick("^mean_wind")),
         wind_max  = parse_number(pick("^max.*wind")))
}

# Daily weather per region, with implausible values set to missing.
# The plausibility bounds are our own cut-offs, not official limits.
build_weather_daily <- function(dir, station_region = STATION_REGION) {
  files <- list.files(dir, pattern = "^S\\d+_\\d{6}(\\.csv)?$", full.names = TRUE)
  usable <- map_lgl(files, is_mss_csv)
  if (any(!usable)) {
    message(sum(!usable), " unusable MSS files: ",
            paste(basename(files[!usable]), collapse = ", "))
  }

  files[usable] |>
    map_dfr(read_mss_file) |>
    distinct(station, date, .keep_all = TRUE) |>
    mutate(rain      = if_else(between(rain, 0, 300), rain, NA_real_),            # mm/day
           temp_mean = if_else(between(temp_mean, 20, 35), temp_mean, NA_real_),  # deg C
           temp_max  = if_else(between(temp_max, 20, 40), temp_max, NA_real_),
           wind_mean = if_else(between(wind_mean, 0, 60), wind_mean, NA_real_),   # km/h
           wind_max  = if_else(between(wind_max, 0, 150), wind_max, NA_real_),
           region    = unname(station_region[station])) |>
    filter(!is.na(region), !is.na(date))
}

# ---- Analysis table --------------------------------------------------------

# One row per region-day. Features use day d or earlier; only the targets
# (pm25_next, high_next) use day d + 1.
build_analysis <- function(pm_daily, weather_daily, fire_daily, t_high) {
  pm_daily |>
    select(region, date, pm25) |>
    complete(region, date = seq(STUDY_START - days(7), STUDY_END, by = "day")) |>
    left_join(select(weather_daily, region, date, rain, temp_mean, temp_max,
                     wind_mean, wind_max),
              by = c("region", "date")) |>
    left_join(fire_daily, by = "date") |>
    arrange(region, date) |>
    group_by(region) |>
    mutate(pm25_next  = lead(pm25, 1),
           pm25_lag1  = lag(pm25, 1),
           pm25_roll3 = slider::slide_dbl(pm25, \(x) mean(x, na.rm = TRUE), .before = 2),
           across(all_of(fire_columns(fire_daily)),
                  list(roll3 = \(x) slider::slide_dbl(x, sum, .before = 2),
                       roll7 = \(x) slider::slide_dbl(x, sum, .before = 6)))) |>
    ungroup() |>
    mutate(pm25_roll3 = if_else(is.nan(pm25_roll3), NA_real_, pm25_roll3),
           doy_sin    = sin(2 * pi * yday(date) / 365.25),
           doy_cos    = cos(2 * pi * yday(date) / 365.25),
           monsoon    = monsoon_season(month(date)),
           year       = year(date),
           high_next  = factor(pm25_next > t_high, levels = c(TRUE, FALSE),
                               labels = c("high", "normal"))) |>
    filter(year >= year(STUDY_START), !is.na(pm25_next))
}

# Pre-registered threshold rule (Step 0), applied to training years only:
# 37.5 ug/m3 (WHO interim target 3) if it gives at least 50 high region-days
# in 2017-2023, otherwise 25 ug/m3.
choose_threshold <- function(pm_next, year, min_high = 50) {
  n_high <- sum(pm_next[year < TEST_YEAR] > 37.5, na.rm = TRUE)
  if (n_high >= min_high) 37.5 else 25
}
