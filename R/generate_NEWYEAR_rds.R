library(dplyr)
library(sf)
library(lubridate)

source("R/viirs_nrt.R")
source("R/viirs_combine.R")
source("R/viirs_sf.R")

# 1. Load existing latest sf object (up to Q3 2026) and drop sf geometry
prev_latest <- readRDS("cache/fires_sf_latest.rds")
prev_tbl <- if (inherits(prev_latest, "sf")) {
  sf::st_drop_geometry(prev_latest)
} else {
  prev_latest
}

# 2. Load new 2026 NRT files
nrt_files <- c(
  "fires_moz_current_year/2026_fire_nrt.csv",
  "fires_moz_current_year/2026_fire_nrt_2.csv"
)

new_rows <- bind_rows(lapply(nrt_files, function(f) {
  df <- load_viirs_nrt(f)
  if (nrow(df) == 0) return(df)
  if ("acq_date" %in% names(df)) {
    df$acq_date <- as.character(df$acq_date)
  }
  if ("acq_time" %in% names(df)) {
    df$acq_time <- sprintf("%04d", suppressWarnings(as.integer(df$acq_time)))
  }
  if ("version" %in% names(df)) {
    df$version <- as.character(df$version)
  }
  df
}))

if ("acq_date" %in% names(prev_tbl)) {
  prev_tbl$acq_date <- as.character(prev_tbl$acq_date)
}
if ("acq_time" %in% names(prev_tbl)) {
  prev_tbl$acq_time <- sprintf("%04d", suppressWarnings(as.integer(prev_tbl$acq_time)))
}

# 3. Combine and deduplicate
combined_tbl <- combine_viirs(prev_tbl, new_rows)

# 4. Convert to sf and save updated latest cache
fires_sf_latest <- prepare_fires_sf(combined_tbl)
saveRDS(fires_sf_latest, "cache/fires_sf_latest.rds")

# 5. Extract 2026 subset for plot_fires_per_region_monthly.R
fires_2026_sf <- fires_sf_latest |>
  filter(year == 2026)

saveRDS(fires_2026_sf, "cache/fires_2026_sf.rds")

# Quick sanity check on date coverage and row count
message("2026 rows: ", nrow(fires_2026_sf))
print(range(fires_2026_sf$date, na.rm = TRUE))