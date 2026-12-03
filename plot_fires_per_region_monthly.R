library(dplyr)
library(ggplot2)
library(sf)
library(lubridate)

# -------------------------------
# 0. LOAD PIPELINE FUNCTIONS
# -------------------------------
source("R/viirs_nrt.R")
source("R/viirs_combine.R")
source("R/viirs_regions.R")
source("R/viirs_summary.R")
source("R/viirs_sf.R")

plot_year <- 2026

# -------------------------------
# 1. LOAD & COMBINE 2026 NRT DATA
# -------------------------------
nrt_part1 <- load_viirs_nrt("fires_moz_current_year/2026_fire_nrt.csv") %>%
  mutate(
    acq_date = as.character(acq_date),
    acq_time = as.character(acq_time),
    version  = as.character(version)
  )

nrt_part2 <- load_viirs_nrt("fires_moz_current_year/2026_fire_nrt_2.csv") %>%
  mutate(
    acq_date = as.character(acq_date),
    acq_time = as.character(acq_time),
    version  = as.character(version)
  )

nrt_combined <- bind_rows(nrt_part1, nrt_part2)

# If you also want historical rows combined first:
# arch <- load_viirs_archive(2017, 2025)
# fires_in <- combine_viirs(arch, nrt_combined)
fires_in <- nrt_combined

fires_sf <- prepare_fires_sf(fires_in)

if ("year" %in% names(fires_sf)) {
  fires_sf <- fires_sf %>% filter(year == plot_year)
} else if ("acq_date" %in% names(fires_sf)) {
  fires_sf <- fires_sf %>% filter(year(ymd(acq_date)) == plot_year)
}

# -------------------------------
# 2. REGIONS, MONTHLY SUMMARY & AREA
# -------------------------------
regions_list <- load_viirs_regions()
monthly_all  <- build_monthly_summary(fires_sf, regions_list)

region_areas <- sapply(regions_list, function(x) {
  as.numeric(st_area(x)) / 1e6
})

plot_data <- monthly_all %>%
  mutate(
    area_km2 = region_areas[region],
    fires_per_km2 = n_fires / area_km2
  ) %>%
  filter(region %in% c("GNP", "Mountain", "Buffer")) %>%
  mutate(month = factor(month, levels = month.name))

# -------------------------------
# 3. PLOT & SAVE
# -------------------------------
p <- ggplot(plot_data, aes(x = month, y = fires_per_km2, fill = region)) +
  geom_col(position = "dodge") +
  labs(
    x = plot_year,
    y = "Fires per km²",
    fill = "Region"
  ) +
  theme_minimal(base_size = 14) +
  scale_fill_manual(values = c(
    "GNP" = "#27ae60",
    "Mountain" = "#2980b9",
    "Buffer" = "#f1c40f"
  )) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "bottom"
  )

print(p)

dir.create("plots", showWarnings = FALSE, recursive = TRUE)
outfile <- paste0("plots/monthly_fires_per_km2_by_region_", plot_year, ".png")
ggsave(outfile, plot = p, width = 10, height = 6, dpi = 300, bg = "white")
message("Saved plot: ", outfile)