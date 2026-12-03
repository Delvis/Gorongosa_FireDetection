
# ============================================================
# 2026 VIIRS FIRE CELL-COUNT MAP
# GNP + MOUNTAIN + BUFFER
#
# LAYOUT:
#   LEFT:  All detections in rectangular study extent
#          Orange cell-count heatmap
#
#   RIGHT: GNP       White -> Green
#          Mountain  White -> Blue
#          Buffer    White -> Yellow
#
# SPATIAL METHOD:
#   - No KDE
#   - Native VIIRS nominal resolution: 375 metres
#   - One common, geographically aligned grid
#   - Individual regional counts
#   - Regional cells clipped to shapefile boundaries
#   - Black shapefile outlines
#   - Independent regional colour scales
#
# ============================================================


# -------------------------------
# 0. PACKAGES
# -------------------------------

required_packages <- c(
  "ggplot2",
  "dplyr",
  "sf",
  "patchwork",
  "ggspatial",
  "scales"
)

missing_packages <- required_packages[
  !vapply(
    required_packages,
    requireNamespace,
    logical(1),
    quietly = TRUE
  )
]

if (length(missing_packages) > 0) {
  stop(
    "Please install missing packages first: ",
    paste(missing_packages, collapse = ", ")
  )
}

library(ggplot2)
library(dplyr)
library(sf)
library(patchwork)
library(ggspatial)
library(scales)


# -------------------------------
# 1. SETTINGS
# -------------------------------

plot_year <- 2026

cell_size <- 1000  # 1 km cells, in metres (min is 375 m)

regions_to_plot <- c(
  "GNP",
  "Mountain",
  "Buffer"
)

region_colours <- c(
  "GNP"      = "#27ae60",
  "Mountain" = "#2980b9",
  "Buffer"   = "#f1c40f"
)

# Main map orange gradient
main_colours <- c(
  "#fff7ec",
  "#fdae6b",
  "#e6550d",
  "#7f2704"
)

fires_file <- paste0(
  "cache/fires_",
  plot_year,
  "_sf.rds"
)


# -------------------------------
# 2. LOAD EXISTING PIPELINE
# -------------------------------

source("R/viirs_regions.R")


# -------------------------------
# 3. LOAD FIRE DATA
# -------------------------------

if (!file.exists(fires_file)) {
  stop("Fire cache not found: ", fires_file)
}

fires_sf <- readRDS(fires_file)

if (!inherits(fires_sf, "sf")) {
  stop("Fire dataset is not an sf object.")
}

if (is.na(st_crs(fires_sf))) {
  stop("Fire dataset has no defined CRS.")
}

# Ensure valid point geometries
if (any(st_is_empty(fires_sf))) {
  fires_sf <- fires_sf[!st_is_empty(fires_sf), ]
}

if (!all(as.character(st_geometry_type(fires_sf)) %in%
         c("POINT", "MULTIPOINT"))) {
  stop(
    "Expected POINT or MULTIPOINT geometries in the fire dataset."
  )
}

# If the cache contains an acquisition date, explicitly
# restrict it to 2026 as an additional safeguard.
if ("acq_date" %in% names(fires_sf)) {
  
  fires_sf <- fires_sf %>%
    filter(
      !is.na(acq_date),
      as.integer(format(as.Date(acq_date), "%Y")) == plot_year
    )
  
}

message(
  "Loaded ",
  format(nrow(fires_sf), big.mark = ","),
  " detections for ",
  plot_year
)

if (nrow(fires_sf) == 0) {
  stop("No fire detections found for 2026.")
}


# -------------------------------
# 4. LOAD REGION BOUNDARIES
# -------------------------------

regions_list <- load_viirs_regions()

missing_regions <- setdiff(
  regions_to_plot,
  names(regions_list)
)

if (length(missing_regions) > 0) {
  stop(
    "Missing region shapefiles: ",
    paste(missing_regions, collapse = ", ")
  )
}

regions <- regions_list[regions_to_plot]

# Validate and repair geometry
regions <- lapply(
  regions,
  function(x) {
    
    if (is.na(st_crs(x))) {
      stop("A region shapefile has no defined CRS.")
    }
    
    st_make_valid(x)
    
  }
)


# -------------------------------
# 5. DETERMINE PROJECTED CRS
# -------------------------------

# Use the centre of all three regions to determine
# the appropriate local UTM projection.

regions_wgs84 <- lapply(
  regions,
  st_transform,
  crs = 4326
)

all_region_geometries <- do.call(
  c,
  lapply(
    regions_wgs84,
    st_geometry
  )
)

combined_union_wgs84 <- st_union(
  all_region_geometries
)

region_bbox_wgs84 <- st_bbox(
  combined_union_wgs84
)

centre_lon <- mean(
  c(
    region_bbox_wgs84["xmin"],
    region_bbox_wgs84["xmax"]
  )
)

centre_lat <- mean(
  c(
    region_bbox_wgs84["ymin"],
    region_bbox_wgs84["ymax"]
  )
)

utm_zone <- floor(
  (centre_lon + 180) / 6
) + 1

if (centre_lat < 0) {
  utm_epsg <- 32700 + utm_zone
} else {
  utm_epsg <- 32600 + utm_zone
}

projected_crs <- st_crs(utm_epsg)

message(
  "Projected CRS: EPSG:",
  utm_epsg
)

fires_projected <- st_transform(
  fires_sf,
  projected_crs
)

regions_projected <- lapply(
  regions,
  st_transform,
  crs = projected_crs
)


# -------------------------------
# 6. COMBINED REGION GEOMETRY
# -------------------------------

combined_boundary <- st_sf(
  geometry = st_union(
    do.call(
      c,
      lapply(
        regions_projected,
        st_geometry
      )
    )
  )
)

combined_boundary <- st_make_valid(
  combined_boundary
)

# Rectangular extent of the three regions
# Fires outside the polygons but inside this
# rectangle will remain visible on the main map.

study_bbox <- st_bbox(
  combined_boundary
)

# Small margin around the overall study area
padding_x <- (
  study_bbox["xmax"] - study_bbox["xmin"]
) * 0.05

padding_y <- (
  study_bbox["ymax"] - study_bbox["ymin"]
) * 0.05

# Make the main map wider by expanding its horizontal extent
# without changing the vertical extent.

horizontal_expansion <- 1.25

map_centre_x <- mean(c(
  study_bbox["xmin"],
  study_bbox["xmax"]
))

map_half_width <- (
  diff(study_bbox[c("xmin", "xmax")]) / 2 + padding_x
) * horizontal_expansion

map_xlim <- c(
  map_centre_x - map_half_width,
  map_centre_x + map_half_width
)

map_ylim <- c(
  study_bbox["ymin"] - padding_y,
  study_bbox["ymax"] + padding_y
)

# Use a rectangular polygon for selecting all
# fires within the main map extent.


# Create rectangular study extent
# Explicitly remove inherited vector names

study_bbox <- c(
  xmin = unname(map_xlim[1]),
  ymin = unname(map_ylim[1]),
  xmax = unname(map_xlim[2]),
  ymax = unname(map_ylim[2])
)

study_rectangle <- st_as_sfc(
  st_bbox(
    study_bbox,
    crs = projected_crs
  )
)



# -------------------------------
# 7. FILTER FIRE DETECTIONS
# -------------------------------

# MAIN MAP:
# All detections inside the rectangular extent.

fires_main <- st_filter(
  fires_projected,
  study_rectangle
)

# REGIONAL MAPS:
# Detections strictly inside each individual polygon.

fires_by_region <- lapply(
  regions_projected,
  function(region_boundary) {
    
    st_filter(
      fires_projected,
      region_boundary
    )
    
  }
)

# Detection count summary

fire_counts <- data.frame(
  Region = c(
    "Main rectangle",
    regions_to_plot
  ),
  
  Detections = c(
    nrow(fires_main),
    sapply(
      fires_by_region,
      nrow
    )
  )
)

print(fire_counts)

if (nrow(fires_main) == 0) {
  stop("No detections within the main map extent.")
}


# -------------------------------
# 8. CREATE COMMON GRID ORIGIN
# -------------------------------

# All four maps use the same 375 m grid alignment.
#
# The origin is anchored to multiples of 375 m,
# so the grid is geographically consistent.

grid_origin_x <- floor(
  min(map_xlim) / cell_size
) * cell_size

grid_origin_y <- floor(
  min(map_ylim) / cell_size
) * cell_size


# -------------------------------
# 9. CELL COUNT FUNCTION
# -------------------------------

# Assign each fire detection to one 375 x 375 m cell.
#
# The grid is aligned across the main and regional maps.
#
# Each detection is counted once.

count_fire_cells <- function(
    fires,
    origin_x,
    origin_y,
    cell_size
) {
  
  if (nrow(fires) == 0) {
    return(
      data.frame(
        ix = integer(0),
        iy = integer(0),
        count = integer(0)
      )
    )
  }
  
  coords <- st_coordinates(fires)
  
  cell_indices <- data.frame(
    ix = floor(
      (coords[, 1] - origin_x) / cell_size
    ),
    
    iy = floor(
      (coords[, 2] - origin_y) / cell_size
    )
  )
  
  cell_counts <- cell_indices %>%
    count(
      ix,
      iy,
      name = "count"
    )
  
  cell_counts
  
}


# -------------------------------
# 10. CONVERT CELL COUNTS TO POLYGONS
# -------------------------------

# Create square polygons for each occupied cell.

make_cell_polygons <- function(
    cell_counts,
    origin_x,
    origin_y,
    cell_size,
    crs
) {
  
  if (nrow(cell_counts) == 0) {
    return(
      st_sf(
        count = integer(0),
        geometry = st_sfc(crs = crs)
      )
    )
  }
  
  geometries <- lapply(
    seq_len(nrow(cell_counts)),
    function(i) {
      
      xmin <- origin_x +
        cell_counts$ix[i] * cell_size
      
      ymin <- origin_y +
        cell_counts$iy[i] * cell_size
      
      xmax <- xmin + cell_size
      ymax <- ymin + cell_size
      
      st_polygon(
        list(
          rbind(
            c(xmin, ymin),
            c(xmax, ymin),
            c(xmax, ymax),
            c(xmin, ymax),
            c(xmin, ymin)
          )
        )
      )
      
    }
  )
  
  st_sf(
    count = cell_counts$count,
    
    geometry = st_sfc(
      geometries,
      crs = crs
    )
  )
  
}


# -------------------------------
# 11. MAIN MAP CELL COUNTS
# -------------------------------

message("Counting fires in main rectangular extent...")

main_counts <- count_fire_cells(
  fires = fires_main,
  origin_x = grid_origin_x,
  origin_y = grid_origin_y,
  cell_size = cell_size
)

main_grid <- make_cell_polygons(
  cell_counts = main_counts,
  origin_x = grid_origin_x,
  origin_y = grid_origin_y,
  cell_size = cell_size,
  crs = projected_crs
)

message(
  "Occupied cells in main map: ",
  nrow(main_grid)
)


# -------------------------------
# 12. REGIONAL CELL COUNTS
# -------------------------------

message("Counting regional fire cells...")

regional_grids <- lapply(
  regions_to_plot,
  function(region_name) {
    
    message("  Processing ", region_name)
    
    # Count only detections inside the region
    regional_counts <- count_fire_cells(
      fires = fires_by_region[[region_name]],
      origin_x = grid_origin_x,
      origin_y = grid_origin_y,
      cell_size = cell_size
    )
    
    # Convert to spatial polygons
    regional_grid <- make_cell_polygons(
      cell_counts = regional_counts,
      origin_x = grid_origin_x,
      origin_y = grid_origin_y,
      cell_size = cell_size,
      crs = projected_crs
    )
    
    # Clip the grid to the actual region polygon
    if (nrow(regional_grid) > 0) {
      
      regional_grid <- suppressWarnings(
        st_intersection(
          regional_grid,
          regions_projected[[region_name]]
        )
      )
      
      regional_grid <- regional_grid[
        !st_is_empty(regional_grid),
      ]
      
    }
    
    regional_grid
    
  }
)

names(regional_grids) <- regions_to_plot


# -------------------------------
# 13. CHECK CELL COUNTS
# -------------------------------

cell_summary <- data.frame(
  Region = c(
    "Main rectangle",
    regions_to_plot
  ),
  
  Fire_detections = c(
    sum(main_grid$count),
    sapply(
      regional_grids,
      function(x) sum(x$count)
    )
  ),
  
  Occupied_cells = c(
    nrow(main_grid),
    sapply(
      regional_grids,
      nrow
    )
  ),
  
  Maximum_cell_count = c(
    max(main_grid$count),
    sapply(
      regional_grids,
      function(x) {
        if (nrow(x) == 0) 0 else max(x$count)
      }
    )
  )
)

print(cell_summary)


# -------------------------------
# 14. MAIN MAP
# -------------------------------

p_main <- ggplot() +
  
  # Orange cell-count heatmap
  geom_sf(
    data = main_grid,
    aes(fill = count),
    colour = NA
  ) +
  
  scale_fill_gradientn(
    colours = main_colours,
    name = "Fire detections\nper cell",
    trans = "sqrt",
    breaks = scales::pretty_breaks(n = 5)
  ) +
  
  # All three shapefile boundaries in BLACK
  geom_sf(
    data = regions_projected[["GNP"]],
    fill = NA,
    colour = "black",
    linewidth = 0.65
  ) +
  
  geom_sf(
    data = regions_projected[["Mountain"]],
    fill = NA,
    colour = "black",
    linewidth = 0.65
  ) +
  
  geom_sf(
    data = regions_projected[["Buffer"]],
    fill = NA,
    colour = "black",
    linewidth = 0.65
  ) +
  
  coord_sf(
    crs = projected_crs,
    xlim = map_xlim,
    ylim = map_ylim,
    expand = FALSE,
    datum = NA
  ) +
  
  labs(
    title = "Combined Fire Distribution",
    subtitle = paste(
      format(nrow(fires_main), big.mark = ","),
      "detections | 2026 | Each cell is 1✕1 km"
    ),
    x = NULL,
    y = NULL
  ) +
  
  theme_minimal(base_size = 11) +
  
  theme(
    panel.background = element_rect(
      fill = "white",
      colour = NA
    ),
    
    plot.background = element_rect(
      fill = "white",
      colour = NA
    ),
    
    panel.grid = element_line(
      colour = "grey90",
      linewidth = 0.25
    ),
    
    plot.title = element_text(
      size = 15,
      face = "bold"
    ),
    
    plot.subtitle = element_text(
      colour = "grey40",
      size = 9
    ),
    
    axis.text = element_text(
      colour = "grey35",
      size = 8
    ),
    
    legend.position = "right",
    
    legend.title = element_text(
      size = 9
    ),
    
    legend.text = element_text(
      size = 8
    )
  )


# -------------------------------
# 15. REGIONAL MAP FUNCTION
# -------------------------------

make_region_plot <- function(
    region_name,
    region_grid,
    region_boundary,
    colour
) {
  
  if (nrow(region_grid) == 0) {
    stop(
      "No occupied cells found for region: ",
      region_name
    )
  }
  
  # Individual bounding box.
  # Each region is independently zoomed.
  
  region_bbox <- st_bbox(
    region_boundary
  )
  
  width <- region_bbox["xmax"] -
    region_bbox["xmin"]
  
  height <- region_bbox["ymax"] -
    region_bbox["ymin"]
  
  # Small padding, relative to the region dimensions
  pad_x <- max(width * 0.08, cell_size)
  pad_y <- max(height * 0.08, cell_size)
  
  region_xlim <- c(
    region_bbox["xmin"] - pad_x,
    region_bbox["xmax"] + pad_x
  )
  
  region_ylim <- c(
    region_bbox["ymin"] - pad_y,
    region_bbox["ymax"] + pad_y
  )
  
  # Individual scale: each region uses its own maximum.
  max_count <- max(
    region_grid$count,
    na.rm = TRUE
  )
  
  ggplot() +
    
    # Regional cell counts
    geom_sf(
      data = region_grid,
      aes(fill = count),
      colour = NA
    ) +
    
    # Individual colour scale
    scale_fill_gradient(
      low = scales::alpha(colour, 0.08),
      high = colour,
      
      limits = c(0, max_count),
      
      oob = scales::squish,
      
      name = "Detections\nper cell",
      
      breaks = scales::pretty_breaks(n = 4),
      
      guide = guide_colourbar(
        barheight = grid::unit(2.5, "cm"),
        barwidth = grid::unit(0.35, "cm")
      )
    ) +
    
    # Black shapefile boundary
    geom_sf(
      data = region_boundary,
      fill = NA,
      colour = "black",
      linewidth = 0.65
    ) +
    
    # Each region has its own zoom level.
    # CRS aspect ratio remains geographically correct.
    
    coord_sf(
      crs = projected_crs,
      xlim = region_xlim,
      ylim = region_ylim,
      expand = FALSE,
      datum = NA
    ) +
    
    # Automatically calculated metric scale bar
    ggspatial::annotation_scale(
      location = "bl",
      width_hint = 0.25,
      unit_category = "metric",
      text_cex = 0.65,
      line_width = 0.7,
      pad_x = grid::unit(0.2, "cm"),
      pad_y = grid::unit(0.2, "cm")
    ) +
    
    labs(
      title = region_name,
      subtitle = paste(
        format(
          sum(region_grid$count),
          big.mark = ","
        ),
        "detections"
      ),
      x = NULL,
      y = NULL
    ) +
    
    theme_minimal(base_size = 10) +
    
    theme(
      panel.background = element_rect(
        fill = "white",
        colour = NA
      ),
      
      plot.background = element_rect(
        fill = "white",
        colour = NA
      ),
      
      panel.grid = element_blank(),
      
      axis.text = element_blank(),
      axis.ticks = element_blank(),
      
      axis.title = element_blank(),
      
      plot.title = element_text(
        colour = colour,
        face = "bold",
        size = 12
      ),
      
      plot.subtitle = element_text(
        colour = "grey40",
        size = 8
      ),
      
      legend.position = "right",
      
      legend.title = element_text(
        size = 8
      ),
      
      legend.text = element_text(
        size = 7
      ),
      
      plot.margin = margin(
        3, 3, 3, 3
      )
    )
  
}


# -------------------------------
# 16. CREATE REGIONAL PLOTS
# -------------------------------

p_gnp <- make_region_plot(
  region_name = "GNP",
  region_grid = regional_grids[["GNP"]],
  region_boundary = regions_projected[["GNP"]],
  colour = region_colours["GNP"]
)

p_mountain <- make_region_plot(
  region_name = "Mountain",
  region_grid = regional_grids[["Mountain"]],
  region_boundary = regions_projected[["Mountain"]],
  colour = region_colours["Mountain"]
)

p_buffer <- make_region_plot(
  region_name = "Buffer",
  region_grid = regional_grids[["Buffer"]],
  region_boundary = regions_projected[["Buffer"]],
  colour = region_colours["Buffer"]
)



# -------------------------------
# 17. ASSEMBLE THREE-COLUMN FIGURE
# -------------------------------

# Column 1: Large main map
# Column 2: GNP and Mountain stacked
# Column 3: Buffer occupying full height

middle_column <- (
  p_gnp /
    p_mountain
)

p_final <- (
  p_main |
    middle_column |
    p_buffer
) +
  plot_layout(
    widths = c(1.35, 0.85, 0.85),
    guides = "keep"
  ) +
  plot_annotation(
    caption = paste(
      "Source: VIIRS active-fire detections, 2026.",
      "Cell counts represent detections assigned to 1 x 1 km grid cells.",
      "\nRegional grids are clipped to their respective boundaries.",
      "Regional colour scales are independent."
    ),
    theme = theme(
      plot.title = element_text(
        size = 19,
        face = "bold",
        colour = "grey10"
      ),
      plot.subtitle = element_text(
        size = 11,
        colour = "grey40"
      ),
      plot.caption = element_text(
        size = 8,
        colour = "grey45",
        hjust = 0
      ),
      plot.background = element_rect(
        fill = "white",
        colour = NA
      )
    )
  )


# -------------------------------
# 18. DISPLAY
# -------------------------------

print(p_final)


# -------------------------------
# 19. SAVE FINAL FIGURE
# -------------------------------

dir.create(
  "plots",
  showWarnings = FALSE,
  recursive = TRUE
)

outfile <- paste0(
  "plots/viirs_fire_cell_count_GNP_Mountain_Buffer_",
  plot_year,
  ".png"
)

ggsave(
  filename = outfile,
  plot = p_final,
  width = 15,
  height = 7,
  units = "in",
  dpi = 300,
  bg = "white",
  scale = 0.75
)

message("------------------------------------------")
message("FIRE CELL-COUNT MAP SAVED")
message(outfile)
message("------------------------------------------")
