# Continuous phylogeographic reconstruction: HDV-3 HDAg region
# Reproduces the geographical visualization using SPREAD3 GeoJSON output.
# Run from the repository root. Input files are described in README.md.

library(sf)
library(ggplot2)
library(viridis)
library(rnaturalearth)
library(dplyr)
library(lubridate)
library(geobr)
library(scales)
library(gganimate)
library(gifski)

# Configuration -------------------------------------------------------------

Sys.setenv(SHAPE_RESTORE_SHX = "YES")
x_limits <- c(-78, -45)
y_limits <- c(-15, 12)
time_limits <- c(1800, 2026)

road_file <- file.path("data", "infrastructure", "brazil_federal_roads.shp")
waterway_file <- file.path("data", "infrastructure", "brazil_waterways.shp")
geojson_file <- file.path("data", "continuous", "HDAg_Continuous_mean_heights_treeannotator.tree.output.geojson")
output_dir <- file.path("outputs", "continuous")

required_files <- c(road_file, waterway_file, geojson_file)
missing_files <- required_files[!file.exists(required_files)]
if (length(missing_files) > 0) {
  stop("Missing input files: ", paste(missing_files, collapse = ", "))
}
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

# Base map and infrastructure -----------------------------------------------

latam_countries <- ne_countries(
  continent = c("South America", "North America"),
  returnclass = "sf",
  scale = "medium"
) %>%
  st_transform(4326)

brazil_states <- read_state(
  code_state = "all",
  year = 2020,
  showProgress = FALSE
) %>%
  st_transform(4326)

brazil_roads <- st_read(road_file, quiet = TRUE) %>%
  st_zm(drop = TRUE, what = "ZM") %>%
  filter(!st_is_empty(geometry)) %>%
  st_transform(4326)

brazil_waterways <- st_read(waterway_file, quiet = TRUE) %>%
  st_zm(drop = TRUE, what = "ZM") %>%
  filter(!st_is_empty(geometry)) %>%
  st_transform(4326)

# SPREAD3 output: spatial and temporal layers -------------------------------

spread_geo <- st_read(geojson_file, quiet = TRUE) %>%
  st_zm(drop = TRUE, what = "ZM") %>%
  st_transform(4326) %>%
  mutate(
    end_year = decimal_date(ymd_hms(end_time, quiet = TRUE)),
    start_year = decimal_date(ymd_hms(start_time, quiet = TRUE))
  )

hpd_polygons <- spread_geo %>%
  filter(!st_is_empty(geometry), !is.na(end_year))

branches <- spread_geo %>%
  st_drop_geometry() %>%
  filter(
    !is.na(start_lon), !is.na(start_lat),
    !is.na(end_lon), !is.na(end_lat),
    !is.na(end_year),
    !(start_lon == end_lon & start_lat == end_lat)
  )

nodes <- spread_geo %>%
  st_drop_geometry() %>%
  filter(!is.na(end_lon), !is.na(end_lat), !is.na(end_year))

message("Road features: ", nrow(brazil_roads))
message("Waterway features: ", nrow(brazil_waterways))
message("SPREAD3 features: ", nrow(spread_geo))
message("Valid branches: ", nrow(branches))
message("Nodes: ", nrow(nodes))
message("End-year range: ",
        min(spread_geo$end_year, na.rm = TRUE), "–",
        max(spread_geo$end_year, na.rm = TRUE))

# Continuous phylogeographic map --------------------------------------------

p_map <- ggplot() +
  geom_sf(
    data = latam_countries,
    fill = "#F2F2F2", color = "black", linewidth = 0.30
  ) +
  geom_sf(
    data = brazil_states,
    fill = "#E8E8E8", color = "black", linewidth = 0.30
  ) +
  geom_sf(
    data = brazil_waterways,
    color = "#4DA8DA", linewidth = 0.40, alpha = 0.70
  ) +
  geom_sf(
    data = brazil_roads,
    color = "gray50", linewidth = 0.30,
    linetype = "dashed", alpha = 0.60
  ) +
  geom_sf(
    data = hpd_polygons, aes(fill = end_year),
    alpha = 0.05, color = NA, show.legend = FALSE
  ) +
  geom_curve(
    data = branches,
    aes(
      x = start_lon, y = start_lat,
      xend = end_lon, yend = end_lat,
      color = end_year
    ),
    linewidth = 0.60, curvature = 0.10, alpha = 0.80
  ) +
  geom_point(
    data = nodes,
    aes(x = end_lon, y = end_lat, fill = end_year),
    shape = 21, color = "black", size = 2.5,
    stroke = 0.40, alpha = 0.70,
    position = position_jitter(width = 0.10, height = 0.10, seed = 123),
    show.legend = FALSE
  ) +
  scale_fill_viridis_c(
    option = "magma", direction = 1,
    limits = time_limits, oob = scales::squish, guide = "none"
  ) +
  scale_color_viridis_c(
    name = "Year", option = "magma", direction = 1,
    limits = time_limits, breaks = c(1800, 1850, 1900, 1950, 2000),
    oob = scales::squish,
    guide = guide_colorbar(title.position = "top", title.hjust = 0.5)
  ) +
  coord_sf(
    xlim = x_limits, ylim = y_limits,
    crs = st_crs(4326), default_crs = st_crs(4326),
    expand = FALSE
  ) +
  theme_bw(base_size = 12, base_family = "Helvetica") +
  theme(
    text = element_text(family = "Helvetica"),
    panel.background = element_rect(fill = "white", color = NA),
    panel.grid.major = element_line(color = "grey80", linewidth = 0.30),
    panel.grid.minor = element_blank(),
    axis.title = element_blank(),
    axis.text = element_text(family = "Helvetica", size = 10, color = "black"),
    axis.ticks = element_line(color = "black"),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 0.40),
    legend.position = "right",
    legend.title = element_text(family = "Helvetica", face = "bold", size = 12),
    legend.text = element_text(family = "Helvetica", size = 10),
    legend.key.height = grid::unit(1.5, "cm"),
    legend.key.width = grid::unit(0.5, "cm")
  )

# Export static figure -------------------------------------------------------

png_file <- file.path(output_dir, "HDV3_HDAg_continuous_phylogeography.png")
pdf_file <- file.path(output_dir, "HDV3_HDAg_continuous_phylogeography.pdf")

ggsave(
  filename = png_file, plot = p_map,
  width = 10, height = 9, units = "in", dpi = 600, bg = "white"
)
ggsave(
  filename = pdf_file, plot = p_map,
  width = 10, height = 9, units = "in", device = "pdf", family = "Helvetica"
)

if (!all(file.exists(c(png_file, pdf_file)))) {
  warning("One or more static figure files were not created.")
} else {
  message("Static figures saved to: ", output_dir)
}

# Animated reconstruction ---------------------------------------------------

p_animation <- p_map +
  transition_time(end_year) +
  shadow_mark(past = TRUE, future = FALSE, alpha = 0.50) +
  labs(title = "HDAg - Viral Dispersion - Year: {floor(frame_time)}") +
  theme(
    plot.title = element_text(
      family = "Helvetica", face = "bold", size = 14, hjust = 0.5
    )
  )

gif_file <- file.path(output_dir, "HDV3_HDAg_continuous_phylogeography.gif")
animate(
  p_animation,
  nframes = 150, fps = 15,
  width = 1000, height = 900, res = 120,
  renderer = gifski_renderer(gif_file)
)

if (!file.exists(gif_file)) {
  warning("Animated GIF was not created.")
} else {
  message("Animated GIF saved to: ", gif_file)
}
