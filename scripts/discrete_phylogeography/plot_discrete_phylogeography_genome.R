# Discrete phylogeographic routes: HDV-3 near-complete genomes
# Plot sampling-adjusted migration routes with BFadj >= 3.
# Run from the repository root (see README.md).

suppressPackageStartupMessages({
  library(sf)
  library(ggplot2)
  library(viridis)
  library(rnaturalearth)
  library(dplyr)
  library(stringr)
  library(readxl)
  library(ggrepel)
  library(geobr)
})

# Input files and map settings ----------------------------------------------

Sys.setenv(SHAPE_RESTORE_SHX = "YES")

routes_file <- file.path("data", "phylogeography", "HDV3_genome_discrete_routes.xlsx")
road_file <- file.path("data", "infrastructure", "roads", "brazil_federal_roads.shp")
waterway_file <- file.path("data", "infrastructure", "waterways", "brazil_waterways.shp")
decimal_comma <- TRUE

# Keep the original map limits and BFadj support classes.
x_limits <- c(-78, -45)
y_limits <- c(-18, 12)

required_files <- c(routes_file, road_file, waterway_file)
missing_files <- required_files[!file.exists(required_files)]
if (length(missing_files) > 0) {
  stop("Missing input files: ", paste(missing_files, collapse = ", "))
}

# Base map and infrastructure -----------------------------------------------

latam_countries <- ne_countries(
  continent = c("South America", "North America"),
  returnclass = "sf",
  scale = "medium"
) %>%
  st_transform(4326)

brazil_states <- read_state(
  code_state = "all", year = 2020, showProgress = FALSE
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

# Geographic visualization anchors -----------------------------------------
# These coordinates are inherited from the original genome plotting script.
# They identify plotting locations, not the individual sampling coordinates.

location_coords <- tribble(
  ~name,       ~lat,   ~lon,
  "AM",       -3.11, -60.02,
  "AC",       -9.97, -67.81,
  "RO",      -10.88, -61.95,
  "PA",       -3.45, -52.50,
  "AP",        1.41, -51.77,
  "MT",      -12.64, -55.49,
  "Venezuela", 6.42, -66.58,
  "Colombia",  4.57, -74.29,
  "Peru",     -9.19, -75.01,
  "Bolivia", -16.29, -63.58
)

# Import and classify migration routes -------------------------------------

parse_numeric <- function(x, decimal_comma = FALSE) {
  x <- str_trim(as.character(x))
  if (decimal_comma) x <- str_replace_all(x, ",", ".")
  suppressWarnings(as.numeric(x))
}

read_migration_routes <- function(path, decimal_comma = FALSE) {
  routes <- read_excel(path, sheet = 1)
  required_columns <- c("Origin", "Destination", "BFadj")
  missing_columns <- setdiff(required_columns, names(routes))
  if (length(missing_columns) > 0) {
    stop("Missing Excel columns: ", paste(missing_columns, collapse = ", "))
  }

  routes %>%
    mutate(
      Origin = str_trim(as.character(Origin)),
      Destination = str_trim(as.character(Destination)),
      BF_val = parse_numeric(BFadj, decimal_comma),
      support_label = case_when(
        BF_val >= 100 ~ "BF >= 100",
        BF_val >= 30  ~ "30 <= BF < 100",
        BF_val >= 10  ~ "10 <= BF < 30",
        BF_val >= 3   ~ "3 <= BF < 10",
        TRUE ~ NA_character_
      )
    ) %>%
    filter(
      !is.na(Origin), !is.na(Destination),
      Origin != Destination, !is.na(support_label)
    ) %>%
    mutate(
      support_label = factor(
        support_label,
        levels = c("BF >= 100", "30 <= BF < 100",
                   "10 <= BF < 30", "3 <= BF < 10")
      )
    ) %>%
    arrange(desc(support_label))
}

routes <- read_migration_routes(routes_file, decimal_comma)
if (nrow(routes) == 0) {
  stop("No migration routes with BFadj >= 3 were found.")
}

locations_in_routes <- unique(c(routes$Origin, routes$Destination))
unknown_locations <- setdiff(locations_in_routes, location_coords$name)
if (length(unknown_locations) > 0) {
  stop(
    "Missing geographic coordinates for: ",
    paste(unknown_locations, collapse = ", "),
    ". Add these locations to location_coords before plotting."
  )
}

map_routes <- routes %>%
  inner_join(location_coords, by = c("Origin" = "name")) %>%
  inner_join(
    location_coords, by = c("Destination" = "name"),
    suffix = c("_o", "_d")
  )

map_locations <- location_coords %>%
  filter(name %in% locations_in_routes)

message("Mapped migration routes: ", nrow(map_routes))

# Discrete phylogeographic map ----------------------------------------------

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
  geom_curve(
    data = map_routes,
    aes(
      x = lon_o, y = lat_o, xend = lon_d, yend = lat_d,
      color = support_label, linewidth = support_label
    ),
    curvature = 0.10,
    arrow = grid::arrow(length = grid::unit(0.12, "cm"), type = "closed"),
    alpha = 0.80, lineend = "round"
  ) +
  geom_point(
    data = map_locations, aes(x = lon, y = lat),
    shape = 21, size = 2.5, fill = "white",
    color = "black", stroke = 0.40,
    alpha = 0.90, show.legend = FALSE
  ) +
  geom_text_repel(
    data = map_locations, aes(x = lon, y = lat, label = name),
    family = "Helvetica", fontface = "bold", size = 3.2,
    color = "black", segment.color = NA,
    seed = 123, show.legend = FALSE
  ) +
  scale_color_viridis_d(
    name = "Sampling-adjusted\nBayes factor",
    option = "mako", direction = 1, end = 0.90, drop = FALSE
  ) +
  scale_linewidth_manual(
    name = "Sampling-adjusted\nBayes factor",
    values = c(
      "BF >= 100" = 2.0,
      "30 <= BF < 100" = 1.5,
      "10 <= BF < 30" = 1.0,
      "3 <= BF < 10" = 0.60
    ),
    drop = FALSE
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
    axis.text = element_text(family = "Helvetica", color = "black", size = 10),
    axis.ticks = element_line(color = "black"),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 0.40),
    legend.position = "right",
    legend.title = element_text(family = "Helvetica", face = "bold", size = 12),
    legend.text = element_text(family = "Helvetica", size = 10),
    legend.key.height = grid::unit(1.5, "cm"),
    legend.key.width = grid::unit(0.7, "cm")
  ) +
  guides(
    color = guide_legend(
      title.position = "top", title.hjust = 0.5,
      override.aes = list(alpha = 1)
    ),
    linewidth = guide_legend(title.position = "top", title.hjust = 0.5)
  )

# Export figures to the working directory -----------------------------------
# Generated files are excluded by .gitignore; no outputs/ directory is needed.

print(p_map)
png_file <- "HDV3_genome_discrete_phylogeography.png"
pdf_file <- "HDV3_genome_discrete_phylogeography.pdf"

ggsave(
  filename = png_file, plot = p_map,
  width = 10, height = 9, units = "in", dpi = 600, bg = "white"
)
ggsave(
  filename = pdf_file, plot = p_map,
  width = 10, height = 9, units = "in",
  device = "pdf", family = "Helvetica"
)

if (!all(file.exists(c(png_file, pdf_file)))) {
  warning("One or more figure files were not created.")
} else {
  message("Saved: ", png_file, " and ", pdf_file)
}
