# HDV-3 historical evidence: individual geographic maps (E1-E6)
# Run from the HDV3-South-America repository root.
# Input: data/historical_evidence/HDV3_historical_evidence_geographic.csv
#
# The six individual maps were subsequently assembled into final figure panels
# manually in Affinity Designer. This script reproduces the individual maps,
# not the manual panel composition or layout performed in Affinity.
# The original Affinity source and preview can be stored in figures_source/.

suppressPackageStartupMessages({
  library(dplyr)
  library(ggplot2)
  library(sf)
  library(readr)
  library(geodata)
  library(rnaturalearth)
})

# Input and validation ----------------------------------------------------

input_file <- file.path(
  "data", "historical_evidence", "HDV3_historical_evidence_geographic.csv"
)
if (!file.exists(input_file)) stop("Missing input file: ", input_file)

hdv_geo <- readr::read_csv(input_file, show_col_types = FALSE)
required_columns <- c("Evidence_level", "Latitude", "Longitude")
missing_columns <- setdiff(required_columns, names(hdv_geo))
if (length(missing_columns)) {
  stop("Missing columns in geographic dataset: ", paste(missing_columns, collapse = ", "))
}

# Map boundaries ----------------------------------------------------------
# Natural Earth provides the country layer; geodata/GADM provides state and
# department boundaries. The geodata call may download data on first use.

south_america <- rnaturalearth::ne_countries(
  scale = 50, continent = "South America", returnclass = "sf"
)
country_codes <- c("BRA", "COL", "PER", "VEN", "ARG", "BOL", "ECU", "CHL")
admin1 <- do.call(rbind, lapply(country_codes, function(code) {
  sf::st_as_sf(geodata::gadm(country = code, level = 1, path = tempdir()))
}))

# Map design --------------------------------------------------------------
# All visual parameters follow the original Map_E1_to_E6.R script.

evidence_colors <- c(
  E1 = "#bcdabc", E2 = "#7fcdbb", E3 = "#2c9c9c",
  E4 = "#634EA6", E5 = "#ae4647", E6 = "#D5BF00"
)

plot_evidence_map <- function(level) {
  # Keep every source record, including independent observations that share
  # identical coordinates. Co-located markers may visually overlap, but no
  # records are collapsed, removed, or assigned artificial coordinates.
  locations <- hdv_geo %>%
    filter(
      Evidence_level == level,
      !is.na(Latitude),
      !is.na(Longitude)
    )

  cat(level, ": ", nrow(locations), " mapped records\n", sep = "")

  figure <- ggplot() +
    geom_sf(
      data = south_america,
      fill = "#F2F2F2", color = "black", linewidth = 0.4
    ) +
    geom_sf(
      data = admin1,
      fill = NA, color = "black", linewidth = 0.3
    ) +
    geom_point(
      data = locations,
      aes(x = Longitude, y = Latitude),
      shape = 21, size = 4.0, fill = evidence_colors[[level]],
      color = "black", stroke = 0.40, alpha = 0.75
    ) +
    coord_sf(xlim = c(-82, -34), ylim = c(-40, 13), expand = FALSE) +
    labs(title = level, x = NULL, y = NULL) +
    theme_bw(base_size = 12) +
    theme(
      panel.background = element_rect(fill = "white", color = NA),
      panel.grid.major = element_line(color = "grey80", linewidth = 0.3),
      panel.grid.minor = element_blank(),
      axis.text = element_text(color = "black"),
      axis.ticks = element_line(color = "black"),
      plot.title = element_text(face = "bold", hjust = 0.5, size = 12),
      panel.border = element_rect(color = "black", fill = NA, linewidth = 0.4)
    )

  print(figure)
  output_prefix <- paste0("HDV3_historical_evidence_", level, "_map")
  ggsave(paste0(output_prefix, ".pdf"), figure, width = 8.5, height = 7)
  ggsave(
    paste0(output_prefix, ".png"), figure,
    width = 8.5, height = 7, dpi = 600, bg = "white"
  )
  invisible(figure)
}

# Generate maps as independent files for optional Affinity composition.
for (level in c("E1", "E2", "E3", "E4", "E5", "E6")) {
  plot_evidence_map(level)
}
