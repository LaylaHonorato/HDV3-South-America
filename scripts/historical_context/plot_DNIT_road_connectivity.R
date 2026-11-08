# HDV-3 historical context: paved/non-dirt share of existing roads
# Run from the HDV3-South-America repository root.
# Input: data/infrastructure/roads/HDV3_DNIT_road_network_timeseries.csv
#
# Original metric retained: paved_non_dirt_km / existing_all_roads_km * 100.
# This is a road-surface PROPORTION (%), not a road-density measure (km/area).
# The historical plot covers 1920-2024, with DNIT observations from 1983.
# Later years in the source CSV are preserved but excluded from this figure.

suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(ggplot2)
})

# Input data ---------------------------------------------------------------

input_file <- file.path(
  "data", "infrastructure", "roads", "HDV3_DNIT_road_network_timeseries.csv"
)
if (!file.exists(input_file)) stop("Missing input file: ", input_file)
roads <- readr::read_csv(input_file, show_col_types = FALSE)
required_columns <- c("year", "state", "paved_non_dirt_km", "existing_all_roads_km")
missing_columns <- setdiff(required_columns, names(roads))
if (length(missing_columns)) {
  stop("Missing DNIT CSV columns: ", paste(missing_columns, collapse = ", "))
}

plot_end_year <- 2024L
roads <- roads %>%
  mutate(
    connectivity = (paved_non_dirt_km / existing_all_roads_km) * 100,
    State = case_when(
      state == "AM" ~ "Amazonas",
      state == "AC" ~ "Acre",
      state == "RO" ~ "Rondônia",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(State), year <= plot_end_year) %>%
  rename(Year = year)

output_prefix <- "HDV3_DNIT_road_connectivity"
write.table(
  roads, paste0(output_prefix, "_data.tsv"),
  sep = "\t", row.names = FALSE, quote = FALSE
)

# Original visualization ----------------------------------------------------

state_colors <- c(
  "Amazonas" = "#33C7A7", "Acre" = "#C21451", "Rondônia" = "#149CC1"
)

figure <- ggplot() +
  annotate(
    "text", x = as.Date("1950-01-01"), y = 12,
    label = "No DNIT\nrecords available", size = 3.5,
    colour = "grey40", fontface = "italic"
  ) +
  annotate(
    "segment", x = as.Date("1983-01-01"), xend = as.Date("1983-01-01"),
    y = 0, yend = 100, colour = "grey60", linetype = "dashed", linewidth = 0.5
  ) +
  annotate(
    "text", x = as.Date("1983-01-01"), y = 95,
    label = "DNIT records begin", angle = 90, vjust = -0.5,
    size = 3, colour = "grey40", fontface = "italic"
  ) +
  geom_line(
    data = roads,
    aes(x = as.Date(paste0(Year, "-01-01")), y = connectivity,
        colour = State, group = State),
    linewidth = 1.0
  ) +
  geom_point(
    data = roads,
    aes(x = as.Date(paste0(Year, "-01-01")), y = connectivity, colour = State),
    size = 2
  ) +
  scale_colour_manual(values = state_colors, name = NULL) +
  scale_x_date(
    limits = as.Date(c("1920-01-01", "2024-01-01")),
    breaks = seq(as.Date("1920-01-01"), as.Date("2020-01-01"), by = "10 years"),
    date_labels = "%Y", expand = c(0, 0)
  ) +
  scale_y_continuous(
    limits = c(0, 100), breaks = seq(0, 100, by = 20), expand = c(0, 0)
  ) +
  labs(x = "Calendar Year", y = "Functional road proportion (%)") +
  theme_classic(base_size = 16) +
  theme(
    panel.border = element_blank(),
    axis.line = element_line(colour = "black", linewidth = 0.8),
    axis.ticks = element_line(colour = "black", linewidth = 0.6),
    axis.ticks.length = grid::unit(3, "mm"),
    axis.text = element_text(colour = "black"),
    axis.title = element_text(face = "plain"),
    axis.title.x = element_text(margin = margin(t = 12)),
    axis.title.y = element_text(margin = margin(r = 12)),
    legend.position = c(0.15, 0.85),
    legend.background = element_blank(),
    panel.background = element_blank(),
    plot.background = element_blank()
  )

print(figure)
ggsave(paste0(output_prefix, ".pdf"), figure, width = 9, height = 5)
ggsave(
  paste0(output_prefix, ".png"), figure,
  width = 9, height = 5, dpi = 600, bg = "white"
)
