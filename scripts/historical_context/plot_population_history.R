# HDV-3 historical context: population change and highway expansion
# Run from the HDV3-South-America repository root.
# Input: data/historical_context/HDV3_state_population_timeseries.csv
#
# The population table was extracted WITHOUT numerical changes from the
# original Human_Population_Highway_Expansion.R script. Source provenance and
# the status of 2023/2024 population figures require verification before release.
# Plot timing, coordinates, colors and typography are retained from the source.

suppressPackageStartupMessages({
  library(readr)
  library(ggplot2)
  library(tidyr)
  library(dplyr)
})

# Plot settings ------------------------------------------------------------

highway_start <- as.Date("1968-01-01")
highway_end <- as.Date("1984-01-01")
plot_start <- as.Date("1920-01-01")
plot_end <- as.Date("2024-01-01")

# Population data ----------------------------------------------------------

input_file <- file.path(
  "data", "historical_context", "HDV3_state_population_timeseries.csv"
)
if (!file.exists(input_file)) stop("Missing input file: ", input_file)
population <- readr::read_csv(input_file, show_col_types = FALSE)
required_columns <- c("Year", "Amazonas", "Acre", "Rondonia")
missing_columns <- setdiff(required_columns, names(population))
if (length(missing_columns)) {
  stop("Missing population CSV columns: ", paste(missing_columns, collapse = ", "))
}

population_long <- population %>%
  tidyr::pivot_longer(
    cols = c(Amazonas, Acre, Rondonia),
    names_to = "State", values_to = "Population"
  ) %>%
  tidyr::drop_na() %>%
  mutate(
    Date = as.Date(paste0(Year, "-01-01")),
    Log10_Pop = log10(Population),
    State = factor(
      State,
      levels = c("Amazonas", "Acre", "Rondonia"),
      labels = c("Amazonas", "Acre", "Rondônia")
    )
  ) %>%
  filter(Date >= plot_start)

output_prefix <- "HDV3_population_highway_expansion"
write.table(
  population_long, paste0(output_prefix, "_data.tsv"),
  sep = "\t", row.names = FALSE, quote = FALSE
)

# Original visualization ----------------------------------------------------

state_colors <- c(
  "Amazonas" = "#33C7A7", "Acre" = "#C21451", "Rondônia" = "#149CC1"
)

figure <- ggplot() +
  annotate(
    "rect", xmin = highway_start, xmax = highway_end,
    ymin = -Inf, ymax = Inf, fill = "grey70", alpha = 0.25
  ) +
  geom_line(
    data = population_long,
    aes(x = Date, y = Log10_Pop, colour = State, group = State),
    linewidth = 1.0
  ) +
  geom_point(
    data = population_long,
    aes(x = Date, y = Log10_Pop, colour = State),
    size = 2
  ) +
  annotate(
    "text", x = as.Date("1976-01-01"), y = 7.0,
    label = "Major highway expansion", size = 3.5,
    colour = "grey35", fontface = "italic"
  ) +
  annotate(
    "text", x = as.Date("1976-01-01"), y = 6.85,
    label = "BR-364 / BR-319", size = 3, colour = "grey35"
  ) +
  scale_colour_manual(values = state_colors, name = NULL) +
  scale_x_date(
    limits = c(plot_start, plot_end),
    breaks = seq(as.Date("1920-01-01"), as.Date("2020-01-01"), by = "10 years"),
    date_labels = "%Y", expand = c(0, 0)
  ) +
  scale_y_continuous(
    limits = c(4.5, 7.1), breaks = seq(4.5, 7.0, by = 0.5), expand = c(0, 0)
  ) +
  labs(x = "Calendar Year", y = expression(log[10] ~ "human population size")) +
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
