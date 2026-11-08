# HDV-3 continuous phylogeography | complete genome wavefront
# Posterior mean displacement and 95% highest posterior density intervals
# Run from the HDV3-South-America repository root.

# Required packages: ggplot2, lubridate, data.table, HDInterval, scales
library(ggplot2)
library(lubridate)
library(data.table)
library(HDInterval)
library(scales)

# Configuration --------------------------------------------------------------
wavefront_file <- "data/phylogeography/HDV3_genome_wavefront_distances.txt"
output_prefix <- "HDV3_genome_wavefront_distance"
# Optional temporal limits (calendar years).
# Set root_year to the median tMRCA estimated from YOUR phylogeny to reproduce
# a root-age cutoff; NA plots all time slices in the supplied dataset.
# The root age cannot be inferred reliably from a wavefront-distance file.
# Set end_year to a specific sampling cutoff if needed; NA uses the data maximum.
root_year <- NA_real_
end_year <- NA_real_
hpd_probability <- 0.95

if (!file.exists(wavefront_file)) {
  stop("Wavefront input not found: ", wavefront_file,
       ". Run this script from the repository root.")
}

# Import posterior wavefront distances ---------------------------------------
# Column 1 contains decimal calendar years; remaining columns are posterior
# wavefront distances in kilometers.
wavefront_raw <- data.table::fread(wavefront_file)
if (ncol(wavefront_raw) < 3) {
  stop("Expected one time column and at least two posterior-distance columns.")
}

time_slices <- as.numeric(wavefront_raw[[1]])
distance_matrix <- as.matrix(wavefront_raw[, 2:ncol(wavefront_raw), with = FALSE])
storage.mode(distance_matrix) <- "numeric"

hpd_interval <- function(x, probability = 0.95) {
  x <- x[is.finite(x)]
  if (length(x) <= 2) {
    return(c(lower = NA_real_, upper = NA_real_))
  }
  interval <- HDInterval::hdi(x, credMass = probability)
  c(lower = as.numeric(interval[1]), upper = as.numeric(interval[2]))
}

# Summarize posterior distributions -----------------------------------------
mean_distance <- apply(distance_matrix, 1, function(x) {
  x <- x[is.finite(x)]
  if (length(x) == 0) NA_real_ else mean(x)
})
hpd_matrix <- t(apply(distance_matrix, 1, hpd_interval,
                      probability = hpd_probability))

wavefront_summary <- data.frame(
  time = time_slices,
  mean_dist = mean_distance,
  lower_hpd = hpd_matrix[, "lower"],
  upper_hpd = hpd_matrix[, "upper"]
)
wavefront_summary <- wavefront_summary[complete.cases(wavefront_summary), , drop = FALSE]
if (nrow(wavefront_summary) == 0) {
  stop("No valid wavefront time slices were found in the input file.")
}

# Apply temporal cutoffs only when explicitly provided by the user.
if (!is.na(root_year)) {
  wavefront_summary <- wavefront_summary[
    wavefront_summary$time >= root_year, , drop = FALSE
  ]
}
if (!is.na(end_year)) {
  wavefront_summary <- wavefront_summary[
    wavefront_summary$time <= end_year, , drop = FALSE
  ]
}
if (nrow(wavefront_summary) == 0) {
  stop("No wavefront data remain after applying the specified time limits.")
}

wavefront_summary$date <- as.Date(lubridate::date_decimal(wavefront_summary$time))
wavefront_summary <- wavefront_summary[order(wavefront_summary$date), , drop = FALSE]

# Plot configuration: default limits come from the input data. --------------
plot_start_year <- if (is.na(root_year)) {
  floor(min(wavefront_summary$time))
} else {
  root_year
}
plot_end_year <- if (is.na(end_year)) {
  max(wavefront_summary$time)
} else {
  end_year
}
if (plot_start_year >= plot_end_year) {
  stop("The selected time range must span more than one year.")
}

plot_start_date <- as.Date(lubridate::date_decimal(plot_start_year))
plot_end_date <- as.Date(sprintf("%d-12-31", floor(plot_end_year)))

# Preserve 20-year x-axis ticks and 50-year colour ticks where possible.
first_break <- ceiling(plot_start_year / 20) * 20
last_break <- floor(plot_end_year / 20) * 20
x_break_years <- if (first_break <= last_break) {
  seq(first_break, last_break, by = 20)
} else {
  unique(round(pretty(c(plot_start_year, plot_end_year), n = 4)))
}
x_break_years <- x_break_years[
  x_break_years >= plot_start_year & x_break_years <= plot_end_year
]
x_break_dates <- as.Date(sprintf("%d-01-01", x_break_years))

first_colour_break <- ceiling(plot_start_year / 50) * 50
last_colour_break <- floor(plot_end_year / 50) * 50
magma_breaks <- if (first_colour_break <= last_colour_break) {
  seq(first_colour_break, last_colour_break, by = 50)
} else {
  unique(round(pretty(c(plot_start_year, plot_end_year), n = 4)))
}
magma_breaks <- magma_breaks[
  magma_breaks >= plot_start_year & magma_breaks <= plot_end_year
]

# Wavefront plot -------------------------------------------------------------
# Vertical intervals preserve the temporal colour gradient used in the study.
p_wavefront <- ggplot(wavefront_summary, aes(x = date)) +
  geom_segment(
    aes(xend = date, y = lower_hpd, yend = upper_hpd, colour = time),
    linewidth = 1.5, alpha = 0.25, lineend = "butt"
  ) +
  geom_line(
    aes(y = mean_dist, colour = time),
    linewidth = 0.9, lineend = "round", linejoin = "round"
  ) +
  scale_colour_viridis_c(
    option = "magma", direction = 1,
    limits = c(plot_start_year, plot_end_year),
    breaks = magma_breaks, name = "Year"
  ) +
  scale_x_date(
    limits = c(plot_start_date, plot_end_date),
    breaks = x_break_dates, date_labels = "%Y",
    expand = expansion(mult = c(0.01, 0.01))
  ) +
  scale_y_continuous(
    labels = scales::label_number(big.mark = ",", accuracy = 1),
    expand = expansion(mult = c(0, 0.04))
  ) +
  labs(x = "Calendar year", y = "Wavefront distance from origin (km)") +
  theme_classic(base_size = 10, base_family = "Helvetica") +
  theme(
    axis.title = element_text(size = 10, face = "plain", colour = "black"),
    axis.title.x = element_text(margin = margin(t = 7)),
    axis.title.y = element_text(margin = margin(r = 7)),
    axis.text = element_text(size = 9, colour = "black"),
    axis.line = element_line(linewidth = 0.45, colour = "black"),
    axis.ticks = element_line(linewidth = 0.35, colour = "black"),
    axis.ticks.length = grid::unit(2, "mm"),
    legend.position = "none",
    plot.margin = margin(t = 8, r = 8, b = 8, l = 8, unit = "pt")
  )

print(p_wavefront)

# Export local results (excluded from Git by .gitignore) ----------------------
data.table::fwrite(
  wavefront_summary,
  file = paste0(output_prefix, "_summary.tsv"),
  sep = "\t"
)

for (extension in c("tiff", "png", "pdf")) {
  filename <- paste0(output_prefix, ".", extension)
  if (extension == "tiff") {
    ggsave(filename, plot = p_wavefront, width = 150, height = 80,
           units = "mm", dpi = 600, compression = "lzw", bg = "white")
  } else if (extension == "png") {
    ggsave(filename, plot = p_wavefront, width = 150, height = 80,
           units = "mm", dpi = 600, bg = "white")
  } else {
    ggsave(filename, plot = p_wavefront, width = 150, height = 80,
           units = "mm", device = grDevices::pdf, useDingbats = FALSE,
           bg = "white")
  }
}

if (requireNamespace("svglite", quietly = TRUE)) {
  ggsave(paste0(output_prefix, ".svg"), plot = p_wavefront,
         width = 150, height = 80, units = "mm",
         device = svglite::svglite, bg = "white")
} else {
  message("Optional package 'svglite' unavailable; SVG not generated.")
}

message(
  "Wavefront summary generated: complete genome",
  "; time range = ", round(min(wavefront_summary$time), 2),
  "–", round(max(wavefront_summary$time), 2),
  "; root-year cutoff = ",
  if (is.na(root_year)) "none" else as.character(root_year),
  "; maximum posterior mean distance = ",
  round(max(wavefront_summary$mean_dist, na.rm = TRUE), 1), " km."
)
