# HDV-3 historical evidence: earliest documented evidence by Brazilian state
# Public plot-only version; run from the HDV3-South-America repository root.
#
# Input: data/historical_evidence/HDV3_first_evidence_by_state_summary.csv
#
# This table contains only the earliest eligible year per state/evidence level.
# Study screening, source reconciliation, and eligibility determination were
# performed separately with the private historical review inventory.
# This script reproduces the FIGURE from the public summary, but does not
# reconstruct literature review decisions from unpublished study-level data.
#
# IMPORTANT: The source calculation used Year_start > Year_end >
# Publication_year as a fallback. Verify that convention against the
# manuscript methods before making the summary public.

suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(ggplot2)
})

analysis_scope <- "all_phylogeographic_states"
state_sets <- list(
  complete_genome = c("Acre", "Amazonas", "Mato Grosso", "Rondônia"),
  all_phylogeographic_states = c(
    "Acre", "Amapá", "Amazonas", "Mato Grosso", "Pará", "Rondônia"
  )
)
if (!analysis_scope %in% names(state_sets)) {
  stop("analysis_scope must be 'complete_genome' or 'all_phylogeographic_states'.")
}
target_states <- state_sets[[analysis_scope]]

input_file <- file.path(
  "data", "historical_evidence", "HDV3_first_evidence_by_state_summary.csv"
)
if (!file.exists(input_file)) stop("Missing input file: ", input_file)

first_evidence_state_level <- readr::read_csv(input_file, show_col_types = FALSE)
required_columns <- c("State", "Evidence_level", "Evidence_year")
missing_columns <- setdiff(required_columns, names(first_evidence_state_level))
if (length(missing_columns)) {
  stop("Missing columns: ", paste(missing_columns, collapse = ", "))
}
if (anyDuplicated(first_evidence_state_level[c("State", "Evidence_level")])) {
  stop("Expected one row per state/evidence level in the public summary.")
}

first_evidence_state_level <- first_evidence_state_level %>%
  filter(State %in% target_states, Evidence_level %in% paste0("E", 1:5)) %>%
  mutate(Evidence_year = as.numeric(Evidence_year)) %>%
  filter(!is.na(Evidence_year))

if (!nrow(first_evidence_state_level)) {
  stop("No eligible evidence rows for the selected scope.")
}
states_without_evidence <- tibble(State = target_states) %>%
  anti_join(first_evidence_state_level %>% distinct(State), by = "State")
cat("\\nEarliest evidence summary (public plot input):\\n")
print(first_evidence_state_level, n = Inf)
cat("\\nStates without eligible evidence:\\n")
print(states_without_evidence, n = Inf)

# Figure ordering and aesthetics ------------------------------------------

state_order <- tibble(State = target_states) %>%
  left_join(
    first_evidence_state_level %>%
      group_by(State) %>%
      summarise(First_year = min(Evidence_year, na.rm = TRUE), .groups = "drop"),
    by = "State"
  ) %>%
  arrange(is.na(First_year), First_year, State) %>%
  pull(State)
state_levels <- rev(state_order)

first_evidence_state_level <- first_evidence_state_level %>%
  mutate(
    State = factor(State, levels = state_levels),
    Evidence_level = factor(Evidence_level, levels = c("E1", "E2", "E3", "E4", "E5")),
    State_y = as.numeric(State),
    # Shift TEXT labels only; markers stay on their state's horizontal line.
    Label_y = State_y + case_when(
      Evidence_level == "E1" ~ 0.22,
      Evidence_level == "E2" ~ 0.38,
      Evidence_level == "E3" ~ 0.54,
      Evidence_level == "E4" ~ 0.22,
      Evidence_level == "E5" ~ 0.38,
      TRUE ~ 0.38
    )
  )

evidence_colors <- c(
  E1 = "#bcdabc", E2 = "#7fcdbb", E3 = "#2c9c9c",
  E4 = "#634EA6", E5 = "#ae4647"
)
year_min <- floor(min(first_evidence_state_level$Evidence_year, na.rm = TRUE) / 10) * 10
year_max <- ceiling(max(first_evidence_state_level$Evidence_year, na.rm = TRUE) / 10) * 10

figure <- ggplot(
  first_evidence_state_level,
  aes(x = Evidence_year, y = State_y)
) +
  geom_hline(
    yintercept = seq_along(state_levels), color = "grey90", linewidth = 0.35
  ) +
  geom_point(
    aes(fill = Evidence_level), shape = 21, size = 4,
    color = "black", stroke = 0.4, alpha = 0.85
  ) +
  geom_text(
    aes(y = Label_y, label = Evidence_year), size = 2.5, color = "black"
  ) +
  scale_fill_manual(values = evidence_colors, name = "Evidence level", drop = FALSE) +
  scale_x_continuous(
    breaks = seq(year_min, year_max, by = 10),
    expand = expansion(mult = c(0.02, 0.04))
  ) +
  scale_y_continuous(
    breaks = seq_along(state_levels), labels = state_levels,
    limits = c(0.5, length(state_levels) + 0.75), expand = expansion(add = 0)
  ) +
  coord_cartesian(xlim = c(year_min - 2, year_max + 4), clip = "off") +
  labs(x = "Year of first documented evidence", y = NULL) +
  theme_classic(base_size = 12) +
  theme(
    axis.text = element_text(color = "black"),
    axis.text.x = element_text(size = 10),
    axis.text.y = element_text(size = 10),
    axis.title.x = element_text(size = 11),
    axis.ticks.y = element_blank(),
    axis.line.y = element_blank(),
    legend.position = "top",
    legend.title = element_text(size = 10),
    legend.text = element_text(size = 9),
    plot.margin = margin(8, 12, 8, 8, unit = "mm")
  ) +
  guides(fill = guide_legend(
    nrow = 1, byrow = TRUE,
    override.aes = list(shape = 21, size = 4, alpha = 1, color = "black")
  ))

print(figure)

# Exports (generated locally, excluded from Git) ---------------------------

output_prefix <- paste0("HDV3_first_evidence_by_state_", analysis_scope)
ggsave(paste0(output_prefix, ".pdf"), figure,
       width = 170, height = 105, units = "mm")
if (requireNamespace("svglite", quietly = TRUE)) {
  ggsave(paste0(output_prefix, ".svg"), figure,
         width = 170, height = 105, units = "mm")
} else {
  warning("Install 'svglite' to export the optional SVG figure.")
}
ggsave(paste0(output_prefix, ".png"), figure,
       width = 170, height = 105, units = "mm", dpi = 600, bg = "white")

readr::write_csv(
  first_evidence_state_level %>%
    transmute(
      State = as.character(State),
      Evidence_level = as.character(Evidence_level),
      Evidence_year
    ),
  paste0(output_prefix, "_plot_data.csv")
)
readr::write_csv(
  states_without_evidence,
  paste0(output_prefix, "_states_without_eligible_evidence.csv")
)
