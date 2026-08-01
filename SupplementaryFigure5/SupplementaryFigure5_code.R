
# =========================================================
# SupplementaryFigure5_code.R
#
# The Laboratory Evolution of Cancer
#
# Supplementary Figure 5:
# Marker-domain dictionary and host-system domain architecture
#
# This script reproduces Supplementary Figure 5 using the
# de-identified figure-level dataset
# `SupplementaryFigure5_data.rds`.
#
# No raw clinical or laboratory files are required.
#
# Expected input:
#   SupplementaryFigure5_data.rds
#
# Expected output:
#   SupplementaryFigure5_reproduced.png
# =========================================================

# ---------------------------------------------------------
# 0. Packages
# ---------------------------------------------------------

packages <- c(
  "dplyr",
  "tidyr",
  "ggplot2",
  "forcats",
  "scales",
  "cowplot",
  "tibble",
  "stringr",
  "grid"
)

invisible(
  lapply(packages, function(pkg) {
    if (!requireNamespace(pkg, quietly = TRUE)) {
      install.packages(pkg)
    }
    library(pkg, character.only = TRUE)
  })
)

# ---------------------------------------------------------
# 1. Load data
# ---------------------------------------------------------

data_file <- "SupplementaryFigure5_data.rds"

if (!file.exists(data_file)) {
  stop("SupplementaryFigure5_data.rds was not found in the working directory.")
}

sfig5 <- readRDS(data_file)

required_elements <- c(
  "marker_dictionary",
  "domain_summary",
  "tile_data",
  "plot_constants"
)

missing_elements <- setdiff(required_elements, names(sfig5))

if (length(missing_elements) > 0) {
  stop(
    "SupplementaryFigure5_data.rds is missing required elements: ",
    paste(missing_elements, collapse = ", ")
  )
}

marker_dictionary_s5 <- sfig5$marker_dictionary
domain_summary_s5 <- sfig5$domain_summary
tile_data_s5 <- sfig5$tile_data

plot_constants <- sfig5$plot_constants

domain_order_s5 <- plot_constants$domain_order
domain_order_reversed_s5 <- plot_constants$domain_order_reversed
marker_order_s5 <- plot_constants$marker_order
domain_palette_s5 <- plot_constants$domain_palette
size_breaks_s5 <- plot_constants$size_breaks
size_limits_s5 <- plot_constants$size_limits
size_range_s5 <- plot_constants$size_range

out_file <- "SupplementaryFigure5_reproduced.png"

# ---------------------------------------------------------
# 2. Helper
# ---------------------------------------------------------

check_cols <- function(df, required_cols, df_name) {
  missing_cols <- setdiff(required_cols, names(df))
  if (length(missing_cols) > 0) {
    stop(
      df_name,
      " is missing required columns: ",
      paste(missing_cols, collapse = ", ")
    )
  }
}

# ---------------------------------------------------------
# 3. Column checks
# ---------------------------------------------------------

check_cols(
  marker_dictionary_s5,
  c(
    "Marker_clean",
    "Domain",
    "n_records",
    "n_patients_record_level",
    "n_patient_marker_pairs",
    "n_patients_with_marker",
    "marker_coverage_percent"
  ),
  "marker_dictionary"
)

check_cols(
  domain_summary_s5,
  c(
    "Domain",
    "n_markers_dictionary",
    "n_records",
    "n_patients_record_level",
    "n_patient_marker_pairs",
    "n_patients_with_domain",
    "n_markers_observed",
    "total_patients",
    "patient_coverage_percent",
    "record_fraction_percent"
  ),
  "domain_summary"
)

check_cols(
  tile_data_s5,
  c(
    "Marker_clean",
    "Domain",
    "n_patients_with_marker",
    "marker_coverage_percent",
    "observed_marker"
  ),
  "tile_data"
)

# ---------------------------------------------------------
# 4. Harmonize factors and numeric columns
# ---------------------------------------------------------

marker_dictionary_s5 <- marker_dictionary_s5 %>%
  mutate(
    Marker_clean = factor(Marker_clean, levels = marker_order_s5),
    Domain = factor(Domain, levels = domain_order_s5),
    n_records = as.integer(n_records),
    n_patients_record_level = as.integer(n_patients_record_level),
    n_patient_marker_pairs = as.integer(n_patient_marker_pairs),
    n_patients_with_marker = as.integer(n_patients_with_marker),
    marker_coverage_percent = as.numeric(marker_coverage_percent)
  )

domain_summary_s5 <- domain_summary_s5 %>%
  mutate(
    Domain = factor(Domain, levels = domain_order_s5),
    n_markers_dictionary = as.integer(n_markers_dictionary),
    n_records = as.integer(n_records),
    n_patients_record_level = as.integer(n_patients_record_level),
    n_patient_marker_pairs = as.integer(n_patient_marker_pairs),
    n_patients_with_domain = as.integer(n_patients_with_domain),
    n_markers_observed = as.integer(n_markers_observed),
    total_patients = as.integer(total_patients),
    patient_coverage_percent = as.numeric(patient_coverage_percent),
    record_fraction_percent = as.numeric(record_fraction_percent)
  )

tile_data_s5 <- tile_data_s5 %>%
  mutate(
    Marker_clean = factor(Marker_clean, levels = marker_order_s5),
    Domain = factor(Domain, levels = domain_order_reversed_s5),
    n_records = as.integer(n_records),
    n_patients_record_level = as.integer(n_patients_record_level),
    n_patient_marker_pairs = as.integer(n_patient_marker_pairs),
    n_patients_with_marker = as.integer(n_patients_with_marker),
    marker_coverage_percent = as.numeric(marker_coverage_percent),
    observed_marker = as.logical(observed_marker)
  )

domain_summary_plot_s5 <- domain_summary_s5 %>%
  mutate(
    Domain_plot = factor(
      as.character(Domain),
      levels = rev(domain_order_s5)
    )
  )

# ---------------------------------------------------------
# 5. Theme
# ---------------------------------------------------------

s5_base_theme <- theme(
  plot.title = element_text(
    size = 13,
    face = "bold",
    hjust = 0,
    color = "grey10"
  ),
  axis.title = element_text(
    size = 11,
    face = "bold",
    color = "grey15"
  ),
  axis.text = element_text(
    size = 11,
    face = "bold",
    color = "grey25"
  ),
  legend.title = element_text(
    size = 11,
    face = "bold"
  ),
  legend.text = element_text(
    size = 11,
    face = "bold"
  ),
  strip.text = element_text(
    size = 11,
    face = "bold"
  ),
  plot.background = element_rect(
    fill = "white",
    color = NA
  ),
  panel.background = element_rect(
    fill = "white",
    color = NA
  ),
  panel.grid.major = element_line(
    color = "grey90",
    linewidth = 0.25
  ),
  panel.grid.minor = element_blank()
)

# =========================================================
# 6A. Panel A: Domain × marker tile map
# =========================================================

p_s5A <- ggplot(
  tile_data_s5,
  aes(
    x = Marker_clean,
    y = Domain,
    fill = Domain
  )
) +
  geom_tile(
    color = "white",
    linewidth = 0.35,
    height = 0.80,
    width = 0.92
  ) +
  geom_point(
    aes(
      size = marker_coverage_percent
    ),
    shape = 21,
    fill = "white",
    color = "grey25",
    stroke = 0.25,
    alpha = 0.75
  ) +
  scale_fill_manual(
    values = domain_palette_s5,
    guide = "none"
  ) +
  scale_size_continuous(
    range = size_range_s5,
    breaks = size_breaks_s5,
    limits = size_limits_s5,
    name = "Patient\ncoverage (%)"
  ) +
  labs(
    title = "A  Marker-domain dictionary",
    x = NULL,
    y = NULL
  ) +
  theme_classic(base_size = 12) +
  s5_base_theme +
  theme(
    axis.text.x = element_text(
      angle = 60,
      hjust = 1,
      vjust = 1,
      size = 12,
      face = "bold"
    ),
    axis.text.y = element_text(
      size = 12,
      face = "bold"
    ),
    legend.position = "right",
    plot.margin = margin(5, 5, 5, 5, unit = "pt")
  )

# =========================================================
# 6B. Panel B: Number of markers per domain
# =========================================================

p_s5B <- ggplot(
  domain_summary_plot_s5,
  aes(
    x = n_markers_dictionary,
    y = Domain_plot,
    fill = Domain
  )
) +
  geom_col(
    width = 0.72,
    alpha = 0.90
  ) +
  geom_text(
    aes(
      label = n_markers_dictionary
    ),
    hjust = -0.15,
    size = 3.5,
    fontface = "bold",
    color = "grey20"
  ) +
  scale_fill_manual(
    values = domain_palette_s5,
    guide = "none"
  ) +
  scale_x_continuous(
    expand = expansion(mult = c(0, 0.25))
  ) +
  labs(
    title = "B  Markers per domain",
    x = "Number of markers",
    y = NULL
  ) +
  theme_classic(base_size = 12) +
  s5_base_theme +
  theme(
    axis.text.y = element_text(
      size = 12,
      face = "bold"
    ),
    plot.margin = margin(5, 5, 5, 5, unit = "pt")
  )

# =========================================================
# 6C. Panel C: Number of laboratory records per domain
# =========================================================

p_s5C <- ggplot(
  domain_summary_plot_s5,
  aes(
    x = n_records,
    y = Domain_plot,
    fill = Domain
  )
) +
  geom_col(
    width = 0.72,
    alpha = 0.90
  ) +
  geom_text(
    aes(
      label = scales::comma(n_records)
    ),
    hjust = -0.05,
    size = 3.5,
    fontface = "bold",
    color = "grey20"
  ) +
  scale_fill_manual(
    values = domain_palette_s5,
    guide = "none"
  ) +
  scale_x_continuous(
    labels = scales::comma,
    expand = expansion(mult = c(0, 0.35))
  ) +
  labs(
    title = "C  Laboratory records per domain",
    x = "Number of records",
    y = NULL
  ) +
  theme_classic(base_size = 12) +
  s5_base_theme +
  theme(
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    plot.margin = margin(5, 5, 5, 5, unit = "pt")
  )

# =========================================================
# 6D. Panel D: Patient coverage per domain
# =========================================================

p_s5D <- ggplot(
  domain_summary_plot_s5,
  aes(
    x = patient_coverage_percent,
    y = Domain_plot,
    fill = Domain
  )
) +
  geom_col(
    width = 0.72,
    alpha = 0.90
  ) +
  geom_text(
    aes(
      label = paste0(
        sprintf("%.1f", patient_coverage_percent),
        "%"
      )
    ),
    hjust = -0.05,
    size = 3.5,
    fontface = "bold",
    color = "grey20"
  ) +
  scale_fill_manual(
    values = domain_palette_s5,
    guide = "none"
  ) +
  scale_x_continuous(
    limits = c(0, 105),
    breaks = c(0, 25, 50, 75, 100),
    labels = function(x) paste0(x, "%"),
    expand = expansion(mult = c(0, 0.05))
  ) +
  labs(
    title = "D  Patient coverage per domain",
    x = "Patients with ≥1 marker in domain",
    y = NULL
  ) +
  theme_classic(base_size = 12) +
  s5_base_theme +
  theme(
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    plot.margin = margin(5, 5, 5, 5, unit = "pt")
  )

# =========================================================
# 7. Combine panels
# =========================================================

s5_bottom <- cowplot::plot_grid(
  p_s5B,
  p_s5C,
  p_s5D,
  nrow = 1,
  rel_widths = c(1.05, 1.15, 1.15),
  align = "none"
)

sfig5_final <- cowplot::plot_grid(
  p_s5A,
  s5_bottom,
  ncol = 1,
  rel_heights = c(1.28, 1.00),
  align = "none"
)

print(sfig5_final)

# =========================================================
# 8. Save
# =========================================================

ggsave(
  filename = out_file,
  plot = sfig5_final,
  width = 12,
  height = 10.5,
  dpi = 300,
  bg = "white",
  limitsize = FALSE
)

cat("\n=========================================================\n")
cat("Supplementary Figure 5 reproduced successfully.\n")
cat("Output file:\n")
cat("  ", out_file, "\n", sep = "")
cat("=========================================================\n")












