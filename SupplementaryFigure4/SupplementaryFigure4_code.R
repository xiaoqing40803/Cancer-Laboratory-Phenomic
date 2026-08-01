
# =========================================================
# SupplementaryFigure4_code.R
#
# The Laboratory Evolution of Cancer
#
# Supplementary Figure 4:
# Marker missingness and coverage landscape
#
# This script reproduces Supplementary Figure 4 using the
# de-identified figure-level dataset
# `SupplementaryFigure4_data.rds`.
#
# No raw clinical or laboratory files are required.
#
# Expected input:
#   SupplementaryFigure4_data.rds
#
# Expected output:
#   SupplementaryFigure4_reproduced.png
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

data_file <- "SupplementaryFigure4_data.rds"

if (!file.exists(data_file)) {
  stop("SupplementaryFigure4_data.rds was not found in the working directory.")
}

sfig4 <- readRDS(data_file)

required_elements <- c(
  "marker_coverage_by_cancer",
  "domain_coverage_by_cancer",
  "marker_domain_strip",
  "marker_availability_histogram",
  "domain_availability_histogram",
  "plot_constants"
)

missing_elements <- setdiff(required_elements, names(sfig4))

if (length(missing_elements) > 0) {
  stop(
    "SupplementaryFigure4_data.rds is missing required elements: ",
    paste(missing_elements, collapse = ", ")
  )
}

marker_coverage_by_cancer_s4 <- sfig4$marker_coverage_by_cancer
domain_coverage_by_cancer_s4 <- sfig4$domain_coverage_by_cancer
marker_domain_strip_s4 <- sfig4$marker_domain_strip
marker_availability_histogram_s4 <- sfig4$marker_availability_histogram
domain_availability_histogram_s4 <- sfig4$domain_availability_histogram

plot_constants <- sfig4$plot_constants

cancer_order_s4 <- plot_constants$cancer_order
domain_order_s4 <- plot_constants$domain_order
marker_order_s4 <- plot_constants$marker_order
domain_palette_s4 <- plot_constants$domain_palette

coverage_palette_s4 <- plot_constants$coverage_palette
coverage_limits_s4 <- plot_constants$coverage_limits
coverage_breaks_s4 <- plot_constants$coverage_breaks

marker_availability_median_s4 <- plot_constants$panelC_marker_availability_median
domain_availability_median_s4 <- plot_constants$panelD_domain_availability_median

out_file <- "SupplementaryFigure4_reproduced.png"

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
  marker_coverage_by_cancer_s4,
  c("Cancer_group", "Marker_clean", "Domain", "n_patients_with_marker", "total_patients", "coverage_percent"),
  "marker_coverage_by_cancer"
)

check_cols(
  domain_coverage_by_cancer_s4,
  c("Cancer_group", "Domain", "n_patients_with_domain", "n_markers_observed", "total_patients", "coverage_percent", "label_text"),
  "domain_coverage_by_cancer"
)

check_cols(
  marker_domain_strip_s4,
  c("Marker_clean", "Domain", "y"),
  "marker_domain_strip"
)

check_cols(
  marker_availability_histogram_s4,
  c("n_markers_available", "n_patients"),
  "marker_availability_histogram"
)

check_cols(
  domain_availability_histogram_s4,
  c("n_domains_available", "n_patients"),
  "domain_availability_histogram"
)

# ---------------------------------------------------------
# 4. Harmonize factors and numeric columns
# ---------------------------------------------------------

marker_coverage_plot_s4 <- marker_coverage_by_cancer_s4 %>%
  mutate(
    Cancer_group = factor(Cancer_group, levels = rev(cancer_order_s4)),
    Marker_clean = factor(Marker_clean, levels = marker_order_s4),
    Domain = factor(Domain, levels = domain_order_s4),
    n_patients_with_marker = as.integer(n_patients_with_marker),
    total_patients = as.integer(total_patients),
    coverage_percent = as.numeric(coverage_percent)
  )

domain_coverage_plot_s4 <- domain_coverage_by_cancer_s4 %>%
  mutate(
    Cancer_group = factor(Cancer_group, levels = rev(cancer_order_s4)),
    Domain = factor(Domain, levels = domain_order_s4),
    n_patients_with_domain = as.integer(n_patients_with_domain),
    n_markers_observed = as.integer(n_markers_observed),
    total_patients = as.integer(total_patients),
    coverage_percent = as.numeric(coverage_percent),
    label_text = as.character(label_text)
  )

marker_domain_strip_s4 <- marker_domain_strip_s4 %>%
  mutate(
    Marker_clean = factor(Marker_clean, levels = marker_order_s4),
    Domain = factor(Domain, levels = domain_order_s4),
    y = as.character(y)
  )

marker_availability_histogram_s4 <- marker_availability_histogram_s4 %>%
  mutate(
    n_markers_available = as.integer(n_markers_available),
    n_patients = as.integer(n_patients)
  ) %>%
  arrange(n_markers_available)

domain_availability_histogram_s4 <- domain_availability_histogram_s4 %>%
  mutate(
    n_domains_available = as.integer(n_domains_available),
    n_patients = as.integer(n_patients)
  ) %>%
  arrange(n_domains_available)

# ---------------------------------------------------------
# 5. Theme
# ---------------------------------------------------------

s4_base_theme <- theme(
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
    color = "grey92",
    linewidth = 0.25
  ),
  panel.grid.minor = element_blank()
)

coverage_fill_s4 <- scale_fill_gradientn(
  colours = coverage_palette_s4,
  limits = coverage_limits_s4,
  breaks = coverage_breaks_s4,
  labels = function(x) paste0(x, "%"),
  name = "Patient\ncoverage"
)

# =========================================================
# 6A. Panel A: Cancer group × marker coverage heatmap
# =========================================================

p_s4A <- ggplot(
  marker_coverage_plot_s4,
  aes(
    x = Marker_clean,
    y = Cancer_group,
    fill = coverage_percent
  )
) +
  geom_tile(
    color = "white",
    linewidth = 0.25
  ) +
  coverage_fill_s4 +
  labs(
    title = "A  Cancer group × marker coverage",
    x = NULL,
    y = NULL
  ) +
  theme_classic(base_size = 12) +
  s4_base_theme +
  theme(
    axis.text.x = element_text(
      angle = 70,
      hjust = 1,
      vjust = 1,
      size = 9,
      face = "bold"
    ),
    axis.text.y = element_text(
      size = 11,
      face = "bold"
    ),
    legend.position = "right",
    plot.margin = margin(5, 5, 5, 5, unit = "pt")
  )

p_s4A_strip <- ggplot(
  marker_domain_strip_s4,
  aes(
    x = Marker_clean,
    y = y,
    fill = Domain
  )
) +
  geom_tile(
    color = "white",
    linewidth = 0.25
  ) +
  scale_fill_manual(
    values = domain_palette_s4,
    name = "Domain"
  ) +
  labs(
    x = NULL,
    y = NULL
  ) +
  theme_void(base_size = 12) +
  theme(
    axis.text.x = element_blank(),
    axis.text.y = element_text(
      size = 12,
      face = "bold"
    ),
    legend.position = "none",
    plot.margin = margin(0, 5, 0, 5, unit = "pt")
  )

p_s4A_combined <- cowplot::plot_grid(
  p_s4A,
  p_s4A_strip,
  ncol = 1,
  rel_heights = c(1.00, 0.045),
  align = "v"
)

# =========================================================
# 6B. Panel B: Cancer group × domain coverage heatmap
# =========================================================

p_s4B <- ggplot(
  domain_coverage_plot_s4,
  aes(
    x = Domain,
    y = Cancer_group,
    fill = coverage_percent
  )
) +
  geom_tile(
    color = "white",
    linewidth = 0.35
  ) +
  geom_text(
    aes(label = label_text),
    size = 3,
    fontface = "bold",
    color = "grey15"
  ) +
  coverage_fill_s4 +
  labs(
    title = "B  Cancer group × domain coverage",
    x = NULL,
    y = NULL
  ) +
  theme_classic(base_size = 12) +
  s4_base_theme +
  theme(
    axis.text.x = element_text(
      angle = 45,
      hjust = 1,
      vjust = 1,
      size = 11,
      face = "bold"
    ),
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    legend.position = "none",
    plot.margin = margin(5, 5, 5, 5, unit = "pt")
  )

# =========================================================
# 6C. Panel C: Marker availability distribution
# =========================================================

p_s4C <- ggplot(
  marker_availability_histogram_s4,
  aes(
    x = n_markers_available,
    y = n_patients
  )
) +
  geom_col(
    width = 0.9,
    color = "white",
    fill = "#2B8CBE",
    alpha = 0.90
  ) +
  geom_vline(
    xintercept = marker_availability_median_s4,
    linetype = "dashed",
    linewidth = 0.65,
    color = "black"
  ) +
  annotate(
    "text",
    x = marker_availability_median_s4,
    y = Inf,
    label = paste0(
      "Median = ",
      marker_availability_median_s4
    ),
    vjust = 1.4,
    hjust = -0.05,
    size = 3.2,
    fontface = "bold"
  ) +
  labs(
    title = "C  Marker availability per patient",
    x = "Number of available markers",
    y = "Patients"
  ) +
  theme_classic(base_size = 12) +
  s4_base_theme +
  theme(
    plot.margin = margin(5, 5, 5, 5, unit = "pt")
  )

# =========================================================
# 6D. Panel D: Domain availability distribution
# =========================================================

p_s4D <- ggplot(
  domain_availability_histogram_s4,
  aes(
    x = n_domains_available,
    y = n_patients
  )
) +
  geom_col(
    width = 0.9,
    color = "white",
    fill = "#31A354",
    alpha = 0.90
  ) +
  scale_x_continuous(
    breaks = seq(
      0,
      max(domain_availability_histogram_s4$n_domains_available, na.rm = TRUE),
      by = 1
    )
  ) +
  geom_vline(
    xintercept = domain_availability_median_s4,
    linetype = "dashed",
    linewidth = 0.65,
    color = "black"
  ) +
  annotate(
    "text",
    x = domain_availability_median_s4,
    y = Inf,
    label = paste0(
      "Median = ",
      domain_availability_median_s4
    ),
    vjust = 1,
    hjust = -0.01,
    size = 3.1,
    fontface = "bold"
  ) +
  labs(
    title = "D  Domain availability per patient",
    x = "Number of available domains",
    y = "Patients"
  ) +
  theme_classic(base_size = 12) +
  s4_base_theme +
  theme(
    plot.margin = margin(5, 5, 5, 5, unit = "pt")
  )

# =========================================================
# 7. Combine panels
# =========================================================

s4_top <- cowplot::plot_grid(
  p_s4A_combined,
  p_s4B,
  nrow = 1,
  rel_widths = c(1.75, 0.80),
  align = "none"
)

s4_bottom <- cowplot::plot_grid(
  p_s4C,
  p_s4D,
  nrow = 1,
  rel_widths = c(0.95, 1.05),
  align = "none"
)

sfig4_final <- cowplot::plot_grid(
  s4_top,
  s4_bottom,
  ncol = 1,
  rel_heights = c(1.45, 0.88),
  align = "none"
)

print(sfig4_final)

# =========================================================
# 8. Save
# =========================================================

ggsave(
  filename = out_file,
  plot = sfig4_final,
  width = 12.5,
  height = 11,
  dpi = 300,
  bg = "white",
  limitsize = FALSE
)

cat("\n=========================================================\n")
cat("Supplementary Figure 4 reproduced successfully.\n")
cat("Output file:\n")
cat("  ", out_file, "\n", sep = "")
cat("=========================================================\n")












