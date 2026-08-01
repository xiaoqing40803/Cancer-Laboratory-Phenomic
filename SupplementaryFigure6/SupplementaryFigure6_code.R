
# =========================================================
# SupplementaryFigure6_code.R
#
# The Laboratory Evolution of Cancer
#
# Supplementary Figure 6:
# Robustness of systemic vulnerability burden
#
# This script reproduces Supplementary Figure 6 using the
# de-identified figure-level dataset
# `SupplementaryFigure6_data.rds`.
#
# No raw clinical or laboratory files are required.
#
# Expected input:
#   SupplementaryFigure6_data.rds
#
# Expected output:
#   SupplementaryFigure6_reproduced.png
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

if (!requireNamespace("ggrepel", quietly = TRUE)) {
  message("Package 'ggrepel' not installed. Labels will use geom_text instead.")
}

# ---------------------------------------------------------
# 1. Load data
# ---------------------------------------------------------

data_file <- "SupplementaryFigure6_data.rds"

if (!file.exists(data_file)) {
  stop("SupplementaryFigure6_data.rds was not found in the working directory.")
}

sfig6 <- readRDS(data_file)

required_elements <- c(
  "score_density_curves",
  "score_density_medians",
  "core_extended_2d_bins",
  "core_extended_lm_line",
  "burden_comparison",
  "robustness_long",
  "sampling_density_long",
  "correlation_labels",
  "plot_constants"
)

missing_elements <- setdiff(required_elements, names(sfig6))

if (length(missing_elements) > 0) {
  stop(
    "SupplementaryFigure6_data.rds is missing required elements: ",
    paste(missing_elements, collapse = ", ")
  )
}

score_density_curves_s6 <- sfig6$score_density_curves
score_density_medians_s6 <- sfig6$score_density_medians
core_extended_2d_bins_s6 <- sfig6$core_extended_2d_bins
core_extended_lm_line_s6 <- sfig6$core_extended_lm_line
burden_compare_s6 <- sfig6$burden_comparison
robustness_long_s6 <- sfig6$robustness_long
sampling_density_long_s6 <- sfig6$sampling_density_long
correlation_labels_s6 <- sfig6$correlation_labels

plot_constants <- sfig6$plot_constants

cancer_order_s6 <- plot_constants$cancer_order
s6_score_palette <- plot_constants$score_palette
s6_estimate_palette <- plot_constants$estimate_palette
high_coverage_marker_threshold_s6 <- plot_constants$high_coverage_marker_threshold
label_cancer_groups_s6 <- plot_constants$label_cancer_groups

out_file <- "SupplementaryFigure6_reproduced.png"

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

get_label <- function(panel_name) {
  x <- correlation_labels_s6 %>%
    filter(panel == panel_name) %>%
    pull(label)
  if (length(x) == 0) return("")
  as.character(x[1])
}

make_label_layer_s6 <- function(data, mapping, size = 2.8) {
  if (requireNamespace("ggrepel", quietly = TRUE)) {
    ggrepel::geom_text_repel(
      data = data,
      mapping = mapping,
      size = size,
      fontface = "bold",
      color = "grey20",
      max.overlaps = 50,
      box.padding = 0.25,
      point.padding = 0.15,
      segment.color = "grey70",
      segment.linewidth = 0.25
    )
  } else {
    geom_text(
      data = data,
      mapping = mapping,
      size = size,
      fontface = "bold",
      color = "grey20",
      check_overlap = TRUE,
      vjust = -0.6
    )
  }
}

# ---------------------------------------------------------
# 3. Column checks
# ---------------------------------------------------------

check_cols(
  score_density_curves_s6,
  c("score_type", "score", "density"),
  "score_density_curves"
)

check_cols(
  score_density_medians_s6,
  c("score_type", "median_score"),
  "score_density_medians"
)

check_cols(
  core_extended_2d_bins_s6,
  c("core_score_mid", "extended_score_mid", "n_patients"),
  "core_extended_2d_bins"
)

check_cols(
  core_extended_lm_line_s6,
  c("core_score", "extended_score"),
  "core_extended_lm_line"
)

check_cols(
  burden_compare_s6,
  c(
    "Cancer_group",
    "n_patients",
    "main_burden",
    "common_marker_burden",
    "high_coverage_burden",
    "median_markers_available",
    "median_records_per_marker"
  ),
  "burden_comparison"
)

check_cols(
  robustness_long_s6,
  c("Cancer_group", "estimate_type", "burden", "ci_low", "ci_high", "n_patients"),
  "robustness_long"
)

check_cols(
  sampling_density_long_s6,
  c("Cancer_group", "n_patients", "main_burden", "sampling_metric", "sampling_value"),
  "sampling_density_long"
)

# ---------------------------------------------------------
# 4. Harmonize data
# ---------------------------------------------------------

score_density_curves_s6 <- score_density_curves_s6 %>%
  mutate(
    score_type = factor(score_type, levels = c("Core score", "Extended score")),
    score = as.numeric(score),
    density = as.numeric(density)
  )

score_density_medians_s6 <- score_density_medians_s6 %>%
  mutate(
    score_type = factor(score_type, levels = c("Core score", "Extended score")),
    median_score = as.numeric(median_score)
  )

core_extended_2d_bins_s6 <- core_extended_2d_bins_s6 %>%
  mutate(
    core_score_mid = as.numeric(core_score_mid),
    extended_score_mid = as.numeric(extended_score_mid),
    n_patients = as.integer(n_patients)
  )

core_extended_lm_line_s6 <- core_extended_lm_line_s6 %>%
  mutate(
    core_score = as.numeric(core_score),
    extended_score = as.numeric(extended_score)
  )

burden_compare_s6 <- burden_compare_s6 %>%
  mutate(
    Cancer_group = as.character(Cancer_group),
    n_patients = as.integer(n_patients),
    main_burden = as.numeric(main_burden),
    common_marker_burden = as.numeric(common_marker_burden),
    high_coverage_burden = as.numeric(high_coverage_burden),
    median_markers_available = as.numeric(median_markers_available),
    median_records_per_marker = as.numeric(median_records_per_marker)
  )

robustness_long_s6 <- robustness_long_s6 %>%
  mutate(
    Cancer_group = factor(Cancer_group, levels = cancer_order_s6),
    estimate_type = as.character(estimate_type),
    burden = as.numeric(burden),
    ci_low = as.numeric(ci_low),
    ci_high = as.numeric(ci_high),
    n_patients = as.integer(n_patients)
  )

sampling_density_long_s6 <- sampling_density_long_s6 %>%
  mutate(
    Cancer_group = as.character(Cancer_group),
    n_patients = as.integer(n_patients),
    main_burden = as.numeric(main_burden),
    sampling_metric = factor(
      sampling_metric,
      levels = c("Median available markers", "Median records per marker")
    ),
    sampling_value = as.numeric(sampling_value)
  )

# ---------------------------------------------------------
# 5. Theme
# ---------------------------------------------------------

s6_base_theme <- theme(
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
# 6A. Panel A: density distributions
# =========================================================

p_s6A <- ggplot(
  score_density_curves_s6,
  aes(
    x = score,
    y = density,
    fill = score_type,
    color = score_type
  )
) +
  geom_area(
    alpha = 0.20,
    position = "identity"
  ) +
  geom_line(
    linewidth = 0.80
  ) +
  geom_vline(
    data = score_density_medians_s6,
    aes(
      xintercept = median_score,
      color = score_type
    ),
    linetype = "dashed",
    linewidth = 0.65,
    show.legend = FALSE
  ) +
  scale_fill_manual(
    values = s6_score_palette,
    name = NULL
  ) +
  scale_color_manual(
    values = s6_score_palette,
    name = NULL
  ) +
  labs(
    title = "A  Distribution of vulnerability scores",
    x = "Patient-level vulnerability score",
    y = "Density"
  ) +
  theme_classic(base_size = 12) +
  s6_base_theme +
  theme(
    legend.position = "top",
    plot.margin = margin(5, 5, 5, 5, unit = "pt")
  )

# =========================================================
# 6B. Panel B: binned core vs extended score
# =========================================================

p_s6B <- ggplot(
  core_extended_2d_bins_s6,
  aes(
    x = core_score_mid,
    y = extended_score_mid,
    fill = n_patients
  )
) +
  geom_tile(
    alpha = 0.90
  ) +
  geom_path(
    data = core_extended_lm_line_s6,
    aes(
      x = core_score,
      y = extended_score
    ),
    inherit.aes = FALSE,
    color = "black",
    linewidth = 0.75
  ) +
  annotate(
    "label",
    x = -Inf,
    y = Inf,
    label = get_label("B"),
    hjust = -0.03,
    vjust = 1.20,
    size = 3.3,
    fontface = "bold",
    label.size = 0.2,
    fill = "white"
  ) +
  scale_fill_gradientn(
    colours = c("#F7FBFF", "#C6DBEF", "#6BAED6", "#2171B5", "#08306B"),
    name = "Patients"
  ) +
  labs(
    title = "B  Core vs extended score concordance",
    x = "Core vulnerability score",
    y = "Extended vulnerability score"
  ) +
  theme_classic(base_size = 12) +
  s6_base_theme +
  theme(
    legend.position = "right",
    plot.margin = margin(5, 5, 5, 5, unit = "pt")
  )

# =========================================================
# 6C. Panel C
# =========================================================

p_s6C_base <- ggplot(
  burden_compare_s6,
  aes(
    x = main_burden,
    y = common_marker_burden
  )
) +
  geom_abline(
    slope = 1,
    intercept = 0,
    linetype = "dashed",
    linewidth = 0.65,
    color = "grey45"
  ) +
  geom_point(
    aes(size = n_patients),
    color = "#756BB1",
    alpha = 0.88
  ) +
  geom_smooth(
    method = "lm",
    se = FALSE,
    color = "black",
    linewidth = 0.70
  ) +
  annotate(
    "label",
    x = -Inf,
    y = Inf,
    label = get_label("C"),
    hjust = -0.03,
    vjust = 1.20,
    size = 3.3,
    fontface = "bold",
    label.size = 0.2,
    fill = "white"
  ) +
  scale_size_continuous(
    range = c(2.5, 7),
    name = "Patients"
  ) +
  labs(
    title = "C  Common-marker restricted burden",
    x = "Main burden estimate",
    y = "Common-marker restricted burden"
  ) +
  theme_classic(base_size = 12) +
  s6_base_theme +
  theme(
    legend.position = "right",
    plot.margin = margin(5, 5, 5, 5, unit = "pt")
  )

if (isTRUE(label_cancer_groups_s6)) {
  p_s6C <- p_s6C_base +
    make_label_layer_s6(
      data = burden_compare_s6,
      mapping = aes(
        x = main_burden,
        y = common_marker_burden,
        label = Cancer_group
      ),
      size = 2.5
    )
} else {
  p_s6C <- p_s6C_base
}

# =========================================================
# 6D. Panel D
# =========================================================

p_s6D_base <- ggplot(
  burden_compare_s6,
  aes(
    x = main_burden,
    y = high_coverage_burden
  )
) +
  geom_abline(
    slope = 1,
    intercept = 0,
    linetype = "dashed",
    linewidth = 0.65,
    color = "grey45"
  ) +
  geom_point(
    aes(size = n_patients),
    color = "#2B8CBE",
    alpha = 0.88
  ) +
  geom_smooth(
    method = "lm",
    se = FALSE,
    color = "black",
    linewidth = 0.70
  ) +
  annotate(
    "label",
    x = -Inf,
    y = Inf,
    label = get_label("D"),
    hjust = -0.03,
    vjust = 1.20,
    size = 3.3,
    fontface = "bold",
    label.size = 0.2,
    fill = "white"
  ) +
  scale_size_continuous(
    range = c(2.5, 7),
    name = "Patients"
  ) +
  labs(
    title = paste0(
      "D  High-coverage marker restricted burden",
      " (coverage ≥ ",
      high_coverage_marker_threshold_s6 * 100,
      "%)"
    ),
    x = "Main burden estimate",
    y = "High-coverage restricted burden"
  ) +
  theme_classic(base_size = 12) +
  s6_base_theme +
  theme(
    legend.position = "right",
    plot.margin = margin(5, 5, 5, 5, unit = "pt")
  )

if (isTRUE(label_cancer_groups_s6)) {
  p_s6D <- p_s6D_base +
    make_label_layer_s6(
      data = burden_compare_s6,
      mapping = aes(
        x = main_burden,
        y = high_coverage_burden,
        label = Cancer_group
      ),
      size = 2.5
    )
} else {
  p_s6D <- p_s6D_base
}

# =========================================================
# 6E. Panel E
# =========================================================

p_s6E <- ggplot(
  robustness_long_s6,
  aes(
    x = burden,
    y = fct_rev(Cancer_group),
    color = estimate_type
  )
) +
  geom_point(
    position = position_dodge(width = 0.55),
    size = 2.7,
    alpha = 0.95
  ) +
  geom_errorbarh(
    aes(
      xmin = ci_low,
      xmax = ci_high
    ),
    position = position_dodge(width = 0.55),
    height = 0.16,
    linewidth = 0.45,
    alpha = 0.45
  ) +
  scale_color_manual(
    values = s6_estimate_palette,
    name = "Sensitivity estimate",
    drop = TRUE
  ) +
  labs(
    title = "E  Outlier and small-group sensitivity",
    x = "Cancer-level mean vulnerability burden",
    y = NULL
  ) +
  theme_classic(base_size = 12) +
  s6_base_theme +
  theme(
    axis.text.y = element_text(
      size = 11,
      face = "bold"
    ),
    legend.position = "right",
    legend.text = element_text(size = 10, face = "bold"),
    plot.margin = margin(5, 5, 5, 5, unit = "pt")
  )

# =========================================================
# 6F. Panel F
# =========================================================

sampling_corr_labels_s6 <- tibble(
  sampling_metric = factor(
    c("Median available markers", "Median records per marker"),
    levels = c("Median available markers", "Median records per marker")
  ),
  label = c(
    get_label("F_marker_availability"),
    get_label("F_records_per_marker")
  )
)

p_s6F <- ggplot(
  sampling_density_long_s6,
  aes(
    x = sampling_value,
    y = main_burden
  )
) +
  geom_label(
    data = sampling_corr_labels_s6,
    aes(
      x = -Inf,
      y = Inf,
      label = label
    ),
    inherit.aes = FALSE,
    hjust = -0.03,
    vjust = 2.20,
    size = 3.0,
    fontface = "bold",
    label.size = 0.2,
    fill = "white"
  ) +
  geom_point(
    aes(size = n_patients),
    color = "#31A354",
    alpha = 0.88
  ) +
  geom_smooth(
    method = "lm",
    se = FALSE,
    color = "black",
    linewidth = 0.70
  ) +
  facet_wrap(
    ~ sampling_metric,
    scales = "free_x",
    nrow = 1
  ) +
  scale_size_continuous(
    range = c(2.5, 7),
    name = "Patients"
  ) +
  labs(
    title = "F  Burden versus sampling density",
    x = "Sampling-density metric",
    y = "Main burden estimate"
  ) +
  theme_classic(base_size = 12) +
  s6_base_theme +
  theme(
    legend.position = "right",
    strip.background = element_rect(fill = "grey95", color = NA),
    plot.margin = margin(5, 5, 5, 5, unit = "pt")
  )

# =========================================================
# 7. Combine panels
# =========================================================

s6_row1 <- cowplot::plot_grid(
  p_s6A,
  p_s6B,
  nrow = 1,
  rel_widths = c(1.00, 1.05),
  align = "none"
)

s6_row2 <- cowplot::plot_grid(
  p_s6C,
  p_s6D,
  nrow = 1,
  rel_widths = c(1.00, 1.00),
  align = "none"
)

s6_row3 <- cowplot::plot_grid(
  p_s6E,
  p_s6F,
  nrow = 1,
  rel_widths = c(1.08, 1.00),
  align = "none"
)

sfig6_final <- cowplot::plot_grid(
  s6_row1,
  s6_row2,
  s6_row3,
  ncol = 1,
  rel_heights = c(1.00, 1.05, 1.15),
  align = "none"
)

print(sfig6_final)

# =========================================================
# 8. Save
# =========================================================

ggsave(
  filename = out_file,
  plot = sfig6_final,
  width = 12,
  height = 11,
  dpi = 300,
  bg = "white",
  limitsize = FALSE
)

cat("\n=========================================================\n")
cat("Supplementary Figure 6 reproduced successfully.\n")
cat("Output file:\n")
cat("  ", out_file, "\n", sep = "")
cat("=========================================================\n")












