
# =========================================================
# Figure4_code.R
#
# The Laboratory Evolution of Cancer
#
# Figure 4:
# Host-system marker-level phenomic atlas and sparse
# laboratory vulnerability panel across cancer types
#
# This script reproduces Figure 4 using the de-identified
# figure-level dataset `Figure4_data.rds`.
#
# No raw clinical or laboratory files are required.
#
# Expected input:
#   Figure4_data.rds
#
# Expected output:
#   Figure4_reproduced.png
# =========================================================

# ---------------------------------------------------------
# 0. Packages
# ---------------------------------------------------------

packages <- c(
  "dplyr",
  "tidyr",
  "ggplot2",
  "forcats",
  "stringr",
  "scales",
  "viridis",
  "cowplot",
  "grid",
  "ggrepel"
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
# 1. Input and output paths
# ---------------------------------------------------------

data_file <- "Figure4_data.rds"

if (!file.exists(data_file)) {
  stop("Figure4_data.rds was not found in the working directory.")
}

fig4 <- readRDS(data_file)

required_elements <- c(
  "marker_summary",
  "bubble_data",
  "cancer_burden",
  "sparse_marker_panel",
  "sparse_vs_full_burden",
  "cancer_rank_long",
  "plot_constants"
)

missing_elements <- setdiff(required_elements, names(fig4))

if (length(missing_elements) > 0) {
  stop(
    "Figure4_data.rds is missing required elements: ",
    paste(missing_elements, collapse = ", ")
  )
}

fig4_marker_summary_v2 <- fig4$marker_summary
fig4_bubble_data <- fig4$bubble_data
fig4_cancer_burden <- fig4$cancer_burden
selected_marker_plot_fig4 <- fig4$sparse_marker_panel
burden_compare_fig4 <- fig4$sparse_vs_full_burden
cancer_rank_long_fig4 <- fig4$cancer_rank_long

plot_constants <- fig4$plot_constants

group_order <- plot_constants$group_order
group_levels_y <- plot_constants$group_levels_y
marker_order_main <- plot_constants$marker_order_main
domain_order <- plot_constants$domain_order
domain_palette <- plot_constants$domain_palette
cor_sparse_fig4 <- plot_constants$cor_sparse_fig4
cor_pearson_fig4 <- plot_constants$cor_pearson_fig4
rank_cor_fig4 <- plot_constants$rank_cor_fig4

out_file <- "Figure4_reproduced.png"

# ---------------------------------------------------------
# 2. Check required columns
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

check_cols(
  fig4_marker_summary_v2,
  c(
    "Marker_clean",
    "Domain",
    "total_patients_with_marker_global",
    "marker_heterogeneity",
    "label_marker_v2"
  ),
  "marker_summary"
)

check_cols(
  fig4_bubble_data,
  c(
    "Primary_cancer_group",
    "Marker_clean",
    "Cancer_group_y",
    "Domain",
    "coverage_fraction_plot",
    "mean_marker_z_plot_clipped",
    "strong_perturbation"
  ),
  "bubble_data"
)

check_cols(
  fig4_cancer_burden,
  c(
    "Primary_cancer_group",
    "Cancer_group_y",
    "host_system_perturbation_burden"
  ),
  "cancer_burden"
)

check_cols(
  selected_marker_plot_fig4,
  c(
    "Marker_clean",
    "Marker_label",
    "Domain",
    "coefficient",
    "abs_coefficient"
  ),
  "sparse_marker_panel"
)

check_cols(
  burden_compare_fig4,
  c(
    "Patient_ID",
    "Primary_cancer_group",
    "full_marker_burden",
    "sparse_marker_burden"
  ),
  "sparse_vs_full_burden"
)

check_cols(
  cancer_rank_long_fig4,
  c(
    "Primary_cancer_group",
    "Burden_type",
    "Mean_burden"
  ),
  "cancer_rank_long"
)

# ---------------------------------------------------------
# 3. Harmonize factors and numeric columns
# ---------------------------------------------------------

fig4_marker_summary_v2 <- fig4_marker_summary_v2 %>%
  mutate(
    Marker_clean = as.character(Marker_clean),
    Domain = factor(Domain, levels = domain_order),
    total_patients_with_marker_global = as.numeric(total_patients_with_marker_global),
    marker_heterogeneity = as.numeric(marker_heterogeneity),
    label_marker_v2 = as.character(label_marker_v2)
  )

fig4_bubble_data <- fig4_bubble_data %>%
  mutate(
    Primary_cancer_group = factor(
      Primary_cancer_group,
      levels = group_order
    ),
    Marker_clean = factor(
      Marker_clean,
      levels = marker_order_main
    ),
    Cancer_group_y = factor(
      Cancer_group_y,
      levels = group_levels_y
    ),
    Domain = factor(Domain, levels = domain_order),
    coverage_fraction_plot = as.numeric(coverage_fraction_plot),
    mean_marker_z_plot_clipped = as.numeric(mean_marker_z_plot_clipped),
    strong_perturbation = as.logical(strong_perturbation)
  )

fig4_cancer_burden <- fig4_cancer_burden %>%
  mutate(
    Primary_cancer_group = factor(
      Primary_cancer_group,
      levels = group_order
    ),
    Cancer_group_y = factor(
      Cancer_group_y,
      levels = group_levels_y
    ),
    host_system_perturbation_burden = as.numeric(host_system_perturbation_burden)
  )

selected_marker_plot_fig4 <- selected_marker_plot_fig4 %>%
  mutate(
    Marker_clean = as.character(Marker_clean),
    Domain = factor(Domain, levels = domain_order),
    Marker_label = factor(
      Marker_label,
      levels = rev(unique(Marker_label))
    ),
    coefficient = as.numeric(coefficient),
    abs_coefficient = as.numeric(abs_coefficient)
  )

burden_compare_fig4 <- burden_compare_fig4 %>%
  mutate(
    Patient_ID = as.character(Patient_ID),
    Primary_cancer_group = as.character(Primary_cancer_group),
    full_marker_burden = as.numeric(full_marker_burden),
    sparse_marker_burden = as.numeric(sparse_marker_burden)
  )

cancer_rank_long_fig4 <- cancer_rank_long_fig4 %>%
  mutate(
    Primary_cancer_group = as.factor(Primary_cancer_group),
    Burden_type = factor(
      Burden_type,
      levels = c(
        "Full burden",
        "Sparse-panel burden"
      )
    ),
    Mean_burden = as.numeric(Mean_burden)
  )

# ---------------------------------------------------------
# 4. Plot aesthetics
# ---------------------------------------------------------

fig4_base_theme_v2 <- theme(
  plot.title = element_text(
    size = 13,
    face = "bold",
    hjust = 0,
    color = "grey10"
  ),
  plot.subtitle = element_blank(),
  axis.title = element_text(
    size = 12,
    face = "bold",
    color = "grey15"
  ),
  axis.text = element_text(
    size = 12,
    face = "bold",
    color = "grey20"
  ),
  legend.title = element_text(
    size = 12,
    face = "bold"
  ),
  legend.text = element_text(
    size = 12,
    face = "bold"
  ),
  plot.background = element_rect(
    fill = "white",
    color = NA
  ),
  panel.background = element_rect(
    fill = "white",
    color = NA
  )
)

# =========================================================
# 5A. Panel A: marker coverage vs heterogeneity
# =========================================================

p_fig4A <- fig4_marker_summary_v2 %>%
  ggplot(
    aes(
      x = total_patients_with_marker_global,
      y = marker_heterogeneity,
      color = Domain,
      size = total_patients_with_marker_global
    )
  ) +
  geom_point(
    alpha = 0.88
  ) +
  ggrepel::geom_text_repel(
    aes(label = label_marker_v2),
    size = 3.1,
    color = "grey10",
    fontface = "bold",
    force = 1.2,
    force_pull = 0.5,
    max.overlaps = 25,
    min.segment.length = 0,
    segment.color = "grey65",
    segment.linewidth = 0.25,
    box.padding = 0.30,
    point.padding = 0.22,
    na.rm = TRUE
  ) +
  scale_color_manual(
    values = domain_palette,
    drop = FALSE,
    name = "Domain"
  ) +
  scale_size_continuous(
    range = c(2.0, 6.0),
    labels = comma,
    name = "Patients"
  ) +
  scale_x_continuous(
    labels = comma,
    expand = expansion(mult = c(0.00, 0.12))
  ) +
  scale_y_continuous(
    expand = expansion(mult = c(0.08, 0.12))
  ) +
  labs(
    title = "A  Marker coverage and heterogeneity",
    x = "Patients with available marker",
    y = "Cancer-group heterogeneity"
  ) +
  theme_classic(base_size = 12) +
  fig4_base_theme_v2 +
  theme(
    panel.grid.major = element_line(
      color = "grey90",
      linewidth = 0.25
    ),
    legend.position = "right",
    legend.box = "vertical",
    legend.title = element_blank(),
    plot.margin = ggplot2::margin(1, 6, 5, 0, unit = "pt")
  ) +
  guides(
    color = guide_legend(
      ncol = 1,
      override.aes = list(size = 3.2, alpha = 1)
    ),
    size = guide_legend(
      ncol = 1,
      override.aes = list(color = "grey25")
    )
  )

# =========================================================
# 5B. Panel B: bubble-dot marker atlas
# =========================================================

p_fig4B <- ggplot(
  fig4_bubble_data,
  aes(
    x = Marker_clean,
    y = Cancer_group_y
  )
) +
  geom_point(
    shape = 21,
    size = 1.15,
    fill = "grey91",
    color = "grey84",
    stroke = 0.12,
    alpha = 0.95
  ) +
  geom_point(
    data = fig4_bubble_data %>%
      filter(!is.na(mean_marker_z_plot_clipped)),
    aes(
      fill = mean_marker_z_plot_clipped,
      size = coverage_fraction_plot
    ),
    shape = 21,
    color = "grey35",
    stroke = 0.16,
    alpha = 0.92
  ) +
  geom_point(
    data = fig4_bubble_data %>%
      filter(strong_perturbation),
    aes(
      size = coverage_fraction_plot
    ),
    shape = 21,
    fill = NA,
    color = "black",
    stroke = 0.55,
    alpha = 0.95
  ) +
  scale_fill_gradient2(
    low = "#2166AC",
    mid = "#F7F7F7",
    high = "#B2182B",
    midpoint = 0,
    limits = c(-1.8, 1.8),
    oob = scales::squish,
    name = "Mean\nmarker\nz-score"
  ) +
  scale_size_continuous(
    range = c(1.35, 6.1),
    limits = c(0, 1),
    breaks = c(0.25, 0.50, 0.75, 1.00),
    labels = c("25%", "50%", "75%", "100%"),
    name = "Marker\ncoverage"
  ) +
  scale_x_discrete(
    position = "bottom",
    drop = FALSE
  ) +
  scale_y_discrete(drop = FALSE) +
  labs(
    title = "B  Host-system marker-level phenomic atlas",
    x = NULL,
    y = NULL
  ) +
  theme_minimal(base_size = 12) +
  fig4_base_theme_v2 +
  theme(
    axis.text.x = element_text(
      size = 12,
      face = "bold",
      angle = 45,
      hjust = 1,
      vjust = 1,
      color = "grey20",
      margin = margin(t = 6)
    ),
    axis.text.y = element_text(
      size = 12,
      face = "bold",
      color = "grey25"
    ),
    panel.grid.major = element_line(
      color = "grey92",
      linewidth = 0.25
    ),
    panel.grid.minor = element_blank(),
    legend.position = "right",
    legend.box = "vertical",
    legend.key.height = unit(0.42, "cm"),
    legend.key.width = unit(0.35, "cm"),
    plot.margin = ggplot2::margin(4, 8, 14, 4, unit = "pt")
  ) +
  guides(
    fill = guide_colorbar(
      order = 1,
      barheight = unit(3.0, "cm"),
      barwidth = unit(0.35, "cm")
    ),
    size = guide_legend(
      order = 2,
      override.aes = list(
        fill = "grey65",
        color = "grey35"
      )
    )
  )

# =========================================================
# 5C. Panel C: cancer-specific perturbation burden
# =========================================================

p_fig4C <- fig4_cancer_burden %>%
  ggplot(
    aes(
      x = host_system_perturbation_burden,
      y = Cancer_group_y
    )
  ) +
  geom_col(
    aes(fill = host_system_perturbation_burden),
    width = 0.72,
    alpha = 0.92
  ) +
  geom_text(
    aes(
      label = sprintf("%.2f", host_system_perturbation_burden)
    ),
    hjust = -0.15,
    size = 3.5,
    fontface = "bold",
    color = "grey15"
  ) +
  scale_fill_viridis_c(
    option = "C",
    begin = 0.18,
    end = 0.90,
    guide = "none"
  ) +
  scale_x_continuous(
    expand = expansion(mult = c(0, 0.16))
  ) +
  labs(
    title = "C  Host-system perturbation burden",
    x = "Host-system perturbation burden",
    y = NULL
  ) +
  theme_classic(base_size = 12) +
  fig4_base_theme_v2 +
  theme(
    axis.line.y = element_blank(),
    axis.ticks.y = element_blank(),
    panel.grid.major.x = element_line(
      color = "grey88",
      linewidth = 0.25
    ),
    plot.margin = ggplot2::margin(4, 8, 5, 4, unit = "pt")
  )

# =========================================================
# 5D. Panel D: selected sparse laboratory panel
# =========================================================

p_fig4D <- selected_marker_plot_fig4 %>%
  ggplot(
    aes(
      x = abs_coefficient,
      y = Marker_label,
      fill = Domain
    )
  ) +
  geom_col(
    width = 0.72,
    alpha = 0.95
  ) +
  geom_text(
    aes(
      label = sprintf("%.2f", abs_coefficient)
    ),
    hjust = -0.08,
    size = 3.4,
    fontface = "bold",
    color = "grey20"
  ) +
  scale_fill_manual(
    values = domain_palette,
    drop = FALSE,
    name = "Domain"
  ) +
  scale_x_continuous(
    limits = c(
      0,
      max(selected_marker_plot_fig4$abs_coefficient, na.rm = TRUE) * 1.30
    ),
    breaks = scales::pretty_breaks(n = 4),
    expand = c(0, 0)
  ) +
  labs(
    title = "D  Selected sparse panel",
    x = "Absolute coefficient",
    y = NULL
  ) +
  theme_classic(base_size = 12) +
  fig4_base_theme_v2 +
  theme(
    axis.line.y = element_blank(),
    axis.ticks.y = element_blank(),
    legend.position = "none",
    legend.title = element_blank(),
    panel.grid.major.x = element_line(
      color = "grey88",
      linewidth = 0.25
    ),
    plot.margin = margin(4, 8, 0, 0, unit = "pt")
  ) +
  guides(
    fill = guide_legend(
      ncol = 1,
      override.aes = list(alpha = 1)
    )
  )

# =========================================================
# 5E. Panel E: full vs sparse-panel burden
# =========================================================

p_fig4E <- burden_compare_fig4 %>%
  ggplot(
    aes(
      x = full_marker_burden,
      y = sparse_marker_burden,
      color = Primary_cancer_group
    )
  ) +
  geom_point(
    size = 1.8,
    alpha = 0.62
  ) +
  geom_smooth(
    method = "lm",
    se = TRUE,
    color = "black",
    fill = "grey70",
    linewidth = 0.75,
    alpha = 0.25
  ) +
  annotate(
    "text",
    x = -Inf,
    y = Inf,
    hjust = -0.05,
    vjust = 1.30,
    label = paste0(
      "Spearman rho = ",
      sprintf("%.2f", cor_sparse_fig4),
      "\nPearson r = ",
      sprintf("%.2f", cor_pearson_fig4)
    ),
    size = 3.5,
    fontface = "bold",
    color = "grey15"
  ) +
  scale_color_viridis_d(
    option = "turbo",
    guide = "none"
  ) +
  labs(
    title = "E  Full vs sparse burden",
    x = "Full marker burden",
    y = "Sparse-panel burden"
  ) +
  theme_classic(base_size = 12) +
  fig4_base_theme_v2 +
  theme(
    panel.grid.major = element_line(
      color = "grey90",
      linewidth = 0.25
    ),
    plot.margin = margin(4, 8, 0, 6, unit = "pt")
  )

# =========================================================
# 5F. Panel F: cancer ranking preservation
# =========================================================

p_fig4F <- cancer_rank_long_fig4 %>%
  ggplot(
    aes(
      x = Mean_burden,
      y = Primary_cancer_group,
      color = Burden_type,
      shape = Burden_type
    )
  ) +
  geom_line(
    aes(group = Primary_cancer_group),
    color = "grey70",
    linewidth = 0.60
  ) +
  geom_point(
    size = 3.0,
    alpha = 0.95
  ) +
  scale_color_manual(
    values = c(
      "Full burden" = "#2166AC",
      "Sparse-panel burden" = "#B2182B"
    ),
    name = NULL
  ) +
  scale_shape_manual(
    values = c(
      "Full burden" = 16,
      "Sparse-panel burden" = 17
    ),
    name = NULL
  ) +
  labs(
    title = "F  Cancer preservation",
    x = "Mean burden",
    y = NULL
  ) +
  annotate(
    "text",
    x = -Inf,
    y = Inf,
    hjust = -0.02,
    vjust = 1.35,
    label = paste0(
      "Rank Spearman rho = ",
      sprintf("%.2f", rank_cor_fig4)
    ),
    size = 3.5,
    fontface = "bold",
    color = "grey15"
  ) +
  theme_classic(base_size = 10) +
  fig4_base_theme_v2 +
  theme(
    axis.line.y = element_blank(),
    axis.ticks.y = element_blank(),
    legend.position = "inside",
    legend.position.inside = c(0.72, 0.18),
    panel.grid.major.x = element_line(
      color = "grey90",
      linewidth = 0.2
    ),
    plot.margin = margin(4, 8, 0, 4, unit = "pt")
  )

# =========================================================
# 6. Combine Figure 4
# Layout:
# Row 1: A + C
# Row 2: B
# Row 3: D + E + F
# =========================================================

fig4_top <- cowplot::plot_grid(
  p_fig4A,
  p_fig4C,
  nrow = 1,
  rel_widths = c(1.25, 0.95),
  align = "h"
)

fig4_bottom <- cowplot::plot_grid(
  p_fig4D,
  p_fig4E,
  p_fig4F,
  nrow = 1,
  rel_widths = c(1.15, 0.85, 1.4),
  align = "h"
)

fig4_final <- cowplot::plot_grid(
  fig4_top,
  p_fig4B,
  fig4_bottom,
  ncol = 1,
  rel_heights = c(1.15, 1.1, 0.95)
)

print(fig4_final)

# =========================================================
# 7. Save Figure 4
# =========================================================

ggsave(
  filename = out_file,
  plot = fig4_final,
  width = 12,
  height = 13,
  dpi = 300,
  bg = "white",
  limitsize = FALSE
)

cat("\n=========================================================\n")
cat("Figure 4 reproduced successfully.\n")
cat("Output file:\n")
cat("  ", out_file, "\n", sep = "")
cat("=========================================================\n")










