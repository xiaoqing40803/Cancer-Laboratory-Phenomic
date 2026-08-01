
# =========================================================
# Figure5_code.R
#
# The Laboratory Evolution of Cancer
#
# Figure 5:
# Longitudinal host-system evolution with trajectory archetypes
#
# This script reproduces Figure 5 using the de-identified
# figure-level dataset `Figure5_data.rds`.
#
# No raw clinical or laboratory files are required.
#
# Expected input:
#   Figure5_data.rds
#
# Expected output:
#   Figure5_reproduced.png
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
# 1. Input and output paths
# ---------------------------------------------------------

data_file <- "Figure5_data.rds"

if (!file.exists(data_file)) {
  stop("Figure5_data.rds was not found in the working directory.")
}

fig5 <- readRDS(data_file)

required_elements <- c(
  "timeline",
  "pan_domain_trajectory",
  "domain_delta",
  "burden_trajectory",
  "marker_trajectory",
  "archetype_centers",
  "archetype_assignment_matrix",
  "archetype_summary",
  "plot_constants"
)

missing_elements <- setdiff(required_elements, names(fig5))

if (length(missing_elements) > 0) {
  stop(
    "Figure5_data.rds is missing required elements: ",
    paste(missing_elements, collapse = ", ")
  )
}

fig5_timeline_df <- fig5$timeline
pan_domain_trajectory_fig5 <- fig5$pan_domain_trajectory
fig5_domain_delta <- fig5$domain_delta
fig5_burden_trajectory_plot_data <- fig5$burden_trajectory
fig5_marker_trajectory <- fig5$marker_trajectory
center_plot_data <- fig5$archetype_centers
archetype_assignment_matrix <- fig5$archetype_assignment_matrix
archetype_summary_fig5 <- fig5$archetype_summary

plot_constants <- fig5$plot_constants

time_labels <- plot_constants$time_labels
time_midpoint_map <- plot_constants$time_midpoint_map
domain_order <- plot_constants$domain_order
domain_palette <- plot_constants$domain_palette
domain_label_short <- plot_constants$domain_label_short
domains_for_panelB <- plot_constants$domains_for_panelB
clean_archetype_levels <- plot_constants$clean_archetype_levels
clean_archetype_palette <- plot_constants$clean_archetype_palette
center_n_labels <- plot_constants$center_n_labels
early_window <- plot_constants$early_window
late_window <- plot_constants$late_window
fig5_cancer_order <- plot_constants$fig5_cancer_order
fig5_cancer_levels_y <- plot_constants$fig5_cancer_levels_y

out_file <- "Figure5_reproduced.png"

# ---------------------------------------------------------
# 2. Helper
# ---------------------------------------------------------

clip_vec <- function(x, lim = 2.5) {
  pmax(pmin(x, lim), -lim)
}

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
  fig5_timeline_df,
  c("xmin", "xmax", "time_window", "y", "time_mid_month", "time_order"),
  "timeline"
)

check_cols(
  pan_domain_trajectory_fig5,
  c(
    "time_window",
    "time_mid_month",
    "time_order",
    "Domain",
    "mean_domain_score",
    "lower_score",
    "upper_score"
  ),
  "pan_domain_trajectory"
)

check_cols(
  fig5_domain_delta,
  c(
    "Primary_cancer_group",
    "Cancer_group_y",
    "Domain",
    "domain_delta_late_vs_early"
  ),
  "domain_delta"
)

check_cols(
  fig5_burden_trajectory_plot_data,
  c(
    "Primary_cancer_group",
    "time_window",
    "time_mid_month",
    "mean_host_system_burden_plot"
  ),
  "burden_trajectory"
)

check_cols(
  fig5_marker_trajectory,
  c(
    "Primary_cancer_group",
    "Marker_clean",
    "time_window",
    "time_mid_month",
    "mean_marker_z_plot"
  ),
  "marker_trajectory"
)

check_cols(
  center_plot_data,
  c(
    "time_mid_month",
    "center_value",
    "Archetype_clean",
    "Archetype_label_with_n"
  ),
  "archetype_centers"
)

check_cols(
  archetype_assignment_matrix,
  c(
    "Primary_cancer_group",
    "Domain",
    "Archetype_clean"
  ),
  "archetype_assignment_matrix"
)

# ---------------------------------------------------------
# 4. Harmonize factors
# ---------------------------------------------------------

time_midpoint_map <- time_midpoint_map %>%
  mutate(
    time_window = factor(time_window, levels = time_labels),
    time_mid_month = as.numeric(time_mid_month),
    time_order = as.integer(time_order)
  )

fig5_timeline_df <- fig5_timeline_df %>%
  mutate(
    time_window = factor(time_window, levels = time_labels),
    xmin = as.numeric(xmin),
    xmax = as.numeric(xmax),
    y = as.numeric(y),
    time_mid_month = as.numeric(time_mid_month)
  )

pan_domain_trajectory_fig5 <- pan_domain_trajectory_fig5 %>%
  mutate(
    time_window = factor(time_window, levels = time_labels),
    time_mid_month = as.numeric(time_mid_month),
    Domain = factor(Domain, levels = domain_order),
    mean_domain_score = as.numeric(mean_domain_score),
    lower_score = as.numeric(lower_score),
    upper_score = as.numeric(upper_score)
  )

fig5_domain_delta <- fig5_domain_delta %>%
  mutate(
    Primary_cancer_group = factor(
      Primary_cancer_group,
      levels = fig5_cancer_order
    ),
    Cancer_group_y = factor(
      Cancer_group_y,
      levels = fig5_cancer_levels_y
    ),
    Domain = factor(Domain, levels = domain_order),
    domain_delta_late_vs_early = as.numeric(domain_delta_late_vs_early)
  )

fig5_burden_trajectory_plot_data <- fig5_burden_trajectory_plot_data %>%
  mutate(
    Primary_cancer_group = as.factor(Primary_cancer_group),
    time_window = factor(time_window, levels = time_labels),
    time_mid_month = as.numeric(time_mid_month),
    mean_host_system_burden_plot = as.numeric(mean_host_system_burden_plot)
  )

fig5_marker_trajectory <- fig5_marker_trajectory %>%
  mutate(
    Primary_cancer_group = as.factor(Primary_cancer_group),
    Marker_clean = as.factor(Marker_clean),
    time_window = factor(time_window, levels = time_labels),
    time_mid_month = as.numeric(time_mid_month),
    mean_marker_z_plot = as.numeric(mean_marker_z_plot)
  )

center_plot_data <- center_plot_data %>%
  mutate(
    time_window = factor(time_window, levels = time_labels),
    time_mid_month = as.numeric(time_mid_month),
    center_value = as.numeric(center_value),
    Archetype_clean = factor(
      Archetype_clean,
      levels = clean_archetype_levels
    )
  )

center_n_labels <- center_n_labels %>%
  mutate(
    Archetype_clean = factor(
      Archetype_clean,
      levels = clean_archetype_levels
    ),
    Archetype_label_with_n = as.character(Archetype_label_with_n)
  )

archetype_assignment_matrix <- archetype_assignment_matrix %>%
  mutate(
    Domain = factor(Domain, levels = domain_order),
    Primary_cancer_group = factor(
      Primary_cancer_group,
      levels = fig5_cancer_levels_y
    ),
    Archetype_clean = factor(
      Archetype_clean,
      levels = clean_archetype_levels
    )
  )

# ---------------------------------------------------------
# 5. Common theme
# ---------------------------------------------------------

fig5_base_theme <- theme(
  plot.title = element_text(
    size = 13,
    face = "bold",
    hjust = 0,
    color = "grey10"
  ),
  plot.subtitle = element_text(
    size = 9.2,
    color = "grey35",
    hjust = 0,
    margin = margin(t = 1, b = 3)
  ),
  axis.title = element_text(
    size = 10,
    face = "bold",
    color = "grey15"
  ),
  axis.text = element_text(
    size = 8.0,
    color = "grey20"
  ),
  legend.title = element_text(
    size = 8.4,
    face = "bold"
  ),
  legend.text = element_text(
    size = 7.4
  ),
  strip.text = element_text(
    size = 8.2,
    face = "bold",
    color = "grey15"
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
# 6A. Panel A: temporal design schematic
# =========================================================

p_fig5A <- ggplot(fig5_timeline_df) +
  geom_rect(
    aes(
      xmin = xmin,
      xmax = xmax,
      ymin = 0.75,
      ymax = 1.25,
      fill = time_window
    ),
    color = "white",
    linewidth = 0.6,
    alpha = 0.95
  ) +
  geom_text(
    aes(
      x = time_mid_month,
      y = 1,
      label = as.character(time_window)
    ),
    size = 3.5,
    fontface = "bold",
    color = "white"
  ) +
  geom_segment(
    aes(
      x = 0,
      xend = 24,
      y = 0.58,
      yend = 0.58
    ),
    linewidth = 0.55,
    arrow = arrow(length = unit(0.15, "cm")),
    color = "grey25"
  ) +
  geom_point(
    aes(x = 0, y = 0.58),
    size = 2.5,
    color = "black"
  ) +
  annotate(
    "text",
    x = 0,
    y = 0.42,
    label = "Baseline",
    size = 4.0,
    fontface = "bold",
    hjust = 0.5
  ) +
  annotate(
    "text",
    x = 24,
    y = 0.42,
    label = "24 months",
    size = 4.0,
    fontface = "bold",
    hjust = 0.5
  ) +
  scale_fill_viridis_d(
    option = "C",
    begin = 0.15,
    end = 0.85,
    guide = "none"
  ) +
  scale_x_continuous(
    limits = c(-1, 25),
    breaks = c(0, 3, 6, 12, 24),
    labels = c("0", "3", "6", "12", "24")
  ) +
  coord_cartesian(
    ylim = c(0.25, 1.35),
    clip = "off"
  ) +
  labs(
    title = "A  Baseline-aligned longitudinal windows",
    x = "Months after baseline",
    y = NULL
  ) +
  theme_classic(base_size = 12) +
  fig5_base_theme +
  theme(
    axis.text.y = element_blank(),
    axis.text.x = element_text(face = "bold", size = 12),
    axis.title.x = element_text(face = "bold", size = 12),
    axis.ticks.y = element_blank(),
    axis.line.y = element_blank(),
    panel.grid = element_blank(),
    plot.margin = margin(4, 8, 4, 4, unit = "pt")
  )

# =========================================================
# 6B. Panel B: pan-cancer domain trajectories
# =========================================================

pan_domain_trajectory_fig5_B <- pan_domain_trajectory_fig5 %>%
  filter(Domain %in% domains_for_panelB) %>%
  mutate(
    Domain = factor(Domain, levels = domains_for_panelB)
  )

p_fig5B <- pan_domain_trajectory_fig5_B %>%
  ggplot(
    aes(
      x = time_mid_month,
      y = mean_domain_score,
      color = Domain,
      group = Domain
    )
  ) +
  geom_hline(
    yintercept = 0,
    color = "grey70",
    linewidth = 0.35,
    linetype = "dashed"
  ) +
  geom_ribbon(
    aes(
      ymin = lower_score,
      ymax = upper_score,
      fill = Domain
    ),
    alpha = 0.06,
    color = NA
  ) +
  geom_line(
    linewidth = 0.85,
    alpha = 0.95
  ) +
  geom_point(
    size = 2.0,
    alpha = 0.95
  ) +
  scale_color_manual(
    values = domain_palette,
    drop = FALSE,
    name = "Domain"
  ) +
  scale_fill_manual(
    values = domain_palette,
    drop = FALSE,
    guide = "none"
  ) +
  scale_x_continuous(
    breaks = time_midpoint_map$time_mid_month,
    labels = as.character(time_midpoint_map$time_window),
    expand = expansion(mult = c(0.05, 0.08))
  ) +
  labs(
    title = "B  Pan-cancer domain-level trajectories",
    x = NULL,
    y = "Mean domain z-score"
  ) +
  theme_classic(base_size = 12) +
  fig5_base_theme +
  theme(
    axis.text.x = element_text(angle = 30, hjust = 1, face = "bold", size = 12),
    axis.text.y = element_text(face = "bold", size = 12),
    axis.title.y = element_text(face = "bold", size = 12),
    legend.position = "right",
    legend.title = element_text(face = "bold", size = 11),
    legend.text = element_text(face = "bold", size = 10),
    legend.key.height = unit(0.28, "cm"),
    plot.margin = margin(4, 8, 6, 4, unit = "pt")
  ) +
  guides(
    color = guide_legend(
      ncol = 1,
      override.aes = list(linewidth = 1.2, size = 2.5)
    )
  )

# =========================================================
# 6C. Panel C: cancer-domain temporal change heatmap
# =========================================================

if (nrow(fig5_domain_delta) > 0) {
  
  delta_lim <- max(
    abs(fig5_domain_delta$domain_delta_late_vs_early),
    na.rm = TRUE
  )
  
  if (!is.finite(delta_lim) || delta_lim == 0) {
    delta_lim <- 0.5
  }
  
  delta_lim <- min(max(delta_lim, 0.4), 1.2)
  
  fig5_domain_delta <- fig5_domain_delta %>%
    mutate(
      delta_plot = clip_vec(domain_delta_late_vs_early, lim = delta_lim),
      label = ifelse(
        abs(domain_delta_late_vs_early) >= 0.45,
        sprintf("%.2f", domain_delta_late_vs_early),
        ""
      )
    )
  
  p_fig5C <- fig5_domain_delta %>%
    ggplot(
      aes(
        x = Domain,
        y = Cancer_group_y,
        fill = delta_plot
      )
    ) +
    geom_tile(
      color = "white",
      linewidth = 0.35
    ) +
    geom_text(
      aes(label = label),
      size = 3.0,
      fontface = "bold",
      color = "grey10"
    ) +
    scale_fill_gradient2(
      low = "#2166AC",
      mid = "#F7F7F7",
      high = "#B2182B",
      midpoint = 0,
      limits = c(-delta_lim, delta_lim),
      oob = scales::squish,
      name = "Late - early\nchange"
    ) +
    scale_x_discrete(
      labels = domain_label_short,
      drop = FALSE
    ) +
    labs(
      title = "C  Cancer-specific domain-level temporal change",
      subtitle = paste0(late_window, " minus ", early_window),
      x = NULL,
      y = NULL
    ) +
    theme_minimal(base_size = 12) +
    fig5_base_theme +
    theme(
      axis.text.x = element_text(angle = 45, hjust = 1, face = "bold", size = 11),
      axis.text.y = element_text(face = "bold", size = 11),
      panel.grid = element_blank(),
      legend.position = "right",
      legend.title = element_text(face = "bold", size = 11),
      legend.text = element_text(face = "bold", size = 11),
      plot.margin = margin(4, 8, 6, 4, unit = "pt")
    )
  
} else {
  
  p_fig5C <- ggplot() +
    annotate(
      "text",
      x = 0,
      y = 0,
      label = "Insufficient data for\n12-24 m vs 0-3 m comparison",
      size = 5,
      fontface = "bold"
    ) +
    labs(
      title = "C  Cancer-specific domain-level temporal change",
      x = NULL,
      y = NULL
    ) +
    theme_void() +
    fig5_base_theme
}

# =========================================================
# 6D. Panel D: cancer burden trajectories
# =========================================================

p_fig5D <- fig5_burden_trajectory_plot_data %>%
  ggplot(
    aes(
      x = time_mid_month,
      y = mean_host_system_burden_plot,
      color = Primary_cancer_group,
      group = Primary_cancer_group
    )
  ) +
  geom_line(
    linewidth = 0.90,
    alpha = 0.92,
    na.rm = TRUE
  ) +
  geom_point(
    size = 2.1,
    alpha = 0.95,
    na.rm = TRUE
  ) +
  scale_color_viridis_d(
    option = "C",
    begin = 0.05,
    end = 0.90,
    name = "Cancer group"
  ) +
  scale_x_continuous(
    breaks = time_midpoint_map$time_mid_month,
    labels = as.character(time_midpoint_map$time_window),
    expand = expansion(mult = c(0.05, 0.08))
  ) +
  scale_y_continuous(
    expand = expansion(mult = c(0.05, 0.12))
  ) +
  labs(
    title = "D  Longitudinal host-system perturbation burden",
    x = NULL,
    y = "Mean absolute domain z-score"
  ) +
  theme_classic(base_size = 12) +
  fig5_base_theme +
  theme(
    axis.text.x = element_text(angle = 30, hjust = 1, face = "bold", size = 12),
    axis.text.y = element_text(face = "bold", size = 12),
    axis.title.y = element_text(face = "bold", size = 12),
    legend.position = "right",
    legend.text = element_text(face = "bold", size = 11),
    legend.title = element_text(face = "bold", size = 10),
    plot.margin = margin(4, 8, 6, 4, unit = "pt")
  )

# =========================================================
# 6E. Panel E: representative marker trajectories
# =========================================================

p_fig5E <- fig5_marker_trajectory %>%
  ggplot(
    aes(
      x = time_mid_month,
      y = mean_marker_z_plot,
      color = Primary_cancer_group,
      group = Primary_cancer_group
    )
  ) +
  geom_hline(
    yintercept = 0,
    color = "grey75",
    linewidth = 0.30,
    linetype = "dashed"
  ) +
  geom_line(
    linewidth = 0.75,
    alpha = 0.92,
    na.rm = TRUE
  ) +
  geom_point(
    size = 1.8,
    alpha = 0.95,
    na.rm = TRUE
  ) +
  scale_color_viridis_d(
    option = "C",
    begin = 0.05,
    end = 0.90,
    name = "Cancer group"
  ) +
  scale_x_continuous(
    breaks = time_midpoint_map$time_mid_month,
    labels = as.character(time_midpoint_map$time_window),
    expand = expansion(mult = c(0.06, 0.08))
  ) +
  facet_wrap(
    ~ Marker_clean,
    nrow = 1,
    scales = "free_y"
  ) +
  labs(
    title = "E  Representative marker-level trajectories",
    x = NULL,
    y = "Mean marker z-score"
  ) +
  theme_classic(base_size = 12) +
  fig5_base_theme +
  theme(
    axis.text.x = element_text(angle = 30, hjust = 1, face = "bold", size = 12),
    axis.text.y = element_text(face = "bold", size = 12),
    axis.title.y = element_text(face = "bold", size = 12),
    strip.background = element_rect(fill = "grey92", color = "grey80", linewidth = 0.3),
    strip.text = element_text(size = 12, face = "bold", color = "grey10"),
    legend.position = "bottom",
    legend.box = "horizontal",
    legend.text = element_text(face = "bold", size = 11),
    legend.title = element_text(face = "bold", size = 10),
    legend.margin = margin(t = -4, r = 0, b = 0, l = 0, unit = "pt"),
    legend.box.margin = margin(t = -6, r = 0, b = -4, l = 0, unit = "pt"),
    plot.margin = margin(4, 8, 4, 4, unit = "pt")
  ) +
  guides(
    color = guide_legend(
      nrow = 1,
      byrow = TRUE
    )
  )

# =========================================================
# 6F. Panel F: trajectory archetype centers
# =========================================================

archetype_labels_for_legend <- center_n_labels$Archetype_label_with_n[
  match(
    clean_archetype_levels,
    as.character(center_n_labels$Archetype_clean)
  )
]

p_fig5F <- center_plot_data %>%
  ggplot(
    aes(
      x = time_mid_month,
      y = center_value,
      color = Archetype_clean,
      group = Archetype_clean
    )
  ) +
  geom_hline(
    yintercept = 0,
    linetype = "dashed",
    linewidth = 0.35,
    color = "grey60"
  ) +
  geom_line(
    linewidth = 1.15
  ) +
  geom_point(
    aes(fill = Archetype_clean),
    size = 2.7,
    shape = 21,
    color = "white",
    stroke = 0.35
  ) +
  scale_color_manual(
    values = clean_archetype_palette,
    name = "Trajectory\narchetype",
    labels = archetype_labels_for_legend
  ) +
  scale_fill_manual(
    values = clean_archetype_palette,
    guide = "none"
  ) +
  scale_x_continuous(
    breaks = time_midpoint_map$time_mid_month,
    labels = c("0-3", "3-6", "6-12", "12-24"),
    expand = expansion(mult = c(0.06, 0.08))
  ) +
  labs(
    title = "F  Longitudinal trajectory archetypes",
    x = "Months from baseline",
    y = "Mean domain score"
  ) +
  theme_classic(base_size = 12) +
  fig5_base_theme +
  theme(
    axis.text.x = element_text(size = 12, face = "bold", angle = 30, hjust = 1),
    axis.text.y = element_text(size = 12, face = "bold"),
    axis.title.x = element_text(size = 12, face = "bold"),
    axis.title.y = element_text(size = 12, face = "bold"),
    legend.position = "right",
    legend.title = element_text(size = 10, face = "bold"),
    legend.text = element_text(size = 10, face = "bold"),
    panel.grid.major.y = element_line(color = "grey90", linewidth = 0.25),
    plot.margin = margin(4, 8, 6, 4, unit = "pt")
  )

# =========================================================
# 6G. Panel G: cancer-domain archetype map
# =========================================================

p_fig5G <- archetype_assignment_matrix %>%
  ggplot(
    aes(
      x = Domain,
      y = Primary_cancer_group,
      fill = Archetype_clean
    )
  ) +
  geom_tile(
    color = "white",
    linewidth = 0.45,
    width = 0.96,
    height = 0.96
  ) +
  scale_fill_manual(
    values = clean_archetype_palette,
    name = "Trajectory\narchetype",
    drop = FALSE
  ) +
  scale_x_discrete(
    labels = domain_label_short,
    drop = FALSE
  ) +
  labs(
    title = "G  Cancer-domain trajectory archetype map",
    x = NULL,
    y = NULL
  ) +
  theme_minimal(base_size = 12) +
  fig5_base_theme +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1, size = 10, face = "bold"),
    axis.text.y = element_text(size = 10, face = "bold"),
    panel.grid = element_blank(),
    legend.position = "right",
    legend.title = element_text(size = 10, face = "bold"),
    legend.text = element_text(size = 10, face = "bold"),
    plot.margin = margin(4, 8, 6, 4, unit = "pt")
  )

# =========================================================
# 7. Combine Figure 5
# =========================================================

fig5_row1 <- cowplot::plot_grid(
  p_fig5A,
  p_fig5B,
  nrow = 1,
  rel_widths = c(0.85, 1.38),
  align = "h",
  axis = "tb"
)

fig5_row2 <- cowplot::plot_grid(
  p_fig5C,
  p_fig5D,
  nrow = 1,
  rel_widths = c(1.35, 1.00),
  align = "h",
  axis = "tb"
)

fig5_row3 <- p_fig5E

fig5_row4 <- cowplot::plot_grid(
  p_fig5F,
  p_fig5G,
  nrow = 1,
  rel_widths = c(1.15, 1.55),
  align = "h",
  axis = "tb"
)

fig5_final_with_archetypes <- cowplot::plot_grid(
  fig5_row1,
  fig5_row2,
  fig5_row3,
  fig5_row4,
  ncol = 1,
  rel_heights = c(0.80, 1.18, 0.85, 1.25),
  align = "v",
  axis = "lr"
)

print(fig5_final_with_archetypes)

# =========================================================
# 8. Save Figure 5
# =========================================================

ggsave(
  filename = out_file,
  plot = fig5_final_with_archetypes,
  width = 12,
  height = 13,
  dpi = 300,
  bg = "white",
  limitsize = FALSE
)

cat("\n=========================================================\n")
cat("Figure 5 reproduced successfully.\n")
cat("Output file:\n")
cat("  ", out_file, "\n", sep = "")
cat("=========================================================\n")











