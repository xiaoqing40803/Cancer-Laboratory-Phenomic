
# =========================================================
# SupplementaryFigure14_code.R
#
# Supplementary Figure 14:
# Marker-level longitudinal trajectories beyond representative markers
#
# Expected input:
#   SupplementaryFigure14_data.rds
#
# Expected output:
#   SupplementaryFigure14_reproduced.png
# =========================================================

packages <- c(
  "dplyr",
  "tidyr",
  "ggplot2",
  "forcats",
  "stringr",
  "scales",
  "cowplot",
  "grid",
  "tibble",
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

data_file <- "SupplementaryFigure14_data.rds"

if (!file.exists(data_file)) {
  stop("SupplementaryFigure14_data.rds was not found in the working directory.")
}

sfig14 <- readRDS(data_file)

required_elements <- c(
  "marker_time_trajectories",
  "marker_early_late_changes",
  "marker_heatmap",
  "marker_order_heatmap",
  "top_increasing_markers",
  "top_decreasing_markers",
  "cancer_marker_shift_panel",
  "plot_constants"
)

missing_elements <- setdiff(required_elements, names(sfig14))

if (length(missing_elements) > 0) {
  stop(
    "SupplementaryFigure14_data.rds is missing required elements: ",
    paste(missing_elements, collapse = ", ")
  )
}

marker_time_s14 <- sfig14$marker_time_trajectories
marker_early_late_s14 <- sfig14$marker_early_late_changes
marker_heatmap_s14 <- sfig14$marker_heatmap
marker_order_heatmap_s14 <- sfig14$marker_order_heatmap
top_increasing_s14 <- sfig14$top_increasing_markers
top_decreasing_s14 <- sfig14$top_decreasing_markers
cancer_marker_shift_panel_s14 <- sfig14$cancer_marker_shift_panel

plot_constants <- sfig14$plot_constants

time_levels_s14 <- plot_constants$time_levels
early_window_s14 <- plot_constants$early_window
late_window_s14 <- plot_constants$late_window
domain_levels_s14 <- plot_constants$domain_levels
domain_palette_s14 <- plot_constants$domain_palette
change_limit_s14 <- plot_constants$change_limit
cancer_shift_limit_s14 <- plot_constants$cancer_shift_limit

out_file <- "SupplementaryFigure14_reproduced.png"

# ---------------------------------------------------------
# Helpers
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

wrap_label_s14 <- function(x, width = 18) {
  stringr::str_wrap(as.character(x), width = width)
}

# ---------------------------------------------------------
# Column checks
# ---------------------------------------------------------

check_cols(
  marker_time_s14,
  c("Marker", "Domain", "time_window", "time_index", "mean_score", "is_representative_fig5e"),
  "marker_time_trajectories"
)

check_cols(
  marker_early_late_s14,
  c("Marker", "Domain", "early_score", "late_score", "late_minus_early", "abs_change"),
  "marker_early_late_changes"
)

check_cols(
  marker_heatmap_s14,
  c("Marker", "Domain", "late_minus_early", "marker_order", "Marker_label"),
  "marker_heatmap"
)

check_cols(
  top_increasing_s14,
  c("Marker", "Marker_label", "Domain", "late_minus_early"),
  "top_increasing_markers"
)

check_cols(
  top_decreasing_s14,
  c("Marker", "Marker_label", "Domain", "late_minus_early"),
  "top_decreasing_markers"
)

# ---------------------------------------------------------
# Harmonize types and factors
# ---------------------------------------------------------

marker_time_s14 <- marker_time_s14 %>%
  mutate(
    Marker = as.character(Marker),
    Domain = factor(as.character(Domain), levels = domain_levels_s14),
    time_window = factor(as.character(time_window), levels = time_levels_s14),
    time_index = as.integer(time_index),
    mean_score = as.numeric(mean_score),
    is_representative_fig5e = as.logical(is_representative_fig5e)
  )

marker_early_late_s14 <- marker_early_late_s14 %>%
  mutate(
    Marker = as.character(Marker),
    Domain = factor(as.character(Domain), levels = domain_levels_s14),
    early_score = as.numeric(early_score),
    late_score = as.numeric(late_score),
    late_minus_early = as.numeric(late_minus_early),
    abs_change = as.numeric(abs_change),
    is_representative_fig5e = as.logical(is_representative_fig5e)
  )

marker_heatmap_s14 <- marker_heatmap_s14 %>%
  mutate(
    Marker = as.character(Marker),
    Domain = factor(as.character(Domain), levels = domain_levels_s14),
    late_minus_early = as.numeric(late_minus_early),
    marker_order = as.integer(marker_order),
    Marker_label = as.character(Marker_label)
  )

marker_order_heatmap_s14 <- marker_order_heatmap_s14 %>%
  mutate(
    Marker = as.character(Marker),
    Domain = as.character(Domain),
    marker_order = as.integer(marker_order)
  ) %>%
  arrange(marker_order)

marker_heatmap_s14 <- marker_heatmap_s14 %>%
  mutate(
    Marker_ordered = factor(
      paste(Marker, Domain, sep = " | "),
      levels = paste(marker_order_heatmap_s14$Marker, marker_order_heatmap_s14$Domain, sep = " | ")
    )
  )

top_increasing_s14 <- top_increasing_s14 %>%
  mutate(
    Marker_label = forcats::fct_reorder(
      wrap_label_s14(Marker, 18),
      as.numeric(late_minus_early)
    ),
    Domain = factor(as.character(Domain), levels = domain_levels_s14),
    late_minus_early = as.numeric(late_minus_early)
  )

top_decreasing_s14 <- top_decreasing_s14 %>%
  mutate(
    Marker_label = forcats::fct_reorder(
      wrap_label_s14(Marker, 18),
      -as.numeric(late_minus_early)
    ),
    Domain = factor(as.character(Domain), levels = domain_levels_s14),
    late_minus_early = as.numeric(late_minus_early)
  )

cancer_marker_shift_panel_s14 <- cancer_marker_shift_panel_s14 %>%
  mutate(
    Cancer_group = as.character(Cancer_group),
    Marker = as.character(Marker),
    Domain = as.character(Domain),
    early_score = as.numeric(early_score),
    late_score = as.numeric(late_score),
    early_n = as.integer(early_n),
    late_n = as.integer(late_n),
    late_minus_early = as.numeric(late_minus_early),
    abs_change = as.numeric(abs_change)
  )

# ---------------------------------------------------------
# Panel A label data
# ---------------------------------------------------------

label_n_A_s14 <- min(12, nrow(marker_early_late_s14))

if (label_n_A_s14 > 0) {
  label_markers_A_s14 <- marker_early_late_s14 %>%
    arrange(desc(abs_change)) %>%
    slice_head(n = label_n_A_s14) %>%
    pull(Marker)
} else {
  label_markers_A_s14 <- character(0)
}

marker_time_for_labels_s14 <- marker_time_s14 %>%
  filter(
    Marker %in% label_markers_A_s14,
    time_window == late_window_s14
  ) %>%
  left_join(
    marker_early_late_s14 %>%
      select(Marker, Domain, abs_change, late_minus_early),
    by = c("Marker", "Domain")
  ) %>%
  group_by(Marker, Domain) %>%
  slice_max(abs_change, n = 1, with_ties = FALSE) %>%
  ungroup()

# ---------------------------------------------------------
# Theme
# ---------------------------------------------------------

s14_base_theme <- theme(
  plot.title = element_text(face = "bold", size = 12, hjust = 0),
  plot.subtitle = element_text(size = 9, color = "grey30", hjust = 0),
  axis.title = element_text(face = "bold", size = 10),
  axis.text = element_text(size = 8, color = "black"),
  legend.title = element_text(face = "bold", size = 9),
  legend.text = element_text(size = 8),
  strip.text = element_text(face = "bold", size = 8.5),
  panel.grid.minor = element_blank()
)

# =========================================================
# Panel A
# =========================================================

p_s14A <- ggplot(
  marker_time_s14,
  aes(
    x = time_window,
    y = mean_score,
    group = Marker
  )
) +
  geom_hline(
    yintercept = 0,
    color = "grey80",
    linewidth = 0.3
  ) +
  geom_line(
    aes(color = Domain),
    alpha = 0.28,
    linewidth = 0.45
  ) +
  geom_point(
    aes(color = Domain),
    alpha = 0.32,
    size = 0.85
  ) +
  geom_line(
    data = marker_time_s14 %>% filter(is_representative_fig5e),
    aes(color = Domain),
    linewidth = 1.1,
    alpha = 0.95
  ) +
  geom_point(
    data = marker_time_s14 %>% filter(is_representative_fig5e),
    aes(color = Domain),
    size = 1.8,
    alpha = 0.95
  ) +
  ggrepel::geom_text_repel(
    data = marker_time_for_labels_s14,
    aes(
      label = Marker,
      color = Domain
    ),
    size = 2.7,
    max.overlaps = 40,
    min.segment.length = 0,
    segment.color = "grey70",
    box.padding = 0.25,
    point.padding = 0.1,
    show.legend = FALSE
  ) +
  facet_wrap(
    ~ Domain,
    scales = "free_y",
    ncol = 4
  ) +
  scale_color_manual(
    values = domain_palette_s14,
    name = "Domain"
  ) +
  labs(
    title = "A  Extended marker trajectories by domain",
    x = NULL,
    y = "Mean standardized marker value"
  ) +
  theme_classic(base_size = 11) +
  s14_base_theme +
  theme(
    axis.text.x = element_text(angle = 30, hjust = 1),
    legend.position = "none",
    plot.margin = margin(5, 5, 5, 5, unit = "pt")
  )

# =========================================================
# Panel B
# =========================================================

p_s14B <- ggplot(
  marker_heatmap_s14,
  aes(
    x = "Late - early",
    y = Marker_ordered,
    fill = late_minus_early
  )
) +
  geom_tile(
    color = "white",
    linewidth = 0.15
  ) +
  facet_grid(
    Domain ~ .,
    scales = "free_y",
    space = "free_y"
  ) +
  scale_fill_gradient2(
    low = "#2166AC",
    mid = "white",
    high = "#B2182B",
    midpoint = 0,
    limits = c(-change_limit_s14, change_limit_s14),
    oob = scales::squish,
    name = paste0(late_window_s14, "\nminus\n", early_window_s14)
  ) +
  labs(
    title = "B  Heatmap of late-early marker changes",
    x = NULL,
    y = NULL
  ) +
  theme_classic(base_size = 11) +
  s14_base_theme +
  theme(
    axis.text.x = element_text(face = "bold"),
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    strip.text.y = element_text(angle = 0, face = "bold", size = 7.5),
    legend.position = "right",
    plot.margin = margin(5, 5, 5, 5, unit = "pt")
  )

# =========================================================
# Panel C
# =========================================================

p_s14C <- ggplot(
  top_increasing_s14,
  aes(
    x = late_minus_early,
    y = Marker_label,
    fill = Domain
  )
) +
  geom_col(
    width = 0.72,
    color = "white",
    linewidth = 0.25
  ) +
  geom_text(
    aes(label = scales::number(late_minus_early, accuracy = 0.01)),
    hjust = -0.12,
    size = 2.9
  ) +
  scale_fill_manual(
    values = domain_palette_s14,
    name = "Domain"
  ) +
  scale_x_continuous(
    expand = expansion(mult = c(0, 0.18))
  ) +
  labs(
    title = "C  Top increasing markers",
    x = "Late-early standardized change",
    y = NULL
  ) +
  theme_classic(base_size = 11) +
  s14_base_theme +
  theme(
    legend.position = "none",
    axis.text.y = element_text(face = "bold"),
    plot.margin = margin(5, 5, 5, 5, unit = "pt")
  )

# =========================================================
# Panel D
# =========================================================

p_s14D <- ggplot(
  top_decreasing_s14,
  aes(
    x = late_minus_early,
    y = Marker_label,
    fill = Domain
  )
) +
  geom_col(
    width = 0.72,
    color = "white",
    linewidth = 0.25
  ) +
  geom_text(
    aes(label = scales::number(late_minus_early, accuracy = 0.01)),
    hjust = 1.08,
    size = 2.9,
    color = "white"
  ) +
  scale_fill_manual(
    values = domain_palette_s14,
    name = "Domain"
  ) +
  scale_x_continuous(
    expand = expansion(mult = c(0.18, 0.04))
  ) +
  labs(
    title = "D  Top decreasing markers",
    x = "Late-early standardized change",
    y = NULL
  ) +
  theme_classic(base_size = 11) +
  s14_base_theme +
  theme(
    legend.position = "none",
    axis.text.y = element_text(face = "bold"),
    plot.margin = margin(5, 5, 5, 5, unit = "pt")
  )

# =========================================================
# Panel E
# =========================================================

if (nrow(cancer_marker_shift_panel_s14) == 0) {
  p_s14E <- ggplot() +
    annotate(
      "text",
      x = 0,
      y = 0,
      label = "Insufficient cancer-specific marker trajectories after filtering",
      size = 5,
      fontface = "bold"
    ) +
    labs(
      title = "E  Cancer-specific marker temporal shifts",
      x = NULL,
      y = NULL
    ) +
    theme_void() +
    s14_base_theme
} else {
  cancer_order_s14 <- cancer_marker_shift_panel_s14 %>%
    dplyr::group_by(Cancer_group) %>%
    dplyr::summarise(
      mean_abs_change = mean(abs_change, na.rm = TRUE),
      n_pairs = dplyr::n(),
      .groups = "drop"
    ) %>%
    arrange(desc(mean_abs_change), desc(n_pairs)) %>%
    slice_head(n = min(14, nrow(.))) %>%
    pull(Cancer_group)
  
  marker_order_E_s14 <- cancer_marker_shift_panel_s14 %>%
    dplyr::group_by(Marker) %>%
    dplyr::summarise(
      global_mean_change = mean(late_minus_early, na.rm = TRUE),
      global_abs_change = mean(abs_change, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    arrange(desc(global_abs_change)) %>%
    pull(Marker)
  
  cancer_marker_shift_panel_s14 <- cancer_marker_shift_panel_s14 %>%
    filter(Cancer_group %in% cancer_order_s14) %>%
    mutate(
      Cancer_group = factor(Cancer_group, levels = rev(cancer_order_s14)),
      Marker = factor(Marker, levels = marker_order_E_s14)
    )
  
  if (!is.finite(cancer_shift_limit_s14)) {
    cancer_shift_limit_s14 <- max(abs(cancer_marker_shift_panel_s14$late_minus_early), na.rm = TRUE)
    cancer_shift_limit_s14 <- max(0.25, min(2.5, cancer_shift_limit_s14))
  }
  
  p_s14E <- ggplot(
    cancer_marker_shift_panel_s14,
    aes(
      x = Marker,
      y = Cancer_group,
      fill = late_minus_early
    )
  ) +
    geom_tile(
      color = "white",
      linewidth = 0.25
    ) +
    geom_point(
      aes(size = pmin(early_n, late_n)),
      shape = 21,
      color = "grey25",
      stroke = 0.15,
      alpha = 0.55
    ) +
    scale_fill_gradient2(
      low = "#2166AC",
      mid = "white",
      high = "#B2182B",
      midpoint = 0,
      limits = c(-cancer_shift_limit_s14, cancer_shift_limit_s14),
      oob = scales::squish,
      name = paste0(late_window_s14, "\nminus\n", early_window_s14)
    ) +
    scale_size_continuous(
      range = c(0.8, 4.0),
      breaks = scales::pretty_breaks(n = 3),
      name = "Min patients\nearly/late"
    ) +
    labs(
      title = "E  Cancer-specific marker temporal shifts",
      x = NULL,
      y = NULL
    ) +
    theme_classic(base_size = 11) +
    s14_base_theme +
    theme(
      axis.text.x = element_text(angle = 30, hjust = 1, face = "bold"),
      axis.text.y = element_text(face = "bold"),
      legend.position = "right",
      legend.title = element_blank(),
      legend.key.height = unit(0.25, "cm"),
      plot.margin = margin(5, 5, 5, 5, unit = "pt")
    )
}

# =========================================================
# Combine panels
# =========================================================

s14_top <- cowplot::plot_grid(
  p_s14A,
  p_s14B,
  nrow = 1,
  rel_widths = c(1.45, 0.80),
  align = "none"
)

s14_middle <- cowplot::plot_grid(
  p_s14C,
  p_s14D,
  nrow = 1,
  rel_widths = c(1, 1),
  align = "none"
)

sfig14_final <- cowplot::plot_grid(
  s14_top,
  s14_middle,
  p_s14E,
  ncol = 1,
  rel_heights = c(1.55, 0.75, 0.95),
  align = "none"
)

#print(sfig14_final)

ggsave(
  filename = out_file,
  plot = sfig14_final,
  width = 12,
  height = 11,
  dpi = 300,
  bg = "white",
  limitsize = FALSE
)

cat("\n=========================================================\n")
cat("Supplementary Figure 14 reproduced successfully.\n")
cat("Output file:\n")
cat("  ", out_file, "\n", sep = "")
cat("=========================================================\n")














