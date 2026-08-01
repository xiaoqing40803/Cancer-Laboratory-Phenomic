
# =========================================================
# SupplementaryFigure12_code.R
#
# Supplementary Figure 12:
# Biological-aging marker subset overlap
#
# Expected input:
#   SupplementaryFigure12_data.rds
#
# Expected output:
#   SupplementaryFigure12_reproduced.png
# =========================================================

packages <- c(
  "dplyr",
  "tidyr",
  "ggplot2",
  "forcats",
  "stringr",
  "scales",
  "grid",
  "purrr",
  "tibble",
  "cowplot",
  "RColorBrewer"
)

invisible(
  lapply(packages, function(pkg) {
    if (!requireNamespace(pkg, quietly = TRUE)) {
      install.packages(pkg)
    }
    library(pkg, character.only = TRUE)
  })
)

data_file <- "SupplementaryFigure12_data.rds"

if (!file.exists(data_file)) {
  stop("SupplementaryFigure12_data.rds was not found in the working directory.")
}

sfig12 <- readRDS(data_file)

required_elements <- c(
  "marker_set_membership",
  "membership_heatmap",
  "intersection_table",
  "intersection_membership",
  "intersection_bar",
  "patient_aging_burden_plot",
  "cancer_aging_summary",
  "marker_burden_ranking",
  "marker_burden_ranking_plot",
  "plot_constants"
)

missing_elements <- setdiff(required_elements, names(sfig12))

if (length(missing_elements) > 0) {
  stop(
    "SupplementaryFigure12_data.rds is missing required elements: ",
    paste(missing_elements, collapse = ", ")
  )
}

marker_set_membership_s12 <- sfig12$marker_set_membership
membership_heatmap_s12 <- sfig12$membership_heatmap
intersection_table_s12 <- sfig12$intersection_table
intersection_membership_s12 <- sfig12$intersection_membership
intersection_bar_s12 <- sfig12$intersection_bar
patient_aging_burden_s12 <- sfig12$patient_aging_burden_plot
cancer_aging_summary_s12 <- sfig12$cancer_aging_summary
marker_burden_ranking_s12 <- sfig12$marker_burden_ranking
marker_burden_ranking_plot_s12 <- sfig12$marker_burden_ranking_plot

plot_constants <- sfig12$plot_constants

aging_set_order_s12 <- plot_constants$aging_set_order
cancer_order_by_aging_s12 <- plot_constants$cancer_order_by_aging
cancer_palette_s12 <- plot_constants$cancer_palette
domain_palette_s12 <- plot_constants$domain_palette

out_file <- "SupplementaryFigure12_reproduced.png"

# ---------------------------------------------------------
# Column checks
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
  intersection_bar_s12,
  c("intersection_id", "n_markers"),
  "intersection_bar"
)

check_cols(
  intersection_membership_s12,
  c("intersection_id", "Aging_set", "member"),
  "intersection_membership"
)

check_cols(
  membership_heatmap_s12,
  c("Marker", "Aging_set", "member"),
  "membership_heatmap"
)

check_cols(
  patient_aging_burden_s12,
  c("Cancer_group_plot", "aging_overlap_burden"),
  "patient_aging_burden_plot"
)

check_cols(
  marker_burden_ranking_plot_s12,
  c("Marker", "Domain", "mean_marker_burden", "n_patients", "n_sets"),
  "marker_burden_ranking_plot"
)

# ---------------------------------------------------------
# Harmonize types
# ---------------------------------------------------------

intersection_bar_s12 <- intersection_bar_s12 %>%
  mutate(
    intersection_id = factor(
      as.character(intersection_id),
      levels = as.character(intersection_id)
    ),
    n_markers = as.integer(n_markers)
  )

intersection_membership_s12 <- intersection_membership_s12 %>%
  mutate(
    intersection_id = factor(
      as.character(intersection_id),
      levels = levels(intersection_bar_s12$intersection_id)
    ),
    Aging_set = factor(
      as.character(Aging_set),
      levels = rev(aging_set_order_s12)
    ),
    member = as.integer(member)
  )

membership_heatmap_s12 <- membership_heatmap_s12 %>%
  mutate(
    Marker = as.character(Marker),
    Aging_set = factor(
      as.character(Aging_set),
      levels = aging_set_order_s12
    ),
    member = as.integer(member)
  )

marker_order_s12 <- membership_heatmap_s12 %>%
  distinct(Marker, n_sets, mean_marker_burden) %>%
  arrange(desc(n_sets), desc(mean_marker_burden), Marker) %>%
  pull(Marker)

membership_heatmap_s12 <- membership_heatmap_s12 %>%
  mutate(
    Marker = factor(
      Marker,
      levels = rev(marker_order_s12)
    )
  )

patient_aging_burden_s12 <- patient_aging_burden_s12 %>%
  mutate(
    Cancer_group_plot = factor(
      as.character(Cancer_group_plot),
      levels = cancer_order_by_aging_s12
    ),
    aging_overlap_burden = as.numeric(aging_overlap_burden)
  )

marker_burden_ranking_plot_s12 <- marker_burden_ranking_plot_s12 %>%
  mutate(
    Marker = forcats::fct_reorder(
      as.character(Marker),
      as.numeric(mean_marker_burden)
    ),
    Domain = as.character(Domain),
    mean_marker_burden = as.numeric(mean_marker_burden),
    n_patients = as.integer(n_patients),
    n_sets = as.integer(n_sets)
  )

# ---------------------------------------------------------
# Theme
# ---------------------------------------------------------

base_theme_s12 <- theme(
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

# =========================================================
# Panel A: UpSet-like intersection plot
# =========================================================

p_s12A_bar <- ggplot(
  intersection_bar_s12,
  aes(
    x = intersection_id,
    y = n_markers
  )
) +
  geom_col(
    fill = "#3B4CC0",
    width = 0.70,
    alpha = 0.90
  ) +
  geom_text(
    aes(label = n_markers),
    vjust = -0.25,
    size = 3.2,
    fontface = "bold",
    color = "grey15"
  ) +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.20))
  ) +
  labs(
    title = "A  Aging-marker subset overlap",
    x = NULL,
    y = "Markers"
  ) +
  theme_classic(base_size = 12) +
  base_theme_s12 +
  theme(
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank(),
    plot.margin = margin(5, 5, 0, 5, unit = "pt")
  )

p_s12A_matrix <- ggplot(
  intersection_membership_s12,
  aes(
    x = intersection_id,
    y = Aging_set
  )
) +
  geom_point(
    aes(fill = factor(member)),
    shape = 21,
    size = 3.8,
    color = "grey35",
    stroke = 0.25
  ) +
  scale_fill_manual(
    values = c(
      "0" = "white",
      "1" = "#D73027"
    ),
    guide = "none"
  ) +
  labs(
    x = "Intersection",
    y = NULL
  ) +
  theme_classic(base_size = 12) +
  base_theme_s12 +
  theme(
    axis.text.x = element_text(
      size = 11,
      face = "bold"
    ),
    axis.text.y = element_text(
      size = 11,
      face = "bold"
    ),
    plot.title = element_blank(),
    plot.margin = margin(0, 5, 5, 5, unit = "pt")
  )

p_s12A <- cowplot::plot_grid(
  p_s12A_bar,
  p_s12A_matrix,
  ncol = 1,
  rel_heights = c(0.62, 0.38),
  align = "none"
)

# =========================================================
# Panel B: Marker-by-set membership matrix
# =========================================================

p_s12B <- ggplot(
  membership_heatmap_s12,
  aes(
    x = Aging_set,
    y = Marker,
    fill = factor(member)
  )
) +
  geom_tile(
    color = "white",
    linewidth = 0.35
  ) +
  scale_fill_manual(
    values = c(
      "0" = "grey94",
      "1" = "#D73027"
    ),
    labels = c(
      "0" = "No",
      "1" = "Yes"
    ),
    name = "Included"
  ) +
  labs(
    title = "B  Marker membership across aging frameworks",
    x = NULL,
    y = NULL
  ) +
  theme_classic(base_size = 12) +
  base_theme_s12 +
  theme(
    axis.text.x = element_text(
      angle = 35,
      hjust = 1,
      vjust = 1,
      size = 11,
      face = "bold"
    ),
    axis.text.y = element_text(
      size = 11,
      face = "bold"
    ),
    legend.position = "right",
    plot.margin = margin(5, 5, 5, 8, unit = "pt")
  )

# =========================================================
# Panel C: Aging-overlap burden by cancer group
# =========================================================

p_s12C <- ggplot(
  patient_aging_burden_s12,
  aes(
    x = Cancer_group_plot,
    y = aging_overlap_burden,
    fill = Cancer_group_plot
  )
) +
  geom_boxplot(
    width = 0.65,
    outlier.shape = NA,
    alpha = 0.85,
    linewidth = 0.35
  ) +
  geom_jitter(
    aes(color = Cancer_group_plot),
    width = 0.18,
    size = 0.45,
    alpha = 0.30,
    stroke = 0,
    show.legend = FALSE
  ) +
  scale_fill_manual(
    values = cancer_palette_s12,
    guide = "none"
  ) +
  scale_color_manual(
    values = cancer_palette_s12,
    guide = "none"
  ) +
  labs(
    title = "C  Aging-overlap burden by cancer group",
    x = NULL,
    y = "Aging-overlap burden\nmean marker score"
  ) +
  theme_classic(base_size = 12) +
  base_theme_s12 +
  theme(
    axis.text.x = element_text(
      angle = 45,
      hjust = 1,
      vjust = 1,
      size = 12,
      face = "bold"
    ),
    plot.margin = margin(5, 8, 5, 5, unit = "pt")
  )

# =========================================================
# Panel D: Marker burden ranking
# =========================================================

p_s12D <- ggplot(
  marker_burden_ranking_plot_s12,
  aes(
    x = mean_marker_burden,
    y = Marker,
    fill = Domain
  )
) +
  geom_col(
    width = 0.70,
    alpha = 0.90
  ) +
  geom_text(
    aes(
      label = paste0(
        "n=",
        n_patients,
        ", sets=",
        n_sets
      )
    ),
    hjust = -0.05,
    size = 2.6,
    fontface = "bold",
    color = "grey25"
  ) +
  scale_fill_manual(
    values = domain_palette_s12,
    name = "Domain"
  ) +
  scale_x_continuous(
    expand = expansion(mult = c(0, 0.28))
  ) +
  labs(
    title = "D  Burden ranking of aging-overlap markers",
    x = "Mean marker score",
    y = NULL
  ) +
  theme_classic(base_size = 12) +
  base_theme_s12 +
  theme(
    axis.text.y = element_text(
      size = 11,
      face = "bold"
    ),
    legend.text = element_text(
      size = 8.5,
      face = "bold"
    ),
    legend.position = "right",
    plot.margin = margin(5, 5, 5, 8, unit = "pt")
  )

# =========================================================
# Combine Supplementary Figure 12
# =========================================================

s12_top <- cowplot::plot_grid(
  p_s12A,
  p_s12B,
  nrow = 1,
  rel_widths = c(1.05, 1.20),
  align = "none"
)

s12_bottom <- cowplot::plot_grid(
  p_s12C,
  p_s12D,
  nrow = 1,
  rel_widths = c(0.85, 1.40),
  align = "none"
)

s12_final <- cowplot::plot_grid(
  s12_top,
  s12_bottom,
  ncol = 1,
  rel_heights = c(1.00, 1.05),
  align = "none"
)

print(s12_final)

ggsave(
  filename = out_file,
  plot = s12_final,
  width = 12,
  height = 12,
  dpi = 300,
  bg = "white",
  limitsize = FALSE
)

cat("\n=========================================================\n")
cat("Supplementary Figure 12 reproduced successfully.\n")
cat("Output file:\n")
cat("  ", out_file, "\n", sep = "")
cat("=========================================================\n")












