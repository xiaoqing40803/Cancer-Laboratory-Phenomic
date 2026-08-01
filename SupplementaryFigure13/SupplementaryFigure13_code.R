
# =========================================================
# SupplementaryFigure13_code.R
#
# Supplementary Figure 13:
# Supporting analyses for trajectory archetypes of longitudinal
# host-system evolution
#
# Expected input:
#   SupplementaryFigure13_data.rds
#
# Expected output:
#   SupplementaryFigure13_reproduced.png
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
  "tibble"
)

invisible(
  lapply(packages, function(pkg) {
    if (!requireNamespace(pkg, quietly = TRUE)) {
      install.packages(pkg)
    }
    library(pkg, character.only = TRUE)
  })
)

data_file <- "SupplementaryFigure13_data.rds"

if (!file.exists(data_file)) {
  stop("SupplementaryFigure13_data.rds was not found in the working directory.")
}

sfig13 <- readRDS(data_file)

required_elements <- c(
  "cancer_domain_time_trajectories",
  "trajectory_archetype_assignments",
  "trajectory_long_clustered_rawscale",
  "trajectory_long_clustered_scaled",
  "archetype_summary_rawscale",
  "archetype_summary_scaled",
  "domain_composition",
  "domain_preference",
  "cancer_composition",
  "trajectory_heatmap",
  "trajectory_order",
  "clustering_sensitivity",
  "plot_constants"
)

missing_elements <- setdiff(required_elements, names(sfig13))

if (length(missing_elements) > 0) {
  stop(
    "SupplementaryFigure13_data.rds is missing required elements: ",
    paste(missing_elements, collapse = ", ")
  )
}

cancer_domain_time_s13 <- sfig13$cancer_domain_time_trajectories
trajectory_meta_s13 <- sfig13$trajectory_archetype_assignments
trajectory_long_clustered_s13 <- sfig13$trajectory_long_clustered_rawscale
trajectory_long_scaled_s13 <- sfig13$trajectory_long_clustered_scaled
archetype_summary_s13 <- sfig13$archetype_summary_rawscale
archetype_summary_scaled_s13 <- sfig13$archetype_summary_scaled
domain_composition_s13 <- sfig13$domain_composition
domain_preference_s13 <- sfig13$domain_preference
cancer_composition_s13 <- sfig13$cancer_composition
trajectory_heatmap_s13 <- sfig13$trajectory_heatmap
trajectory_order_s13 <- sfig13$trajectory_order
cluster_sensitivity_s13 <- sfig13$clustering_sensitivity

plot_constants <- sfig13$plot_constants

time_levels_s13 <- plot_constants$time_levels
domain_levels_s13 <- plot_constants$domain_levels
archetype_levels_s13 <- plot_constants$archetype_levels
domain_palette_s13 <- plot_constants$domain_palette

out_file <- "SupplementaryFigure13_reproduced.png"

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

# ---------------------------------------------------------
# Column checks
# ---------------------------------------------------------

check_cols(
  trajectory_long_scaled_s13,
  c("trajectory_id", "time_window", "time_index", "scaled_score", "Cancer_group", "Domain", "Archetype"),
  "trajectory_long_clustered_scaled"
)

check_cols(
  archetype_summary_scaled_s13,
  c("Archetype", "time_window", "time_index", "mean_scaled_score"),
  "archetype_summary_scaled"
)

check_cols(
  domain_composition_s13,
  c("Archetype", "Domain", "trajectory_count", "proportion"),
  "domain_composition"
)

check_cols(
  domain_preference_s13,
  c("Archetype", "Domain", "observed", "log2_observed_expected"),
  "domain_preference"
)

check_cols(
  cancer_composition_s13,
  c("Archetype", "Cancer_group", "trajectory_count"),
  "cancer_composition"
)

check_cols(
  trajectory_heatmap_s13,
  c("trajectory_id", "time_window", "time_index", "scaled_score", "Archetype", "trajectory_order"),
  "trajectory_heatmap"
)

# ---------------------------------------------------------
# Harmonize factors
# ---------------------------------------------------------

trajectory_long_scaled_s13 <- trajectory_long_scaled_s13 %>%
  mutate(
    time_window = factor(as.character(time_window), levels = time_levels_s13),
    time_index = as.integer(time_index),
    scaled_score = as.numeric(scaled_score),
    Cancer_group = as.character(Cancer_group),
    Domain = as.character(Domain),
    Archetype = factor(as.character(Archetype), levels = archetype_levels_s13),
    trajectory_id = as.character(trajectory_id)
  )

archetype_summary_scaled_s13 <- archetype_summary_scaled_s13 %>%
  mutate(
    time_window = factor(as.character(time_window), levels = time_levels_s13),
    time_index = as.integer(time_index),
    mean_scaled_score = as.numeric(mean_scaled_score),
    Archetype = factor(as.character(Archetype), levels = archetype_levels_s13)
  )

domain_composition_s13 <- domain_composition_s13 %>%
  mutate(
    Archetype = factor(as.character(Archetype), levels = archetype_levels_s13),
    Domain = as.character(Domain),
    trajectory_count = as.integer(trajectory_count),
    proportion = as.numeric(proportion)
  )

domain_preference_s13 <- domain_preference_s13 %>%
  mutate(
    Archetype = factor(as.character(Archetype), levels = archetype_levels_s13),
    Domain = factor(as.character(Domain), levels = rev(domain_levels_s13)),
    observed = as.integer(observed),
    log2_observed_expected = as.numeric(log2_observed_expected),
    label_value = ifelse(
      abs(log2_observed_expected) >= 0.75 & observed > 0,
      as.character(observed),
      ""
    )
  )

cancer_composition_s13 <- cancer_composition_s13 %>%
  mutate(
    Archetype = factor(as.character(Archetype), levels = archetype_levels_s13),
    Cancer_group = forcats::fct_reorder(
      as.character(Cancer_group),
      trajectory_count,
      .fun = sum,
      .desc = TRUE
    ),
    trajectory_count = as.integer(trajectory_count)
  )

trajectory_heatmap_s13 <- trajectory_heatmap_s13 %>%
  mutate(
    trajectory_id = as.character(trajectory_id),
    time_window = factor(as.character(time_window), levels = time_levels_s13),
    time_index = as.integer(time_index),
    scaled_score = as.numeric(scaled_score),
    Archetype = factor(as.character(Archetype), levels = archetype_levels_s13),
    trajectory_order = as.integer(trajectory_order)
  )

trajectory_order_s13 <- trajectory_order_s13 %>%
  mutate(
    trajectory_id = as.character(trajectory_id),
    trajectory_order = as.integer(trajectory_order)
  ) %>%
  arrange(trajectory_order)

trajectory_heatmap_s13 <- trajectory_heatmap_s13 %>%
  mutate(
    trajectory_id_ordered = factor(
      trajectory_id,
      levels = trajectory_order_s13$trajectory_id
    )
  )

# ---------------------------------------------------------
# Theme
# ---------------------------------------------------------

s13_base_theme <- theme(
  plot.title = element_text(face = "bold", size = 12, hjust = 0),
  plot.subtitle = element_text(size = 11, color = "grey30", hjust = 0),
  axis.title = element_text(face = "bold", size = 11),
  axis.text = element_text(size = 10, color = "black"),
  legend.title = element_text(face = "bold", size = 10),
  legend.text = element_text(size = 9),
  strip.text = element_text(face = "bold", size = 11),
  panel.grid.minor = element_blank()
)

# =========================================================
# Panel A: Individual trajectories grouped by archetype
# =========================================================

p_s13A <- ggplot(
  trajectory_long_scaled_s13,
  aes(
    x = time_window,
    y = scaled_score,
    group = trajectory_id
  )
) +
  geom_line(
    aes(color = Domain),
    alpha = 0.22,
    linewidth = 0.45
  ) +
  geom_line(
    data = archetype_summary_scaled_s13,
    aes(
      x = time_window,
      y = mean_scaled_score,
      group = Archetype
    ),
    inherit.aes = FALSE,
    color = "black",
    linewidth = 1.15
  ) +
  geom_point(
    data = archetype_summary_scaled_s13,
    aes(
      x = time_window,
      y = mean_scaled_score
    ),
    inherit.aes = FALSE,
    color = "black",
    size = 1.7
  ) +
  facet_wrap(
    ~ Archetype,
    ncol = min(3, length(archetype_levels_s13)),
    scales = "free_y"
  ) +
  scale_color_manual(
    values = domain_palette_s13,
    name = "Domain"
  ) +
  labs(
    title = "A  Individual cancer-domain trajectories grouped by archetype",
    x = "Baseline-aligned follow-up window",
    y = "Shape-normalized trajectory score"
  ) +
  theme_classic(base_size = 11) +
  s13_base_theme +
  theme(
    axis.text.x = element_text(angle = 30, hjust = 1),
    legend.position = "none",
    legend.title = element_blank(),
    legend.text = element_text(size = 8, face = "bold"),
    plot.margin = margin(5, 5, 5, 5, unit = "pt")
  )

# =========================================================
# Panel B: Domain composition
# =========================================================

p_s13B <- ggplot(
  domain_composition_s13,
  aes(
    x = Archetype,
    y = proportion,
    fill = Domain
  )
) +
  geom_col(
    color = "white",
    linewidth = 0.2,
    width = 0.82
  ) +
  scale_fill_manual(
    values = domain_palette_s13,
    name = "Domain"
  ) +
  scale_y_continuous(
    labels = scales::percent_format(accuracy = 1),
    expand = expansion(mult = c(0, 0.04))
  ) +
  labs(
    title = "B  Domain composition of trajectory archetypes",
    x = NULL,
    y = "Trajectory proportion"
  ) +
  theme_classic(base_size = 11) +
  s13_base_theme +
  theme(
    axis.text.x = element_text(angle = 30, hjust = 1, face = "bold"),
    legend.position = "right",
    legend.title = element_blank(),
    legend.key.height = unit(0.25, "cm"),
    plot.margin = margin(5, 5, 5, 5, unit = "pt")
  )

# =========================================================
# Panel C: Domain preference
# =========================================================

p_s13C <- ggplot(
  domain_preference_s13,
  aes(
    x = Archetype,
    y = Domain,
    fill = log2_observed_expected
  )
) +
  geom_tile(
    color = "white",
    linewidth = 0.35
  ) +
  geom_text(
    aes(label = label_value),
    size = 2.6,
    fontface = "bold",
    color = "black"
  ) +
  scale_fill_gradient2(
    low = "#2166AC",
    mid = "white",
    high = "#B2182B",
    midpoint = 0,
    name = "log2\nobserved /\nexpected"
  ) +
  labs(
    title = "C  Domain preference for trajectory archetypes",
    x = NULL,
    y = NULL
  ) +
  theme_classic(base_size = 11) +
  s13_base_theme +
  theme(
    axis.text.x = element_text(angle = 30, hjust = 1, face = "bold"),
    axis.text.y = element_text(face = "bold"),
    legend.position = "right",
    legend.title = element_blank(),
    legend.key.height = unit(0.25, "cm"),
    plot.margin = margin(5, 5, 5, 5, unit = "pt")
  )

# =========================================================
# Panel D: Cancer-group composition
# =========================================================

p_s13D <- ggplot(
  cancer_composition_s13,
  aes(
    x = Archetype,
    y = trajectory_count,
    fill = Cancer_group
  )
) +
  geom_col(
    position = "stack",
    color = "white",
    linewidth = 0.15,
    width = 0.82
  ) +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.05))
  ) +
  labs(
    title = "D  Cancer-group composition of trajectory archetypes",
    x = NULL,
    y = "Number of cancer-domain trajectories",
    fill = "Cancer group"
  ) +
  theme_classic(base_size = 11) +
  s13_base_theme +
  theme(
    axis.text.x = element_text(angle = 30, hjust = 1, face = "bold"),
    axis.title.y = element_text(size = 10, face = "bold"),
    legend.position = "right",
    legend.title = element_blank(),
    legend.key.height = unit(0.25, "cm"),
    plot.margin = margin(5, 5, 5, 5, unit = "pt")
  )

# =========================================================
# Panel E: Full trajectory heatmap
# =========================================================

p_s13E <- ggplot(
  trajectory_heatmap_s13,
  aes(
    x = time_window,
    y = trajectory_id_ordered,
    fill = scaled_score
  )
) +
  geom_tile(
    color = "white",
    linewidth = 0.12
  ) +
  facet_grid(
    Archetype ~ .,
    scales = "free_y",
    space = "free_y"
  ) +
  scale_fill_gradient2(
    low = "#2166AC",
    mid = "white",
    high = "#B2182B",
    midpoint = 0,
    name = "Shape-\nnormalized\nscore"
  ) +
  labs(
    title = "E  Full cancer-domain trajectory map",
    x = NULL,
    y = NULL
  ) +
  theme_classic(base_size = 11) +
  s13_base_theme +
  theme(
    axis.text.x = element_text(angle = 30, hjust = 1),
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    strip.text.y = element_text(angle = 0, face = "bold", size = 8),
    legend.position = "right",
    plot.margin = margin(5, 5, 5, 5, unit = "pt")
  )

# =========================================================
# Combine panels
# =========================================================

s13_top <- cowplot::plot_grid(
  p_s13A,
  p_s13B,
  nrow = 1,
  rel_widths = c(1.55, 1.00),
  align = "none"
)

s13_middle <- cowplot::plot_grid(
  p_s13C,
  p_s13D,
  nrow = 1,
  rel_widths = c(1.00, 1.25),
  align = "none"
)

sfig13_final <- cowplot::plot_grid(
  s13_top,
  s13_middle,
  p_s13E,
  ncol = 1,
  rel_heights = c(1.05, 1.00, 1.25),
  align = "none"
)

print(sfig13_final)

ggsave(
  filename = out_file,
  plot = sfig13_final,
  width = 12,
  height = 10,
  dpi = 300,
  bg = "white",
  limitsize = FALSE
)

cat("\n=========================================================\n")
cat("Supplementary Figure 13 reproduced successfully.\n")
cat("Output file:\n")
cat("  ", out_file, "\n", sep = "")
cat("=========================================================\n")













