
# =========================================================
# Figure2_code.R
#
# Reviewer-facing reproducibility script for Figure 2.
#
# Required file in the same directory:
#   Figure2_data.rds
#
# This script reproduces Figure 2 from packaged,
# deidentified and aggregate source data.
#
# Outputs:
#   Figure2_reproduced.png
#   Figure2_reproduced.pdf
# =========================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(ggplot2)
  library(stringr)
  library(scales)
  library(viridis)
  library(cowplot)
  library(grid)
})

options(na.print = "NA")

# =========================================================
# 0. Locate package data
# =========================================================

fig2_dir <- getwd()
fig2_data_file <- file.path(fig2_dir, "Figure2_data.rds")

if (!file.exists(fig2_data_file)) {
  stop("Figure2_data.rds not found in current working directory.")
}

fig2_pkg <- readRDS(fig2_data_file)

required_objects <- c(
  "fig2_patient_scores_deidentified",
  "fig2_group_summary",
  "fig2_module_summary",
  "fig2_domain_centrality",
  "fig2_network_edges",
  "fig2_network_nodes",
  "group_order",
  "group_levels_y",
  "module_name_map"
)

missing_objects <- required_objects[
  !required_objects %in% names(fig2_pkg)
]

if (length(missing_objects) > 0) {
  stop(
    paste0(
      "Figure2_data.rds is missing required objects: ",
      paste(missing_objects, collapse = ", ")
    )
  )
}

fig2_patient_scores <- fig2_pkg$fig2_patient_scores_deidentified
fig2_group_summary <- fig2_pkg$fig2_group_summary
fig2_module_summary <- fig2_pkg$fig2_module_summary
fig2_domain_centrality <- fig2_pkg$fig2_domain_centrality
fig2_network_edges <- fig2_pkg$fig2_network_edges
fig2_network_nodes <- fig2_pkg$fig2_network_nodes

group_order <- fig2_pkg$group_order
group_levels_y <- fig2_pkg$group_levels_y
module_name_map <- fig2_pkg$module_name_map

# =========================================================
# 1. Validate package data
# =========================================================

required_patient_cols <- c(
  "Figure2_patient_id",
  "Primary_cancer_group",
  "Core_systemic_vulnerability_v2",
  "Extended_systemic_vulnerability_v2",
  "Hematopoietic_impairment_v2",
  "CBC_inflammatory_burden_v2",
  "Acute_inflammatory_burden_v2",
  "Coagulation_burden_v2",
  "Nutritional_depletion_v2",
  "LDH_burden_proxy_v2"
)

missing_patient_cols <- setdiff(
  required_patient_cols,
  colnames(fig2_patient_scores)
)

if (length(missing_patient_cols) > 0) {
  stop(
    paste0(
      "Patient score table is missing columns: ",
      paste(missing_patient_cols, collapse = ", ")
    )
  )
}

required_edge_cols <- c(
  "from",
  "to",
  "edge_weight",
  "edge_sign",
  "x_from",
  "y_from",
  "x_to",
  "y_to"
)

missing_edge_cols <- setdiff(
  required_edge_cols,
  colnames(fig2_network_edges)
)

if (length(missing_edge_cols) > 0) {
  stop(
    paste0(
      "Network edge table is missing columns: ",
      paste(missing_edge_cols, collapse = ", ")
    )
  )
}

required_node_cols <- c(
  "node_name",
  "label",
  "node_type",
  "raw_name",
  "node_size",
  "x",
  "y"
)

missing_node_cols <- setdiff(
  required_node_cols,
  colnames(fig2_network_nodes)
)

if (length(missing_node_cols) > 0) {
  stop(
    paste0(
      "Network node table is missing columns: ",
      paste(missing_node_cols, collapse = ", ")
    )
  )
}

required_domain_cols <- c(
  "Domain",
  "Domain_label",
  "domain_degree",
  "domain_strength"
)

missing_domain_cols <- setdiff(
  required_domain_cols,
  colnames(fig2_domain_centrality)
)

if (length(missing_domain_cols) > 0) {
  stop(
    paste0(
      "Domain centrality table is missing columns: ",
      paste(missing_domain_cols, collapse = ", ")
    )
  )
}

if (nrow(fig2_network_edges) != 40) {
  stop(
    paste0(
      "Expected 40 network edges, found ",
      nrow(fig2_network_edges)
    )
  )
}

if (sum(fig2_network_nodes$node_type == "Domain") != 9) {
  stop(
    paste0(
      "Expected 9 domain nodes, found ",
      sum(fig2_network_nodes$node_type == "Domain")
    )
  )
}

if (nrow(fig2_domain_centrality) != 9) {
  stop(
    paste0(
      "Expected 9 domain centrality rows, found ",
      nrow(fig2_domain_centrality)
    )
  )
}

# =========================================================
# 2. Prepare patient-level plotting data
# =========================================================

fig2_data <- fig2_patient_scores %>%
  dplyr::mutate(
    Cancer_group = factor(
      Primary_cancer_group,
      levels = group_order
    ),
    Cancer_group_y = factor(
      Primary_cancer_group,
      levels = group_levels_y
    ),
    Core_score = as.numeric(Core_systemic_vulnerability_v2),
    Extended_score = as.numeric(Extended_systemic_vulnerability_v2)
  )

# =========================================================
# 3. Common theme
# =========================================================

fig2_base_theme <- theme(
  plot.title = element_text(
    size = 13,
    face = "bold",
    hjust = 0,
    color = "grey10"
  ),
  plot.subtitle = element_text(
    size = 9,
    color = "grey35"
  ),
  axis.title = element_text(
    size = 12,
    face = "bold",
    color = "grey15"
  ),
  axis.text = element_text(
    size = 12,
    color = "grey20",
    face = "bold"
  ),
  legend.title = element_text(
    size = 9,
    face = "bold"
  ),
  legend.text = element_text(
    size = 8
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
# 4A. Panel A: Core systemic vulnerability
# =========================================================

p_fig2A <- fig2_data %>%
  dplyr::filter(!is.na(Core_score)) %>%
  ggplot(
    aes(
      x = Cancer_group_y,
      y = Core_score,
      fill = Cancer_group_y,
      color = Cancer_group_y
    )
  ) +
  geom_violin(
    scale = "width",
    trim = TRUE,
    alpha = 0.75,
    linewidth = 0.25,
    width = 0.85
  ) +
  geom_boxplot(
    width = 0.18,
    outlier.shape = NA,
    alpha = 0.80,
    color = "grey20",
    linewidth = 0.30
  ) +
  geom_jitter(
    width = 0.08,
    size = 0.75,
    alpha = 0.35,
    color = "grey15"
  ) +
  coord_flip() +
  scale_fill_viridis_d(
    option = "turbo",
    guide = "none"
  ) +
  scale_color_viridis_d(
    option = "turbo",
    guide = "none"
  ) +
  labs(
    title = "A  Core systemic vulnerability",
    x = NULL,
    y = "Core vulnerability score"
  ) +
  theme_classic(base_size = 12) +
  fig2_base_theme +
  theme(
    axis.text.y = element_text(
      size = 12,
      face = "bold",
      color = "grey20"
    ),
    axis.text.x = element_text(
      size = 12,
      color = "grey25",
      face = "bold"
    ),
    axis.title.x = element_text(
      size = 12,
      color = "grey25",
      face = "bold"
    ),
    axis.line.y = element_blank(),
    axis.ticks.y = element_blank(),
    panel.grid.major.x = element_line(
      color = "grey88",
      linewidth = 0.28
    ),
    plot.margin = ggplot2::margin(4, 8, 6, 4, unit = "pt")
  )

# =========================================================
# 4B. Panel B: Extended systemic vulnerability
# =========================================================

p_fig2B <- fig2_data %>%
  dplyr::filter(!is.na(Extended_score)) %>%
  ggplot(
    aes(
      x = Cancer_group_y,
      y = Extended_score,
      fill = Cancer_group_y,
      color = Cancer_group_y
    )
  ) +
  geom_violin(
    scale = "width",
    trim = TRUE,
    alpha = 0.75,
    linewidth = 0.25,
    width = 0.85
  ) +
  geom_boxplot(
    width = 0.18,
    outlier.shape = NA,
    alpha = 0.80,
    color = "grey20",
    linewidth = 0.30
  ) +
  geom_jitter(
    width = 0.08,
    size = 0.75,
    alpha = 0.35,
    color = "grey15"
  ) +
  coord_flip() +
  scale_fill_viridis_d(
    option = "turbo",
    guide = "none"
  ) +
  scale_color_viridis_d(
    option = "turbo",
    guide = "none"
  ) +
  labs(
    title = "B  Extended systemic vulnerability",
    x = NULL,
    y = "Extended vulnerability score"
  ) +
  theme_classic(base_size = 12) +
  fig2_base_theme +
  theme(
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    axis.line.y = element_blank(),
    axis.text.x = element_text(
      size = 12,
      color = "grey25",
      face = "bold"
    ),
    axis.title.x = element_text(
      size = 12,
      color = "grey25",
      face = "bold"
    ),
    panel.grid.major.x = element_line(
      color = "grey88",
      linewidth = 0.28
    ),
    plot.margin = ggplot2::margin(4, 8, 6, 4, unit = "pt")
  )

# =========================================================
# 4C. Panel C: Module-level vulnerability landscape
# =========================================================

heat_midpoint <- median(fig2_module_summary$mean_score, na.rm = TRUE)

fig2_module_summary <- fig2_module_summary %>%
  dplyr::mutate(
    Cancer_group_y = factor(
      Cancer_group_y,
      levels = group_levels_y
    ),
    Module = factor(
      Module,
      levels = unname(module_name_map)
    )
  )

p_fig2C <- fig2_module_summary %>%
  ggplot(
    aes(
      x = Module,
      y = Cancer_group_y,
      fill = mean_score
    )
  ) +
  geom_tile(
    color = "white",
    linewidth = 0.50,
    width = 0.96,
    height = 0.96
  ) +
  geom_text(
    aes(label = label),
    size = 3.5,
    fontface = "bold",
    color = "grey10"
  ) +
  scale_fill_gradient2(
    low = "#2166AC",
    mid = "#F7F7F7",
    high = "#B2182B",
    midpoint = heat_midpoint,
    name = "Mean\nmodule\nscore"
  ) +
  scale_y_discrete(drop = FALSE) +
  labs(
    title = "C  Module-level vulnerability landscape",
    x = NULL,
    y = NULL
  ) +
  theme_minimal(base_size = 12) +
  fig2_base_theme +
  theme(
    axis.text.x = element_text(
      size = 12,
      face = "bold",
      color = "grey15",
      angle = 35,
      hjust = 1,
      vjust = 1
    ),
    axis.text.y = element_text(
      size = 12,
      face = "bold",
      color = "grey25"
    ),
    panel.grid = element_blank(),
    legend.position = "right",
    legend.title = element_text(size = 9, face = "bold"),
    legend.text = element_text(size = 8.5),
    plot.margin = ggplot2::margin(4, 8, 6, 4, unit = "pt")
  )

# =========================================================
# 4D. Panel D: Core-extended vulnerability concordance
# =========================================================

cor_data <- fig2_data %>%
  dplyr::filter(
    !is.na(Core_score),
    !is.na(Extended_score)
  )

cor_val <- suppressWarnings(
  cor(
    cor_data$Core_score,
    cor_data$Extended_score,
    use = "complete.obs",
    method = "spearman"
  )
)

p_fig2D <- cor_data %>%
  ggplot(
    aes(
      x = Core_score,
      y = Extended_score,
      color = Cancer_group
    )
  ) +
  geom_point(
    size = 1.7,
    alpha = 0.65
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
    vjust = 1.25,
    label = paste0("Spearman rho = ", sprintf("%.2f", cor_val)),
    size = 3.3,
    fontface = "bold",
    color = "grey15"
  ) +
  scale_color_viridis_d(
    option = "turbo",
    name = ""
  ) +
  labs(
    title = "D  Core-extended vulnerability concordance",
    x = "Core vulnerability score",
    y = "Extended vulnerability score"
  ) +
  theme_classic(base_size = 12) +
  fig2_base_theme +
  theme(
    axis.text.x = element_text(
      size = 12,
      face = "bold"
    ),
    axis.title.x = element_text(
      size = 12,
      face = "bold"
    ),
    axis.text.y = element_text(
      size = 12,
      face = "bold"
    ),
    axis.title.y = element_text(
      size = 12,
      face = "bold"
    ),
    panel.grid.major = element_line(
      color = "grey90",
      linewidth = 0.25
    ),
    legend.position = "right",
    legend.title = element_text(size = 8.5, face = "bold"),
    legend.text = element_text(size = 8.5, face = "bold"),
    plot.margin = ggplot2::margin(4, 8, 6, 6, unit = "pt")
  )

# =========================================================
# 4E. Panel E: Cancer-domain bipartite network
# =========================================================

p_fig2E <- ggplot() +
  geom_curve(
    data = fig2_network_edges,
    aes(
      x = x_from,
      y = y_from,
      xend = x_to,
      yend = y_to,
      linewidth = edge_weight,
      color = edge_sign,
      alpha = edge_weight
    ),
    curvature = 0.18,
    lineend = "round"
  ) +
  geom_point(
    data = fig2_network_nodes,
    aes(
      x = x,
      y = y,
      size = node_size,
      fill = node_type
    ),
    shape = 21,
    color = "white",
    stroke = 0.55
  ) +
  geom_text(
    data = fig2_network_nodes %>%
      dplyr::filter(node_type == "Cancer"),
    aes(
      x = x - 0.035,
      y = y,
      label = label
    ),
    hjust = 1,
    size = 3.6,
    fontface = "bold",
    color = "grey20"
  ) +
  geom_text(
    data = fig2_network_nodes %>%
      dplyr::filter(node_type == "Domain"),
    aes(
      x = x + 0.035,
      y = y,
      label = label
    ),
    hjust = 0,
    size = 3.6,
    fontface = "bold",
    color = "grey20"
  ) +
  annotate(
    "text",
    x = 0,
    y = max(fig2_network_nodes$y, na.rm = TRUE) + 1.0,
    label = "Cancer groups",
    fontface = "bold",
    size = 4.0,
    color = "grey10"
  ) +
  annotate(
    "text",
    x = 1,
    y = max(fig2_network_nodes$y, na.rm = TRUE) + 1.0,
    label = "Host-system domains",
    fontface = "bold",
    size = 4.0,
    color = "grey10"
  ) +
  scale_color_manual(
    values = c(
      "Higher" = "#B2182B",
      "Lower" = "#2166AC"
    ),
    name = "Direction"
  ) +
  scale_fill_manual(
    values = c(
      "Cancer" = "#4D4D4D",
      "Domain" = "#FDB863"
    ),
    guide = "none"
  ) +
  scale_linewidth(
    range = c(0.45, 3.2),
    name = "|Effect|"
  ) +
  scale_alpha(
    range = c(0.30, 0.90),
    guide = "none"
  ) +
  scale_size_continuous(
    range = c(3.5, 9.5),
    guide = "none"
  ) +
  coord_cartesian(
    xlim = c(-0.42, 1.42),
    clip = "off"
  ) +
  labs(
    title = "E  Cancer-domain bipartite network",
    x = NULL,
    y = NULL
  ) +
  theme_void(base_size = 12) +
  fig2_base_theme +
  theme(
    axis.title = element_blank(),
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    panel.grid = element_blank(),
    legend.position = "right",
    legend.title = element_text(size = 11, face = "bold"),
    legend.text = element_text(size = 10),
    plot.margin = margin(4, 18, 6, 18, unit = "pt")
  )

# =========================================================
# 4F. Panel F: Host-system domain hub strength
# =========================================================

fig2_domain_label_map <- fig2_network_nodes %>%
  dplyr::filter(node_type == "Domain") %>%
  dplyr::transmute(
    Domain = as.character(raw_name),
    Domain_label_plot = as.character(label)
  ) %>%
  dplyr::distinct()

fig2_domain_centrality_plot <- fig2_domain_centrality %>%
  dplyr::mutate(
    Domain = as.character(Domain),
    Domain_label = as.character(Domain_label)
  ) %>%
  dplyr::left_join(
    fig2_domain_label_map,
    by = "Domain"
  ) %>%
  dplyr::mutate(
    Domain_label_plot = dplyr::case_when(
      !is.na(Domain_label_plot) & Domain_label_plot != "" ~ Domain_label_plot,
      !is.na(Domain_label) & Domain_label != "" ~ Domain_label,
      TRUE ~ Domain
    )
  ) %>%
  dplyr::filter(
    !is.na(Domain_label_plot),
    Domain_label_plot != "",
    !is.na(domain_strength)
  ) %>%
  dplyr::distinct(
    Domain,
    .keep_all = TRUE
  ) %>%
  dplyr::arrange(domain_strength) %>%
  dplyr::mutate(
    Domain_label_plot = factor(
      Domain_label_plot,
      levels = unique(Domain_label_plot)
    )
  )

p_fig2F <- fig2_domain_centrality_plot %>%
  ggplot(
    aes(
      x = domain_strength,
      y = Domain_label_plot,
      fill = domain_strength
    )
  ) +
  geom_col(
    width = 0.72,
    alpha = 0.96
  ) +
  geom_text(
    aes(
      label = paste0(
        "degree=",
        domain_degree
      )
    ),
    hjust = -0.08,
    size = 3.5,
    fontface = "bold",
    color = "grey20"
  ) +
  scale_fill_gradientn(
    colors = c("#A6CEE3", "#FDBF6F", "#B2182B"),
    guide = "none"
  ) +
  scale_x_continuous(
    limits = c(
      0,
      max(fig2_domain_centrality_plot$domain_strength, na.rm = TRUE) * 1.30
    ),
    breaks = scales::pretty_breaks(n = 4),
    expand = c(0, 0)
  ) +
  labs(
    title = "F  Host-system domain hub strength",
    x = "Domain network strength",
    y = NULL
  ) +
  theme_classic(base_size = 12) +
  fig2_base_theme +
  theme(
    axis.text.y = element_text(
      size = 12,
      face = "bold"
    ),
    axis.text.x = element_text(
      size = 12,
      face = "bold"
    ),
    axis.title.x = element_text(
      size = 12,
      face = "bold"
    ),
    axis.line.y = element_blank(),
    axis.ticks.y = element_blank(),
    panel.grid.major.x = element_line(
      color = "grey88",
      linewidth = 0.25
    ),
    plot.margin = margin(4, 8, 6, 4, unit = "pt")
  )

# =========================================================
# 5. Combine Figure 2
# =========================================================

fig2_row1 <- cowplot::plot_grid(
  p_fig2A,
  p_fig2B,
  nrow = 1,
  rel_widths = c(1.08, 1.00),
  align = "h",
  axis = "tb"
)

fig2_row2 <- cowplot::plot_grid(
  p_fig2C,
  p_fig2D,
  nrow = 1,
  rel_widths = c(1.25, 1.05),
  align = "h",
  axis = "tb"
)

fig2_row3 <- cowplot::plot_grid(
  p_fig2E,
  p_fig2F,
  nrow = 1,
  rel_widths = c(1.45, 1.00),
  align = "h",
  axis = "tb"
)

fig2_final <- cowplot::plot_grid(
  fig2_row1,
  fig2_row2,
  fig2_row3,
  ncol = 1,
  rel_heights = c(1.00, 1.18, 1.15),
  align = "v",
  axis = "lr"
)

print(fig2_final)

# =========================================================
# 6. Save reproduced figure
# =========================================================

ggsave(
  filename = file.path(fig2_dir, "Figure2_reproduced.png"),
  plot = fig2_final,
  width = 12,
  height = 13,
  dpi = 300,
  bg = "white",
  limitsize = FALSE
)

ggsave(
  filename = file.path(fig2_dir, "Figure2_reproduced.pdf"),
  plot = fig2_final,
  width = 12,
  height = 13,
  bg = "white",
  limitsize = FALSE
)

cat("\nFigure 2 reproduced successfully.\n")
cat(file.path(fig2_dir, "Figure2_reproduced.png"), "\n")
cat(file.path(fig2_dir, "Figure2_reproduced.pdf"), "\n")










