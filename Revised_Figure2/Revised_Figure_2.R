
# =========================================================
# Reproduce revised Figure 2 from RDS
# Revised 12-domain 6-panel version
#
# Input:
#   Reviewer_reproducibility/
#     Figure2_revised_12domain_6panel_plot_data_bundle.rds
#
# Output:
#   Reviewer_reproducibility/Figure2_reproduced/
#     Figure2_reproduced_from_RDS.pdf
#     Figure2_reproduced_from_RDS.png
#     Figure2_reproduced_from_RDS.rds
#     Figure2_reproduced_denominator_audit.csv
#     Figure2_reproduced_panelC_cell_audit.csv
#     Figure2_reproduced_panelEF_network_audit.csv
#
# This script uses plot-ready objects stored in the RDS bundle.
# It does not reconstruct the source score or longitudinal domain objects.
# =========================================================


# =========================================================
# 0. Packages
# =========================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(ggplot2)
  library(forcats)
  library(stringr)
  library(scales)
  library(viridis)
  library(cowplot)
  library(tibble)
  library(readr)
})


# =========================================================
# 1. Paths
# =========================================================

repro_rds_path <- file.path(
  "Reviewer_reproducibility",
  "Figure2_revised_12domain_6panel_plot_data_bundle.rds"
)

out_dir <- file.path(
  "Reviewer_reproducibility",
  "Figure2_reproduced"
)

dir.create(
  out_dir,
  showWarnings = FALSE,
  recursive = TRUE
)

if (!file.exists(repro_rds_path)) {
  stop("Cannot find Figure 2 reproducibility RDS: ", repro_rds_path)
}


# =========================================================
# 2. Load RDS bundle
# =========================================================

fig2_pkg <- readRDS(repro_rds_path)

required_top_level_objects <- c(
  "metadata",
  "group_order",
  "group_levels_y",
  "fig2_data",
  "fig2_group_n",
  "fig2_group_summary",
  "fig2C_domain_heatmap",
  "domain_order_fig2C",
  "heat_max_fig2C",
  "cor_data",
  "cor_val",
  "fig2EF_q75_threshold",
  "fig2EF_edges",
  "fig2EF_domain_hub",
  "fig2EF_cancer_strength",
  "fig2EF_nodes",
  "fig2EF_edges_plot",
  "Figure2_revised_denominator_audit",
  "Figure2C_revised_cell_audit",
  "Figure2EF_revised_network_audit"
)

missing_top_level_objects <- setdiff(
  required_top_level_objects,
  names(fig2_pkg)
)

if (length(missing_top_level_objects) > 0) {
  stop(
    "Figure 2 RDS bundle is missing required objects: ",
    paste(missing_top_level_objects, collapse = ", ")
  )
}

metadata <- fig2_pkg$metadata

group_order <- fig2_pkg$group_order
group_levels_y <- fig2_pkg$group_levels_y

fig2_data <- fig2_pkg$fig2_data
fig2_group_n <- fig2_pkg$fig2_group_n
fig2_group_summary <- fig2_pkg$fig2_group_summary

fig2C_domain_heatmap <- fig2_pkg$fig2C_domain_heatmap
domain_order_fig2C <- fig2_pkg$domain_order_fig2C
heat_max_fig2C <- fig2_pkg$heat_max_fig2C

cor_data <- fig2_pkg$cor_data
cor_val <- fig2_pkg$cor_val

fig2EF_q75_threshold <- fig2_pkg$fig2EF_q75_threshold
fig2EF_edges <- fig2_pkg$fig2EF_edges
fig2EF_domain_hub <- fig2_pkg$fig2EF_domain_hub
fig2EF_cancer_strength <- fig2_pkg$fig2EF_cancer_strength
fig2EF_nodes <- fig2_pkg$fig2EF_nodes
fig2EF_edges_plot <- fig2_pkg$fig2EF_edges_plot

Figure2_revised_denominator_audit <- fig2_pkg$Figure2_revised_denominator_audit
Figure2C_revised_cell_audit <- fig2_pkg$Figure2C_revised_cell_audit
Figure2EF_revised_network_audit <- fig2_pkg$Figure2EF_revised_network_audit


# =========================================================
# 3. Audit checks
# =========================================================

required_panels <- c("A", "B", "C", "D")

if (!all(required_panels %in% Figure2_revised_denominator_audit$Panel)) {
  stop("Figure 2 denominator audit does not contain all required panels A-D.")
}

if (!isTRUE(metadata$other_unclassified_excluded)) {
  stop("Audit failed: metadata does not indicate exclusion of Other/Unclassified.")
}

if (dplyr::n_distinct(fig2C_domain_heatmap$Domain) != 12) {
  stop("Audit failed: Fig.2C does not contain 12 host-system domains.")
}

if (any(fig2C_domain_heatmap$Primary_cancer_group == "Other/Unclassified", na.rm = TRUE)) {
  stop("Audit failed: Other/Unclassified is present in Fig.2C heatmap data.")
}

if (any(fig2_data$Cancer_group == "Other/Unclassified", na.rm = TRUE)) {
  stop("Audit failed: Other/Unclassified is present in Fig.2 score data.")
}

if (!is.finite(cor_val)) {
  stop("Audit failed: Fig.2D Spearman correlation is not finite.")
}

if (!is.finite(fig2EF_q75_threshold)) {
  stop("Audit failed: Fig.2E/F q75 threshold is not finite.")
}

if (nrow(fig2EF_edges) != Figure2EF_revised_network_audit$N_edges[1]) {
  stop("Audit failed: Fig.2E edge count does not match network audit.")
}

if (dplyr::n_distinct(fig2EF_edges$Domain) != Figure2EF_revised_network_audit$N_domains[1]) {
  stop("Audit failed: Fig.2E/F domain count does not match network audit.")
}

if (dplyr::n_distinct(fig2EF_edges$Primary_cancer_group) != Figure2EF_revised_network_audit$N_cancer_groups[1]) {
  stop("Audit failed: Fig.2E/F cancer-group count does not match network audit.")
}

message("Figure 2 audit checks passed.")
message("Fig.2D Spearman rho: ", sprintf("%.2f", cor_val))
message("Fig.2E/F q75 threshold: ", sprintf("%.3f", fig2EF_q75_threshold))
message("Fig.2E/F strong edges: ", nrow(fig2EF_edges))
message("Fig.2E/F cancer groups: ", dplyr::n_distinct(fig2EF_edges$Primary_cancer_group))
message("Fig.2E/F domains: ", dplyr::n_distinct(fig2EF_edges$Domain))


# =========================================================
# 4. Common theme
# =========================================================

fig2_base_theme <- theme(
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
  ),
  legend.background = element_rect(
    fill = "white",
    color = NA
  ),
  legend.box.background = element_rect(
    fill = "white",
    color = NA
  ),
  panel.border = element_blank(),
  plot.margin = ggplot2::margin(
    4,
    8,
    6,
    4,
    unit = "pt"
  )
)


# =========================================================
# 5. Panel A: Core systemic vulnerability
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
# 6. Panel B: Extended systemic vulnerability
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
# 7. Panel C: 12-domain vulnerability landscape
# =========================================================

p_fig2C <- fig2C_domain_heatmap %>%
  ggplot(
    aes(
      x = Domain,
      y = Cancer_group_y,
      fill = mean_domain_burden
    )
  ) +
  geom_tile(
    color = "white",
    linewidth = 0.45,
    width = 0.96,
    height = 0.96
  ) +
  geom_text(
    aes(label = label),
    size = 2.6,
    fontface = "bold",
    color = "grey10"
  ) +
  scale_fill_gradient(
    low = "#F7F7F7",
    high = "#B2182B",
    limits = c(0, heat_max_fig2C),
    oob = scales::squish,
    name = "Mean\ndomain\nburden"
  ) +
  scale_y_discrete(drop = FALSE) +
  labs(
    title = "C  12-domain vulnerability landscape",
    x = NULL,
    y = NULL
  ) +
  theme_minimal(base_size = 12) +
  fig2_base_theme +
  theme(
    axis.text.x = element_text(
      size = 10,
      face = "bold",
      color = "grey15",
      angle = 45,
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
# 8. Panel D: Core-extended vulnerability concordance
# =========================================================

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
# 9. Panel E: 12-domain cancer-domain strong-burden network
# =========================================================

p_fig2E <- ggplot() +
  geom_curve(
    data = fig2EF_edges_plot,
    aes(
      x = x_from,
      y = y_from,
      xend = x_to,
      yend = y_to,
      linewidth = edge_weight,
      alpha = edge_weight
    ),
    color = "#B2182B",
    curvature = 0.18,
    lineend = "round"
  ) +
  geom_point(
    data = fig2EF_nodes,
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
    data = fig2EF_nodes %>%
      dplyr::filter(node_type == "Cancer"),
    aes(
      x = x - 0.035,
      y = y,
      label = label
    ),
    hjust = 1,
    size = 3.3,
    fontface = "bold",
    color = "grey20"
  ) +
  geom_text(
    data = fig2EF_nodes %>%
      dplyr::filter(node_type == "Domain"),
    aes(
      x = x + 0.035,
      y = y,
      label = label
    ),
    hjust = 0,
    size = 3.3,
    fontface = "bold",
    color = "grey20"
  ) +
  annotate(
    "text",
    x = 0,
    y = max(fig2EF_nodes$y, na.rm = TRUE) + 1.0,
    label = "Cancer groups",
    fontface = "bold",
    size = 3.8,
    color = "grey10"
  ) +
  annotate(
    "text",
    x = 1,
    y = max(fig2EF_nodes$y, na.rm = TRUE) + 1.0,
    label = "Host-system domains",
    fontface = "bold",
    size = 3.8,
    color = "grey10"
  ) +
  scale_fill_manual(
    values = c(
      "Cancer" = "#4D4D4D",
      "Domain" = "#FDB863"
    ),
    guide = "none"
  ) +
  scale_linewidth(
    range = c(0.45, 3.0),
    name = "Mean\ndomain\nburden"
  ) +
  scale_alpha(
    range = c(0.35, 0.90),
    guide = "none"
  ) +
  scale_size_continuous(
    range = c(3.0, 8.0),
    guide = "none"
  ) +
  coord_cartesian(
    xlim = c(-0.45, 1.45),
    clip = "off"
  ) +
  labs(
    title = "E  12-domain cancer-domain strong-burden network",
    subtitle = paste0(
      "Strong edges: top quartile of mean domain burden; n = ",
      nrow(fig2EF_edges),
      " edges"
    ),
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
    legend.title = element_text(size = 9, face = "bold"),
    legend.text = element_text(size = 8),
    plot.margin = margin(4, 18, 6, 18, unit = "pt")
  )


# =========================================================
# 10. Panel F: 12-domain recurrent hub strength
# =========================================================

fig2EF_domain_hub_plot <- fig2EF_domain_hub %>%
  dplyr::arrange(domain_strength) %>%
  dplyr::mutate(
    Domain = factor(
      Domain,
      levels = Domain
    )
  )

p_fig2F <- fig2EF_domain_hub_plot %>%
  ggplot(
    aes(
      x = domain_strength,
      y = Domain,
      fill = domain_strength
    )
  ) +
  geom_col(
    width = 0.72,
    alpha = 0.96
  ) +
  geom_text(
    aes(
      label = paste0("degree=", domain_degree)
    ),
    hjust = -0.08,
    size = 3.4,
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
      max(fig2EF_domain_hub_plot$domain_strength, na.rm = TRUE) * 1.30
    ),
    breaks = scales::pretty_breaks(n = 4),
    expand = c(0, 0)
  ) +
  labs(
    title = "F  12-domain recurrent hub strength",
    subtitle = "Summed mean burden across strong cancer-domain edges",
    x = "Domain hub strength",
    y = NULL
  ) +
  theme_classic(base_size = 12) +
  fig2_base_theme +
  theme(
    axis.text.y = element_text(
      size = 11,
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
# 11. Combine revised 6-panel Figure 2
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
  rel_widths = c(1.35, 1.05),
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

fig2_final_revised_6panel <- cowplot::ggdraw(
  cowplot::plot_grid(
    fig2_row1,
    fig2_row2,
    fig2_row3,
    ncol = 1,
    rel_heights = c(1.00, 1.25, 1.12),
    align = "v",
    axis = "lr"
  )
) +
  theme(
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
# 12. Save reproduced Figure 2 and audit outputs
# =========================================================

ggsave(
  filename = file.path(out_dir, "Figure2_reproduced_from_RDS.pdf"),
  plot = fig2_final_revised_6panel,
  width = 15,
  height = 16,
  units = "in",
  device = cairo_pdf,
  bg = "white"
)

ggsave(
  filename = file.path(out_dir, "Figure2_reproduced_from_RDS.png"),
  plot = fig2_final_revised_6panel,
  width = 15,
  height = 16,
  units = "in",
  dpi = 600,
  bg = "white"
)

saveRDS(
  fig2_final_revised_6panel,
  file = file.path(out_dir, "Figure2_reproduced_from_RDS.rds")
)

readr::write_csv(
  Figure2_revised_denominator_audit,
  file.path(out_dir, "Figure2_reproduced_denominator_audit.csv")
)

readr::write_csv(
  Figure2C_revised_cell_audit,
  file.path(out_dir, "Figure2_reproduced_panelC_cell_audit.csv")
)

readr::write_csv(
  Figure2EF_revised_network_audit,
  file.path(out_dir, "Figure2_reproduced_panelEF_network_audit.csv")
)

readr::write_csv(
  fig2EF_edges,
  file.path(out_dir, "Figure2_reproduced_panelE_edges.csv")
)

readr::write_csv(
  fig2EF_domain_hub,
  file.path(out_dir, "Figure2_reproduced_panelF_domain_hub.csv")
)

message("Reproduced Figure 2 saved to: ", out_dir)
message("Fig.2D Spearman rho = ", sprintf("%.2f", cor_val))
message("Fig.2E/F strong-edge threshold = ", sprintf("%.3f", fig2EF_q75_threshold))
message("Fig.2E/F strong edges = ", nrow(fig2EF_edges))
