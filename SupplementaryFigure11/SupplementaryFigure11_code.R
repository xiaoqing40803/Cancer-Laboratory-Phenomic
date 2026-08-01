
# =========================================================
# SupplementaryFigure11_code.R
#
# Supplementary Figure 11:
# Host-system marker and domain co-vulnerability structure
#
# Expected input:
#   SupplementaryFigure11_data.rds
#
# Expected output:
#   SupplementaryFigure11_reproduced.png
# =========================================================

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
  "purrr",
  "igraph",
  "tidygraph",
  "ggraph",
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

data_file <- "SupplementaryFigure11_data.rds"

if (!file.exists(data_file)) {
  stop("SupplementaryFigure11_data.rds was not found in the working directory.")
}

sfig11 <- readRDS(data_file)

required_elements <- c(
  "marker_pair_correlations",
  "domain_pair_associations",
  "domain_heatmap_data",
  "domain_network_nodes",
  "domain_network_edges",
  "top_domain_pairs",
  "marker_summary",
  "domain_node_summary",
  "plot_constants"
)

missing_elements <- setdiff(required_elements, names(sfig11))

if (length(missing_elements) > 0) {
  stop(
    "SupplementaryFigure11_data.rds is missing required elements: ",
    paste(missing_elements, collapse = ", ")
  )
}

marker_pair_cor_s11 <- sfig11$marker_pair_correlations
domain_pair_cor_s11 <- sfig11$domain_pair_associations
domain_heatmap_data_s11 <- sfig11$domain_heatmap_data
network_nodes_domain_s11 <- sfig11$domain_network_nodes
network_edges_domain_s11 <- sfig11$domain_network_edges
top_domain_pairs_s11 <- sfig11$top_domain_pairs

plot_constants <- sfig11$plot_constants

domain_order <- plot_constants$domain_order
domain_palette <- plot_constants$domain_palette
domain_label_map <- plot_constants$domain_label_map
marker_label_s11 <- plot_constants$marker_label
marker_cols_s11 <- plot_constants$marker_cols
domain_cols_s11 <- plot_constants$domain_cols

out_file <- "SupplementaryFigure11_reproduced.png"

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
  marker_pair_cor_s11,
  c(
    "Marker_1",
    "Marker_2",
    "n_pair",
    "spearman_rho",
    "Domain_1",
    "Domain_2",
    "Marker_1_label",
    "Marker_2_label"
  ),
  "marker_pair_correlations"
)

check_cols(
  domain_heatmap_data_s11,
  c(
    "Domain_1",
    "Domain_2",
    "spearman_rho",
    "Domain_1_label",
    "Domain_2_label",
    "show_label"
  ),
  "domain_heatmap_data"
)

check_cols(
  network_nodes_domain_s11,
  c(
    "name",
    "N_patients_domain",
    "Domain_label",
    "Domain_label_wrap",
    "Domain"
  ),
  "domain_network_nodes"
)

check_cols(
  network_edges_domain_s11,
  c(
    "from",
    "to",
    "weight",
    "abs_weight",
    "n_pair",
    "expected_pair"
  ),
  "domain_network_edges"
)

check_cols(
  top_domain_pairs_s11,
  c(
    "Pair_label",
    "spearman_rho",
    "expected_pair_label"
  ),
  "top_domain_pairs"
)

# ---------------------------------------------------------
# Harmonize data types and factor levels
# ---------------------------------------------------------

marker_pair_cor_s11 <- marker_pair_cor_s11 %>%
  mutate(
    Marker_1 = as.character(Marker_1),
    Marker_2 = as.character(Marker_2),
    n_pair = as.integer(n_pair),
    spearman_rho = as.numeric(spearman_rho),
    Domain_1 = as.character(Domain_1),
    Domain_2 = as.character(Domain_2),
    Marker_1_label = as.character(Marker_1_label),
    Marker_2_label = as.character(Marker_2_label)
  )

if (!is.null(marker_label_s11)) {
  marker_label_levels_x <- marker_label_s11[marker_cols_s11]
  marker_label_levels_y <- rev(marker_label_s11[marker_cols_s11])
} else {
  marker_label_levels_x <- unique(marker_pair_cor_s11$Marker_2_label)
  marker_label_levels_y <- rev(unique(marker_pair_cor_s11$Marker_1_label))
}

marker_pair_cor_s11 <- marker_pair_cor_s11 %>%
  mutate(
    Marker_1_label = factor(
      Marker_1_label,
      levels = marker_label_levels_y
    ),
    Marker_2_label = factor(
      Marker_2_label,
      levels = marker_label_levels_x
    )
  )

domain_heatmap_data_s11 <- domain_heatmap_data_s11 %>%
  mutate(
    Domain_1 = as.character(Domain_1),
    Domain_2 = as.character(Domain_2),
    spearman_rho = as.numeric(spearman_rho),
    Domain_1_label = as.character(Domain_1_label),
    Domain_2_label = as.character(Domain_2_label),
    show_label = as.logical(show_label),
    Domain_1_label = factor(
      Domain_1_label,
      levels = rev(recode(domain_cols_s11, !!!domain_label_map))
    ),
    Domain_2_label = factor(
      Domain_2_label,
      levels = recode(domain_cols_s11, !!!domain_label_map)
    )
  )

network_nodes_domain_s11 <- network_nodes_domain_s11 %>%
  mutate(
    name = as.character(name),
    N_patients_domain = as.integer(N_patients_domain),
    mean_domain_score = as.numeric(mean_domain_score),
    median_domain_score = as.numeric(median_domain_score),
    Domain_label = as.character(Domain_label),
    Domain_label_wrap = as.character(Domain_label_wrap),
    Domain = factor(as.character(Domain), levels = domain_order)
  )

network_edges_domain_s11 <- network_edges_domain_s11 %>%
  mutate(
    from = as.character(from),
    to = as.character(to),
    weight = as.numeric(weight),
    abs_weight = as.numeric(abs_weight),
    n_pair = as.integer(n_pair),
    p_adj = as.numeric(p_adj),
    expected_pair = as.logical(expected_pair),
    Edge_type = as.character(Edge_type)
  )

top_domain_pairs_s11 <- top_domain_pairs_s11 %>%
  mutate(
    Pair_label = factor(
      as.character(Pair_label),
      levels = rev(as.character(Pair_label))
    ),
    spearman_rho = as.numeric(spearman_rho),
    expected_pair_label = as.character(expected_pair_label)
  )

graph_domain_s11 <- tidygraph::tbl_graph(
  nodes = network_nodes_domain_s11,
  edges = network_edges_domain_s11,
  directed = FALSE
)

# ---------------------------------------------------------
# Theme
# ---------------------------------------------------------

s11_base_theme <- theme(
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
    size = 10.5,
    face = "bold",
    color = "grey20"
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
  )
)

# =========================================================
# Panel A: marker-marker correlation heatmap
# =========================================================

p_s11A <- ggplot(
  marker_pair_cor_s11,
  aes(
    x = Marker_2_label,
    y = Marker_1_label,
    fill = spearman_rho
  )
) +
  geom_tile(
    color = "white",
    linewidth = 0.20
  ) +
  scale_fill_gradient2(
    low = "#2166AC",
    mid = "#F7F7F7",
    high = "#B2182B",
    midpoint = 0,
    limits = c(-0.40, 0.80),
    oob = scales::squish,
    name = "Spearman\nrho"
  ) +
  labs(
    title = "A  Marker-marker correlation structure",
    x = NULL,
    y = NULL
  ) +
  theme_minimal(base_size = 12) +
  s11_base_theme +
  theme(
    axis.text.x = element_text(
      angle = 50,
      hjust = 1,
      vjust = 1,
      size = 8.5,
      face = "bold",
      color = "grey20"
    ),
    axis.text.y = element_text(
      size = 9,
      face = "bold",
      color = "grey20"
    ),
    panel.grid = element_blank(),
    legend.position = "bottom",
    legend.key.height = unit(2.4, "cm"),
    legend.key.width = unit(0.35, "cm"),
    plot.margin = margin(4, 4, 4, 4, unit = "pt")
  ) +
  guides(
    fill = guide_colorbar(
      barheight = unit(0.35, "cm"),
      barwidth = unit(4.8, "cm"),
      direction = "horizontal"
    )
  )

# =========================================================
# Panel B: domain-level correlation heatmap
# =========================================================

p_s11B <- ggplot(
  domain_heatmap_data_s11,
  aes(
    x = Domain_2_label,
    y = Domain_1_label,
    fill = spearman_rho
  )
) +
  geom_tile(
    color = "white",
    linewidth = 0.35
  ) +
  geom_text(
    aes(
      label = ifelse(
        show_label,
        sprintf("%.2f", spearman_rho),
        ""
      )
    ),
    size = 2.7,
    fontface = "bold",
    color = "grey10"
  ) +
  scale_fill_gradient2(
    low = "#2166AC",
    mid = "#F7F7F7",
    high = "#B2182B",
    midpoint = 0,
    limits = c(-0.25, 0.75),
    oob = scales::squish,
    name = "Spearman\nrho"
  ) +
  labs(
    title = "B  Domain-level co-vulnerability correlations",
    x = NULL,
    y = NULL
  ) +
  theme_minimal(base_size = 12) +
  s11_base_theme +
  theme(
    axis.text.x = element_text(
      angle = 45,
      hjust = 1,
      vjust = 1,
      size = 10,
      face = "bold",
      color = "grey20"
    ),
    axis.text.y = element_text(
      size = 10,
      face = "bold",
      color = "grey20"
    ),
    panel.grid = element_blank(),
    legend.position = "bottom",
    legend.key.height = unit(2.4, "cm"),
    legend.key.width = unit(0.35, "cm"),
    plot.margin = margin(4, 4, 4, 4, unit = "pt")
  ) +
  guides(
    fill = guide_colorbar(
      barheight = unit(0.35, "cm"),
      barwidth = unit(4.8, "cm"),
      direction = "horizontal"
    )
  )

# =========================================================
# Panel C: domain co-vulnerability network
# =========================================================

set.seed(20260625)

p_s11C <- ggraph(
  graph_domain_s11,
  layout = "fr"
) +
  geom_edge_link(
    aes(
      width = weight,
      alpha = weight,
      color = expected_pair
    ),
    lineend = "round"
  ) +
  geom_node_point(
    aes(
      fill = Domain,
      size = N_patients_domain
    ),
    shape = 21,
    color = "white",
    stroke = 1.0,
    alpha = 0.98
  ) +
  geom_node_text(
    aes(
      label = Domain_label_wrap
    ),
    repel = TRUE,
    size = 3.5,
    fontface = "bold",
    color = "grey10",
    max.overlaps = Inf
  ) +
  scale_fill_manual(
    values = domain_palette,
    drop = FALSE,
    name = "Domain"
  ) +
  scale_edge_color_manual(
    values = c(
      "TRUE" = "#B2182B",
      "FALSE" = "grey45"
    ),
    labels = c(
      "TRUE" = "Expected pair",
      "FALSE" = "Other pair"
    ),
    name = NULL
  ) +
  scale_edge_width_continuous(
    range = c(0.5, 3.0),
    name = "Spearman\nrho"
  ) +
  scale_edge_alpha_continuous(
    range = c(0.35, 0.95),
    guide = "none"
  ) +
  scale_size_continuous(
    range = c(4.5, 10.5),
    labels = comma,
    name = "Patients"
  ) +
  labs(
    title = "C  Domain co-vulnerability network"
  ) +
  theme_void(base_size = 12) +
  s11_base_theme +
  theme(
    axis.title = element_blank(),
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    axis.line = element_blank(),
    panel.grid = element_blank(),
    legend.position = "right",
    plot.margin = margin(15, 20, 15, 20, unit = "pt")
  ) +
  guides(
    fill = "none",
    size = guide_legend(
      order = 1,
      override.aes = list(fill = "grey60")
    ),
    edge_width = guide_legend(order = 2),
    edge_color = guide_legend(
      order = 3,
      override.aes = list(edge_width = 1.6, edge_alpha = 1)
    )
  )

# =========================================================
# Panel D: top domain-pair associations
# =========================================================

p_s11D <- top_domain_pairs_s11 %>%
  ggplot(
    aes(
      x = spearman_rho,
      y = Pair_label,
      fill = expected_pair_label
    )
  ) +
  geom_col(
    width = 0.72,
    alpha = 0.95
  ) +
  geom_text(
    aes(
      label = sprintf("%.2f", spearman_rho)
    ),
    hjust = -0.08,
    size = 3.1,
    fontface = "bold",
    color = "grey20"
  ) +
  scale_fill_manual(
    values = c(
      "Expected pair" = "#B2182B",
      "Other pair" = "grey55"
    ),
    name = NULL
  ) +
  scale_x_continuous(
    limits = c(
      0,
      max(top_domain_pairs_s11$spearman_rho, na.rm = TRUE) * 1.24
    ),
    expand = c(0, 0)
  ) +
  labs(
    title = "D  Top domain-pair associations",
    x = "Spearman rho",
    y = NULL
  ) +
  theme_classic(base_size = 12) +
  s11_base_theme +
  theme(
    axis.line.y = element_blank(),
    axis.ticks.y = element_blank(),
    axis.text.y = element_text(
      size = 11,
      face = "bold",
      color = "grey20"
    ),
    legend.position = "top",
    panel.grid.major.x = element_line(
      color = "grey90",
      linewidth = 0.25
    ),
    plot.margin = margin(4, 4, 4, 4, unit = "pt")
  )

# =========================================================
# Combine Supplementary Figure 11
# =========================================================

s11_top <- cowplot::plot_grid(
  p_s11A,
  p_s11B,
  nrow = 1,
  rel_widths = c(1.25, 0.95),
  align = "h"
)

s11_bottom <- cowplot::plot_grid(
  p_s11C,
  p_s11D,
  nrow = 1,
  rel_widths = c(1.05, 1.05),
  align = "h"
)

s11_final <- cowplot::plot_grid(
  s11_top,
  s11_bottom,
  ncol = 1,
  rel_heights = c(1.18, 1.00),
  align = "v"
)

#print(s11_final)

ggsave(
  filename = out_file,
  plot = s11_final,
  width = 13,
  height = 12.5,
  dpi = 300,
  bg = "white",
  limitsize = FALSE
)

cat("\n=========================================================\n")
cat("Supplementary Figure 11 reproduced successfully.\n")
cat("Output file:\n")
cat("  ", out_file, "\n", sep = "")
cat("=========================================================\n")












