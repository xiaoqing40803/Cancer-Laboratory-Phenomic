
# =========================================================
# SupplementaryFigure7_code.R
#
# The Laboratory Evolution of Cancer
#
# Supplementary Figure 7 revised:
# Cancer-domain co-vulnerability architecture and
# perturbation breadth supporting Figure 2E
#
# This script reproduces Supplementary Figure 7 using the
# de-identified figure-level dataset
# `SupplementaryFigure7_data.rds`.
#
# No raw clinical or laboratory files are required.
#
# Expected input:
#   SupplementaryFigure7_data.rds
#
# Expected output:
#   SupplementaryFigure7_reproduced.png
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
  "readr",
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

data_file <- "SupplementaryFigure7_data.rds"

if (!file.exists(data_file)) {
  stop("SupplementaryFigure7_data.rds was not found in the working directory.")
}

sfig7 <- readRDS(data_file)

required_elements <- c(
  "all_cancer_domain_edges",
  "strong_edges",
  "cancer_breadth",
  "domain_centrality",
  "edge_distribution",
  "node_positions",
  "edge_plot",
  "plot_constants"
)

missing_elements <- setdiff(required_elements, names(sfig7))

if (length(missing_elements) > 0) {
  stop(
    "SupplementaryFigure7_data.rds is missing required elements: ",
    paste(missing_elements, collapse = ", ")
  )
}

cancer_domain_s7 <- sfig7$all_cancer_domain_edges
strong_edges_s7 <- sfig7$strong_edges
cancer_breadth_s7 <- sfig7$cancer_breadth
domain_centrality_s7 <- sfig7$domain_centrality
edge_distribution_s7 <- sfig7$edge_distribution
node_positions_s7 <- sfig7$node_positions
edge_plot_s7 <- sfig7$edge_plot

plot_constants <- sfig7$plot_constants

strong_edge_threshold_s7 <- plot_constants$strong_edge_threshold
connected_domain_breaks_s7 <- plot_constants$connected_domain_breaks
strong_edge_breaks_s7 <- plot_constants$strong_edge_breaks

s7_edge_palette <- plot_constants$edge_palette
s7_node_palette <- plot_constants$node_palette
s7_edge_class_palette <- plot_constants$edge_class_palette

out_file <- "SupplementaryFigure7_reproduced.png"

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
  cancer_domain_s7,
  c("Cancer_group", "Domain", "effect_size", "abs_effect", "edge_direction"),
  "all_cancer_domain_edges"
)

check_cols(
  strong_edges_s7,
  c("Cancer_group", "Domain", "effect_size", "abs_effect", "edge_direction"),
  "strong_edges"
)

check_cols(
  cancer_breadth_s7,
  c(
    "Cancer_group",
    "n_connected_domains",
    "sum_abs_edge_strength",
    "mean_abs_edge_strength",
    "max_abs_edge_strength"
  ),
  "cancer_breadth"
)

check_cols(
  domain_centrality_s7,
  c(
    "Domain",
    "n_cancer_groups",
    "mean_abs_edge_strength",
    "median_abs_edge_strength",
    "sum_abs_edge_strength",
    "max_abs_edge_strength",
    "n_strong_edges"
  ),
  "domain_centrality"
)

check_cols(
  edge_distribution_s7,
  c("Cancer_group", "Domain", "effect_size", "abs_effect", "edge_direction", "edge_class"),
  "edge_distribution"
)

check_cols(
  node_positions_s7,
  c("node", "node_type", "x", "y", "label_x", "label_hjust"),
  "node_positions"
)

check_cols(
  edge_plot_s7,
  c(
    "Cancer_group_chr",
    "Domain_chr",
    "effect_size",
    "abs_effect",
    "edge_direction",
    "x_from",
    "y_from",
    "x_to",
    "y_to",
    "edge_alpha"
  ),
  "edge_plot"
)

# ---------------------------------------------------------
# 4. Harmonize data types
# ---------------------------------------------------------

cancer_domain_s7 <- cancer_domain_s7 %>%
  mutate(
    Cancer_group = as.character(Cancer_group),
    Domain = as.character(Domain),
    effect_size = as.numeric(effect_size),
    abs_effect = as.numeric(abs_effect),
    edge_direction = as.character(edge_direction),
    p_or_fdr = as.numeric(p_or_fdr),
    n_for_edge = as.numeric(n_for_edge)
  )

strong_edges_s7 <- strong_edges_s7 %>%
  mutate(
    Cancer_group = as.character(Cancer_group),
    Domain = as.character(Domain),
    effect_size = as.numeric(effect_size),
    abs_effect = as.numeric(abs_effect),
    edge_direction = as.character(edge_direction),
    p_or_fdr = as.numeric(p_or_fdr),
    n_for_edge = as.numeric(n_for_edge)
  )

cancer_breadth_s7 <- cancer_breadth_s7 %>%
  mutate(
    Cancer_group = factor(
      Cancer_group,
      levels = rev(Cancer_group)
    ),
    n_connected_domains = as.integer(n_connected_domains),
    sum_abs_edge_strength = as.numeric(sum_abs_edge_strength),
    mean_abs_edge_strength = as.numeric(mean_abs_edge_strength),
    max_abs_edge_strength = as.numeric(max_abs_edge_strength)
  )

domain_centrality_s7 <- domain_centrality_s7 %>%
  mutate(
    Domain = factor(
      Domain,
      levels = rev(Domain)
    ),
    n_cancer_groups = as.integer(n_cancer_groups),
    mean_abs_edge_strength = as.numeric(mean_abs_edge_strength),
    median_abs_edge_strength = as.numeric(median_abs_edge_strength),
    sum_abs_edge_strength = as.numeric(sum_abs_edge_strength),
    max_abs_edge_strength = as.numeric(max_abs_edge_strength),
    n_strong_edges = as.integer(n_strong_edges)
  )

edge_distribution_s7 <- edge_distribution_s7 %>%
  mutate(
    Cancer_group = as.character(Cancer_group),
    Domain = as.character(Domain),
    effect_size = as.numeric(effect_size),
    abs_effect = as.numeric(abs_effect),
    edge_direction = as.character(edge_direction),
    p_or_fdr = as.numeric(p_or_fdr),
    n_for_edge = as.numeric(n_for_edge),
    edge_class = factor(
      edge_class,
      levels = c("Other edge", "Strong edge")
    )
  )

node_positions_s7 <- node_positions_s7 %>%
  mutate(
    node = as.character(node),
    node_type = as.character(node_type),
    x = as.numeric(x),
    y = as.numeric(y),
    label_x = as.numeric(label_x),
    label_hjust = as.numeric(label_hjust)
  )

edge_plot_s7 <- edge_plot_s7 %>%
  mutate(
    Cancer_group_chr = as.character(Cancer_group_chr),
    Domain_chr = as.character(Domain_chr),
    effect_size = as.numeric(effect_size),
    abs_effect = as.numeric(abs_effect),
    edge_direction = as.character(edge_direction),
    x_from = as.numeric(x_from),
    y_from = as.numeric(y_from),
    x_to = as.numeric(x_to),
    y_to = as.numeric(y_to),
    edge_alpha = as.numeric(edge_alpha)
  )

# ---------------------------------------------------------
# 5. Theme
# ---------------------------------------------------------

s7_base_theme <- theme(
  plot.title = element_text(face = "bold", size = 12, hjust = 0),
  plot.subtitle = element_text(size = 11, color = "grey30", hjust = 0),
  axis.title = element_text(face = "bold", size = 11),
  axis.text = element_text(size = 11, color = "black"),
  legend.title = element_text(face = "bold", size = 11),
  legend.text = element_text(size = 10),
  strip.text = element_text(face = "bold", size = 11),
  panel.grid.minor = element_blank()
)

# =========================================================
# 6A. Panel A: bipartite cancer-domain network
# =========================================================

p_s7A <- ggplot() +
  geom_curve(
    data = edge_plot_s7,
    aes(
      x = x_from,
      y = y_from,
      xend = x_to,
      yend = y_to,
      color = edge_direction,
      linewidth = abs_effect,
      alpha = abs_effect
    ),
    curvature = 0.18,
    lineend = "round"
  ) +
  geom_point(
    data = node_positions_s7,
    aes(
      x = x,
      y = y,
      fill = node_type
    ),
    shape = 21,
    size = 4.2,
    color = "white",
    stroke = 0.45
  ) +
  geom_text(
    data = node_positions_s7,
    aes(
      x = label_x,
      y = y,
      label = node,
      hjust = label_hjust
    ),
    size = 3.0,
    fontface = "bold",
    color = "black"
  ) +
  annotate(
    "text",
    x = 0,
    y = 1.08,
    label = "Cancer groups",
    hjust = 0.5,
    size = 3.2,
    fontface = "bold",
    color = "#525252"
  ) +
  annotate(
    "text",
    x = 1,
    y = 1.08,
    label = "Host-system domains",
    hjust = 0.5,
    size = 3.2,
    fontface = "bold",
    color = "#238B45"
  ) +
  scale_color_manual(
    values = s7_edge_palette,
    name = "Edge direction"
  ) +
  scale_linewidth_continuous(
    range = c(0.35, 2.3),
    name = "|Effect size|"
  ) +
  scale_alpha_continuous(
    range = c(0.40, 0.95),
    guide = "none"
  ) +
  scale_fill_manual(
    values = s7_node_palette,
    name = "Node type"
  ) +
  coord_cartesian(
    xlim = plot_constants$network_xlim,
    ylim = plot_constants$network_ylim,
    clip = "off"
  ) +
  labs(
    title = "A  Strong cancer-domain co-vulnerability architecture",
    x = NULL,
    y = NULL
  ) +
  theme_void(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold", size = 12, hjust = 0),
    plot.subtitle = element_text(size = 9, color = "grey30", hjust = 0),
    legend.position = "right",
    legend.title = element_text(face = "bold", size = 9),
    legend.text = element_text(size = 7),
    plot.margin = margin(8, 8, 8, 8, unit = "pt")
  )

# =========================================================
# 6B. Panel B: Cancer perturbation breadth
# =========================================================

p_s7B <- ggplot(
  cancer_breadth_s7,
  aes(
    x = sum_abs_edge_strength,
    y = Cancer_group
  )
) +
  geom_segment(
    aes(
      x = 0,
      xend = sum_abs_edge_strength,
      y = Cancer_group,
      yend = Cancer_group
    ),
    color = "grey75",
    linewidth = 0.7
  ) +
  geom_point(
    aes(
      size = n_connected_domains,
      color = mean_abs_edge_strength
    ),
    alpha = 0.92
  ) +
  geom_text(
    aes(
      label = paste0("n=", n_connected_domains)
    ),
    hjust = -0.55,
    size = 2.8,
    fontface = "bold",
    color = "grey20",
    show.legend = FALSE
  ) +
  scale_size_continuous(
    breaks = connected_domain_breaks_s7,
    range = c(3.2, 7.2),
    name = "Connected\ndomains"
  ) +
  scale_color_gradientn(
    colours = c("#DEEBF7", "#6BAED6", "#2171B5", "#08306B"),
    name = "Mean |effect|"
  ) +
  scale_x_continuous(
    expand = expansion(mult = c(0, 0.18))
  ) +
  labs(
    title = "B  Cancer-group systemic perturbation breadth",
    x = "Summed |effect size| across strong domain edges",
    y = NULL
  ) +
  theme_classic(base_size = 11) +
  s7_base_theme +
  theme(
    legend.position = "right",
    axis.text.y = element_text(size = 8, face = "bold"),
    axis.text.x = element_text(angle = 0),
    plot.margin = margin(5, 5, 5, 5, unit = "pt")
  )

# =========================================================
# 6C. Panel C: Distribution of absolute effect sizes
# =========================================================

p_s7C <- ggplot(
  edge_distribution_s7,
  aes(x = abs_effect)
) +
  geom_histogram(
    aes(fill = edge_class),
    bins = 40,
    color = "white",
    linewidth = 0.15,
    alpha = 0.95
  ) +
  geom_vline(
    xintercept = strong_edge_threshold_s7,
    linetype = "dashed",
    linewidth = 0.7,
    color = "#B2182B"
  ) +
  annotate(
    "text",
    x = strong_edge_threshold_s7,
    y = Inf,
    label = paste0("Strong-edge threshold\n", signif(strong_edge_threshold_s7, 3)),
    hjust = -0.03,
    vjust = 1.25,
    size = 3.0,
    fontface = "bold",
    color = "#B2182B"
  ) +
  scale_fill_manual(
    values = s7_edge_class_palette,
    name = NULL
  ) +
  scale_x_continuous(
    expand = expansion(mult = c(0.02, 0.18))
  ) +
  labs(
    title = "C  Distribution of absolute cancer-domain effect sizes",
    x = "Absolute cancer-domain effect size",
    y = "Number of cancer-domain pairs"
  ) +
  theme_classic(base_size = 11) +
  s7_base_theme +
  theme(
    legend.position = "top",
    axis.text.x = element_text(angle = 0),
    plot.margin = margin(5, 5, 5, 5, unit = "pt")
  )

# =========================================================
# 6D. Panel D: Domain centrality ranking
# =========================================================

p_s7D <- ggplot(
  domain_centrality_s7,
  aes(
    x = mean_abs_edge_strength,
    y = Domain
  )
) +
  geom_segment(
    aes(
      x = 0,
      xend = mean_abs_edge_strength,
      y = Domain,
      yend = Domain
    ),
    color = "grey75",
    linewidth = 0.7
  ) +
  geom_point(
    aes(
      size = n_strong_edges,
      color = sum_abs_edge_strength
    ),
    alpha = 0.92
  ) +
  geom_text(
    aes(
      label = paste0("n=", n_strong_edges)
    ),
    hjust = -0.55,
    size = 2.7,
    fontface = "bold",
    color = "grey20",
    show.legend = FALSE
  ) +
  scale_size_continuous(
    breaks = strong_edge_breaks_s7,
    range = c(2.8, 7.5),
    name = "Strong\nedges"
  ) +
  scale_color_gradientn(
    colours = c("#FEE5D9", "#FCAE91", "#FB6A4A", "#CB181D"),
    name = "Summed\n|effect|"
  ) +
  scale_x_continuous(
    expand = expansion(mult = c(0, 0.22))
  ) +
  labs(
    title = "D  Host-system domain centrality ranking",
    x = "Mean absolute cancer-domain effect size",
    y = NULL
  ) +
  theme_classic(base_size = 11) +
  s7_base_theme +
  theme(
    legend.position = "right",
    axis.text.y = element_text(size = 8, face = "bold"),
    axis.text.x = element_text(angle = 0),
    plot.margin = margin(5, 5, 5, 5, unit = "pt")
  )

# =========================================================
# 7. Combine panels
# =========================================================

s7_top <- cowplot::plot_grid(
  p_s7A,
  p_s7B,
  nrow = 1,
  rel_widths = c(1.35, 1.00),
  align = "none"
)

s7_bottom <- cowplot::plot_grid(
  p_s7C,
  p_s7D,
  nrow = 1,
  rel_widths = c(1.00, 1.00),
  align = "none"
)

sfig7_final <- cowplot::plot_grid(
  s7_top,
  s7_bottom,
  ncol = 1,
  rel_heights = c(1.28, 1.00),
  align = "none"
)

print(sfig7_final)

# =========================================================
# 8. Save
# =========================================================

ggsave(
  filename = out_file,
  plot = sfig7_final,
  width = 12,
  height = 9,
  dpi = 300,
  bg = "white",
  limitsize = FALSE
)

cat("\n=========================================================\n")
cat("Supplementary Figure 7 reproduced successfully.\n")
cat("Output file:\n")
cat("  ", out_file, "\n", sep = "")
cat("=========================================================\n")












