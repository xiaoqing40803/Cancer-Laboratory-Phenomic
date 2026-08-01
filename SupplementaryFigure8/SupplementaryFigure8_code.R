
# =========================================================
# SupplementaryFigure8_code.R
#
# Supplementary Figure 8:
# Patient-level host-system phenomic map
#
# Expected input:
#   SupplementaryFigure8_data.rds
#
# Expected output:
#   SupplementaryFigure8_reproduced.png
# =========================================================

packages <- c(
  "dplyr",
  "tidyr",
  "ggplot2",
  "forcats",
  "stringr",
  "scales",
  "viridis",
  "grid",
  "tibble",
  "patchwork"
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
  stop("Package 'ggrepel' is required. Please install.packages('ggrepel').")
}

data_file <- "SupplementaryFigure8_data.rds"

if (!file.exists(data_file)) {
  stop("SupplementaryFigure8_data.rds was not found in the working directory.")
}

sfig8 <- readRDS(data_file)

required_elements <- c(
  "patient_embedding_plot",
  "pca_loadings",
  "pca_loadings_plot",
  "treatment_availability",
  "cancer_group_counts",
  "plot_constants"
)

missing_elements <- setdiff(required_elements, names(sfig8))

if (length(missing_elements) > 0) {
  stop(
    "SupplementaryFigure8_data.rds is missing required elements: ",
    paste(missing_elements, collapse = ", ")
  )
}

patient_embedding_fe <- sfig8$patient_embedding_plot
pca_loadings_fe <- sfig8$pca_loadings
pca_loadings_plot_fe <- sfig8$pca_loadings_plot
treatment_availability_fe <- sfig8$treatment_availability
cancer_group_counts_fe <- sfig8$cancer_group_counts

plot_constants <- sfig8$plot_constants

domain_order <- plot_constants$domain_order
domain_palette <- plot_constants$domain_palette
domain_label_map <- plot_constants$domain_label_map
cancer_palette_fe <- plot_constants$cancer_palette
pca_var_fe <- plot_constants$pca_var
pc1_lim_fe <- plot_constants$pc1_lim
pc2_lim_fe <- plot_constants$pc2_lim
pc1_lab_fe <- plot_constants$pc1_lab
pc2_lab_fe <- plot_constants$pc2_lab
umap_point_size_fe <- plot_constants$umap_point_size
umap_point_alpha_fe <- plot_constants$umap_point_alpha

out_file <- "SupplementaryFigure8_reproduced.png"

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
  patient_embedding_fe,
  c(
    "Primary_cancer_group",
    "Cancer_group_plot",
    "n_domains_available",
    "vulnerability_burden",
    "UMAP1",
    "UMAP2",
    "PC1",
    "PC2"
  ),
  "patient_embedding_plot"
)

check_cols(
  pca_loadings_plot_fe,
  c(
    "Domain",
    "Domain_label_wrap",
    "xend",
    "yend",
    "label_domain"
  ),
  "pca_loadings_plot"
)

# ---------------------------------------------------------
# Harmonize types
# ---------------------------------------------------------

patient_embedding_fe <- patient_embedding_fe %>%
  mutate(
    Primary_cancer_group = as.character(Primary_cancer_group),
    Cancer_group_plot = as.character(Cancer_group_plot),
    Cancer_group_plot = factor(
      Cancer_group_plot,
      levels = names(cancer_palette_fe)
    ),
    n_domains_available = as.integer(n_domains_available),
    vulnerability_burden = as.numeric(vulnerability_burden),
    vulnerability_burden_z = as.numeric(vulnerability_burden_z),
    vulnerability_burden_group = as.character(vulnerability_burden_group),
    UMAP1 = as.numeric(UMAP1),
    UMAP2 = as.numeric(UMAP2),
    PC1 = as.numeric(PC1),
    PC2 = as.numeric(PC2)
  )

pca_loadings_plot_fe <- pca_loadings_plot_fe %>%
  mutate(
    Domain = as.character(Domain),
    Domain = factor(Domain, levels = domain_order),
    Domain_label_wrap = as.character(Domain_label_wrap),
    xend = as.numeric(xend),
    yend = as.numeric(yend),
    label_domain = as.logical(label_domain)
  )

# ---------------------------------------------------------
# Plot theme
# ---------------------------------------------------------

base_theme_fe <- theme(
  plot.title = element_text(
    size = 13,
    face = "bold",
    hjust = 0,
    color = "grey10"
  ),
  axis.title = element_text(
    size = 12,
    face = "bold",
    color = "grey15"
  ),
  axis.text = element_text(
    size = 12,
    face = "bold",
    color = "grey25"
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
  ),
  panel.grid.major = element_line(
    color = "grey92",
    linewidth = 0.25
  ),
  panel.grid.minor = element_blank()
)

umap_axis_labs_fe <- labs(
  x = "UMAP 1",
  y = "UMAP 2"
)

# =========================================================
# Panel A
# =========================================================

p_feA <- ggplot(
  patient_embedding_fe,
  aes(
    x = UMAP1,
    y = UMAP2,
    color = Cancer_group_plot
  )
) +
  geom_point(
    size = umap_point_size_fe,
    alpha = 0.78,
    stroke = 0,
    shape = 16
  ) +
  scale_color_manual(
    values = cancer_palette_fe,
    name = "Cancer group",
    drop = FALSE
  ) +
  labs(
    title = "A  Patient phenomic map by cancer group"
  ) +
  umap_axis_labs_fe +
  theme_classic(base_size = 12) +
  base_theme_fe +
  theme(
    legend.title = element_blank(),
    legend.position = "right",
    legend.text = element_text(size = 10, face = "bold"),
    legend.key.height = unit(0.28, "cm"),
    legend.key.width = unit(0.35, "cm"),
    plot.margin = margin(5, 8, 5, 5, unit = "pt")
  ) +
  guides(
    color = guide_legend(
      override.aes = list(
        size = 2.8,
        alpha = 1
      )
    )
  )

# =========================================================
# Panel B
# =========================================================

patient_embedding_burden_plot_fe <- patient_embedding_fe %>%
  arrange(vulnerability_burden)

p_feB <- ggplot(
  patient_embedding_burden_plot_fe,
  aes(
    x = UMAP1,
    y = UMAP2,
    color = vulnerability_burden
  )
) +
  geom_point(
    size = umap_point_size_fe,
    alpha = umap_point_alpha_fe,
    stroke = 0,
    shape = 16
  ) +
  scale_color_viridis_c(
    option = "magma",
    direction = 1,
    name = "Vulnerability\nburden"
  ) +
  labs(
    title = "B  Patient phenomic map by burden"
  ) +
  umap_axis_labs_fe +
  theme_classic(base_size = 12) +
  base_theme_fe +
  theme(
    legend.position = "right",
    legend.key.height = unit(1.4, "cm"),
    legend.key.width = unit(0.35, "cm"),
    plot.margin = margin(5, 5, 5, 8, unit = "pt")
  )

# =========================================================
# Panel C
# =========================================================

patient_embedding_coverage_plot_fe <- patient_embedding_fe %>%
  arrange(n_domains_available)

coverage_breaks_fe <- c(
  min(patient_embedding_fe$n_domains_available, na.rm = TRUE),
  6,
  8,
  10,
  max(patient_embedding_fe$n_domains_available, na.rm = TRUE)
) %>%
  unique() %>%
  sort()

p_feC <- ggplot(
  patient_embedding_coverage_plot_fe,
  aes(
    x = UMAP1,
    y = UMAP2,
    color = n_domains_available
  )
) +
  geom_point(
    size = umap_point_size_fe,
    alpha = umap_point_alpha_fe,
    stroke = 0,
    shape = 16
  ) +
  scale_color_viridis_c(
    option = "viridis",
    direction = 1,
    breaks = coverage_breaks_fe,
    name = "Available\nhost-system\ndomains"
  ) +
  labs(
    title = "C  Patient phenomic map by domain coverage"
  ) +
  umap_axis_labs_fe +
  theme_classic(base_size = 12) +
  base_theme_fe +
  theme(
    legend.position = "right",
    legend.key.height = unit(1.4, "cm"),
    legend.key.width = unit(0.35, "cm"),
    plot.margin = margin(5, 8, 5, 5, unit = "pt")
  )

# =========================================================
# Panel D
# =========================================================

p_feD <- ggplot() +
  geom_hline(
    yintercept = 0,
    color = "grey82",
    linewidth = 0.35
  ) +
  geom_vline(
    xintercept = 0,
    color = "grey82",
    linewidth = 0.35
  ) +
  geom_point(
    data = patient_embedding_fe,
    aes(
      x = PC1,
      y = PC2
    ),
    color = "grey72",
    size = 0.50,
    alpha = 0.16,
    stroke = 0,
    shape = 16
  ) +
  geom_segment(
    data = pca_loadings_plot_fe,
    aes(
      x = 0,
      y = 0,
      xend = xend,
      yend = yend,
      color = Domain
    ),
    arrow = arrow(
      length = unit(0.18, "cm"),
      type = "closed"
    ),
    linewidth = 1.05,
    alpha = 0.95,
    inherit.aes = FALSE
  ) +
  ggrepel::geom_text_repel(
    data = pca_loadings_plot_fe %>%
      filter(label_domain),
    aes(
      x = xend * 1.06,
      y = yend * 1.06,
      label = Domain_label_wrap,
      color = Domain
    ),
    size = 3.05,
    fontface = "bold",
    box.padding = 0.35,
    point.padding = 0.15,
    segment.color = "grey55",
    segment.linewidth = 0.25,
    max.overlaps = Inf,
    min.segment.length = 0,
    show.legend = FALSE,
    inherit.aes = FALSE
  ) +
  scale_color_manual(
    values = domain_palette,
    name = "Domain"
  ) +
  labs(
    title = "D  Domain loadings in patient phenomic space",
    x = pc1_lab_fe,
    y = pc2_lab_fe
  ) +
  theme_classic(base_size = 12) +
  base_theme_fe +
  theme(
    legend.position = "none",
    plot.margin = margin(5, 5, 5, 8, unit = "pt")
  ) +
  coord_equal(
    xlim = pc1_lim_fe,
    ylim = pc2_lim_fe,
    clip = "off"
  )

# =========================================================
# Combine with patchwork
# =========================================================

fancyE_top <- p_feA + p_feB +
  patchwork::plot_layout(
    widths = c(1.10, 1.00),
    guides = "keep"
  )

fancyE_bottom <- p_feC + p_feD +
  patchwork::plot_layout(
    widths = c(1.10, 1.00),
    guides = "keep"
  )

fancyE_final <- fancyE_top / fancyE_bottom +
  patchwork::plot_layout(
    heights = c(1.05, 1.00),
    guides = "keep"
  ) +
  patchwork::plot_annotation(
    theme = theme(
      plot.background = element_rect(
        fill = "white",
        color = NA
      ),
      plot.margin = margin(
        6,
        6,
        6,
        6,
        unit = "pt"
      )
    )
  )

print(fancyE_final)

ggsave(
  filename = out_file,
  plot = fancyE_final,
  width = 12,
  height = 10,
  dpi = 300,
  bg = "white",
  limitsize = FALSE
)

cat("\n=========================================================\n")
cat("Supplementary Figure 8 reproduced successfully.\n")
cat("Output file:\n")
cat("  ", out_file, "\n", sep = "")
cat("=========================================================\n")













