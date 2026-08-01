
# =========================================================
# SupplementaryFigure10_code.R
#
# Supplementary Figure 10:
# Treatment-adjusted preservation of cancer-domain architecture
#
# Expected input:
#   SupplementaryFigure10_data.rds
#
# Expected output:
#   SupplementaryFigure10_reproduced.png
# =========================================================

packages <- c(
  "dplyr",
  "tidyr",
  "ggplot2",
  "forcats",
  "scales",
  "cowplot",
  "tibble",
  "stringr",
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

if (!requireNamespace("ggrepel", quietly = TRUE)) {
  stop("Package 'ggrepel' is required. Please install.packages('ggrepel').")
}

data_file <- "SupplementaryFigure10_data.rds"

if (!file.exists(data_file)) {
  stop("SupplementaryFigure10_data.rds was not found in the working directory.")
}

sfig10 <- readRDS(data_file)

required_elements <- c(
  "effect_preservation",
  "domain_preservation",
  "cancer_preservation",
  "top_shift",
  "top_shift_long",
  "label_points",
  "plot_constants"
)

missing_elements <- setdiff(required_elements, names(sfig10))

if (length(missing_elements) > 0) {
  stop(
    "SupplementaryFigure10_data.rds is missing required elements: ",
    paste(missing_elements, collapse = ", ")
  )
}

effect_preservation_s10 <- sfig10$effect_preservation
domain_preservation_s10 <- sfig10$domain_preservation
cancer_preservation_s10 <- sfig10$cancer_preservation
top_shift_s10 <- sfig10$top_shift
top_shift_long_s10 <- sfig10$top_shift_long
label_points_s10 <- sfig10$label_points

plot_constants <- sfig10$plot_constants

s10_domain_palette <- plot_constants$domain_palette
s10_shift_palette <- plot_constants$shift_palette
domain_n_breaks_s10 <- plot_constants$domain_n_breaks
cancer_n_breaks_s10 <- plot_constants$cancer_n_breaks
domain_x_lim_s10 <- plot_constants$domain_x_lim
cancer_x_lim_s10 <- plot_constants$cancer_x_lim
scatter_lim_s10 <- plot_constants$scatter_lim
global_label_s10 <- plot_constants$global_label

out_file <- "SupplementaryFigure10_reproduced.png"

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
  effect_preservation_s10,
  c(
    "Domain",
    "Cancer_group",
    "n_target",
    "unadjusted_effect",
    "adjusted_effect",
    "signed_shift",
    "abs_shift"
  ),
  "effect_preservation"
)

check_cols(
  domain_preservation_s10,
  c("Domain", "n_cancer_groups", "spearman_rho", "mean_abs_shift"),
  "domain_preservation"
)

check_cols(
  cancer_preservation_s10,
  c("Cancer_group", "n_domains", "spearman_rho", "mean_abs_shift"),
  "cancer_preservation"
)

check_cols(
  top_shift_s10,
  c("pair_label", "unadjusted_effect", "adjusted_effect", "signed_shift", "abs_shift"),
  "top_shift"
)

check_cols(
  top_shift_long_s10,
  c("pair_label", "effect_type", "effect_value"),
  "top_shift_long"
)

effect_preservation_s10 <- effect_preservation_s10 %>%
  mutate(
    Domain = as.character(Domain),
    Cancer_group = as.character(Cancer_group),
    n_target = as.integer(n_target),
    unadjusted_effect = as.numeric(unadjusted_effect),
    adjusted_effect = as.numeric(adjusted_effect),
    signed_shift = as.numeric(signed_shift),
    abs_shift = as.numeric(abs_shift)
  )

label_points_s10 <- label_points_s10 %>%
  mutate(
    Domain = as.character(Domain),
    Cancer_group = as.character(Cancer_group),
    unadjusted_effect = as.numeric(unadjusted_effect),
    adjusted_effect = as.numeric(adjusted_effect)
  )

domain_preservation_s10 <- domain_preservation_s10 %>%
  mutate(
    Domain = factor(Domain, levels = rev(Domain)),
    n_cancer_groups = as.integer(n_cancer_groups),
    spearman_rho = as.numeric(spearman_rho),
    mean_abs_shift = as.numeric(mean_abs_shift)
  )

cancer_preservation_s10 <- cancer_preservation_s10 %>%
  mutate(
    Cancer_group = factor(Cancer_group, levels = rev(Cancer_group)),
    n_domains = as.integer(n_domains),
    spearman_rho = as.numeric(spearman_rho),
    mean_abs_shift = as.numeric(mean_abs_shift)
  )

top_shift_s10 <- top_shift_s10 %>%
  mutate(
    pair_label = factor(pair_label, levels = rev(pair_label)),
    unadjusted_effect = as.numeric(unadjusted_effect),
    adjusted_effect = as.numeric(adjusted_effect),
    signed_shift = as.numeric(signed_shift),
    abs_shift = as.numeric(abs_shift)
  )

top_shift_long_s10 <- top_shift_long_s10 %>%
  mutate(
    pair_label = factor(pair_label, levels = levels(top_shift_s10$pair_label)),
    effect_type = factor(effect_type, levels = c("Unadjusted", "Treatment-adjusted")),
    effect_value = as.numeric(effect_value)
  )

s10_base_theme <- theme(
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
# Panel A
# =========================================================

p_s10A <- ggplot(
  effect_preservation_s10,
  aes(
    x = unadjusted_effect,
    y = adjusted_effect
  )
) +
  geom_hline(yintercept = 0, color = "grey85", linewidth = 0.35) +
  geom_vline(xintercept = 0, color = "grey85", linewidth = 0.35) +
  geom_abline(
    slope = 1,
    intercept = 0,
    linetype = "dashed",
    linewidth = 0.7,
    color = "grey35"
  ) +
  geom_point(
    aes(
      color = Domain,
      size = n_target,
      alpha = abs_shift
    ),
    stroke = 0,
    show.legend = TRUE
  ) +
  ggrepel::geom_text_repel(
    data = label_points_s10,
    aes(
      label = paste0(Cancer_group, "\n", Domain)
    ),
    size = 2.4,
    color = "grey15",
    max.overlaps = Inf,
    box.padding = 0.3,
    point.padding = 0.2,
    min.segment.length = 0
  ) +
  annotate(
    "label",
    x = scatter_lim_s10[1],
    y = scatter_lim_s10[2],
    label = global_label_s10,
    hjust = 0,
    vjust = 1,
    size = 3.5,
    fontface = "bold",
    color = "grey15",
    fill = "white",
    label.size = 0.25
  ) +
  scale_color_manual(values = s10_domain_palette, name = "Module") +
  scale_size_continuous(range = c(1.8, 5.0), name = "Target\npatients") +
  scale_alpha_continuous(range = c(0.45, 0.95), guide = "none") +
  coord_equal(xlim = scatter_lim_s10, ylim = scatter_lim_s10) +
  labs(
    title = "A  Module-level treatment-adjusted effect preservation",
    x = "Unadjusted cancer-module effect",
    y = "Treatment-adjusted cancer-module effect"
  ) +
  theme_classic(base_size = 11) +
  s10_base_theme +
  theme(
    legend.position = "right",
    plot.margin = margin(5, 5, 5, 5, unit = "pt")
  )

# =========================================================
# Panel B
# =========================================================

p_s10B <- ggplot(
  domain_preservation_s10,
  aes(
    x = spearman_rho,
    y = Domain
  )
) +
  geom_vline(xintercept = 0, color = "grey80", linewidth = 0.4) +
  geom_segment(
    aes(x = 0, xend = spearman_rho, y = Domain, yend = Domain),
    color = "grey75",
    linewidth = 0.7
  ) +
  geom_point(
    aes(size = n_cancer_groups, color = mean_abs_shift),
    alpha = 0.92
  ) +
  geom_text(
    aes(label = ifelse(is.finite(spearman_rho), sprintf("%.2f", spearman_rho), "NA")),
    hjust = -0.45,
    size = 3.2,
    fontface = "bold",
    color = "grey20"
  ) +
  scale_size_continuous(
    breaks = domain_n_breaks_s10,
    range = c(3, 7),
    name = "Cancer\ngroups"
  ) +
  scale_color_gradientn(
    colours = c("#EFF3FF", "#9ECAE1", "#4292C6", "#084594"),
    name = "Mean\n|shift|"
  ) +
  scale_x_continuous(
    limits = domain_x_lim_s10,
    breaks = seq(-1, 1, by = 0.25)
  ) +
  labs(
    title = "B  Module-specific preservation",
    x = "Spearman rho: unadjusted vs adjusted effects",
    y = NULL
  ) +
  theme_classic(base_size = 11) +
  s10_base_theme +
  theme(
    legend.position = "right",
    axis.text.y = element_text(size = 8, face = "bold"),
    plot.margin = margin(5, 5, 5, 5, unit = "pt")
  )

# =========================================================
# Panel C
# =========================================================

p_s10C <- ggplot(
  cancer_preservation_s10,
  aes(
    x = spearman_rho,
    y = Cancer_group
  )
) +
  geom_vline(xintercept = 0, color = "grey80", linewidth = 0.4) +
  geom_segment(
    aes(x = 0, xend = spearman_rho, y = Cancer_group, yend = Cancer_group),
    color = "grey75",
    linewidth = 0.7
  ) +
  geom_point(
    aes(size = n_domains, color = mean_abs_shift),
    alpha = 0.92
  ) +
  geom_text(
    aes(label = ifelse(is.finite(spearman_rho), sprintf("%.2f", spearman_rho), "NA")),
    hjust = -0.45,
    size = 3.2,
    fontface = "bold",
    color = "grey20"
  ) +
  scale_size_continuous(
    breaks = cancer_n_breaks_s10,
    range = c(3, 7),
    name = "Modules"
  ) +
  scale_color_gradientn(
    colours = c("#FEE5D9", "#FCAE91", "#FB6A4A", "#CB181D"),
    name = "Mean\n|shift|"
  ) +
  scale_x_continuous(
    limits = cancer_x_lim_s10,
    breaks = seq(-1, 1, by = 0.25)
  ) +
  labs(
    title = "C  Cancer-specific preservation",
    x = "Spearman rho: unadjusted vs adjusted effects",
    y = NULL
  ) +
  theme_classic(base_size = 11) +
  s10_base_theme +
  theme(
    legend.position = "right",
    axis.text.y = element_text(size = 8, face = "bold"),
    plot.margin = margin(5, 5, 5, 5, unit = "pt")
  )

# =========================================================
# Panel D
# =========================================================

p_s10D <- ggplot(
  top_shift_s10,
  aes(y = pair_label)
) +
  geom_segment(
    aes(
      x = unadjusted_effect,
      xend = adjusted_effect,
      y = pair_label,
      yend = pair_label,
      color = signed_shift
    ),
    linewidth = 1.0,
    alpha = 0.85
  ) +
  geom_point(
    data = top_shift_long_s10,
    aes(
      x = effect_value,
      y = pair_label,
      shape = effect_type,
      fill = effect_type
    ),
    size = 3.0,
    color = "black",
    stroke = 0.35
  ) +
  geom_vline(xintercept = 0, color = "grey75", linewidth = 0.4) +
  scale_color_gradient2(
    low = "#2166AC",
    mid = "grey85",
    high = "#B2182B",
    midpoint = 0,
    name = "Adjusted -\nunadjusted"
  ) +
  scale_shape_manual(
    values = c("Unadjusted" = 21, "Treatment-adjusted" = 24),
    name = NULL
  ) +
  scale_fill_manual(
    values = s10_shift_palette,
    name = NULL
  ) +
  labs(
    title = "D  Largest treatment adjustment shifts",
    x = "Cancer-module effect size",
    y = NULL
  ) +
  theme_classic(base_size = 11) +
  s10_base_theme +
  theme(
    legend.position = "bottom",
    legend.direction = "horizontal",
    legend.box = "horizontal",
    legend.title = element_text(size = 8, face = "bold"),
    legend.text = element_text(size = 8, face = "bold"),
    legend.key.height = unit(0.28, "cm"),
    legend.key.width = unit(0.6, "cm"),
    axis.text.y = element_text(size = 9, face = "bold"),
    plot.margin = margin(5, 5, 5, 5, unit = "pt")
  ) +
  guides(color = "none")

# =========================================================
# Combine
# =========================================================

s10_top <- cowplot::plot_grid(
  p_s10A,
  p_s10B,
  nrow = 1,
  rel_widths = c(1.35, 1.00),
  align = "none"
)

s10_bottom <- cowplot::plot_grid(
  p_s10C,
  p_s10D,
  nrow = 1,
  rel_widths = c(1.00, 1.25),
  align = "none"
)

sfig10_final <- cowplot::plot_grid(
  s10_top,
  s10_bottom,
  ncol = 1,
  rel_heights = c(1.10, 1.00),
  align = "none"
)

print(sfig10_final)

ggsave(
  filename = out_file,
  plot = sfig10_final,
  width = 11,
  height = 8,
  dpi = 300,
  bg = "white",
  limitsize = FALSE
)

cat("\n=========================================================\n")
cat("Supplementary Figure 10 reproduced successfully.\n")
cat("Output file:\n")
cat("  ", out_file, "\n", sep = "")
cat("=========================================================\n")












