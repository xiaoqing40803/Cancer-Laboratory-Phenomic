
# =========================================================
# Reproduce revised Figure 3 from RDS
# Locked-denominator version
#
# Input:
#   Reviewer_reproducibility/Figure3_revised_locked_denominator_repro_package.rds
#
# Output:
#   Figure3_reproduced_from_RDS.png/pdf
# =========================================================

library(dplyr)
library(tidyr)
library(ggplot2)
library(scales)
library(cowplot)
library(grid)

# -----------------------------
# 1. Paths
# -----------------------------

repro_rds_path <- file.path(
  "Reviewer_reproducibility",
  "Figure3_revised_locked_denominator_repro_package.rds"
)

out_dir <- file.path(
  "Reviewer_reproducibility",
  "Figure3_reproduced"
)

dir.create(
  out_dir,
  showWarnings = FALSE,
  recursive = TRUE
)

if (!file.exists(repro_rds_path)) {
  stop("Cannot find RDS file: ", repro_rds_path)
}

# -----------------------------
# 2. Load RDS
# -----------------------------

fig3_pkg <- readRDS(repro_rds_path)

# Plot-ready objects
fig3_density <- fig3_pkg$plot_ready_objects$fig3_density
fig3_domain_coverage <- fig3_pkg$plot_ready_objects$fig3_domain_coverage
fig3_treatment_domain <- fig3_pkg$plot_ready_objects$fig3_treatment_domain
fig3_effects <- fig3_pkg$plot_ready_objects$fig3_effects
fig3_sampling_sensitivity <- fig3_pkg$plot_ready_objects$fig3_sampling_sensitivity

# Locked denominator audit
fig3A_revised_violations <- fig3_pkg$locked_denominator_audit$fig3A_revised_violations
fig3_locked_violation_table <- fig3_pkg$locked_denominator_audit$fig3_locked_violation_table
fig3_locked_0_3_counts <- fig3_pkg$locked_denominator_audit$fig3_locked_0_3_counts

# Constants
domain_order <- fig3_pkg$constants$domain_order
domain_label_short <- fig3_pkg$constants$domain_label_short
domain_palette <- fig3_pkg$constants$domain_palette
soft_seq_cols <- fig3_pkg$constants$soft_seq_cols
coverage_cols <- fig3_pkg$constants$coverage_cols
fig3_sampling_rho_label <- fig3_pkg$constants$fig3_sampling_rho_label
fig3_rho_label <- fig3_pkg$constants$fig3_rho_label

# -----------------------------
# 3. Locked denominator checks
# -----------------------------

if (nrow(fig3A_revised_violations) > 0) {
  stop("Fig.3A denominator audit failed: plot counts exceed locked group totals.")
}

if (nrow(fig3_locked_violation_table) > 0) {
  stop("Fig.3 denominator audit failed: window counts exceed locked group totals.")
}

message("Locked denominator checks passed.")
message("Revised 0-3 month counts:")
print(fig3_locked_0_3_counts)

# -----------------------------
# 4. Plot theme
# -----------------------------

fig3_base_theme <- theme(
  plot.title = element_text(
    size = 13,
    face = "bold",
    hjust = 0,
    color = "grey10"
  ),
  plot.subtitle = element_text(
    size = 9,
    color = "grey35",
    hjust = 0,
    margin = margin(t = 1, b = 3)
  ),
  axis.title = element_text(
    size = 9.5,
    face = "bold",
    color = "grey15"
  ),
  axis.text = element_text(
    size = 7.8,
    color = "grey20"
  ),
  legend.title = element_text(
    size = 8.4,
    face = "bold"
  ),
  legend.text = element_text(
    size = 7.2
  ),
  strip.text = element_text(
    size = 8.2,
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

# -----------------------------
# 5. Panel A
# -----------------------------

p_fig3A <- fig3_density %>%
  ggplot(
    aes(
      x = time_window,
      y = Primary_cancer_group,
      fill = n_patients
    )
  ) +
  geom_tile(
    color = "white",
    linewidth = 0.35
  ) +
  geom_text(
    aes(label = label),
    size = 3.5,
    fontface = "bold",
    color = "grey10"
  ) +
  scale_fill_gradientn(
    colors = soft_seq_cols,
    trans = "sqrt",
    name = "Patients"
  ) +
  labs(
    title = "A  Longitudinal data density",
    x = NULL,
    y = NULL
  ) +
  theme_minimal(base_size = 12) +
  fig3_base_theme +
  theme(
    axis.text.x = element_text(
      angle = 30,
      hjust = 1,
      face = "bold",
      size = 11
    ),
    axis.text.y = element_text(
      face = "bold",
      size = 10
    ),
    panel.grid = element_blank(),
    legend.position = "right",
    legend.text = element_text(size = 12, face = "bold"),
    legend.title = element_text(size = 12, face = "bold"),
    plot.margin = margin(4, 8, 4, 4, unit = "pt")
  )

# -----------------------------
# 6. Panel B
# -----------------------------

p_fig3B <- fig3_domain_coverage %>%
  ggplot(
    aes(
      x = Domain,
      y = Primary_cancer_group,
      fill = coverage_pct
    )
  ) +
  geom_tile(
    color = "white",
    linewidth = 0.35
  ) +
  geom_text(
    aes(label = label),
    size = 3.5,
    fontface = "bold",
    color = "grey10"
  ) +
  scale_fill_gradientn(
    colors = coverage_cols,
    limits = c(0, 100),
    name = "Coverage\n%"
  ) +
  scale_x_discrete(
    labels = domain_label_short,
    drop = FALSE
  ) +
  labs(
    title = "B  Host-system domain coverage",
    x = NULL,
    y = NULL
  ) +
  theme_minimal(base_size = 12) +
  fig3_base_theme +
  theme(
    axis.text.x = element_text(
      angle = 45,
      hjust = 1,
      face = "bold",
      size = 9
    ),
    axis.text.y = element_blank(),
    panel.grid = element_blank(),
    legend.position = "right",
    legend.text = element_text(size = 12, face = "bold"),
    legend.title = element_text(size = 12, face = "bold"),
    plot.margin = margin(4, 8, 4, 4, unit = "pt")
  )

# -----------------------------
# 7. Panel C
# -----------------------------

sampling_effect_lim <- max(
  abs(c(
    fig3_sampling_sensitivity$main_effect,
    fig3_sampling_sensitivity$restricted_effect
  )),
  na.rm = TRUE
)

if (!is.finite(sampling_effect_lim) || sampling_effect_lim == 0) {
  sampling_effect_lim <- 1
}

sampling_effect_lim <- min(
  max(sampling_effect_lim, 0.5),
  2.0
)

p_fig3C <- fig3_sampling_sensitivity %>%
  ggplot(
    aes(
      x = main_effect,
      y = restricted_effect,
      color = Domain
    )
  ) +
  geom_abline(
    slope = 1,
    intercept = 0,
    linetype = "dashed",
    linewidth = 0.45,
    color = "grey45"
  ) +
  geom_hline(
    yintercept = 0,
    linewidth = 0.25,
    color = "grey80"
  ) +
  geom_vline(
    xintercept = 0,
    linewidth = 0.25,
    color = "grey80"
  ) +
  geom_point(
    size = 2.0,
    alpha = 0.78
  ) +
  scale_color_manual(
    values = domain_palette,
    drop = FALSE,
    name = "Domain"
  ) +
  coord_equal(
    xlim = c(-sampling_effect_lim, sampling_effect_lim),
    ylim = c(-sampling_effect_lim, sampling_effect_lim)
  ) +
  annotate(
    "text",
    x = -sampling_effect_lim * 0.95,
    y = sampling_effect_lim * 0.92,
    label = fig3_sampling_rho_label,
    hjust = 0,
    size = 3.2,
    fontface = "bold",
    color = "grey10"
  ) +
  labs(
    title = "C  Sampling-density sensitivity",
    x = "Main cancer-domain effect",
    y = "High-sampling restricted effect"
  ) +
  theme_classic(base_size = 12) +
  fig3_base_theme +
  theme(
    axis.text.x = element_text(
      face = "bold",
      size = 12
    ),
    axis.text.y = element_text(
      face = "bold",
      size = 12
    ),
    axis.title.x = element_text(
      face = "bold",
      size = 12
    ),
    axis.title.y = element_text(
      face = "bold",
      size = 12
    ),
    legend.position = "none",
    legend.key.height = unit(0.32, "cm"),
    plot.margin = margin(4, 8, 4, 4, unit = "pt")
  )

# -----------------------------
# 8. Panel D
# -----------------------------

p_fig3D <- fig3_treatment_domain %>%
  ggplot(
    aes(
      x = Domain,
      y = treatment_combo,
      fill = mean_domain_score_plot
    )
  ) +
  geom_tile(
    color = "white",
    linewidth = 0.35
  ) +
  geom_text(
    aes(label = label),
    size = 3.5,
    fontface = "bold",
    color = "grey10"
  ) +
  scale_fill_gradient2(
    low = "#74A9CF",
    mid = "#F7F7F7",
    high = "#E78AC3",
    midpoint = 0,
    limits = c(-0.8, 0.8),
    oob = scales::squish,
    na.value = "grey92",
    name = "Mean domain\nz-score"
  ) +
  scale_x_discrete(
    labels = domain_label_short,
    drop = FALSE
  ) +
  labs(
    title = "D  Treatment-associated host-system domain shifts",
    x = NULL,
    y = NULL
  ) +
  theme_minimal(base_size = 12) +
  fig3_base_theme +
  theme(
    axis.text.x = element_text(
      angle = 40,
      hjust = 1,
      face = "bold",
      size = 10
    ),
    axis.text.y = element_text(
      face = "bold",
      size = 10
    ),
    panel.grid = element_blank(),
    legend.position = "right",
    legend.text = element_text(size = 12, face = "bold"),
    legend.title = element_text(size = 12, face = "bold"),
    plot.margin = margin(4, 8, 4, 4, unit = "pt")
  )

# -----------------------------
# 9. Panel E
# -----------------------------

effect_lim <- max(
  abs(c(
    fig3_effects$unadjusted_effect,
    fig3_effects$adjusted_effect
  )),
  na.rm = TRUE
)

if (!is.finite(effect_lim) || effect_lim == 0) {
  effect_lim <- 1
}

effect_lim <- min(max(effect_lim, 0.5), 2.0)

p_fig3E <- fig3_effects %>%
  ggplot(
    aes(
      x = unadjusted_effect,
      y = adjusted_effect,
      color = Domain
    )
  ) +
  geom_abline(
    slope = 1,
    intercept = 0,
    linetype = "dashed",
    linewidth = 0.45,
    color = "grey45"
  ) +
  geom_hline(
    yintercept = 0,
    linewidth = 0.25,
    color = "grey80"
  ) +
  geom_vline(
    xintercept = 0,
    linewidth = 0.25,
    color = "grey80"
  ) +
  geom_point(
    size = 2.0,
    alpha = 0.78
  ) +
  scale_color_manual(
    values = domain_palette,
    drop = FALSE,
    name = "Domain"
  ) +
  coord_equal(
    xlim = c(-effect_lim, effect_lim),
    ylim = c(-effect_lim, effect_lim)
  ) +
  annotate(
    "text",
    x = -effect_lim * 0.95,
    y = effect_lim * 0.92,
    label = fig3_rho_label,
    hjust = 0,
    size = 3.2,
    fontface = "bold",
    color = "grey10"
  ) +
  labs(
    title = "E  Cancer-domain effects after treatment adjustment",
    x = "Unadjusted cancer-domain effect",
    y = "Treatment-adjusted cancer-domain effect"
  ) +
  theme_classic(base_size = 12) +
  fig3_base_theme +
  theme(
    axis.text.x = element_text(
      face = "bold",
      size = 12
    ),
    axis.text.y = element_text(
      face = "bold",
      size = 12
    ),
    axis.title.x = element_text(
      face = "bold",
      size = 12
    ),
    axis.title.y = element_text(
      face = "bold",
      size = 12
    ),
    legend.position = "right",
    legend.text = element_text(size = 12, face = "bold"),
    legend.title = element_text(size = 12, face = "bold"),
    legend.key.height = unit(0.3, "cm"),
    plot.margin = margin(4, 8, 4, 4, unit = "pt")
  ) +
  guides(
    color = guide_legend(
      ncol = 1,
      override.aes = list(size = 2, alpha = 1)
    )
  )

# -----------------------------
# 10. Combine
# -----------------------------

fig3_white_blank <- ggplot() +
  theme_void() +
  theme(
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA)
  )

p_fig3A_white <- p_fig3A +
  theme(
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA),
    legend.background = element_rect(fill = "white", color = NA),
    legend.box.background = element_rect(fill = "white", color = NA)
  )

p_fig3B_white <- p_fig3B +
  theme(
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA),
    legend.background = element_rect(fill = "white", color = NA),
    legend.box.background = element_rect(fill = "white", color = NA)
  )

p_fig3C_white <- p_fig3C +
  theme(
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA),
    legend.background = element_rect(fill = "white", color = NA),
    legend.box.background = element_rect(fill = "white", color = NA)
  )

p_fig3D_white <- p_fig3D +
  theme(
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA),
    legend.background = element_rect(fill = "white", color = NA),
    legend.box.background = element_rect(fill = "white", color = NA)
  )

p_fig3E_white <- p_fig3E +
  theme(
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA),
    legend.background = element_rect(fill = "white", color = NA),
    legend.box.background = element_rect(fill = "white", color = NA)
  )

fig3_top_white <- cowplot::plot_grid(
  p_fig3A_white,
  p_fig3B_white,
  nrow = 1,
  rel_widths = c(1.00, 1.20),
  align = "h",
  axis = "tb"
)

fig3_middle_white <- cowplot::plot_grid(
  p_fig3C_white,
  p_fig3D_white,
  nrow = 1,
  rel_widths = c(0.95, 1.25),
  align = "h",
  axis = "tb"
)

fig3_E_row_white <- cowplot::plot_grid(
  fig3_white_blank,
  p_fig3E_white,
  fig3_white_blank,
  nrow = 1,
  rel_widths = c(0.18, 1.00, 0.18)
)

fig3_final_white <- cowplot::plot_grid(
  fig3_top_white,
  fig3_middle_white,
  fig3_E_row_white,
  ncol = 1,
  rel_heights = c(1.00, 1.00, 1.12),
  align = "v",
  axis = "lr"
) +
  theme(
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA)
  )

# -----------------------------
# 11. Save
# -----------------------------

ggsave(
  filename = file.path(out_dir, "Figure3_reproduced_from_RDS.pdf"),
  plot = fig3_final_white,
  width = 15,
  height = 15.5,
  units = "in",
  device = cairo_pdf,
  bg = "white"
)

ggsave(
  filename = file.path(out_dir, "Figure3_reproduced_from_RDS.png"),
  plot = fig3_final_white,
  width = 15,
  height = 15.5,
  units = "in",
  dpi = 600,
  bg = "white"
)

saveRDS(
  fig3_final_white,
  file = file.path(out_dir, "Figure3_reproduced_from_RDS.rds")
)

message("Reproduced Figure 3 saved to: ", out_dir)

