
# =========================================================
# Figure3_code.R
#
# The Laboratory Evolution of Cancer
#
# Figure 3:
# Robustness of host-system phenomic patterns to sampling
# density and treatment exposure
#
# This script reproduces Figure 3 using the de-identified
# figure-level dataset `Figure3_data.rds`.
#
# No raw clinical files are required.
#
# Expected input:
#   Figure3_data.rds
#
# Expected output:
#   Figure3_reproduced.png
# =========================================================

# ---------------------------------------------------------
# 0. Packages
# ---------------------------------------------------------

packages <- c(
  "dplyr",
  "tidyr",
  "ggplot2",
  "forcats",
  "stringr",
  "scales",
  "viridis",
  "cowplot",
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
# 1. Input and output paths
# ---------------------------------------------------------

data_file <- "Figure3_data.rds"

if (!file.exists(data_file)) {
  stop("Figure3_data.rds was not found in the working directory.")
}

fig3 <- readRDS(data_file)

required_elements <- c(
  "density",
  "domain_coverage",
  "sampling_sensitivity",
  "treatment_domain",
  "treatment_adjusted_effects",
  "plot_constants"
)

missing_elements <- setdiff(required_elements, names(fig3))

if (length(missing_elements) > 0) {
  stop(
    "Figure3_data.rds is missing required elements: ",
    paste(missing_elements, collapse = ", ")
  )
}

fig3_density <- fig3$density
fig3_domain_coverage <- fig3$domain_coverage
fig3_sampling_sensitivity <- fig3$sampling_sensitivity
fig3_treatment_domain <- fig3$treatment_domain
fig3_effects <- fig3$treatment_adjusted_effects

plot_constants <- fig3$plot_constants

fig3_cancer_order <- plot_constants$fig3_cancer_order
fig3_cancer_levels_y <- plot_constants$fig3_cancer_levels_y
domain_order <- plot_constants$domain_order
domain_label_short <- plot_constants$domain_label_short
domain_palette <- plot_constants$domain_palette
fig3_sampling_rho_label <- plot_constants$fig3_sampling_rho_label
fig3_rho_label <- plot_constants$fig3_rho_label

out_file <- "Figure3_reproduced.png"

# ---------------------------------------------------------
# 2. Check required columns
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
  fig3_density,
  c("Primary_cancer_group", "time_window", "n_patients", "label"),
  "density"
)

check_cols(
  fig3_domain_coverage,
  c("Primary_cancer_group", "Domain", "coverage_pct", "label"),
  "domain_coverage"
)

check_cols(
  fig3_sampling_sensitivity,
  c("Domain", "Primary_cancer_group", "main_effect", "restricted_effect"),
  "sampling_sensitivity"
)

check_cols(
  fig3_treatment_domain,
  c("treatment_combo", "Domain", "mean_domain_score_plot", "label"),
  "treatment_domain"
)

check_cols(
  fig3_effects,
  c("Domain", "Primary_cancer_group", "unadjusted_effect", "adjusted_effect"),
  "treatment_adjusted_effects"
)

# ---------------------------------------------------------
# 3. Plot constants and color palettes
# ---------------------------------------------------------

time_labels <- c(
  "0-3 m",
  "3-6 m",
  "6-12 m",
  "12-24 m"
)

treatment_combo_order <- c(
  "None recorded",
  "Chemo only",
  "Immuno only",
  "Radio only",
  "Chemo + immuno",
  "Chemo + radio",
  "Immuno + radio",
  "Triple therapy"
)

soft_seq_cols <- c(
  "#F7FBFF",
  "#DEEBF7",
  "#C6DBEF",
  "#FEE8C8",
  "#FDBB84",
  "#E78AC3"
)

coverage_cols <- c(
  "#74A9CF",
  "#D0E1F2",
  "#F7F7F7",
  "#FDE0DD",
  "#F4A3B8"
)

# ---------------------------------------------------------
# 4. Harmonize factors
# ---------------------------------------------------------

fig3_density <- fig3_density %>%
  mutate(
    Primary_cancer_group = factor(
      Primary_cancer_group,
      levels = fig3_cancer_levels_y
    ),
    time_window = factor(
      time_window,
      levels = time_labels
    ),
    n_patients = as.numeric(n_patients),
    label = as.character(label)
  )

fig3_domain_coverage <- fig3_domain_coverage %>%
  mutate(
    Primary_cancer_group = factor(
      Primary_cancer_group,
      levels = fig3_cancer_levels_y
    ),
    Domain = factor(
      Domain,
      levels = domain_order
    ),
    coverage_pct = as.numeric(coverage_pct),
    label = as.character(label)
  )

fig3_sampling_sensitivity <- fig3_sampling_sensitivity %>%
  mutate(
    Domain = factor(
      Domain,
      levels = domain_order
    ),
    Primary_cancer_group = as.character(Primary_cancer_group),
    main_effect = as.numeric(main_effect),
    restricted_effect = as.numeric(restricted_effect)
  )

fig3_treatment_domain <- fig3_treatment_domain %>%
  mutate(
    treatment_combo = factor(
      treatment_combo,
      levels = rev(treatment_combo_order)
    ),
    Domain = factor(
      Domain,
      levels = domain_order
    ),
    mean_domain_score_plot = as.numeric(mean_domain_score_plot),
    label = as.character(label)
  )

fig3_effects <- fig3_effects %>%
  mutate(
    Domain = factor(
      Domain,
      levels = domain_order
    ),
    Primary_cancer_group = as.character(Primary_cancer_group),
    unadjusted_effect = as.numeric(unadjusted_effect),
    adjusted_effect = as.numeric(adjusted_effect)
  )

# ---------------------------------------------------------
# 5. Plot theme
# ---------------------------------------------------------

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

# =========================================================
# 6A. Panel A: Longitudinal data density
# =========================================================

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

# =========================================================
# 6B. Panel B: Host-system domain coverage
# =========================================================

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

# =========================================================
# 6C. Panel C: Sampling-density sensitivity
# =========================================================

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
  ) +
  guides(
    color = guide_legend(
      ncol = 1,
      override.aes = list(
        size = 3.4,
        alpha = 1
      )
    )
  )

# =========================================================
# 6D. Panel D: Treatment-associated domain shifts
# =========================================================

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

# =========================================================
# 6E. Panel E: Treatment-adjusted cancer-domain effects
# =========================================================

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

effect_lim <- min(
  max(effect_lim, 0.5),
  2.0
)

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

# =========================================================
# 7. Combine Figure 3
# =========================================================

fig3_top <- cowplot::plot_grid(
  p_fig3A,
  p_fig3B,
  nrow = 1,
  rel_widths = c(1.00, 1.20),
  align = "h",
  axis = "tb"
)

fig3_middle <- cowplot::plot_grid(
  p_fig3C,
  p_fig3D,
  nrow = 1,
  rel_widths = c(0.95, 1.25),
  align = "h",
  axis = "tb"
)

fig3_E_row <- cowplot::plot_grid(
  NULL,
  p_fig3E,
  NULL,
  nrow = 1,
  rel_widths = c(0.18, 1.00, 0.18)
)

fig3_final <- cowplot::plot_grid(
  fig3_top,
  fig3_middle,
  fig3_E_row,
  ncol = 1,
  rel_heights = c(1.00, 1.00, 1.12),
  align = "v",
  axis = "lr"
)

print(fig3_final)

# =========================================================
# 8. Save Figure 3
# =========================================================

ggsave(
  filename = out_file,
  plot = fig3_final,
  width = 12,
  height = 10,
  dpi = 300,
  bg = "white",
  limitsize = FALSE
)

cat("\n=========================================================\n")
cat("Figure 3 reproduced successfully.\n")
cat("Output file:\n")
cat("  ", out_file, "\n", sep = "")
cat("=========================================================\n")









