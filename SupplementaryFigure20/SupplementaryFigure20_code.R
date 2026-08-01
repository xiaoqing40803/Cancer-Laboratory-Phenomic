
# =========================================================
# SupplementaryFigure20_code.R
#
# Supplementary Figure 20:
# Host-system vulnerability versus conventional laboratory risk indices
#
# Expected input:
#   SupplementaryFigure20_data.rds
#
# Expected output:
#   SupplementaryFigure20_reproduced.png
# =========================================================

packages <- c(
  "dplyr",
  "tidyr",
  "ggplot2",
  "patchwork",
  "stringr",
  "forcats",
  "tibble",
  "scales",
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

data_file <- "SupplementaryFigure20_data.rds"

if (!file.exists(data_file)) {
  stop("SupplementaryFigure20_data.rds was not found in the working directory.")
}

sfig20 <- readRDS(data_file)

required_elements <- c(
  "correlation_matrix",
  "scatter_rho",
  "binned_relationships",
  "adjusted_cox",
  "cindex",
  "residual_cox",
  "plot_constants"
)

missing_elements <- setdiff(required_elements, names(sfig20))

if (length(missing_elements) > 0) {
  stop(
    "SupplementaryFigure20_data.rds is missing required elements: ",
    paste(missing_elements, collapse = ", ")
  )
}

s20_corr_long <- sfig20$correlation_matrix
s20_scatter_rho <- sfig20$scatter_rho
s20_scatter_binned <- sfig20$binned_relationships
s20_hr_tbl <- sfig20$adjusted_cox
s20_cindex_tbl <- sfig20$cindex
s20_resid_hr <- sfig20$residual_cox

plot_constants <- sfig20$plot_constants
colors_s20 <- plot_constants$colors

out_file <- "SupplementaryFigure20_reproduced.png"

# ---------------------------------------------------------
# Harmonize types
# ---------------------------------------------------------

s20_corr_long <- s20_corr_long %>%
  mutate(
    Var1_label = factor(
      as.character(Var1_label),
      levels = rev(unique(as.character(Var2_label)))
    ),
    Var2_label = factor(
      as.character(Var2_label),
      levels = unique(as.character(Var2_label))
    ),
    rho = as.numeric(rho)
  )

s20_scatter_binned <- s20_scatter_binned %>%
  mutate(
    Index = factor(
      as.character(Index),
      levels = unique(as.character(Index))
    ),
    x_bin_start = as.numeric(x_bin_start),
    x_bin_end = as.numeric(x_bin_end),
    x_mid = as.numeric(x_mid),
    y_mean = as.numeric(y_mean),
    y_se = as.numeric(y_se),
    y_median = as.numeric(y_median),
    n_patients = as.integer(n_patients)
  )

s20_scatter_rho <- s20_scatter_rho %>%
  mutate(
    Index = factor(
      as.character(Index),
      levels = levels(s20_scatter_binned$Index)
    ),
    label = as.character(label)
  )

s20_hr_tbl <- s20_hr_tbl %>%
  mutate(
    Label = factor(
      as.character(Label),
      levels = rev(unique(as.character(Label)))
    ),
    Group = as.character(Group),
    hazard_ratio = as.numeric(hazard_ratio),
    conf_low = as.numeric(conf_low),
    conf_high = as.numeric(conf_high)
  )

s20_cindex_tbl <- s20_cindex_tbl %>%
  mutate(
    Model = factor(
      as.character(Model),
      levels = unique(as.character(Model))
    ),
    C_index = as.numeric(C_index),
    Is_host = as.logical(Is_host)
  )

s20_resid_hr <- s20_resid_hr %>%
  mutate(
    Label = factor(
      as.character(Label),
      levels = rev(unique(as.character(Label)))
    ),
    hazard_ratio = as.numeric(hazard_ratio),
    conf_low = as.numeric(conf_low),
    conf_high = as.numeric(conf_high)
  )

# =========================================================
# Panel A
# =========================================================

p_s20A <- ggplot(
  s20_corr_long,
  aes(
    x = Var2_label,
    y = Var1_label,
    fill = rho
  )
) +
  geom_tile(
    color = "white",
    linewidth = 0.25
  ) +
  geom_text(
    aes(label = sprintf("%.2f", rho)),
    size = 3,
    fontface = "bold",
    color = "black"
  ) +
  scale_fill_gradient2(
    low = "#2166AC",
    mid = "white",
    high = "#B2182B",
    midpoint = 0,
    limits = c(-1, 1),
    name = "Spearman\nrho"
  ) +
  labs(
    title = "A. Correlation with conventional indices",
    x = NULL,
    y = NULL
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title = element_text(size = 13, face = "bold"),
    axis.text.x = element_text(size = 11, face = "bold", angle = 30, hjust = 1, vjust = 1),
    axis.text.y = element_text(size = 11, face = "bold"),
    panel.grid = element_blank(),
    legend.text = element_text(size = 10, face = "bold")
  )

# =========================================================
# Panel B
# =========================================================

p_s20B <- ggplot(
  s20_scatter_binned,
  aes(
    x = x_mid,
    y = y_mean
  )
) +
  geom_ribbon(
    aes(
      ymin = y_mean - y_se,
      ymax = y_mean + y_se
    ),
    fill = "#3C5488",
    alpha = 0.16
  ) +
  geom_point(
    aes(size = n_patients),
    alpha = 0.75,
    color = "#3C5488"
  ) +
  geom_smooth(
    method = "lm",
    se = TRUE,
    color = "#B2182B",
    linewidth = 0.55
  ) +
  facet_wrap(
    ~ Index,
    scales = "free_x",
    nrow = 1
  ) +
  geom_text(
    data = s20_scatter_rho,
    aes(
      x = -Inf,
      y = Inf,
      label = label
    ),
    inherit.aes = FALSE,
    hjust = -0.1,
    vjust = 1.2,
    size = 3.5
  ) +
  scale_size_continuous(
    range = c(1.2, 4.5),
    guide = "none"
  ) +
  labs(
    title = "B. Patient-level relationships",
    x = "Conventional index, adverse-oriented z-score",
    y = "Core vulnerability z-score"
  ) +
  theme_classic(base_size = 11) +
  theme(
    plot.title = element_text(size = 13, face = "bold"),
    axis.text.x = element_text(size = 11, face = "bold"),
    axis.text.y = element_text(size = 11, face = "bold"),
    axis.title.y = element_text(size = 12, face = "bold"),
    axis.title.x = element_text(size = 12, face = "bold"),
    strip.background = element_rect(fill = "grey95", color = NA),
    strip.text = element_text(size = 12, face = "bold")
  )

# =========================================================
# Panel C
# =========================================================

p_s20C <- ggplot(
  s20_hr_tbl,
  aes(
    x = hazard_ratio,
    y = Label,
    color = Group
  )
) +
  geom_vline(
    xintercept = 1,
    linetype = "dashed",
    color = "grey50"
  ) +
  geom_errorbarh(
    aes(
      xmin = conf_low,
      xmax = conf_high
    ),
    height = 0.18,
    linewidth = 0.5,
    na.rm = TRUE
  ) +
  geom_point(
    size = 2,
    na.rm = TRUE
  ) +
  scale_x_log10() +
  scale_color_manual(
    values = c(
      "Host-system phenomics" = "#B2182B",
      "Conventional index" = "#3C5488"
    )
  ) +
  labs(
    title = "C. Adjusted Cox associations",
    x = "Hazard ratio per 1-s.d. adverse increase",
    y = NULL,
    color = NULL
  ) +
  theme_classic(base_size = 11) +
  theme(
    plot.title = element_text(size = 13, face = "bold"),
    axis.text.x = element_text(size = 11, face = "bold"),
    axis.text.y = element_text(size = 11, face = "bold"),
    axis.title.y = element_text(size = 12, face = "bold"),
    axis.title.x = element_text(size = 12, face = "bold"),
    legend.text = element_text(size = 10, face = "bold"),
    legend.position = "bottom"
  )

# =========================================================
# Panel D
# =========================================================

p_s20D <- ggplot(
  s20_cindex_tbl,
  aes(
    x = Model,
    y = C_index,
    fill = Is_host
  )
) +
  geom_col(
    width = 0.75,
    color = "grey30"
  ) +
  geom_text(
    aes(label = sprintf("%.3f", C_index)),
    vjust = -0.35,
    size = 3.3
  ) +
  scale_fill_manual(
    values = c(
      "TRUE" = "#B2182B",
      "FALSE" = "#3C5488"
    ),
    guide = "none"
  ) +
  coord_cartesian(
    ylim = c(
      min(s20_cindex_tbl$C_index, na.rm = TRUE) - 0.02,
      max(s20_cindex_tbl$C_index, na.rm = TRUE) + 0.03
    )
  ) +
  labs(
    title = "D. Model discrimination",
    x = NULL,
    y = "Apparent C-index"
  ) +
  theme_classic(base_size = 11) +
  theme(
    plot.title = element_text(size = 13, face = "bold"),
    axis.text.x = element_text(size = 11, face = "bold", angle = 30, hjust = 1),
    axis.text.y = element_text(size = 11, face = "bold"),
    axis.title.y = element_text(size = 12, face = "bold")
  )

# =========================================================
# Panel E
# =========================================================

p_s20E <- ggplot(
  s20_resid_hr,
  aes(
    x = hazard_ratio,
    y = Label
  )
) +
  geom_vline(
    xintercept = 1,
    linetype = "dashed",
    color = "grey50"
  ) +
  geom_errorbarh(
    aes(
      xmin = conf_low,
      xmax = conf_high
    ),
    height = 0.18,
    linewidth = 0.6,
    color = "#B2182B",
    na.rm = TRUE
  ) +
  geom_point(
    size = 2.2,
    color = "#B2182B",
    na.rm = TRUE
  ) +
  scale_x_log10() +
  labs(
    title = "E. Residual vulnerability",
    x = "Adjusted HR per 1-SD residual increase",
    y = NULL
  ) +
  theme_classic(base_size = 11) +
  theme(
    plot.title = element_text(size = 13, face = "bold"),
    axis.text.x = element_text(size = 11, face = "bold", angle = 30, hjust = 1),
    axis.text.y = element_text(size = 11, face = "bold"),
    axis.title.x = element_text(size = 12, face = "bold")
  )

# =========================================================
# Assemble S20
# =========================================================

fig_s20 <- (p_s20A | p_s20B) /
  (p_s20C | p_s20D | p_s20E) +
  patchwork::plot_layout(heights = c(1.15, 1))

print(fig_s20)

ggsave(
  filename = out_file,
  plot = fig_s20,
  width = 14,
  height = 10,
  dpi = 300,
  bg = "white",
  limitsize = FALSE
)

cat("\n=========================================================\n")
cat("Supplementary Figure 20 reproduced successfully.\n")
cat("Output file:\n")
cat("  ", out_file, "\n", sep = "")
cat("=========================================================\n")



















