
# =========================================================
# SupplementaryFigure22_code.R
#
# Supplementary Figure 22:
# Temporal and split-sample internal validation
#
# Expected input:
#   SupplementaryFigure22_data.rds
#
# Expected output:
#   SupplementaryFigure22_reproduced.png
# =========================================================

packages <- c(
  "dplyr",
  "tidyr",
  "ggplot2",
  "stringr",
  "forcats",
  "tibble",
  "scales",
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

data_file <- "SupplementaryFigure22_data.rds"

if (!file.exists(data_file)) {
  stop("SupplementaryFigure22_data.rds was not found in the working directory.")
}

sfig22 <- readRDS(data_file)

required_elements <- c(
  "temporal_split_summary",
  "calendar_year_event_composition",
  "temporal_cox_fully_adjusted",
  "temporal_cindex_fully_adjusted",
  "sparse_panel_summary",
  "sparse_panel_binned",
  "repeated_split_hr_results",
  "plot_constants"
)

missing_elements <- setdiff(required_elements, names(sfig22))

if (length(missing_elements) > 0) {
  stop(
    "SupplementaryFigure22_data.rds is missing required elements: ",
    paste(missing_elements, collapse = ", ")
  )
}

s22_split_summary <- sfig22$temporal_split_summary
s22_year_tbl <- sfig22$calendar_year_event_composition
s22_hr_tbl <- sfig22$temporal_cox_fully_adjusted
s22_cindex_tbl <- sfig22$temporal_cindex_fully_adjusted
s22_sparse_tbl <- sfig22$sparse_panel_summary
s22_sparse_binned <- sfig22$sparse_panel_binned
split_hr_results <- sfig22$repeated_split_hr_results

plot_constants <- sfig22$plot_constants
colors_s22 <- plot_constants$colors

out_file <- "SupplementaryFigure22_reproduced.png"

# ---------------------------------------------------------
# Harmonize types
# ---------------------------------------------------------

temporal_order <- plot_constants$temporal_split_order
score_order <- plot_constants$score_order
model_order <- plot_constants$model_order
split_order <- plot_constants$split_order

s22_split_summary <- s22_split_summary %>%
  mutate(
    Temporal_split = factor(as.character(Temporal_split), levels = temporal_order),
    N = as.integer(N),
    Events = as.integer(Events)
  )

s22_year_tbl <- s22_year_tbl %>%
  mutate(
    baseline_year = as.integer(baseline_year),
    Temporal_split = factor(as.character(Temporal_split), levels = temporal_order),
    Event_status = factor(as.character(Event_status), levels = c("Death", "Censored")),
    n = as.integer(n)
  )

s22_hr_tbl <- s22_hr_tbl %>%
  mutate(
    Temporal_split = factor(as.character(Temporal_split), levels = temporal_order),
    Score = factor(as.character(Score), levels = score_order),
    hazard_ratio = as.numeric(hazard_ratio),
    conf_low = as.numeric(conf_low),
    conf_high = as.numeric(conf_high)
  )

s22_cindex_tbl <- s22_cindex_tbl %>%
  mutate(
    Temporal_split = factor(as.character(Temporal_split), levels = temporal_order),
    Model = factor(as.character(Model), levels = model_order),
    C_index = as.numeric(C_index)
  )

s22_sparse_tbl <- s22_sparse_tbl %>%
  mutate(
    Temporal_split = factor(as.character(Temporal_split), levels = temporal_order),
    Spearman_rho = as.numeric(Spearman_rho),
    Pearson_r = as.numeric(Pearson_r)
  )

s22_sparse_binned <- s22_sparse_binned %>%
  mutate(
    Temporal_split = factor(as.character(Temporal_split), levels = temporal_order),
    x_mid = as.numeric(x_mid),
    y_mean = as.numeric(y_mean),
    y_se = as.numeric(y_se),
    n_patients = as.integer(n_patients)
  )

split_hr_results <- split_hr_results %>%
  mutate(
    Split = factor(as.character(Split), levels = split_order),
    Iteration = as.integer(Iteration),
    hazard_ratio = as.numeric(hazard_ratio)
  )

# =========================================================
# Panel A
# =========================================================

p_s22A <- ggplot(
  s22_split_summary,
  aes(
    x = Temporal_split,
    y = N,
    fill = Temporal_split
  )
) +
  geom_col(
    width = 0.65,
    color = "grey30"
  ) +
  geom_text(
    aes(label = paste0("N=", N, "\nEvents=", Events)),
    vjust = -0.25,
    size = 3.5
  ) +
  scale_fill_manual(
    values = c(
      "Development: 2020-2023" = colors_s22$development,
      "Validation: 2024-2026" = colors_s22$validation
    ),
    guide = "none"
  ) +
  coord_cartesian(
    ylim = c(0, max(s22_split_summary$N, na.rm = TRUE) * 1.18)
  ) +
  labs(
    title = "A. Temporal internal validation design",
    x = NULL,
    y = "Patients"
  ) +
  theme_classic(base_size = 11) +
  theme(
    plot.title = element_text(size = 13, face = "bold"),
    axis.text.x = element_text(size = 11, face = "bold", angle = 15, hjust = 1),
    axis.text.y = element_text(size = 11, face = "bold")
  )

# =========================================================
# Panel B
# =========================================================

p_s22B <- ggplot(
  s22_year_tbl,
  aes(
    x = factor(baseline_year),
    y = n,
    fill = Event_status
  )
) +
  geom_col(
    color = "grey30",
    linewidth = 0.2
  ) +
  scale_fill_manual(
    values = c(
      "Death" = colors_s22$validation,
      "Censored" = colors_s22$censored
    )
  ) +
  labs(
    title = "B. Calendar-year composition",
    x = "Baseline laboratory year",
    y = "Patients",
    fill = NULL
  ) +
  theme_classic(base_size = 11) +
  theme(
    plot.title = element_text(size = 13, face = "bold"),
    axis.text.x = element_text(size = 11, face = "bold"),
    axis.text.y = element_text(size = 11, face = "bold"),
    axis.title.x = element_text(size = 12, face = "bold"),
    axis.title.y = element_text(size = 12, face = "bold"),
    legend.text = element_text(size = 10, face = "bold")
  )

# =========================================================
# Panel C
# =========================================================

p_s22C <- ggplot(
  s22_hr_tbl,
  aes(
    x = hazard_ratio,
    y = Score,
    color = Temporal_split
  )
) +
  geom_vline(
    xintercept = 1,
    linetype = "dashed",
    color = "grey55"
  ) +
  geom_errorbarh(
    aes(
      xmin = conf_low,
      xmax = conf_high
    ),
    height = 0.18,
    position = position_dodge(width = 0.55),
    linewidth = 0.6,
    na.rm = TRUE
  ) +
  geom_point(
    position = position_dodge(width = 0.55),
    size = 2.2,
    na.rm = TRUE
  ) +
  scale_x_log10() +
  scale_color_manual(
    values = c(
      "Development: 2020-2023" = colors_s22$development,
      "Validation: 2024-2026" = colors_s22$validation
    )
  ) +
  labs(
    title = "C. Replication of survival associations",
    x = "Adjusted HR per 1-s.d. increase",
    y = NULL,
    color = NULL
  ) +
  theme_classic(base_size = 11) +
  theme(
    plot.title = element_text(size = 13, face = "bold"),
    axis.text.x = element_text(size = 11, face = "bold"),
    axis.text.y = element_text(size = 11, face = "bold"),
    axis.title.x = element_text(size = 12, face = "bold"),
    legend.text = element_text(size = 10, face = "bold"),
    legend.position = "bottom"
  )

# =========================================================
# Panel D
# =========================================================

p_s22D <- ggplot(
  s22_cindex_tbl,
  aes(
    x = Model,
    y = C_index,
    fill = Temporal_split
  )
) +
  geom_col(
    position = position_dodge(width = 0.75),
    width = 0.65,
    color = "grey30"
  ) +
  geom_text(
    aes(label = sprintf("%.3f", C_index)),
    position = position_dodge(width = 0.75),
    vjust = -0.35,
    size = 2.4
  ) +
  scale_fill_manual(
    values = c(
      "Development: 2020-2023" = colors_s22$development,
      "Validation: 2024-2026" = colors_s22$validation
    )
  ) +
  coord_cartesian(
    ylim = c(
      min(s22_cindex_tbl$C_index, na.rm = TRUE) - 0.03,
      max(s22_cindex_tbl$C_index, na.rm = TRUE) + 0.04
    )
  ) +
  labs(
    title = "D. Discrimination across temporal subsets",
    x = NULL,
    y = "Apparent C-index",
    fill = NULL
  ) +
  theme_classic(base_size = 11) +
  theme(
    plot.title = element_text(size = 13, face = "bold"),
    axis.text.x = element_text(size = 11, face = "bold", angle = 25, hjust = 1),
    axis.text.y = element_text(size = 11, face = "bold"),
    axis.title.y = element_text(size = 12, face = "bold"),
    legend.text = element_text(size = 10, face = "bold"),
    legend.position = "bottom"
  )

# =========================================================
# Panel E
# =========================================================

p_s22E <- ggplot(
  s22_sparse_binned,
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
    linewidth = 0.6
  ) +
  facet_wrap(
    ~ Temporal_split,
    nrow = 1
  ) +
  geom_text(
    data = s22_sparse_tbl,
    aes(
      x = -Inf,
      y = Inf,
      label = paste0(
        "rho=", sprintf("%.2f", Spearman_rho),
        "\nr=", sprintf("%.2f", Pearson_r)
      )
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
    title = "E. Sparse-panel replication",
    x = "Full marker perturbation burden",
    y = "Sparse-panel burden"
  ) +
  theme_classic(base_size = 11) +
  theme(
    plot.title = element_text(size = 13, face = "bold"),
    axis.text.x = element_text(size = 11, face = "bold"),
    axis.text.y = element_text(size = 11, face = "bold"),
    axis.title.x = element_text(size = 12, face = "bold"),
    axis.title.y = element_text(size = 12, face = "bold"),
    strip.background = element_rect(fill = "grey95", color = NA),
    strip.text = element_text(size = 12, face = "bold")
  )

# =========================================================
# Panel F
# =========================================================

p_s22F <- split_hr_results %>%
  filter(!is.na(hazard_ratio)) %>%
  ggplot(
    aes(
      x = Split,
      y = hazard_ratio,
      fill = Split
    )
  ) +
  geom_hline(
    yintercept = 1,
    linetype = "dashed",
    color = "grey55"
  ) +
  geom_boxplot(
    width = 0.55,
    outlier.size = 0.6,
    alpha = 0.85
  ) +
  scale_y_log10() +
  scale_fill_manual(
    values = c(
      "Development" = colors_s22$development,
      "Held-out validation" = colors_s22$validation
    ),
    guide = "none"
  ) +
  labs(
    title = "F. Repeated split-sample HR stability",
    x = NULL,
    y = "Adjusted HR for core vulnerability"
  ) +
  theme_classic(base_size = 11) +
  theme(
    plot.title = element_text(size = 13, face = "bold"),
    axis.text.x = element_text(size = 11, face = "bold"),
    axis.text.y = element_text(size = 11, face = "bold"),
    axis.title.y = element_text(size = 12, face = "bold")
  )

# =========================================================
# Assemble S22
# =========================================================

fig_s22_row1 <- cowplot::plot_grid(
  p_s22A,
  p_s22B,
  nrow = 1,
  rel_widths = c(1, 1),
  align = "none"
)

fig_s22_row2 <- cowplot::plot_grid(
  p_s22C,
  p_s22D,
  nrow = 1,
  rel_widths = c(1, 1),
  align = "none"
)

fig_s22_row3 <- cowplot::plot_grid(
  p_s22E,
  p_s22F,
  nrow = 1,
  rel_widths = c(1, 1),
  align = "none"
)

fig_s22_final <- cowplot::plot_grid(
  fig_s22_row1,
  fig_s22_row2,
  fig_s22_row3,
  ncol = 1,
  rel_heights = c(1.00, 1.00, 1.00),
  align = "none"
)

print(fig_s22_final)

ggsave(
  filename = out_file,
  plot = fig_s22_final,
  width = 12,
  height = 12,
  dpi = 300,
  bg = "white",
  limitsize = FALSE
)

cat("\n=========================================================\n")
cat("Supplementary Figure 22 reproduced successfully.\n")
cat("Output file:\n")
cat("  ", out_file, "\n", sep = "")
cat("=========================================================\n")












