
# =========================================================
# Figure6_code.R
#
# The Laboratory Evolution of Cancer
#
# Figure 6:
# Prognostic relevance of systemic vulnerability and
# pre-landmark longitudinal host-system trajectories
#
# This script reproduces Figure 6 using the de-identified
# figure-level dataset `Figure6_data.rds`.
#
# No raw survival, clinical, or laboratory files are required.
#
# Expected input:
#   Figure6_data.rds
#
# Expected output:
#   Figure6_reproduced.png
# =========================================================

# ---------------------------------------------------------
# 0. Packages
# ---------------------------------------------------------

packages <- c(
  "dplyr",
  "tidyr",
  "stringr",
  "ggplot2",
  "forcats",
  "scales",
  "cowplot",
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

# ---------------------------------------------------------
# 1. Load data
# ---------------------------------------------------------

data_file <- "Figure6_data.rds"

if (!file.exists(data_file)) {
  stop("Figure6_data.rds was not found in the working directory.")
}

fig6 <- readRDS(data_file)

required_elements <- c(
  "km_curve_baseline",
  "baseline_cox_results",
  "cindex_summary",
  "prelandmark_cox_results",
  "adjusted_survival_curves",
  "cancer_stratified_cox",
  "plot_constants"
)

missing_elements <- setdiff(required_elements, names(fig6))

if (length(missing_elements) > 0) {
  stop(
    "Figure6_data.rds is missing required elements: ",
    paste(missing_elements, collapse = ", ")
  )
}

km_curve_fig6A <- fig6$km_curve_baseline
cox_baseline_results_fig6B <- fig6$baseline_cox_results
cindex_summary_fig6C <- fig6$cindex_summary
cox_prelandmark_results_fig6D <- fig6$prelandmark_cox_results
adjusted_curve_data_fig6E <- fig6$adjusted_survival_curves
cox_cancer_stratified_fig6F <- fig6$cancer_stratified_cox

plot_constants <- fig6$plot_constants

vulnerability_group_levels <- plot_constants$vulnerability_group_levels
vulnerability_palette <- plot_constants$vulnerability_palette
vulnerability_short_labels <- plot_constants$vulnerability_short_labels
panelA_logrank_label <- plot_constants$panelA_logrank_label
panelE_adjusted_p_label <- plot_constants$panelE_adjusted_p_label
prelandmark_model_palette <- plot_constants$prelandmark_model_palette

out_file <- "Figure6_reproduced.png"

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
  km_curve_fig6A,
  c("time", "surv", "strata"),
  "km_curve_baseline"
)

check_cols(
  cox_baseline_results_fig6B,
  c("estimate", "conf.low", "conf.high", "Variable_label", "HR_label"),
  "baseline_cox_results"
)

check_cols(
  cindex_summary_fig6C,
  c("Model", "C_index", "lower", "upper", "Cindex_label"),
  "cindex_summary"
)

check_cols(
  cox_prelandmark_results_fig6D,
  c("estimate", "conf.low", "conf.high", "Variable_label", "Model_type", "HR_label"),
  "prelandmark_cox_results"
)

check_cols(
  adjusted_curve_data_fig6E,
  c("time", "surv", "lower", "upper", "strata"),
  "adjusted_survival_curves"
)

check_cols(
  cox_cancer_stratified_fig6F,
  c("Primary_cancer_group", "estimate", "conf.low", "conf.high", "N_model", "Events_model"),
  "cancer_stratified_cox"
)

# ---------------------------------------------------------
# 4. Harmonize data types
# ---------------------------------------------------------

km_curve_fig6A <- km_curve_fig6A %>%
  mutate(
    time = as.numeric(time),
    surv = as.numeric(surv),
    lower = as.numeric(lower),
    upper = as.numeric(upper),
    strata = factor(
      strata,
      levels = vulnerability_group_levels
    )
  )

cox_baseline_results_fig6B <- cox_baseline_results_fig6B %>%
  mutate(
    estimate = as.numeric(estimate),
    conf.low = as.numeric(conf.low),
    conf.high = as.numeric(conf.high),
    Variable_label = factor(
      Variable_label,
      levels = rev(unique(Variable_label))
    ),
    HR_label = as.character(HR_label)
  )

cindex_summary_fig6C <- cindex_summary_fig6C %>%
  mutate(
    Model = factor(Model, levels = Model),
    C_index = as.numeric(C_index),
    lower = as.numeric(lower),
    upper = as.numeric(upper),
    Cindex_label = as.character(Cindex_label)
  )

cox_prelandmark_results_fig6D <- cox_prelandmark_results_fig6D %>%
  mutate(
    estimate = as.numeric(estimate),
    conf.low = as.numeric(conf.low),
    conf.high = as.numeric(conf.high),
    Variable_label = factor(
      Variable_label,
      levels = rev(unique(Variable_label))
    ),
    Model_type = as.character(Model_type),
    HR_label = as.character(HR_label)
  )

adjusted_curve_data_fig6E <- adjusted_curve_data_fig6E %>%
  mutate(
    time = as.numeric(time),
    surv = as.numeric(surv),
    lower = as.numeric(lower),
    upper = as.numeric(upper),
    strata = factor(
      strata,
      levels = vulnerability_group_levels
    )
  )

cox_cancer_stratified_fig6F <- cox_cancer_stratified_fig6F %>%
  mutate(
    Primary_cancer_group = factor(
      Primary_cancer_group,
      levels = rev(unique(Primary_cancer_group))
    ),
    estimate = as.numeric(estimate),
    conf.low = as.numeric(conf.low),
    conf.high = as.numeric(conf.high),
    N_model = as.numeric(N_model),
    Events_model = as.numeric(Events_model)
  )

# =========================================================
# 5A. Panel A: KM survival curves
# =========================================================

p_fig6A <- km_curve_fig6A %>%
  ggplot(
    aes(
      x = time,
      y = surv,
      color = strata
    )
  ) +
  geom_step(
    linewidth = 0.9
  ) +
  annotate(
    "text",
    x = 4,
    y = 0.18,
    label = panelA_logrank_label,
    hjust = 0,
    size = 4.0,
    fontface = "bold"
  ) +
  scale_color_manual(
    values = vulnerability_palette,
    labels = vulnerability_short_labels,
    name = NULL
  ) +
  scale_y_continuous(
    limits = c(0, 1.02),
    breaks = c(0, 0.25, 0.50, 0.75, 1.00)
  ) +
  labs(
    title = "A  Overall survival by baseline systemic vulnerability",
    x = "Months from baseline",
    y = "Overall survival probability"
  ) +
  theme_classic(base_size = 12) +
  theme(
    plot.title = element_text(size = 13, face = "bold"),
    axis.title = element_text(size = 12, face = "bold"),
    axis.text = element_text(size = 11, face = "bold"),
    legend.text = element_text(size = 10, face = "bold"),
    legend.position = "top"
  )

# =========================================================
# 5B. Panel B: baseline Cox forest plot
# =========================================================

xmax_fig6B <- max(cox_baseline_results_fig6B$conf.high, na.rm = TRUE)
xmax_fig6B <- max(1.8, xmax_fig6B * 1.55)

p_fig6B <- cox_baseline_results_fig6B %>%
  ggplot(
    aes(
      x = estimate,
      y = Variable_label
    )
  ) +
  geom_vline(
    xintercept = 1,
    linetype = "dashed",
    color = "grey50",
    linewidth = 0.5
  ) +
  geom_errorbarh(
    aes(
      xmin = conf.low,
      xmax = conf.high
    ),
    height = 0.18,
    linewidth = 0.65,
    color = "grey25"
  ) +
  geom_point(
    size = 3.0,
    color = "#B2182B"
  ) +
  geom_text(
    aes(
      x = xmax_fig6B,
      label = HR_label
    ),
    hjust = 1,
    size = 3.1,
    fontface = "bold",
    color = "grey15"
  ) +
  scale_x_log10(
    limits = c(
      min(0.8, min(cox_baseline_results_fig6B$conf.low, na.rm = TRUE) * 0.9),
      xmax_fig6B
    ),
    breaks = c(0.75, 1, 1.25, 1.5, 2, 3),
    labels = c("0.75", "1", "1.25", "1.5", "2", "3")
  ) +
  labs(
    title = "B  Baseline vulnerability Cox models",
    x = "Hazard ratio per 1 SD increase",
    y = NULL
  ) +
  coord_cartesian(clip = "off") +
  theme_classic(base_size = 12) +
  theme(
    plot.title = element_text(size = 13, face = "bold"),
    axis.title = element_text(size = 12, face = "bold"),
    axis.text = element_text(size = 10.5, face = "bold"),
    panel.grid.major.x = element_line(color = "grey90", linewidth = 0.25),
    plot.margin = margin(5, 18, 5, 5, unit = "pt")
  )

# =========================================================
# 5C. Panel C: C-index improvement
# =========================================================

p_fig6C <- cindex_summary_fig6C %>%
  ggplot(
    aes(
      x = C_index,
      y = forcats::fct_rev(Model)
    )
  ) +
  geom_col(
    aes(fill = C_index),
    width = 0.68,
    alpha = 0.92
  ) +
  geom_errorbarh(
    aes(
      xmin = lower,
      xmax = upper
    ),
    height = 0.18,
    linewidth = 0.55,
    color = "grey20"
  ) +
  geom_text(
    aes(label = Cindex_label),
    hjust = -0.08,
    size = 3.1,
    fontface = "bold",
    color = "grey15"
  ) +
  scale_fill_gradientn(
    colors = c("#D1E5F0", "#FDB863", "#B2182B"),
    guide = "none"
  ) +
  scale_x_continuous(
    limits = c(
      max(0.4, min(cindex_summary_fig6C$lower, na.rm = TRUE) - 0.04),
      min(1.0, max(cindex_summary_fig6C$upper, na.rm = TRUE) + 0.10)
    )
  ) +
  labs(
    title = "C  Prognostic discrimination",
    x = "Harrell's C-index",
    y = NULL
  ) +
  theme_classic(base_size = 12) +
  theme(
    plot.title = element_text(size = 13, face = "bold"),
    axis.title = element_text(size = 12, face = "bold"),
    axis.text = element_text(size = 10.5, face = "bold"),
    panel.grid.major.x = element_line(color = "grey90", linewidth = 0.25)
  )

# =========================================================
# 5D. Panel D: landmark Cox forest plot
# =========================================================

p_fig6D <- cox_prelandmark_results_fig6D %>%
  ggplot(
    aes(
      x = estimate,
      y = Variable_label,
      color = Model_type
    )
  ) +
  geom_vline(
    xintercept = 1,
    linetype = "dashed",
    color = "grey50",
    linewidth = 0.5
  ) +
  geom_errorbarh(
    aes(
      xmin = conf.low,
      xmax = conf.high
    ),
    height = 0.18,
    linewidth = 0.65
  ) +
  geom_point(size = 3.0) +
  scale_color_manual(
    values = prelandmark_model_palette,
    labels = c(
      "Continuous burden",
      "Trajectory archetype"
    ),
    name = NULL
  ) +
  scale_x_log10(
    breaks = c(0.5, 0.75, 1, 1.5, 2, 3, 5),
    labels = c("0.5", "0.75", "1", "1.5", "2", "3", "5")
  ) +
  labs(
    title = "D  Landmark Cox models",
    x = "Hazard ratio",
    y = NULL
  ) +
  theme_classic(base_size = 12) +
  theme(
    plot.title = element_text(size = 13, face = "bold"),
    axis.title = element_text(size = 12, face = "bold"),
    axis.text = element_text(size = 10.5, face = "bold"),
    legend.position = "top",
    legend.text = element_text(size = 10, face = "bold"),
    panel.grid.major.x = element_line(color = "grey90", linewidth = 0.25)
  )

# =========================================================
# 5E. Panel E: adjusted survival curves
# =========================================================

p_fig6E <- adjusted_curve_data_fig6E %>%
  ggplot(
    aes(
      x = time,
      y = surv,
      color = strata,
      fill = strata
    )
  ) +
  geom_ribbon(
    aes(
      ymin = lower,
      ymax = upper
    ),
    alpha = 0.12,
    color = NA
  ) +
  geom_step(
    linewidth = 0.85
  ) +
  annotate(
    "text",
    x = 4,
    y = 0.18,
    label = panelE_adjusted_p_label,
    hjust = 0,
    size = 4.2,
    fontface = "bold"
  ) +
  scale_color_manual(
    values = vulnerability_palette,
    labels = vulnerability_short_labels,
    name = NULL
  ) +
  scale_fill_manual(
    values = vulnerability_palette,
    labels = vulnerability_short_labels,
    name = NULL
  ) +
  scale_y_continuous(
    limits = c(0, 1.02),
    breaks = c(0, 0.25, 0.50, 0.75, 1.00)
  ) +
  labs(
    title = "E  Adjusted survival by baseline vulnerability",
    x = "Months from baseline",
    y = "Adjusted survival probability"
  ) +
  theme_classic(base_size = 12) +
  theme(
    plot.title = element_text(size = 13, face = "bold"),
    axis.title = element_text(size = 12, face = "bold"),
    axis.text = element_text(size = 11, face = "bold"),
    legend.position = "top",
    legend.text = element_text(size = 10, face = "bold")
  )

# =========================================================
# 5F. Panel F: cancer-stratified association
# =========================================================

p_fig6F <- cox_cancer_stratified_fig6F %>%
  filter(
    !is.na(estimate),
    !is.na(conf.low),
    !is.na(conf.high)
  ) %>%
  ggplot(
    aes(
      x = estimate,
      y = Primary_cancer_group
    )
  ) +
  geom_vline(
    xintercept = 1,
    linetype = "dashed",
    color = "grey50",
    linewidth = 0.5
  ) +
  geom_errorbarh(
    aes(
      xmin = conf.low,
      xmax = conf.high
    ),
    height = 0.18,
    linewidth = 0.65,
    color = "grey25"
  ) +
  geom_point(
    aes(
      size = N_model,
      fill = Events_model
    ),
    shape = 21,
    color = "black",
    stroke = 0.3
  ) +
  scale_x_log10(
    breaks = c(0.5, 0.75, 1, 1.5, 2, 3, 5),
    labels = c("0.5", "0.75", "1", "1.5", "2", "3", "5")
  ) +
  scale_size_continuous(
    range = c(2.5, 6),
    name = "Patients"
  ) +
  scale_fill_gradientn(
    colors = c("#D1E5F0", "#FDB863", "#B2182B"),
    name = "Events"
  ) +
  labs(
    title = "F  Cancer-stratified baseline vulnerability association",
    x = "Hazard ratio per 1 SD core vulnerability",
    y = NULL
  ) +
  theme_classic(base_size = 12) +
  theme(
    plot.title = element_text(size = 13, face = "bold"),
    axis.title = element_text(size = 12, face = "bold"),
    axis.text = element_text(size = 10.5, face = "bold"),
    legend.position = "right",
    legend.box = "vertical",
    panel.grid.major.x = element_line(color = "grey90", linewidth = 0.25)
  )

# =========================================================
# 6. Combine Figure 6
# =========================================================

fig6_row1 <- cowplot::plot_grid(
  p_fig6A,
  p_fig6B,
  nrow = 1,
  rel_widths = c(0.9, 1.20),
  align = "h",
  axis = "tb"
)

fig6_row2 <- cowplot::plot_grid(
  p_fig6C,
  p_fig6D,
  nrow = 1,
  rel_widths = c(0.90, 1.18),
  align = "h",
  axis = "tb"
)

fig6_row3 <- cowplot::plot_grid(
  p_fig6E,
  p_fig6F,
  nrow = 1,
  rel_widths = c(0.9, 1.2),
  align = "h",
  axis = "tb"
)

fig6_final <- cowplot::plot_grid(
  fig6_row1,
  fig6_row2,
  fig6_row3,
  ncol = 1,
  rel_heights = c(1.00, 1.00, 1.00),
  align = "v",
  axis = "lr"
)

print(fig6_final)

# =========================================================
# 7. Save Figure 6
# =========================================================

ggsave(
  filename = out_file,
  plot = fig6_final,
  width = 12,
  height = 12,
  dpi = 300,
  bg = "white",
  limitsize = FALSE
)

cat("\n=========================================================\n")
cat("Figure 6 reproduced successfully.\n")
cat("Output file:\n")
cat("  ", out_file, "\n", sep = "")
cat("=========================================================\n")











