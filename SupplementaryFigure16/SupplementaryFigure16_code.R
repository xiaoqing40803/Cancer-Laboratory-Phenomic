
# =========================================================
# SupplementaryFigure16_code.R
#
# Supplementary Figure 16:
# Incremental predictive value of host-system phenomics
#
# Expected input:
#   SupplementaryFigure16_data.rds
#
# Expected output:
#   SupplementaryFigure16_reproduced.png
# =========================================================

packages <- c(
  "dplyr",
  "tidyr",
  "ggplot2",
  "stringr",
  "forcats",
  "tibble",
  "cowplot",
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

data_file <- "SupplementaryFigure16_data.rds"

if (!file.exists(data_file)) {
  stop("SupplementaryFigure16_data.rds was not found in the working directory.")
}

sfig16 <- readRDS(data_file)

required_elements <- c(
  "apparent_cindex",
  "bootstrap_optimism_corrected_cindex",
  "time_dependent_auc",
  "calibration_24month",
  "decision_curve_24month",
  "plot_constants"
)

missing_elements <- setdiff(required_elements, names(sfig16))

if (length(missing_elements) > 0) {
  stop(
    "SupplementaryFigure16_data.rds is missing required elements: ",
    paste(missing_elements, collapse = ", ")
  )
}

apparent_cindex_s16 <- sfig16$apparent_cindex
optimism_cindex_s16 <- sfig16$bootstrap_optimism_corrected_cindex
time_auc_s16 <- sfig16$time_dependent_auc
calibration_data_s16 <- sfig16$calibration_24month
dca_data_s16 <- sfig16$decision_curve_24month

plot_constants <- sfig16$plot_constants

model_order_s16 <- plot_constants$model_order
model_color_map_s16 <- plot_constants$model_color_map
calibration_time_s16 <- plot_constants$calibration_time
dca_time_s16 <- plot_constants$dca_time
dca_thresholds_s16 <- plot_constants$dca_thresholds

out_file <- "SupplementaryFigure16_reproduced.png"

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
  apparent_cindex_s16,
  c("Model", "C_index", "N_model", "Events_model"),
  "apparent_cindex"
)

check_cols(
  optimism_cindex_s16,
  c("Model", "Optimism_corrected_C", "Boot_valid", "N_model", "Events_model"),
  "bootstrap_optimism_corrected_cindex"
)

check_cols(
  time_auc_s16,
  c("Model", "Time_months", "AUC", "Time_label"),
  "time_dependent_auc"
)

check_cols(
  calibration_data_s16,
  c("Model", "Risk_group", "N_group", "Predicted_risk_mean", "Observed_risk"),
  "calibration_24month"
)

check_cols(
  dca_data_s16,
  c("Model", "Threshold", "Net_benefit"),
  "decision_curve_24month"
)

# ---------------------------------------------------------
# Harmonize types
# ---------------------------------------------------------

apparent_cindex_s16 <- apparent_cindex_s16 %>%
  mutate(
    Model = factor(as.character(Model), levels = model_order_s16),
    C_index = as.numeric(C_index),
    N_model = as.integer(N_model),
    Events_model = as.integer(Events_model)
  )

optimism_cindex_s16 <- optimism_cindex_s16 %>%
  mutate(
    Model = factor(as.character(Model), levels = model_order_s16),
    Optimism_corrected_C = as.numeric(Optimism_corrected_C),
    Boot_valid = as.integer(Boot_valid),
    N_model = as.integer(N_model),
    Events_model = as.integer(Events_model)
  )

time_auc_s16 <- time_auc_s16 %>%
  mutate(
    Model = factor(as.character(Model), levels = model_order_s16),
    Time_months = as.numeric(Time_months),
    Time_label = as.character(Time_label),
    AUC = as.numeric(AUC)
  )

calibration_data_s16 <- calibration_data_s16 %>%
  mutate(
    Model = factor(as.character(Model), levels = model_order_s16),
    Risk_group = as.integer(Risk_group),
    N_group = as.integer(N_group),
    Predicted_risk_mean = as.numeric(Predicted_risk_mean),
    Observed_risk = as.numeric(Observed_risk)
  )

dca_data_s16 <- dca_data_s16 %>%
  mutate(
    Model = factor(
      as.character(Model),
      levels = c(model_order_s16, "Treat all", "Treat none")
    ),
    Threshold = as.numeric(Threshold),
    Net_benefit = as.numeric(Net_benefit)
  )

# Ensure color maps include references for DCA
dca_color_map_s16 <- c(
  model_color_map_s16,
  "Treat all" = "grey50",
  "Treat none" = "black"
)

dca_linetype_map_s16 <- c(
  "Clinical" = "solid",
  "Clinical + core" = "solid",
  "Clinical + extended" = "solid",
  "Clinical + domains" = "solid",
  "Treat all" = "dashed",
  "Treat none" = "dotted"
)

# =========================================================
# Panel A. Apparent C-index
# =========================================================

p_s16A <- apparent_cindex_s16 %>%
  ggplot(
    aes(
      x = Model,
      y = C_index,
      color = Model
    )
  ) +
  geom_hline(
    yintercept = 0.50,
    linetype = "dashed",
    color = "grey55",
    linewidth = 0.45
  ) +
  geom_segment(
    aes(
      x = Model,
      xend = Model,
      y = 0.50,
      yend = C_index
    ),
    linewidth = 1.0,
    alpha = 0.75
  ) +
  geom_point(
    size = 4.0
  ) +
  geom_text(
    aes(label = sprintf("%.3f", C_index)),
    vjust = -1.0,
    size = 3.5,
    fontface = "bold",
    color = "black"
  ) +
  scale_color_manual(
    values = model_color_map_s16,
    guide = "none"
  ) +
  scale_y_continuous(
    limits = c(0.50, 0.72),
    breaks = seq(0.50, 0.72, by = 0.05)
  ) +
  labs(
    title = "A  Apparent C-index",
    x = NULL,
    y = "C-index"
  ) +
  theme_classic(base_size = 12) +
  theme(
    plot.title = element_text(size = 13, face = "bold"),
    axis.title = element_text(size = 11.5, face = "bold"),
    axis.text.x = element_text(size = 10, face = "bold", angle = 25, hjust = 1),
    axis.text.y = element_text(size = 11, face = "bold"),
    panel.grid.major.y = element_line(color = "grey90", linewidth = 0.25)
  )

# =========================================================
# Panel B. Bootstrap optimism-corrected C-index
# =========================================================

p_s16B <- optimism_cindex_s16 %>%
  ggplot(
    aes(
      x = Model,
      y = Optimism_corrected_C,
      color = Model
    )
  ) +
  geom_hline(
    yintercept = 0.50,
    linetype = "dashed",
    color = "grey55",
    linewidth = 0.45
  ) +
  geom_segment(
    aes(
      x = Model,
      xend = Model,
      y = 0.50,
      yend = Optimism_corrected_C
    ),
    linewidth = 1.0,
    alpha = 0.75
  ) +
  geom_point(
    size = 4.0
  ) +
  geom_text(
    aes(label = sprintf("%.3f", Optimism_corrected_C)),
    vjust = -1.0,
    size = 3.5,
    fontface = "bold",
    color = "black"
  ) +
  scale_color_manual(
    values = model_color_map_s16,
    guide = "none"
  ) +
  scale_y_continuous(
    limits = c(0.50, 0.72),
    breaks = seq(0.50, 0.72, by = 0.05)
  ) +
  labs(
    title = "B  Bootstrap optimism-corrected C-index",
    x = NULL,
    y = "Optimism-corrected C-index"
  ) +
  theme_classic(base_size = 12) +
  theme(
    plot.title = element_text(size = 13, face = "bold"),
    axis.title = element_text(size = 11.5, face = "bold"),
    axis.text.x = element_text(size = 10, face = "bold", angle = 25, hjust = 1),
    axis.text.y = element_text(size = 11, face = "bold"),
    panel.grid.major.y = element_line(color = "grey90", linewidth = 0.25)
  )

# =========================================================
# Panel C. Time-dependent AUC
# =========================================================

auc_y_max_s16 <- max(0.80, max(time_auc_s16$AUC, na.rm = TRUE) + 0.04)

p_s16C <- time_auc_s16 %>%
  ggplot(
    aes(
      x = Time_label,
      y = AUC,
      group = Model,
      color = Model
    )
  ) +
  geom_line(
    linewidth = 0.75
  ) +
  geom_point(
    size = 2.8
  ) +
  geom_text(
    aes(label = sprintf("%.2f", AUC)),
    vjust = -0.75,
    size = 3.0,
    fontface = "bold",
    show.legend = FALSE
  ) +
  scale_color_manual(
    values = model_color_map_s16,
    name = NULL
  ) +
  scale_y_continuous(
    limits = c(0.50, auc_y_max_s16),
    breaks = seq(0.50, 0.85, by = 0.05)
  ) +
  labs(
    title = "C  Time-dependent AUC",
    x = NULL,
    y = "AUC"
  ) +
  theme_classic(base_size = 12) +
  theme(
    plot.title = element_text(size = 13, face = "bold"),
    axis.title = element_text(size = 11.5, face = "bold"),
    axis.text = element_text(size = 10.0, face = "bold"),
    legend.position = "top",
    legend.text = element_text(size = 9.2, face = "bold"),
    panel.grid.major.y = element_line(color = "grey90", linewidth = 0.25)
  )

# =========================================================
# Panel D. Calibration
# =========================================================

cal_x_max_s16 <- max(
  0.85,
  max(calibration_data_s16$Predicted_risk_mean, na.rm = TRUE) * 1.05
)

cal_y_max_s16 <- max(
  0.85,
  max(calibration_data_s16$Observed_risk, na.rm = TRUE) * 1.05
)

p_s16D <- calibration_data_s16 %>%
  ggplot(
    aes(
      x = Predicted_risk_mean,
      y = Observed_risk,
      color = Model
    )
  ) +
  geom_abline(
    slope = 1,
    intercept = 0,
    linetype = "dashed",
    color = "grey50",
    linewidth = 0.55
  ) +
  geom_line(
    linewidth = 0.75
  ) +
  geom_point(
    size = 2.7
  ) +
  scale_color_manual(
    values = model_color_map_s16,
    name = NULL
  ) +
  scale_x_continuous(
    labels = scales::percent_format(accuracy = 1),
    limits = c(0, cal_x_max_s16)
  ) +
  scale_y_continuous(
    labels = scales::percent_format(accuracy = 1),
    limits = c(0, cal_y_max_s16)
  ) +
  labs(
    title = paste0("D  ", calibration_time_s16, "-month calibration"),
    x = "Mean predicted risk",
    y = "Observed risk"
  ) +
  theme_classic(base_size = 12) +
  theme(
    plot.title = element_text(size = 13, face = "bold"),
    axis.title = element_text(size = 11.5, face = "bold"),
    axis.text = element_text(size = 10.0, face = "bold"),
    legend.position = "top",
    legend.text = element_text(size = 9.2, face = "bold"),
    panel.grid.major = element_line(color = "grey92", linewidth = 0.25)
  )

# =========================================================
# Panel E. Decision curve analysis
# =========================================================

p_s16E <- dca_data_s16 %>%
  ggplot(
    aes(
      x = Threshold,
      y = Net_benefit,
      color = Model,
      linetype = Model
    )
  ) +
  geom_line(
    linewidth = 0.75
  ) +
  scale_color_manual(
    values = dca_color_map_s16,
    name = NULL
  ) +
  scale_linetype_manual(
    values = dca_linetype_map_s16,
    name = NULL
  ) +
  scale_x_continuous(
    labels = scales::percent_format(accuracy = 1),
    limits = c(min(dca_thresholds_s16), max(dca_thresholds_s16))
  ) +
  labs(
    title = paste0("E  ", dca_time_s16, "-month decision curve analysis"),
    x = "Risk threshold",
    y = "Net benefit"
  ) +
  theme_classic(base_size = 12) +
  theme(
    plot.title = element_text(size = 13, face = "bold"),
    axis.title = element_text(size = 11.5, face = "bold"),
    axis.text = element_text(size = 10.0, face = "bold"),
    legend.position = "top",
    legend.text = element_text(size = 8.7, face = "bold"),
    panel.grid.major = element_line(color = "grey92", linewidth = 0.25)
  )

# =========================================================
# Combine Supplementary Figure 16
# =========================================================

supp16_row1 <- cowplot::plot_grid(
  p_s16A,
  p_s16B,
  nrow = 1,
  rel_widths = c(1, 1),
  align = "h",
  axis = "tb"
)

supp16_row2 <- cowplot::plot_grid(
  p_s16C,
  p_s16D,
  nrow = 1,
  rel_widths = c(1, 1),
  align = "h",
  axis = "tb"
)

supp16_final <- cowplot::plot_grid(
  supp16_row1,
  supp16_row2,
  p_s16E,
  ncol = 1,
  rel_heights = c(1, 1, 1.05),
  align = "v",
  axis = "lr"
)

print(supp16_final)

ggsave(
  filename = out_file,
  plot = supp16_final,
  width = 12,
  height = 12,
  dpi = 300,
  bg = "white",
  limitsize = FALSE
)

cat("\n=========================================================\n")
cat("Supplementary Figure 16 reproduced successfully.\n")
cat("Output file:\n")
cat("  ", out_file, "\n", sep = "")
cat("=========================================================\n")
















