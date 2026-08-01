
# =========================================================
# SupplementaryFigure19_code.R
#
# Supplementary Figure 19:
# Longitudinal trajectory-outcome associations
#
# Expected input:
#   SupplementaryFigure19_data.rds
#
# Expected output:
#   SupplementaryFigure19_reproduced.png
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

data_file <- "SupplementaryFigure19_data.rds"

if (!file.exists(data_file)) {
  stop("SupplementaryFigure19_data.rds was not found in the working directory.")
}

sfig19 <- readRDS(data_file)

required_elements <- c(
  "trajectory_centers",
  "panelB_histogram",
  "km_curve",
  "continuous_feature_cox",
  "worsening_summary",
  "worsening_cox",
  "time_window_cox",
  "plot_constants"
)

missing_elements <- setdiff(required_elements, names(sfig19))

if (length(missing_elements) > 0) {
  stop(
    "SupplementaryFigure19_data.rds is missing required elements: ",
    paste(missing_elements, collapse = ", ")
  )
}

trajectory_centers_s19 <- sfig19$trajectory_centers
panelB_histogram_s19 <- sfig19$panelB_histogram
km_curve_s19 <- sfig19$km_curve
cox_features_s19 <- sfig19$continuous_feature_cox
worsening_summary_s19 <- sfig19$worsening_summary
worsening_cox_s19 <- sfig19$worsening_cox
window_cox_s19 <- sfig19$time_window_cox

plot_constants <- sfig19$plot_constants

landmark_time_s19 <- plot_constants$landmark_time
trajectory_time_grid_s19 <- plot_constants$trajectory_time_grid
forest_x_limits_s19 <- plot_constants$forest_x_limits
forest_x_breaks_s19 <- plot_constants$forest_x_breaks
trajectory_color_map_s19 <- plot_constants$trajectory_color_map
km_p_label_s19 <- plot_constants$km_p_label

out_file <- "SupplementaryFigure19_reproduced.png"

# ---------------------------------------------------------
# Harmonize types
# ---------------------------------------------------------

trajectory_levels_s19 <- c("Low/stable", "Intermediate", "High/worsening")

trajectory_centers_s19 <- trajectory_centers_s19 %>%
  mutate(
    trajectory_archetype = factor(
      as.character(trajectory_archetype),
      levels = trajectory_levels_s19
    ),
    Time_months = as.numeric(Time_months),
    Mean_burden_z = as.numeric(Mean_burden_z),
    SE_burden_z = as.numeric(SE_burden_z),
    N_patients = as.integer(N_patients)
  )

panelB_histogram_s19 <- panelB_histogram_s19 %>%
  mutate(
    Feature = factor(
      as.character(Feature),
      levels = c(
        "Change from first to last pre-landmark visit",
        "Slope per 3 months"
      )
    ),
    bin_start = as.numeric(bin_start),
    bin_end = as.numeric(bin_end),
    bin_mid = as.numeric(bin_mid),
    count = as.integer(count)
  )

km_curve_s19 <- km_curve_s19 %>%
  mutate(
    trajectory_archetype = factor(
      as.character(trajectory_archetype),
      levels = trajectory_levels_s19
    ),
    time = as.numeric(time),
    survival = as.numeric(survival)
  )

cox_features_s19 <- cox_features_s19 %>%
  mutate(
    Feature_label = factor(
      as.character(Feature_label),
      levels = rev(c(
        "Baseline burden",
        "Last pre-landmark burden",
        "Mean pre-landmark burden",
        "Change in burden",
        "Slope per 3 months"
      ))
    ),
    hazard_ratio = as.numeric(hazard_ratio),
    conf_low = as.numeric(conf_low),
    conf_high = as.numeric(conf_high),
    Text_label = as.character(Text_label),
    Significance = as.character(Significance)
  )

worsening_summary_s19 <- worsening_summary_s19 %>%
  mutate(
    worsening_binary = factor(
      as.character(worsening_binary),
      levels = c("Non-worsening", "Worsening")
    ),
    N_patients = as.integer(N_patients),
    Events = as.integer(Events),
    Event_rate = as.numeric(Event_rate)
  )

worsening_cox_s19 <- worsening_cox_s19 %>%
  mutate(
    Contrast = as.character(Contrast),
    hazard_ratio = as.numeric(hazard_ratio),
    conf_low = as.numeric(conf_low),
    conf_high = as.numeric(conf_high),
    Text_label = as.character(Text_label)
  )

window_cox_s19 <- window_cox_s19 %>%
  mutate(
    Window_label = factor(
      as.character(Window_label),
      levels = rev(c("0-3 months", "3-6 months", "6-12 months"))
    ),
    hazard_ratio = as.numeric(hazard_ratio),
    conf_low = as.numeric(conf_low),
    conf_high = as.numeric(conf_high),
    Text_label = as.character(Text_label),
    Significance = as.character(Significance)
  )

# =========================================================
# Panel A
# =========================================================

p_s19A <- trajectory_centers_s19 %>%
  ggplot(
    aes(
      x = Time_months,
      y = Mean_burden_z,
      color = trajectory_archetype,
      fill = trajectory_archetype
    )
  ) +
  geom_ribbon(
    aes(
      ymin = Mean_burden_z - SE_burden_z,
      ymax = Mean_burden_z + SE_burden_z
    ),
    alpha = 0.16,
    color = NA
  ) +
  geom_line(linewidth = 0.95) +
  geom_point(size = 2.6) +
  scale_color_manual(values = trajectory_color_map_s19, name = NULL) +
  scale_fill_manual(values = trajectory_color_map_s19, name = NULL) +
  scale_x_continuous(breaks = trajectory_time_grid_s19) +
  labs(
    title = "A  Pre-landmark trajectory centers",
    x = "Months from baseline",
    y = "Systemic burden, z-score"
  ) +
  theme_classic(base_size = 12) +
  theme(
    plot.title = element_text(size = 13, face = "bold"),
    axis.title = element_text(size = 11.5, face = "bold"),
    axis.text = element_text(size = 10.0, face = "bold"),
    legend.position = "top",
    legend.text = element_text(size = 10, face = "bold"),
    panel.grid.major.y = element_line(color = "grey90", linewidth = 0.25)
  )

# =========================================================
# Panel B
# =========================================================

p_s19B <- panelB_histogram_s19 %>%
  ggplot(
    aes(
      x = bin_mid,
      y = count,
      fill = Feature
    )
  ) +
  geom_vline(
    xintercept = 0,
    linetype = "dashed",
    color = "grey45",
    linewidth = 0.55
  ) +
  geom_col(
    aes(width = bin_end - bin_start),
    color = "white",
    linewidth = 0.20,
    alpha = 0.82
  ) +
  facet_wrap(
    ~ Feature,
    scales = "free_x",
    ncol = 1
  ) +
  scale_fill_manual(
    values = c(
      "Change from first to last pre-landmark visit" = "#B2182B",
      "Slope per 3 months" = "#2166AC"
    ),
    guide = "none"
  ) +
  labs(
    title = "B  Pre-landmark burden change distribution",
    x = "Longitudinal burden feature, z-score scale",
    y = "Patients"
  ) +
  theme_classic(base_size = 12) +
  theme(
    plot.title = element_text(size = 13, face = "bold"),
    strip.text = element_text(size = 10.3, face = "bold"),
    axis.title = element_text(size = 11.5, face = "bold"),
    axis.text = element_text(size = 10.5, face = "bold"),
    panel.grid.major.y = element_line(color = "grey90", linewidth = 0.25)
  )

# =========================================================
# Panel C
# =========================================================

p_s19C <- km_curve_s19 %>%
  ggplot(
    aes(
      x = time,
      y = survival,
      color = trajectory_archetype
    )
  ) +
  geom_step(linewidth = 0.9) +
  scale_color_manual(
    values = trajectory_color_map_s19,
    name = NULL
  ) +
  annotate(
    "text",
    x = max(km_curve_s19$time, na.rm = TRUE) * 0.05,
    y = 0.15,
    label = km_p_label_s19,
    hjust = 0,
    size = 3.8,
    fontface = "bold"
  ) +
  labs(
    title = "C  Landmark survival by trajectory archetype",
    x = paste0("Months after ", landmark_time_s19, "-month landmark"),
    y = "Overall survival probability"
  ) +
  theme_classic(base_size = 12) +
  theme(
    plot.title = element_text(size = 13, face = "bold"),
    axis.title = element_text(size = 11.5, face = "bold"),
    axis.text = element_text(size = 10.0, face = "bold"),
    legend.position = "top",
    legend.text = element_text(size = 10, face = "bold")
  )

# =========================================================
# Panel D
# =========================================================

p_s19D <- cox_features_s19 %>%
  ggplot(
    aes(
      x = hazard_ratio,
      y = Feature_label
    )
  ) +
  geom_vline(
    xintercept = 1,
    linetype = "dashed",
    color = "grey50",
    linewidth = 0.55
  ) +
  geom_errorbarh(
    data = cox_features_s19 %>% filter(!is.na(hazard_ratio)),
    aes(
      xmin = conf_low,
      xmax = conf_high
    ),
    height = 0.18,
    linewidth = 0.70,
    color = "grey25"
  ) +
  geom_point(
    data = cox_features_s19 %>% filter(!is.na(hazard_ratio)),
    aes(fill = Significance),
    shape = 21,
    size = 4.0,
    color = "black",
    stroke = 0.35
  ) +
  geom_text(
    aes(
      x = forest_x_limits_s19[2] * 0.98,
      label = Text_label
    ),
    hjust = 1,
    size = 3.3,
    fontface = "bold"
  ) +
  scale_x_log10(
    limits = forest_x_limits_s19,
    breaks = forest_x_breaks_s19,
    labels = as.character(forest_x_breaks_s19)
  ) +
  scale_fill_manual(
    values = c(
      "P < 0.05" = "#B2182B",
      "P < 0.10" = "#FDB863",
      "NS" = "#BDBDBD"
    ),
    name = NULL
  ) +
  labs(
    title = "D  Continuous pre-landmark features",
    x = "Hazard ratio per 1 SD increase",
    y = NULL
  ) +
  theme_classic(base_size = 12) +
  theme(
    plot.title = element_text(size = 13, face = "bold"),
    axis.title = element_text(size = 11.5, face = "bold"),
    axis.text = element_text(size = 10, face = "bold"),
    legend.position = "top",
    legend.text = element_text(size = 10, face = "bold"),
    panel.grid.major.x = element_line(color = "grey90", linewidth = 0.25),
    plot.margin = margin(5.5, 20, 5.5, 5.5)
  )

# =========================================================
# Panel E
# =========================================================

p_s19E_left <- worsening_summary_s19 %>%
  ggplot(
    aes(
      x = worsening_binary,
      y = Event_rate,
      fill = worsening_binary
    )
  ) +
  geom_col(
    width = 0.65,
    color = "black",
    linewidth = 0.25
  ) +
  geom_text(
    aes(
      label = paste0(
        scales::percent(Event_rate, accuracy = 1),
        "\n",
        Events,
        "/",
        N_patients
      )
    ),
    vjust = -0.35,
    size = 3.3,
    fontface = "bold"
  ) +
  scale_fill_manual(
    values = c(
      "Non-worsening" = "#2166AC",
      "Worsening" = "#B2182B"
    ),
    guide = "none"
  ) +
  scale_y_continuous(
    labels = scales::percent_format(accuracy = 1),
    limits = c(0, max(0.80, max(worsening_summary_s19$Event_rate, na.rm = TRUE) + 0.12))
  ) +
  labs(
    title = "E  Worsening vs non-worsening",
    x = NULL,
    y = "Landmark event rate"
  ) +
  theme_classic(base_size = 12) +
  theme(
    plot.title = element_text(size = 13, face = "bold"),
    axis.title = element_text(size = 11.5, face = "bold"),
    axis.text = element_text(size = 10, face = "bold"),
    panel.grid.major.y = element_line(color = "grey90", linewidth = 0.25)
  )

p_s19E_right <- worsening_cox_s19 %>%
  ggplot(
    aes(
      x = hazard_ratio,
      y = Contrast
    )
  ) +
  geom_vline(
    xintercept = 1,
    linetype = "dashed",
    color = "grey50",
    linewidth = 0.55
  ) +
  geom_errorbarh(
    aes(
      xmin = conf_low,
      xmax = conf_high
    ),
    height = 0.18,
    linewidth = 0.70,
    color = "grey25"
  ) +
  geom_point(
    shape = 21,
    size = 4.0,
    fill = "#B2182B",
    color = "black",
    stroke = 0.35
  ) +
  geom_text(
    aes(
      x = forest_x_limits_s19[2] * 0.97,
      label = Text_label
    ),
    hjust = 1,
    size = 3.3,
    fontface = "bold"
  ) +
  scale_x_log10(
    limits = forest_x_limits_s19,
    breaks = forest_x_breaks_s19,
    labels = as.character(forest_x_breaks_s19)
  ) +
  labs(
    x = "Adjusted HR",
    y = NULL
  ) +
  theme_classic(base_size = 12) +
  theme(
    axis.title = element_text(size = 11.5, face = "bold"),
    axis.text = element_text(size = 10, face = "bold"),
    panel.grid.major.x = element_line(color = "grey90", linewidth = 0.25)
  )

p_s19E <- cowplot::plot_grid(
  p_s19E_left,
  p_s19E_right,
  nrow = 1,
  rel_widths = c(0.85, 1.15),
  align = "h",
  axis = "tb"
)

# =========================================================
# Panel F
# =========================================================

p_s19F <- window_cox_s19 %>%
  ggplot(
    aes(
      x = hazard_ratio,
      y = Window_label
    )
  ) +
  geom_vline(
    xintercept = 1,
    linetype = "dashed",
    color = "grey50",
    linewidth = 0.55
  ) +
  geom_errorbarh(
    data = window_cox_s19 %>% filter(!is.na(hazard_ratio)),
    aes(
      xmin = conf_low,
      xmax = conf_high
    ),
    height = 0.18,
    linewidth = 0.70,
    color = "grey25"
  ) +
  geom_point(
    data = window_cox_s19 %>% filter(!is.na(hazard_ratio)),
    aes(fill = Significance),
    shape = 21,
    size = 4.0,
    color = "black",
    stroke = 0.35
  ) +
  geom_text(
    aes(
      x = forest_x_limits_s19[2] * 0.98,
      label = Text_label
    ),
    hjust = 1,
    size = 3.3,
    fontface = "bold"
  ) +
  scale_x_log10(
    limits = forest_x_limits_s19,
    breaks = forest_x_breaks_s19,
    labels = as.character(forest_x_breaks_s19)
  ) +
  scale_fill_manual(
    values = c(
      "P < 0.05" = "#B2182B",
      "P < 0.10" = "#FDB863",
      "NS" = "#BDBDBD"
    ),
    name = NULL
  ) +
  labs(
    title = "F  Time-window-specific burden models",
    x = "Hazard ratio per 1 SD mean burden",
    y = NULL
  ) +
  theme_classic(base_size = 12) +
  theme(
    plot.title = element_text(size = 13, face = "bold"),
    axis.title = element_text(size = 11.5, face = "bold"),
    axis.text = element_text(size = 10, face = "bold"),
    legend.position = "top",
    legend.text = element_text(size = 10, face = "bold"),
    panel.grid.major.x = element_line(color = "grey90", linewidth = 0.25),
    plot.margin = margin(5.5, 20, 5.5, 5.5)
  )

# =========================================================
# Combine Supplementary Figure 19
# =========================================================

supp19_row1 <- cowplot::plot_grid(
  p_s19A,
  p_s19B,
  nrow = 1,
  rel_widths = c(1, 1),
  align = "h",
  axis = "tb"
)

supp19_row2 <- cowplot::plot_grid(
  p_s19C,
  p_s19D,
  nrow = 1,
  rel_widths = c(1, 1),
  align = "h",
  axis = "tb"
)

supp19_row3 <- cowplot::plot_grid(
  p_s19E,
  p_s19F,
  nrow = 1,
  rel_widths = c(1, 1),
  align = "h",
  axis = "tb"
)

supp19_final <- cowplot::plot_grid(
  supp19_row1,
  supp19_row2,
  supp19_row3,
  ncol = 1,
  rel_heights = c(1, 1.05, 1),
  align = "v",
  axis = "lr"
)

print(supp19_final)

ggsave(
  filename = out_file,
  plot = supp19_final,
  width = 14,
  height = 12,
  dpi = 300,
  bg = "white",
  limitsize = FALSE
)

cat("\n=========================================================\n")
cat("Supplementary Figure 19 reproduced successfully.\n")
cat("Output file:\n")
cat("  ", out_file, "\n", sep = "")
cat("=========================================================\n")



















