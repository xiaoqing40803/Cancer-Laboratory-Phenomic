
# =========================================================
# SupplementaryFigure18_code.R
#
# Supplementary Figure 18:
# Cancer-specific outcome associations
#
# Expected input:
#   SupplementaryFigure18_data.rds
#
# Expected output:
#   SupplementaryFigure18_reproduced.png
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

data_file <- "SupplementaryFigure18_data.rds"

if (!file.exists(data_file)) {
  stop("SupplementaryFigure18_data.rds was not found in the working directory.")
}

sfig18 <- readRDS(data_file)

required_elements <- c(
  "cancer_group_summary",
  "score_cancer_cox",
  "cancer_domain_cox",
  "heatmap_data",
  "selected_cancer_domain_forest",
  "plot_constants"
)

missing_elements <- setdiff(required_elements, names(sfig18))

if (length(missing_elements) > 0) {
  stop(
    "SupplementaryFigure18_data.rds is missing required elements: ",
    paste(missing_elements, collapse = ", ")
  )
}

cancer_summary_s18 <- sfig18$cancer_group_summary
score_cancer_cox_s18 <- sfig18$score_cancer_cox
cancer_domain_cox_s18 <- sfig18$cancer_domain_cox
heatmap_data_s18 <- sfig18$heatmap_data
selected_domain_forest_plot_s18 <- sfig18$selected_cancer_domain_forest

plot_constants <- sfig18$plot_constants

core_var_s18 <- plot_constants$core_var
extended_var_s18 <- plot_constants$extended_var
domain_label_map_s18 <- plot_constants$domain_label_map
heatmap_cancer_order_s18 <- plot_constants$heatmap_cancer_order
heatmap_domain_order_s18 <- plot_constants$heatmap_domain_order
forest_x_limits_s18 <- plot_constants$forest_x_limits
forest_x_breaks_s18 <- plot_constants$forest_x_breaks
heatmap_score_cap_s18 <- plot_constants$heatmap_score_cap
x_min_d_s18 <- plot_constants$selected_forest_x_min
x_max_d_s18 <- plot_constants$selected_forest_x_max

out_file <- "SupplementaryFigure18_reproduced.png"

# ---------------------------------------------------------
# Helpers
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
  cancer_summary_s18,
  c("Primary_cancer_group", "N_patients", "N_events"),
  "cancer_group_summary"
)

check_cols(
  score_cancer_cox_s18,
  c(
    "Primary_cancer_group",
    "Marker",
    "hazard_ratio",
    "conf_low",
    "conf_high",
    "p_value",
    "N_model",
    "Model_status",
    "HR_label",
    "Small_group_flag"
  ),
  "score_cancer_cox"
)

check_cols(
  heatmap_data_s18,
  c(
    "Primary_cancer_group",
    "Domain",
    "Domain_label",
    "hazard_ratio",
    "p_value",
    "signed_log10_p_capped",
    "heatmap_label"
  ),
  "heatmap_data"
)

check_cols(
  selected_domain_forest_plot_s18,
  c(
    "association_label",
    "hazard_ratio",
    "conf_low",
    "conf_high",
    "p_value",
    "point_fill",
    "HR_label"
  ),
  "selected_cancer_domain_forest"
)

# ---------------------------------------------------------
# Harmonize types
# ---------------------------------------------------------

cancer_summary_s18 <- cancer_summary_s18 %>%
  mutate(
    Primary_cancer_group = as.character(Primary_cancer_group),
    N_patients = as.integer(N_patients),
    N_events = as.integer(N_events)
  )

score_cancer_cox_s18 <- score_cancer_cox_s18 %>%
  mutate(
    Primary_cancer_group = as.character(Primary_cancer_group),
    Marker = as.character(Marker),
    hazard_ratio = as.numeric(hazard_ratio),
    conf_low = as.numeric(conf_low),
    conf_high = as.numeric(conf_high),
    p_value = as.numeric(p_value),
    N_model = as.integer(N_model),
    Model_status = as.character(Model_status),
    Small_group_flag = as.character(Small_group_flag),
    HR_label = as.character(HR_label),
    HR_label_plot = ifelse(
      is.na(hazard_ratio),
      "not estimated",
      HR_label
    ),
    HR_label_color = ifelse(
      Model_status == "Estimated",
      "grey15",
      "grey60"
    ),
    point_fill = case_when(
      Model_status != "Estimated" ~ "Not estimated",
      Small_group_flag == "Smaller subgroup" ~ "Smaller subgroup",
      TRUE ~ "Estimated"
    )
  )

heatmap_data_s18 <- heatmap_data_s18 %>%
  mutate(
    Primary_cancer_group = factor(
      as.character(Primary_cancer_group),
      levels = heatmap_cancer_order_s18
    ),
    Domain = as.character(Domain),
    Domain_label = factor(
      as.character(Domain_label),
      levels = unname(domain_label_map_s18[heatmap_domain_order_s18])
    ),
    hazard_ratio = as.numeric(hazard_ratio),
    p_value = as.numeric(p_value),
    signed_log10_p_capped = as.numeric(signed_log10_p_capped),
    heatmap_label = as.character(heatmap_label)
  )

selected_domain_forest_plot_s18 <- selected_domain_forest_plot_s18 %>%
  mutate(
    association_label = factor(
      as.character(association_label),
      levels = rev(as.character(association_label))
    ),
    hazard_ratio = as.numeric(hazard_ratio),
    conf_low = as.numeric(conf_low),
    conf_high = as.numeric(conf_high),
    p_value = as.numeric(p_value),
    point_fill = as.character(point_fill),
    HR_label = as.character(HR_label)
  )

# ---------------------------------------------------------
# Forest plot helper
# ---------------------------------------------------------

make_score_forest_s18 <- function(plot_data, marker_var, panel_title) {
  
  cancer_order_for_forest_s18 <- cancer_summary_s18 %>%
    arrange(desc(N_patients)) %>%
    pull(Primary_cancer_group)
  
  dat_plot <- plot_data %>%
    filter(Marker == marker_var) %>%
    mutate(
      Primary_cancer_group = factor(
        Primary_cancer_group,
        levels = rev(cancer_order_for_forest_s18)
      )
    )
  
  ggplot(
    dat_plot,
    aes(
      x = hazard_ratio,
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
      data = dat_plot %>% filter(!is.na(hazard_ratio)),
      aes(
        xmin = conf_low,
        xmax = conf_high
      ),
      height = 0.18,
      linewidth = 0.58,
      color = "grey25"
    ) +
    geom_point(
      data = dat_plot %>% filter(!is.na(hazard_ratio)),
      aes(
        size = N_model,
        fill = point_fill
      ),
      shape = 21,
      color = "black",
      stroke = 0.25
    ) +
    geom_text(
      data = dat_plot,
      aes(
        x = forest_x_limits_s18[2] * 1.02,
        label = HR_label_plot,
        color = HR_label_color
      ),
      hjust = 1,
      size = 2.75,
      fontface = "bold"
    ) +
    scale_x_log10(
      limits = c(forest_x_limits_s18[1], forest_x_limits_s18[2] * 1.08),
      breaks = forest_x_breaks_s18,
      labels = as.character(forest_x_breaks_s18)
    ) +
    scale_size_continuous(
      range = c(2.0, 5.2),
      guide = "none"
    ) +
    scale_fill_manual(
      values = c(
        "Estimated" = "#B2182B",
        "Smaller subgroup" = "#BDBDBD",
        "Not estimated" = "#F0F0F0"
      ),
      breaks = c("Estimated", "Smaller subgroup"),
      name = NULL
    ) +
    scale_color_identity() +
    labs(
      title = panel_title,
      x = "Hazard ratio per 1 SD increase",
      y = NULL
    ) +
    theme_classic(base_size = 12) +
    theme(
      plot.title = element_text(size = 13, face = "bold"),
      axis.title = element_text(size = 11.5, face = "bold"),
      axis.text = element_text(size = 9.5, face = "bold"),
      legend.position = "bottom",
      legend.text = element_text(size = 9.5, face = "bold"),
      panel.grid.major.x = element_line(color = "grey90", linewidth = 0.25),
      plot.margin = margin(5.5, 20, 5.5, 5.5)
    )
}

# =========================================================
# Panel A
# =========================================================

p_s18A <- make_score_forest_s18(
  plot_data = score_cancer_cox_s18,
  marker_var = core_var_s18,
  panel_title = "A  Core vulnerability"
)

# =========================================================
# Panel B
# =========================================================

if (extended_var_s18 %in% score_cancer_cox_s18$Marker) {
  p_s18B <- make_score_forest_s18(
    plot_data = score_cancer_cox_s18,
    marker_var = extended_var_s18,
    panel_title = "B  Extended vulnerability"
  )
} else {
  p_s18B <- ggplot() +
    annotate(
      "text",
      x = 0,
      y = 0,
      label = "Extended vulnerability variable not available",
      size = 5,
      fontface = "bold"
    ) +
    labs(title = "B  Extended vulnerability") +
    theme_void(base_size = 12) +
    theme(
      plot.title = element_text(size = 13, face = "bold")
    )
}

# =========================================================
# Panel C
# =========================================================

p_s18C <- heatmap_data_s18 %>%
  ggplot(
    aes(
      x = Domain_label,
      y = Primary_cancer_group,
      fill = signed_log10_p_capped
    )
  ) +
  geom_tile(
    color = "white",
    linewidth = 0.35
  ) +
  geom_text(
    aes(label = heatmap_label),
    size = 4.0,
    fontface = "bold",
    color = "black"
  ) +
  scale_fill_gradient2(
    low = "#2166AC",
    mid = "white",
    high = "#B2182B",
    midpoint = 0,
    limits = c(-heatmap_score_cap_s18, heatmap_score_cap_s18),
    oob = scales::squish,
    na.value = "grey90",
    name = "Signed\n-log10(P)"
  ) +
  labs(
    title = "C  Cancer × domain prognostic heatmap",
    x = NULL,
    y = NULL
  ) +
  theme_classic(base_size = 12) +
  theme(
    plot.title = element_text(size = 13, face = "bold"),
    axis.text.x = element_text(size = 8.6, face = "bold", angle = 35, hjust = 1),
    axis.text.y = element_text(size = 9.2, face = "bold"),
    legend.title = element_text(size = 9.5, face = "bold"),
    legend.text = element_text(size = 8.5, face = "bold")
  )

# =========================================================
# Panel D
# =========================================================

if (nrow(selected_domain_forest_plot_s18) == 0) {
  
  p_s18D <- ggplot() +
    annotate(
      "text",
      x = 0,
      y = 0,
      label = "No eligible cancer-domain associations",
      size = 5,
      fontface = "bold"
    ) +
    labs(
      title = "D  Selected cancer-domain associations"
    ) +
    theme_void(base_size = 12) +
    theme(
      plot.title = element_text(size = 13, face = "bold")
    )
  
} else {
  
  p_s18D <- selected_domain_forest_plot_s18 %>%
    ggplot(
      aes(
        x = hazard_ratio,
        y = association_label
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
        xmin = conf_low,
        xmax = conf_high
      ),
      height = 0.18,
      linewidth = 0.62,
      color = "grey25"
    ) +
    geom_point(
      aes(fill = point_fill),
      shape = 21,
      size = 3.4,
      color = "black",
      stroke = 0.30
    ) +
    geom_text(
      aes(
        x = x_max_d_s18 * 0.96,
        label = HR_label
      ),
      hjust = 1,
      size = 2.7,
      fontface = "bold"
    ) +
    scale_x_log10(
      limits = c(x_min_d_s18, x_max_d_s18),
      breaks = c(0.5, 0.75, 1, 1.5, 2, 3, 5),
      labels = c("0.5", "0.75", "1", "1.5", "2", "3", "5")
    ) +
    scale_fill_manual(
      values = c(
        "P < 0.05" = "#B2182B",
        "P < 0.10" = "#FDB863",
        "Selected" = "#BDBDBD"
      ),
      name = NULL
    ) +
    labs(
      title = "D  Cancer-domain associations",
      x = "Hazard ratio per 1 SD domain burden",
      y = NULL
    ) +
    theme_classic(base_size = 12) +
    theme(
      plot.title = element_text(size = 13, face = "bold"),
      axis.title = element_text(size = 11.5, face = "bold"),
      axis.text = element_text(size = 8.7, face = "bold"),
      legend.position = "top",
      legend.text = element_text(size = 9.5, face = "bold"),
      panel.grid.major.x = element_line(color = "grey90", linewidth = 0.25)
    )
}

# =========================================================
# Combine Supplementary Figure 18
# =========================================================

supp18_top <- cowplot::plot_grid(
  p_s18A,
  p_s18B,
  nrow = 1,
  rel_widths = c(1.00, 1.00),
  align = "none"
)

supp18_bottom <- cowplot::plot_grid(
  p_s18C,
  p_s18D,
  nrow = 1,
  rel_widths = c(0.92, 1.08),
  align = "h",
  axis = "tb"
)

supp18_final <- cowplot::plot_grid(
  supp18_top,
  supp18_bottom,
  ncol = 1,
  rel_heights = c(1.00, 1.08),
  align = "v",
  axis = "lr"
)

print(supp18_final)

ggsave(
  filename = out_file,
  plot = supp18_final,
  width = 12,
  height = 9,
  dpi = 300,
  bg = "white",
  limitsize = FALSE
)

cat("\n=========================================================\n")
cat("Supplementary Figure 18 reproduced successfully.\n")
cat("Output file:\n")
cat("  ", out_file, "\n", sep = "")
cat("=========================================================\n")


















