
# =========================================================
# SupplementaryFigure17_code.R
#
# Supplementary Figure 17:
# Sensitivity analyses for prognostic models
#
# Expected input:
#   SupplementaryFigure17_data.rds
#
# Expected output:
#   SupplementaryFigure17_reproduced.png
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

data_file <- "SupplementaryFigure17_data.rds"

if (!file.exists(data_file)) {
  stop("SupplementaryFigure17_data.rds was not found in the working directory.")
}

sfig17 <- readRDS(data_file)

required_elements <- c(
  "cox_sensitivity_results",
  "model_specs",
  "plot_constants"
)

missing_elements <- setdiff(required_elements, names(sfig17))

if (length(missing_elements) > 0) {
  stop(
    "SupplementaryFigure17_data.rds is missing required elements: ",
    paste(missing_elements, collapse = ", ")
  )
}

sensitivity_results_s17 <- sfig17$cox_sensitivity_results
model_specs_s17 <- sfig17$model_specs
plot_constants <- sfig17$plot_constants

forest_x_limits_s17 <- plot_constants$forest_x_limits
forest_x_breaks_s17 <- plot_constants$forest_x_breaks
marker_colors_s17 <- plot_constants$marker_colors

out_file <- "SupplementaryFigure17_reproduced.png"

# ---------------------------------------------------------
# Checks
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
  sensitivity_results_s17,
  c(
    "Model_id",
    "Marker_label",
    "hazard_ratio",
    "conf_low",
    "conf_high",
    "Text_label"
  ),
  "cox_sensitivity_results"
)

check_cols(
  model_specs_s17,
  c("Model_id", "Panel_title", "Model_label"),
  "model_specs"
)

# ---------------------------------------------------------
# Harmonize types
# ---------------------------------------------------------

sensitivity_results_s17 <- sensitivity_results_s17 %>%
  mutate(
    Model_id = factor(
      as.character(Model_id),
      levels = c("A", "B", "C", "D", "E")
    ),
    Marker_label = factor(
      as.character(Marker_label),
      levels = c("Core vulnerability", "Extended vulnerability")
    ),
    hazard_ratio = as.numeric(hazard_ratio),
    conf_low = as.numeric(conf_low),
    conf_high = as.numeric(conf_high),
    p_value = as.numeric(p_value),
    N_model = as.integer(N_model),
    Events_model = as.integer(Events_model),
    Text_label = as.character(Text_label)
  )

model_specs_s17 <- model_specs_s17 %>%
  mutate(
    Model_id = as.character(Model_id),
    Panel_title = as.character(Panel_title)
  )

# ---------------------------------------------------------
# Panel plotting function
# ---------------------------------------------------------

make_s17_panel <- function(model_id_i, panel_title_i) {
  
  dat_plot <- sensitivity_results_s17 %>%
    filter(as.character(Model_id) == model_id_i) %>%
    mutate(
      Marker_label = factor(
        as.character(Marker_label),
        levels = rev(c(
          "Core vulnerability",
          "Extended vulnerability"
        ))
      ),
      point_fill = case_when(
        Marker_label == "Core vulnerability" ~ "Core vulnerability",
        Marker_label == "Extended vulnerability" ~ "Extended vulnerability",
        TRUE ~ "Other"
      )
    )
  
  ggplot(
    dat_plot,
    aes(
      x = hazard_ratio,
      y = Marker_label
    )
  ) +
    geom_vline(
      xintercept = 1,
      linetype = "dashed",
      color = "grey50",
      linewidth = 0.55
    ) +
    geom_errorbarh(
      data = dat_plot %>% filter(!is.na(hazard_ratio)),
      aes(
        xmin = conf_low,
        xmax = conf_high
      ),
      height = 0.18,
      linewidth = 0.70,
      color = "grey25"
    ) +
    geom_point(
      data = dat_plot %>% filter(!is.na(hazard_ratio)),
      aes(fill = point_fill),
      shape = 21,
      size = 4.2,
      color = "black",
      stroke = 0.35
    ) +
    geom_text(
      data = dat_plot,
      aes(
        x = forest_x_limits_s17[2] * 0.98,
        label = Text_label
      ),
      hjust = 1,
      size = 3.1,
      fontface = "bold",
      lineheight = 0.92,
      color = "grey15"
    ) +
    scale_x_log10(
      limits = forest_x_limits_s17,
      breaks = forest_x_breaks_s17,
      labels = as.character(forest_x_breaks_s17)
    ) +
    scale_fill_manual(
      values = marker_colors_s17,
      name = NULL
    ) +
    labs(
      title = panel_title_i,
      x = "Hazard ratio per 1 SD increase",
      y = NULL
    ) +
    theme_classic(base_size = 12) +
    theme(
      plot.title = element_text(size = 13, face = "bold"),
      axis.title = element_text(size = 11.5, face = "bold"),
      axis.text = element_text(size = 10.5, face = "bold"),
      legend.position = "none",
      panel.grid.major.x = element_line(color = "grey90", linewidth = 0.25),
      plot.margin = margin(5.5, 16, 5.5, 5.5)
    )
}

# =========================================================
# Panels
# =========================================================

panel_title_lookup <- setNames(
  model_specs_s17$Panel_title,
  model_specs_s17$Model_id
)

p_s17A <- make_s17_panel(
  model_id_i = "A",
  panel_title_i = panel_title_lookup[["A"]]
)

p_s17B <- make_s17_panel(
  model_id_i = "B",
  panel_title_i = panel_title_lookup[["B"]]
)

p_s17C <- make_s17_panel(
  model_id_i = "C",
  panel_title_i = panel_title_lookup[["C"]]
)

p_s17D <- make_s17_panel(
  model_id_i = "D",
  panel_title_i = panel_title_lookup[["D"]]
)

p_s17E <- make_s17_panel(
  model_id_i = "E",
  panel_title_i = panel_title_lookup[["E"]]
)

# =========================================================
# Combine
# =========================================================

supp17_row1 <- cowplot::plot_grid(
  p_s17A,
  p_s17B,
  nrow = 1,
  rel_widths = c(1, 1),
  align = "h",
  axis = "tb"
)

supp17_row2 <- cowplot::plot_grid(
  p_s17C,
  p_s17D,
  nrow = 1,
  rel_widths = c(1, 1),
  align = "h",
  axis = "tb"
)

supp17_row3 <- cowplot::plot_grid(
  p_s17E,
  NULL,
  nrow = 1,
  rel_widths = c(1, 1),
  align = "h",
  axis = "tb"
)

supp17_final <- cowplot::plot_grid(
  supp17_row1,
  supp17_row2,
  supp17_row3,
  ncol = 1,
  rel_heights = c(1, 1, 1),
  align = "v",
  axis = "lr"
)

print(supp17_final)

ggsave(
  filename = out_file,
  plot = supp17_final,
  width = 11,
  height = 9,
  dpi = 300,
  bg = "white",
  limitsize = FALSE
)

cat("\n=========================================================\n")
cat("Supplementary Figure 17 reproduced successfully.\n")
cat("Output file:\n")
cat("  ", out_file, "\n", sep = "")
cat("=========================================================\n")

















