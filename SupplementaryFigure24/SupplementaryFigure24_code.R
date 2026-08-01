
# =========================================================
# SupplementaryFigure24_code.R
#
# Supplementary Figure 24:
# Benchmarking, treatment subgroups, and sensitivity analyses
# =========================================================

packages <- c(
  "dplyr",
  "tidyr",
  "ggplot2",
  "patchwork",
  "stringr",
  "scales",
  "tibble",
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

theme_nm <- function(base_size = 12) {
  theme_classic(base_size = base_size) +
    theme(
      axis.text = element_text(color = "black"),
      axis.title = element_text(color = "black"),
      plot.title = element_text(face = "bold", size = base_size + 1),
      legend.title = element_text(face = "bold"),
      legend.position = "right",
      strip.background = element_rect(fill = "grey95", color = "grey70"),
      strip.text = element_text(face = "bold"),
      panel.grid.major.y = element_line(color = "grey92", linewidth = 0.25)
    )
}

data_file <- "SupplementaryFigure24_data.rds"

if (!file.exists(data_file)) {
  stop("SupplementaryFigure24_data.rds was not found.")
}

sfig24 <- readRDS(data_file)

bench_high_tbl <- sfig24$nested_benchmark
ind_cc_tbl <- sfig24$individual_benchmark
treat_tbl_clean <- sfig24$treatment_plot
early_tbl <- sfig24$early_death_exclusion
diagnostics_tbl <- sfig24$model_diagnostics_sensitivity

plot_constants <- sfig24$plot_constants
colors_s24 <- plot_constants$colors

out_file <- "SupplementaryFigure24_reproduced.png"

# ---------------------------------------------------------
# Harmonize types
# ---------------------------------------------------------

bench_high_tbl <- bench_high_tbl %>%
  mutate(
    Model = as.character(Model),
    C_index = as.numeric(C_index)
  )

ind_cc_tbl <- ind_cc_tbl %>%
  mutate(
    Model = as.character(Model),
    C_index = as.numeric(C_index)
  )

treat_tbl_clean <- treat_tbl_clean %>%
  mutate(
    Score_label = factor(
      as.character(Score_label),
      levels = plot_constants$score_order
    ),
    Treatment_stratum_clean = factor(
      as.character(Treatment_stratum_clean),
      levels = rev(plot_constants$treatment_order)
    ),
    hazard_ratio = as.numeric(hazard_ratio),
    conf_low = as.numeric(conf_low),
    conf_high = as.numeric(conf_high)
  )

early_tbl <- early_tbl %>%
  mutate(
    Score = factor(
      as.character(Score),
      levels = plot_constants$score_order
    ),
    Exclusion = factor(
      as.character(Exclusion),
      levels = rev(c(
        "No exclusion",
        "Exclude deaths within 1 month",
        "Exclude deaths within 3 months",
        "Exclude deaths within 6 months"
      ))
    ),
    hazard_ratio = as.numeric(hazard_ratio),
    conf_low = as.numeric(conf_low),
    conf_high = as.numeric(conf_high)
  )

diagnostics_tbl <- diagnostics_tbl %>%
  mutate(
    Score = factor(
      as.character(Score),
      levels = plot_constants$score_order
    ),
    hazard_ratio = as.numeric(hazard_ratio),
    conf_low = as.numeric(conf_low),
    conf_high = as.numeric(conf_high)
  )

# =========================================================
# Panel A
# =========================================================

p_s24a <- ind_cc_tbl %>%
  mutate(
    Model = stringr::str_replace(Model, "^Clinical \\+ ", ""),
    Model = factor(Model, levels = rev(Model[order(C_index)]))
  ) %>%
  ggplot(aes(x = C_index, y = Model)) +
  geom_col(fill = colors_s24$individual, width = 0.7) +
  geom_text(aes(label = sprintf("%.3f", C_index)), hjust = -0.1, size = 3) +
  coord_cartesian(
    xlim = c(
      min(ind_cc_tbl$C_index, na.rm = TRUE) - 0.02,
      max(ind_cc_tbl$C_index, na.rm = TRUE) + 0.04
    )
  ) +
  labs(
    x = "Harrell's C-index",
    y = NULL,
    title = "A. Complete-case individual benchmark"
  ) +
  theme_nm()

# =========================================================
# Panel B
# =========================================================

p_s24b <- bench_high_tbl %>%
  mutate(Model = factor(Model, levels = rev(Model))) %>%
  ggplot(aes(x = C_index, y = Model)) +
  geom_col(fill = colors_s24$nested, width = 0.7) +
  geom_text(aes(label = sprintf("%.3f", C_index)), hjust = -0.1, size = 3) +
  coord_cartesian(
    xlim = c(
      min(bench_high_tbl$C_index, na.rm = TRUE) - 0.02,
      max(bench_high_tbl$C_index, na.rm = TRUE) + 0.04
    )
  ) +
  labs(
    x = "Harrell's C-index",
    y = NULL,
    title = "B. Nested conventional-panel benchmark"
  ) +
  theme_nm()

# =========================================================
# Treatment forest helper
# =========================================================

make_treat_forest <- function(score_name, color_value, panel_title) {
  
  dd <- treat_tbl_clean %>%
    filter(Score_label == score_name)
  
  ggplot(dd, aes(x = hazard_ratio, y = Treatment_stratum_clean)) +
    annotate(
      "rect",
      xmin = -Inf,
      xmax = Inf,
      ymin = c(5.5, 3.5, 1.5),
      ymax = c(6.5, 4.5, 2.5),
      fill = "grey97",
      color = NA
    ) +
    geom_vline(xintercept = 1, linetype = "dashed", color = "grey45") +
    geom_errorbarh(
      aes(xmin = conf_low, xmax = conf_high),
      height = 0.14,
      color = color_value,
      linewidth = 0.55,
      na.rm = TRUE
    ) +
    geom_point(size = 2.4, color = color_value, na.rm = TRUE) +
    scale_x_log10() +
    labs(
      x = "Adjusted HR per 1-s.d. increase",
      y = NULL,
      title = panel_title
    ) +
    theme_nm() +
    theme(
      legend.position = "none",
      axis.text.y = element_text(size = 9),
      panel.grid.major.y = element_line(color = "grey90", linewidth = 0.25)
    )
}

# =========================================================
# Panel C
# =========================================================

p_s24c <- make_treat_forest(
  score_name = "Core vulnerability",
  color_value = colors_s24$core,
  panel_title = "C. Treatment-exposure subgroups: core"
)

# =========================================================
# Panel D
# =========================================================

p_s24d <- make_treat_forest(
  score_name = "Extended vulnerability",
  color_value = colors_s24$extended,
  panel_title = "D. Treatment-exposure subgroups: extended"
)

# =========================================================
# Panel E
# =========================================================

p_s24e <- early_tbl %>%
  ggplot(
    aes(
      x = hazard_ratio,
      y = Exclusion,
      color = Score
    )
  ) +
  geom_vline(xintercept = 1, linetype = "dashed", color = "grey40") +
  geom_errorbarh(
    aes(xmin = conf_low, xmax = conf_high),
    position = position_dodge(width = 0.45),
    height = 0.15,
    linewidth = 0.5,
    na.rm = TRUE
  ) +
  geom_point(
    position = position_dodge(width = 0.45),
    size = 2.1,
    na.rm = TRUE
  ) +
  scale_x_log10() +
  scale_color_manual(
    values = c(
      "Core vulnerability" = colors_s24$core,
      "Extended vulnerability" = colors_s24$extended
    )
  ) +
  labs(
    x = "Adjusted HR per 1-s.d. increase",
    y = NULL,
    color = NULL,
    title = "E. Early-death exclusion sensitivity"
  ) +
  theme_nm()

# =========================================================
# Panel F
# =========================================================

p_s24f <- diagnostics_tbl %>%
  filter(
    Analysis %in% c(
      "Additional adjustment for baseline year",
      "High-coverage complete-case sensitivity"
    ) |
      stringr::str_detect(Analysis, "marker availability")
  ) %>%
  mutate(
    Analysis_short = case_when(
      Analysis == "Additional adjustment for baseline year" ~ "Baseline-year adjusted",
      stringr::str_detect(Analysis, "marker availability") ~ "Marker-availability adjusted",
      Analysis == "High-coverage complete-case sensitivity" ~ "Complete-case",
      TRUE ~ Analysis
    ),
    Analysis_short = factor(Analysis_short, levels = rev(unique(Analysis_short)))
  ) %>%
  ggplot(
    aes(
      x = hazard_ratio,
      y = Analysis_short,
      color = Score
    )
  ) +
  geom_vline(xintercept = 1, linetype = "dashed", color = "grey40") +
  geom_errorbarh(
    aes(xmin = conf_low, xmax = conf_high),
    position = position_dodge(width = 0.45),
    height = 0.15,
    linewidth = 0.5,
    na.rm = TRUE
  ) +
  geom_point(
    position = position_dodge(width = 0.45),
    size = 2.1,
    na.rm = TRUE
  ) +
  scale_x_log10() +
  scale_color_manual(
    values = c(
      "Core vulnerability" = colors_s24$core,
      "Extended vulnerability" = colors_s24$extended
    )
  ) +
  labs(
    x = "Adjusted HR per 1-s.d. increase",
    y = NULL,
    color = NULL,
    title = "F. Additional model robustness checks"
  ) +
  theme_nm()

# =========================================================
# Assemble S24
# =========================================================

fig_s24 <- ((p_s24a | p_s24b) /
              (p_s24c | p_s24d) /
              (p_s24e | p_s24f))

print(fig_s24)

ggsave(
  filename = out_file,
  plot = fig_s24,
  width = 13,
  height = 12,
  dpi = 300,
  bg = "white",
  limitsize = FALSE
)

cat("\nSupplementary Figure 24 reproduced successfully:\n")
cat(out_file, "\n")













