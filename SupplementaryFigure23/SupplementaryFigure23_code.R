
# =========================================================
# SupplementaryFigure23_code.R
#
# Supplementary Figure 23:
# Pan-cancer generalizability, absolute mortality risk,
# and sparse-panel prognostic performance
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

data_file <- "SupplementaryFigure23_data.rds"

if (!file.exists(data_file)) {
  stop("SupplementaryFigure23_data.rds was not found.")
}

sfig23 <- readRDS(data_file)

loo_tbl <- sfig23$leave_one_cancer_group_out
abs_risk_tbl <- sfig23$absolute_mortality_risk
sparse_hr_tbl <- sfig23$sparse_panel_hr
sparse_km_df <- sfig23$sparse_km_curve

plot_constants <- sfig23$plot_constants
colors_s23 <- plot_constants$colors

out_file <- "SupplementaryFigure23_reproduced.png"

# ---------------------------------------------------------
# Harmonize types
# ---------------------------------------------------------

loo_tbl <- loo_tbl %>%
  mutate(
    Score = factor(
      Score,
      levels = c("Core vulnerability", "Extended vulnerability")
    ),
    Excluded_cancer_group = factor(
      Excluded_cancer_group,
      levels = rev(sort(unique(as.character(Excluded_cancer_group))))
    ),
    hazard_ratio = as.numeric(hazard_ratio),
    conf_low = as.numeric(conf_low),
    conf_high = as.numeric(conf_high)
  )

abs_risk_tbl <- abs_risk_tbl %>%
  mutate(
    Score = as.character(Score),
    Group = factor(Group, levels = plot_constants$tertile_order),
    Time_months = as.numeric(Time_months),
    Mortality_pct = as.numeric(Mortality_pct),
    Mortality_low_pct = as.numeric(Mortality_low_pct),
    Mortality_high_pct = as.numeric(Mortality_high_pct)
  )

sparse_hr_tbl <- sparse_hr_tbl %>%
  mutate(
    Score = factor(
      Score,
      levels = plot_constants$score_order
    ),
    hazard_ratio = as.numeric(hazard_ratio),
    conf_low = as.numeric(conf_low),
    conf_high = as.numeric(conf_high)
  )

sparse_km_df <- sparse_km_df %>%
  mutate(
    Group = factor(Group, levels = plot_constants$tertile_order),
    time = as.numeric(time),
    survival = as.numeric(survival)
  )

# =========================================================
# Panel A
# =========================================================

p_s23a <- loo_tbl %>%
  filter(Score == "Core vulnerability") %>%
  ggplot(aes(x = hazard_ratio, y = Excluded_cancer_group)) +
  geom_vline(xintercept = 1, linetype = "dashed", color = "grey40") +
  geom_errorbarh(
    aes(xmin = conf_low, xmax = conf_high),
    height = 0.15,
    color = colors_s23$core,
    na.rm = TRUE
  ) +
  geom_point(size = 2.1, color = colors_s23$core, na.rm = TRUE) +
  scale_x_log10() +
  labs(
    x = "Adjusted HR per 1-s.d. increase",
    y = "Excluded cancer group",
    title = "A. Leave-one-cancer-group-out: core"
  ) +
  theme_nm()

# =========================================================
# Panel B
# =========================================================

p_s23b <- loo_tbl %>%
  filter(Score == "Extended vulnerability") %>%
  ggplot(aes(x = hazard_ratio, y = Excluded_cancer_group)) +
  geom_vline(xintercept = 1, linetype = "dashed", color = "grey40") +
  geom_errorbarh(
    aes(xmin = conf_low, xmax = conf_high),
    height = 0.15,
    color = colors_s23$extended,
    na.rm = TRUE
  ) +
  geom_point(size = 2.1, color = colors_s23$extended, na.rm = TRUE) +
  scale_x_log10() +
  labs(
    x = "Adjusted HR per 1-s.d. increase",
    y = "Excluded cancer group",
    title = "B. Leave-one-cancer-group-out: extended"
  ) +
  theme_nm()

# =========================================================
# Panel C
# =========================================================

p_s23c <- abs_risk_tbl %>%
  filter(Score == "Core vulnerability") %>%
  ggplot(
    aes(
      x = factor(Time_months),
      y = Mortality_pct,
      color = Group,
      group = Group
    )
  ) +
  geom_line(linewidth = 0.7) +
  geom_point(size = 2) +
  geom_errorbar(
    aes(
      ymin = Mortality_low_pct,
      ymax = Mortality_high_pct
    ),
    width = 0.12,
    linewidth = 0.45
  ) +
  scale_color_manual(values = colors_s23$tertile) +
  labs(
    x = "Time from baseline",
    y = "Estimated cumulative mortality (%)",
    color = "Tertile",
    title = "C. Absolute mortality risk by core tertile"
  ) +
  theme_nm()

# =========================================================
# Panel D
# =========================================================

p_s23d <- abs_risk_tbl %>%
  filter(Score == "Extended vulnerability") %>%
  ggplot(
    aes(
      x = factor(Time_months),
      y = Mortality_pct,
      color = Group,
      group = Group
    )
  ) +
  geom_line(linewidth = 0.7) +
  geom_point(size = 2) +
  geom_errorbar(
    aes(
      ymin = Mortality_low_pct,
      ymax = Mortality_high_pct
    ),
    width = 0.12,
    linewidth = 0.45
  ) +
  scale_color_manual(values = colors_s23$tertile) +
  labs(
    x = "Time from baseline",
    y = "Estimated cumulative mortality (%)",
    color = "Tertile",
    title = "D. Absolute mortality risk by extended tertile"
  ) +
  theme_nm()

# =========================================================
# Panel E
# =========================================================

p_s23e <- ggplot(
  sparse_km_df,
  aes(
    x = time,
    y = survival,
    color = Group,
    group = Group
  )
) +
  geom_step(linewidth = 0.85, alpha = 0.95) +
  scale_color_manual(
    values = colors_s23$tertile,
    breaks = plot_constants$tertile_order,
    drop = FALSE
  ) +
  scale_y_continuous(
    labels = scales::percent_format(accuracy = 1),
    limits = c(0, 1)
  ) +
  coord_cartesian(xlim = c(0, 48)) +
  annotate(
    "text",
    x = 2,
    y = 0.08,
    label = plot_constants$sparse_p_label,
    hjust = 0,
    size = 3.5
  ) +
  labs(
    x = "Time from baseline, months",
    y = "Overall survival probability",
    color = "Sparse-panel tertile",
    title = "E. Sparse-panel tertile survival"
  ) +
  theme_nm() +
  theme(
    legend.position = "right",
    legend.key.height = unit(0.45, "cm"),
    legend.text = element_text(size = 9, face = "bold"),
    legend.title = element_text(size = 10, face = "bold")
  )

# =========================================================
# Panel F
# =========================================================

p_s23f <- sparse_hr_tbl %>%
  ggplot(aes(x = hazard_ratio, y = Score)) +
  geom_vline(xintercept = 1, linetype = "dashed", color = "grey40") +
  geom_errorbarh(
    aes(xmin = conf_low, xmax = conf_high),
    height = 0.14,
    color = colors_s23$core,
    na.rm = TRUE
  ) +
  geom_point(size = 2.4, color = colors_s23$core, na.rm = TRUE) +
  scale_x_log10() +
  labs(
    x = "Adjusted HR per 1-SD increase",
    y = NULL,
    title = "F. Sparse-panel prognostic performance"
  ) +
  theme_nm()

# =========================================================
# Assemble S23
# =========================================================

fig_s23 <- ((p_s23a | p_s23b) /
              (p_s23c | p_s23d) /
              (p_s23e | p_s23f))

print(fig_s23)

ggsave(
  filename = out_file,
  plot = fig_s23,
  width = 13,
  height = 12,
  dpi = 300,
  bg = "white",
  limitsize = FALSE
)

cat("\nSupplementary Figure 23 reproduced successfully:\n")
cat(out_file, "\n")












