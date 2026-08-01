
# =========================================================
# SupplementaryFigure21_code.R
#
# Supplementary Figure 21:
# Age-independent vulnerability and biological host aging
#
# Expected input:
#   SupplementaryFigure21_data.rds
#
# Expected output:
#   SupplementaryFigure21_reproduced.png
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

data_file <- "SupplementaryFigure21_data.rds"

if (!file.exists(data_file)) {
  stop("SupplementaryFigure21_data.rds was not found in the working directory.")
}

sfig21 <- readRDS(data_file)

required_elements <- c(
  "age_correlation",
  "age_binned",
  "age_adjusted_by_cancer",
  "km_tertile_curve",
  "age_adjusted_cox",
  "km_2x2_curve",
  "aging_overlap_cox",
  "plot_constants"
)

missing_elements <- setdiff(required_elements, names(sfig21))

if (length(missing_elements) > 0) {
  stop(
    "SupplementaryFigure21_data.rds is missing required elements: ",
    paste(missing_elements, collapse = ", ")
  )
}

s21_age_rho <- sfig21$age_correlation
s21_age_binned <- sfig21$age_binned
s21_resid_cancer <- sfig21$age_adjusted_by_cancer
s21_km_curve_tertile <- sfig21$km_tertile_curve
s21_hr_tbl <- sfig21$age_adjusted_cox
s21_km_curve_2x2 <- sfig21$km_2x2_curve
s21_aging_hr <- sfig21$aging_overlap_cox

plot_constants <- sfig21$plot_constants
colors_s21 <- plot_constants$colors

p_logrank_s21 <- plot_constants$p_logrank_tertile
p_logrank_2x2 <- plot_constants$p_logrank_2x2

p_format <- function(p) {
  ifelse(
    is.na(p),
    "NA",
    ifelse(p < 0.001, "<0.001", sprintf("%.3f", p))
  )
}

out_file <- "SupplementaryFigure21_reproduced.png"

# ---------------------------------------------------------
# Harmonize types
# ---------------------------------------------------------

s21_age_binned <- s21_age_binned %>%
  mutate(
    Score = factor(
      as.character(Score),
      levels = plot_constants$score_order
    ),
    age_mid = as.numeric(age_mid),
    age_bin_start = as.numeric(age_bin_start),
    age_bin_end = as.numeric(age_bin_end),
    vulnerability_mean = as.numeric(vulnerability_mean),
    vulnerability_se = as.numeric(vulnerability_se),
    vulnerability_median = as.numeric(vulnerability_median),
    n_patients = as.integer(n_patients)
  )

s21_age_rho <- s21_age_rho %>%
  mutate(
    Score = factor(
      as.character(Score),
      levels = levels(s21_age_binned$Score)
    ),
    label = as.character(label)
  )

s21_resid_cancer <- s21_resid_cancer %>%
  mutate(
    Primary_cancer_group = factor(
      as.character(Primary_cancer_group),
      levels = as.character(Primary_cancer_group)
    ),
    N = as.integer(N),
    mean_resid = as.numeric(mean_resid),
    se = as.numeric(se)
  )

s21_km_curve_tertile <- s21_km_curve_tertile %>%
  mutate(
    Age_adjusted_vulnerability_tertile = factor(
      as.character(Age_adjusted_vulnerability_tertile),
      levels = plot_constants$tertile_order
    ),
    time = as.numeric(time),
    survival = as.numeric(survival)
  )

s21_hr_tbl <- s21_hr_tbl %>%
  mutate(
    Label = factor(
      as.character(Label),
      levels = rev(unique(as.character(Label)))
    ),
    hazard_ratio = as.numeric(hazard_ratio),
    conf_low = as.numeric(conf_low),
    conf_high = as.numeric(conf_high)
  )

s21_km_curve_2x2 <- s21_km_curve_2x2 %>%
  mutate(
    AgeVuln_group = factor(
      as.character(AgeVuln_group),
      levels = plot_constants$age_vuln_order
    ),
    time = as.numeric(time),
    survival = as.numeric(survival)
  )

s21_aging_hr <- s21_aging_hr %>%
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

p_s21A <- ggplot(
  s21_age_binned,
  aes(
    x = age_mid,
    y = vulnerability_mean
  )
) +
  geom_ribbon(
    aes(
      ymin = vulnerability_mean - vulnerability_se,
      ymax = vulnerability_mean + vulnerability_se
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
    ~ Score,
    nrow = 1
  ) +
  geom_text(
    data = s21_age_rho,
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
    title = "A. Relationship with chronological age",
    x = "Chronological age, years",
    y = "Systemic vulnerability z-score"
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
# Panel B
# =========================================================

p_s21B <- ggplot(
  s21_resid_cancer,
  aes(
    x = Primary_cancer_group,
    y = mean_resid
  )
) +
  geom_hline(
    yintercept = 0,
    linetype = "dashed",
    color = "grey55"
  ) +
  geom_col(
    fill = "#3C5488",
    width = 0.75
  ) +
  geom_errorbar(
    aes(
      ymin = mean_resid - 1.96 * se,
      ymax = mean_resid + 1.96 * se
    ),
    width = 0.2,
    linewidth = 0.4
  ) +
  coord_flip() +
  labs(
    title = "B. Age-adjusted vulnerability across cancers",
    x = NULL,
    y = "Mean age-adjusted core vulnerability"
  ) +
  theme_classic(base_size = 11) +
  theme(
    plot.title = element_text(size = 13, face = "bold"),
    axis.text.x = element_text(size = 11, face = "bold"),
    axis.text.y = element_text(size = 11, face = "bold"),
    axis.title.x = element_text(size = 12, face = "bold")
  )

# =========================================================
# Panel C
# =========================================================

p_s21C <- ggplot(
  s21_km_curve_tertile,
  aes(
    x = time,
    y = survival,
    color = Age_adjusted_vulnerability_tertile
  )
) +
  geom_step(linewidth = 0.9) +
  scale_color_manual(
    values = colors_s21$tertile_palette,
    name = "Age-adjusted vulnerability"
  ) +
  annotate(
    "text",
    x = max(s21_km_curve_tertile$time, na.rm = TRUE) * 0.05,
    y = 0.15,
    label = paste0("Log-rank P=", p_format(p_logrank_s21)),
    hjust = 0,
    size = 3.8,
    fontface = "bold"
  ) +
  labs(
    title = "C. Survival by age-adjusted vulnerability",
    x = "Time from baseline, months",
    y = "Overall survival"
  ) +
  theme_classic(base_size = 11) +
  theme(
    plot.title = element_text(size = 13, face = "bold"),
    axis.text.x = element_text(size = 11, face = "bold"),
    axis.text.y = element_text(size = 11, face = "bold"),
    axis.title.x = element_text(size = 12, face = "bold"),
    axis.title.y = element_text(size = 12, face = "bold"),
    legend.text = element_text(size = 10, face = "bold"),
    legend.position = "bottom"
  )

# =========================================================
# Panel D
# =========================================================

p_s21D <- ggplot(
  s21_hr_tbl,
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
    color = "#B2182B"
  ) +
  geom_point(
    size = 2.2,
    color = "#B2182B"
  ) +
  scale_x_log10() +
  labs(
    title = "D. Prognostic value after age adjustment",
    x = "Adjusted HR per 1-s.d. increase",
    y = NULL
  ) +
  theme_classic(base_size = 11) +
  theme(
    plot.title = element_text(size = 13, face = "bold"),
    axis.text.x = element_text(size = 11, face = "bold"),
    axis.text.y = element_text(size = 11, face = "bold"),
    axis.title.x = element_text(size = 12, face = "bold")
  )

# =========================================================
# Panel E
# =========================================================

p_s21E <- ggplot(
  s21_km_curve_2x2,
  aes(
    x = time,
    y = survival,
    color = AgeVuln_group
  )
) +
  geom_step(linewidth = 0.9) +
  scale_color_manual(
    values = colors_s21$age_vuln_palette,
    name = "Age / vulnerability"
  ) +
  annotate(
    "text",
    x = max(s21_km_curve_2x2$time, na.rm = TRUE) * 0.05,
    y = 0.15,
    label = paste0("Log-rank P=", p_format(p_logrank_2x2)),
    hjust = 0,
    size = 3.8,
    fontface = "bold"
  ) +
  labs(
    title = "E. Chronological age and biological vulnerability",
    x = "Time from baseline, months",
    y = "Overall survival"
  ) +
  theme_classic(base_size = 11) +
  theme(
    plot.title = element_text(size = 13, face = "bold"),
    axis.text.x = element_text(size = 11, face = "bold"),
    axis.text.y = element_text(size = 11, face = "bold"),
    axis.title.x = element_text(size = 12, face = "bold"),
    axis.title.y = element_text(size = 12, face = "bold"),
    legend.text = element_text(size = 8, face = "bold"),
    legend.title = element_text(size = 9, face = "bold"),
    legend.position = "bottom"
  )

# =========================================================
# Panel F
# =========================================================

p_s21F <- ggplot(
  s21_aging_hr,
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
    color = "#3C5488"
  ) +
  geom_point(
    size = 2.2,
    color = "#3C5488"
  ) +
  scale_x_log10() +
  labs(
    title = "F. Aging-overlap and residual host burden",
    x = "Adjusted HR per 1-s.d. increase",
    y = NULL
  ) +
  theme_classic(base_size = 11) +
  theme(
    plot.title = element_text(size = 13, face = "bold"),
    axis.text.x = element_text(size = 11, face = "bold"),
    axis.text.y = element_text(size = 11, face = "bold"),
    axis.title.x = element_text(size = 12, face = "bold")
  )

# =========================================================
# Assemble S21
# =========================================================

fig_s21 <- (p_s21A | p_s21B) /
  (p_s21C | p_s21D) /
  (p_s21E | p_s21F) +
  patchwork::plot_layout(heights = c(1, 1, 1))

print(fig_s21)

ggsave(
  filename = out_file,
  plot = fig_s21,
  width = 13,
  height = 12,
  dpi = 300,
  bg = "white",
  limitsize = FALSE
)

cat("\n=========================================================\n")
cat("Supplementary Figure 21 reproduced successfully.\n")
cat("Output file:\n")
cat("  ", out_file, "\n", sep = "")
cat("=========================================================\n")












