
# =========================================================
# SupplementaryFigure15_code.R
#
# Supplementary Figure 15:
# Outcome follow-up profile
#
# Expected input:
#   SupplementaryFigure15_data.rds
#
# Expected output:
#   SupplementaryFigure15_reproduced.png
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

data_file <- "SupplementaryFigure15_data.rds"

if (!file.exists(data_file)) {
  stop("SupplementaryFigure15_data.rds was not found in the working directory.")
}

sfig15 <- readRDS(data_file)

required_elements <- c(
  "followup_histogram_bins",
  "followup_summary",
  "event_cancer_summary",
  "event_cancer_rect",
  "event_cancer_segment_label",
  "event_cancer_total_label",
  "covariate_missingness",
  "plot_constants"
)

missing_elements <- setdiff(required_elements, names(sfig15))

if (length(missing_elements) > 0) {
  stop(
    "SupplementaryFigure15_data.rds is missing required elements: ",
    paste(missing_elements, collapse = ", ")
  )
}

followup_histogram_bins_s15 <- sfig15$followup_histogram_bins
followup_summary_s15 <- sfig15$followup_summary
event_cancer_summary_s15 <- sfig15$event_cancer_summary
event_cancer_rect_s15 <- sfig15$event_cancer_rect
event_cancer_segment_label_s15 <- sfig15$event_cancer_segment_label
event_cancer_total_label_s15 <- sfig15$event_cancer_total_label
missingness_data_s15 <- sfig15$covariate_missingness
plot_constants <- sfig15$plot_constants

out_file <- "SupplementaryFigure15_reproduced.png"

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
  followup_histogram_bins_s15,
  c("xmin", "xmax", "xmid", "patient_count"),
  "followup_histogram_bins"
)

check_cols(
  followup_summary_s15,
  c(
    "cohort_n",
    "median_followup_months",
    "q1_followup_months",
    "q3_followup_months",
    "event_n",
    "censor_n"
  ),
  "followup_summary"
)

check_cols(
  event_cancer_summary_s15,
  c("Primary_cancer_group", "Total", "Event_n", "Censor_n", "y_id"),
  "event_cancer_summary"
)

check_cols(
  event_cancer_rect_s15,
  c("Outcome_status", "xmin", "xmax", "ymin", "ymax"),
  "event_cancer_rect"
)

check_cols(
  event_cancer_segment_label_s15,
  c("xpos", "ypos", "segment_label", "show_label"),
  "event_cancer_segment_label"
)

check_cols(
  event_cancer_total_label_s15,
  c("xpos", "y_id", "total_label"),
  "event_cancer_total_label"
)

check_cols(
  missingness_data_s15,
  c("Variable_label", "Missing_percent", "Missing_label"),
  "covariate_missingness"
)

# ---------------------------------------------------------
# Harmonize types
# ---------------------------------------------------------

followup_histogram_bins_s15 <- followup_histogram_bins_s15 %>%
  mutate(
    xmin = as.numeric(xmin),
    xmax = as.numeric(xmax),
    xmid = as.numeric(xmid),
    patient_count = as.integer(patient_count)
  )

followup_summary_s15 <- followup_summary_s15 %>%
  mutate(
    cohort_n = as.integer(cohort_n),
    median_followup_months = as.numeric(median_followup_months),
    q1_followup_months = as.numeric(q1_followup_months),
    q3_followup_months = as.numeric(q3_followup_months),
    max_followup_months = as.numeric(max_followup_months),
    event_n = as.integer(event_n),
    censor_n = as.integer(censor_n)
  )

event_cancer_summary_s15 <- event_cancer_summary_s15 %>%
  mutate(
    Primary_cancer_group = as.character(Primary_cancer_group),
    Total = as.integer(Total),
    Event_n = as.integer(Event_n),
    Censor_n = as.integer(Censor_n),
    y_id = as.integer(y_id)
  )

event_cancer_rect_s15 <- event_cancer_rect_s15 %>%
  mutate(
    Primary_cancer_group = as.character(Primary_cancer_group),
    y_id = as.integer(y_id),
    Outcome_status = factor(
      as.character(Outcome_status),
      levels = c("Death", "Censored")
    ),
    xmin = as.numeric(xmin),
    xmax = as.numeric(xmax),
    ymin = as.numeric(ymin),
    ymax = as.numeric(ymax)
  )

event_cancer_segment_label_s15 <- event_cancer_segment_label_s15 %>%
  mutate(
    xpos = as.numeric(xpos),
    ypos = as.numeric(ypos),
    show_label = as.logical(show_label),
    segment_label = as.character(segment_label)
  )

event_cancer_total_label_s15 <- event_cancer_total_label_s15 %>%
  mutate(
    xpos = as.numeric(xpos),
    y_id = as.integer(y_id),
    total_label = as.character(total_label)
  )

missingness_data_s15 <- missingness_data_s15 %>%
  mutate(
    Variable_label = factor(
      as.character(Variable_label),
      levels = as.character(Variable_label)
    ),
    Missing_percent = as.numeric(Missing_percent),
    Missing_label = as.character(Missing_label)
  )

max_total_s15 <- plot_constants$max_total
max_missing_s15 <- plot_constants$max_missing

# =========================================================
# Panel A. Follow-up duration distribution
# =========================================================

followup_label_s15 <- paste0(
  "N = ",
  scales::comma(followup_summary_s15$cohort_n[1]),
  "\nEvents = ",
  scales::comma(followup_summary_s15$event_n[1]),
  "; censored = ",
  scales::comma(followup_summary_s15$censor_n[1]),
  "\nMedian = ",
  sprintf("%.1f", followup_summary_s15$median_followup_months[1]),
  " months\nIQR = ",
  sprintf("%.1f", followup_summary_s15$q1_followup_months[1]),
  "-",
  sprintf("%.1f", followup_summary_s15$q3_followup_months[1])
)

p_s15A <- ggplot(
  followup_histogram_bins_s15,
  aes(
    x = xmid,
    y = patient_count
  )
) +
  geom_col(
    width = followup_histogram_bins_s15$xmax - followup_histogram_bins_s15$xmin,
    fill = "#2166AC",
    color = "white",
    linewidth = 0.25,
    alpha = 0.88
  ) +
  geom_vline(
    xintercept = followup_summary_s15$median_followup_months[1],
    linetype = "dashed",
    color = "#B2182B",
    linewidth = 0.75
  ) +
  annotate(
    "text",
    x = followup_summary_s15$median_followup_months[1] + 1.2,
    y = Inf,
    label = followup_label_s15,
    hjust = 0,
    vjust = 1.15,
    size = 3.7,
    fontface = "bold",
    color = "#B2182B",
    lineheight = 0.95
  ) +
  labs(
    title = "A  Follow-up duration distribution",
    x = "Follow-up duration, months",
    y = "Patients"
  ) +
  theme_classic(base_size = 12) +
  theme(
    plot.title = element_text(size = 13, face = "bold"),
    axis.title = element_text(size = 12, face = "bold"),
    axis.text = element_text(size = 11, face = "bold")
  )

# =========================================================
# Panel B. Event/censor distribution by cancer group
# =========================================================

p_s15B <- ggplot() +
  geom_rect(
    data = event_cancer_rect_s15,
    aes(
      xmin = xmin,
      xmax = xmax,
      ymin = ymin,
      ymax = ymax,
      fill = Outcome_status
    ),
    color = "white",
    linewidth = 0.25
  ) +
  geom_text(
    data = event_cancer_segment_label_s15 %>%
      filter(show_label),
    aes(
      x = xpos,
      y = ypos,
      label = segment_label
    ),
    size = 3.0,
    fontface = "bold",
    color = "white"
  ) +
  geom_text(
    data = event_cancer_total_label_s15,
    aes(
      x = xpos,
      y = y_id,
      label = total_label
    ),
    hjust = 0,
    size = 3.0,
    fontface = "bold",
    color = "grey25"
  ) +
  scale_fill_manual(
    values = c(
      "Death" = "#B2182B",
      "Censored" = "#D1E5F0"
    ),
    breaks = c("Death", "Censored"),
    name = NULL
  ) +
  scale_y_continuous(
    breaks = event_cancer_summary_s15$y_id,
    labels = event_cancer_summary_s15$Primary_cancer_group,
    expand = expansion(mult = c(0.02, 0.04))
  ) +
  scale_x_continuous(
    limits = c(0, max_total_s15 * 1.42),
    expand = expansion(mult = c(0, 0.02))
  ) +
  labs(
    title = "B  Event and censoring distribution by cancer group",
    x = "Patients",
    y = NULL
  ) +
  theme_classic(base_size = 12) +
  theme(
    plot.title = element_text(size = 13, face = "bold"),
    axis.title = element_text(size = 12, face = "bold"),
    axis.text = element_text(size = 11, face = "bold"),
    legend.position = "top",
    legend.text = element_text(size = 11, face = "bold"),
    plot.margin = margin(5.5, 40, 5.5, 5.5)
  )

# =========================================================
# Panel C. Covariate missingness
# =========================================================

p_s15C <- missingness_data_s15 %>%
  ggplot(
    aes(
      x = Missing_percent,
      y = Variable_label
    )
  ) +
  geom_col(
    width = 0.68,
    fill = "#4D4D4D",
    alpha = 0.85
  ) +
  geom_text(
    aes(label = Missing_label),
    hjust = -0.10,
    size = 3.4,
    fontface = "bold"
  ) +
  scale_x_continuous(
    limits = c(
      0,
      max(5, max_missing_s15 * 1.22)
    ),
    expand = expansion(mult = c(0, 0.04))
  ) +
  labs(
    title = "C  Covariate missingness",
    x = "Missing values, %",
    y = NULL
  ) +
  theme_classic(base_size = 12) +
  theme(
    plot.title = element_text(size = 13, face = "bold"),
    axis.title = element_text(size = 12, face = "bold"),
    axis.text = element_text(size = 10.2, face = "bold")
  )

# =========================================================
# Combine Supplementary Figure 15
# =========================================================

supp15_top <- cowplot::plot_grid(
  p_s15A,
  p_s15C,
  nrow = 1,
  rel_widths = c(1.10, 0.90),
  align = "h",
  axis = "tb"
)

supp15_final <- cowplot::plot_grid(
  supp15_top,
  p_s15B,
  ncol = 1,
  rel_heights = c(0.86, 1.14),
  align = "v",
  axis = "lr"
)

print(supp15_final)

ggsave(
  filename = out_file,
  plot = supp15_final,
  width = 11,
  height = 8,
  dpi = 300,
  bg = "white",
  limitsize = FALSE
)

cat("\n=========================================================\n")
cat("Supplementary Figure 15 reproduced successfully.\n")
cat("Output file:\n")
cat("  ", out_file, "\n", sep = "")
cat("=========================================================\n")















