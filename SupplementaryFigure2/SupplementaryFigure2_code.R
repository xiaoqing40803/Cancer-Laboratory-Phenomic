
# =========================================================
# SupplementaryFigure2_code.R
#
# The Laboratory Evolution of Cancer
#
# Supplementary Figure 2:
# Full multi-biospecimen laboratory landscape and
# non-blood compartmental enrichment
#
# This script reproduces Supplementary Figure 2 using the
# de-identified figure-level dataset
# `SupplementaryFigure2_data.rds`.
#
# No raw clinical or laboratory files are required.
#
# Expected input:
#   SupplementaryFigure2_data.rds
#
# Expected output:
#   SupplementaryFigure2_reproduced.png
# =========================================================

# ---------------------------------------------------------
# 0. Packages
# ---------------------------------------------------------

packages <- c(
  "dplyr",
  "tidyr",
  "ggplot2",
  "forcats",
  "scales",
  "cowplot",
  "tibble",
  "stringr",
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

# ---------------------------------------------------------
# 1. Load data
# ---------------------------------------------------------

data_file <- "SupplementaryFigure2_data.rds"

if (!file.exists(data_file)) {
  stop("SupplementaryFigure2_data.rds was not found in the working directory.")
}

sfig2 <- readRDS(data_file)

required_elements <- c(
  "sample_record_counts",
  "sample_patient_counts",
  "sample_composition",
  "blood_nonblood_by_cancer",
  "nonblood_enrichment",
  "nonblood_patient_prop",
  "nonblood_profile",
  "expected_enrichment_examples",
  "plot_constants"
)

missing_elements <- setdiff(required_elements, names(sfig2))

if (length(missing_elements) > 0) {
  stop(
    "SupplementaryFigure2_data.rds is missing required elements: ",
    paste(missing_elements, collapse = ", ")
  )
}

sample_record_counts_s2 <- sfig2$sample_record_counts
sample_patient_counts_s2 <- sfig2$sample_patient_counts
sample_composition_s2 <- sfig2$sample_composition
blood_nonblood_by_cancer_s2 <- sfig2$blood_nonblood_by_cancer
nonblood_enrichment_s2 <- sfig2$nonblood_enrichment
nonblood_patient_prop_s2 <- sfig2$nonblood_patient_prop
nonblood_profile_s2 <- sfig2$nonblood_profile
expected_pairs_plot_s2 <- sfig2$expected_enrichment_examples

plot_constants <- sfig2$plot_constants

cancer_order_s2 <- plot_constants$cancer_order
cancer_levels_y_s2 <- plot_constants$cancer_levels_y
sample_order_s2 <- plot_constants$sample_order
nonblood_sample_order_s2 <- plot_constants$nonblood_sample_order
s2_blood_nonblood_palette <- plot_constants$blood_nonblood_palette
sample_palette_s2 <- plot_constants$sample_palette
max_abs_log2oe_s2 <- plot_constants$max_abs_log2oe

out_file <- "SupplementaryFigure2_reproduced.png"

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
  sample_record_counts_s2,
  c("Cancer_group", "Sample_type", "n_records", "log10_records"),
  "sample_record_counts"
)

check_cols(
  sample_patient_counts_s2,
  c("Cancer_group", "Sample_type", "n_patients"),
  "sample_patient_counts"
)

check_cols(
  sample_composition_s2,
  c("Sample_type", "metric", "n", "proportion"),
  "sample_composition"
)

check_cols(
  blood_nonblood_by_cancer_s2,
  c("Cancer_group", "Biospecimen_layer", "n_records", "proportion"),
  "blood_nonblood_by_cancer"
)

check_cols(
  nonblood_enrichment_s2,
  c("Cancer_group", "Sample_type", "observed_records", "expected_records", "log2_oe", "label"),
  "nonblood_enrichment"
)

check_cols(
  nonblood_patient_prop_s2,
  c("Cancer_group", "Sample_type", "n_patients_with_sample", "n_total_patients", "patient_proportion", "label"),
  "nonblood_patient_prop"
)

check_cols(
  nonblood_profile_s2,
  c("Cancer_group", "Sample_type", "n_records", "proportion"),
  "nonblood_profile"
)

check_cols(
  expected_pairs_plot_s2,
  c("Cancer_group", "Sample_type", "observed_records", "expected_records", "log2_oe", "Expected_context", "example_label"),
  "expected_enrichment_examples"
)

# ---------------------------------------------------------
# 4. Harmonize factors and numeric columns
# ---------------------------------------------------------

sample_record_counts_s2 <- sample_record_counts_s2 %>%
  mutate(
    Cancer_group = factor(Cancer_group, levels = cancer_order_s2),
    Sample_type = factor(Sample_type, levels = sample_order_s2),
    n_records = as.integer(n_records),
    log10_records = as.numeric(log10_records)
  )

sample_patient_counts_s2 <- sample_patient_counts_s2 %>%
  mutate(
    Cancer_group = factor(Cancer_group, levels = cancer_order_s2),
    Sample_type = factor(Sample_type, levels = sample_order_s2),
    n_patients = as.integer(n_patients)
  )

sample_composition_s2 <- sample_composition_s2 %>%
  mutate(
    Sample_type = factor(Sample_type, levels = rev(sample_order_s2)),
    metric = factor(metric, levels = c("Records", "Patients")),
    n = as.integer(n),
    proportion = as.numeric(proportion)
  )

blood_nonblood_by_cancer_s2 <- blood_nonblood_by_cancer_s2 %>%
  mutate(
    Cancer_group = factor(Cancer_group, levels = cancer_order_s2),
    Biospecimen_layer = factor(
      Biospecimen_layer,
      levels = c("Blood-derived", "Non-blood compartmental")
    ),
    n_records = as.integer(n_records),
    proportion = as.numeric(proportion)
  )

nonblood_enrichment_s2 <- nonblood_enrichment_s2 %>%
  mutate(
    Cancer_group = factor(Cancer_group, levels = cancer_order_s2),
    Sample_type = factor(Sample_type, levels = nonblood_sample_order_s2),
    observed_records = as.integer(observed_records),
    expected_records = as.numeric(expected_records),
    log2_oe = as.numeric(log2_oe),
    label = as.character(label)
  )

nonblood_patient_prop_s2 <- nonblood_patient_prop_s2 %>%
  mutate(
    Cancer_group = factor(Cancer_group, levels = cancer_order_s2),
    Sample_type = factor(Sample_type, levels = nonblood_sample_order_s2),
    n_patients_with_sample = as.integer(n_patients_with_sample),
    n_total_patients = as.integer(n_total_patients),
    patient_proportion = as.numeric(patient_proportion),
    label = as.character(label)
  )

nonblood_profile_s2 <- nonblood_profile_s2 %>%
  mutate(
    Cancer_group = factor(Cancer_group, levels = cancer_order_s2),
    Sample_type = factor(Sample_type, levels = nonblood_sample_order_s2),
    n_records = as.integer(n_records),
    proportion = as.numeric(proportion)
  )

expected_pairs_plot_s2 <- expected_pairs_plot_s2 %>%
  arrange(desc(log2_oe)) %>%
  mutate(
    Sample_type = factor(Sample_type, levels = nonblood_sample_order_s2),
    observed_records = as.integer(observed_records),
    expected_records = as.numeric(expected_records),
    log2_oe = as.numeric(log2_oe),
    Expected_context = as.character(Expected_context),
    example_label = factor(example_label, levels = rev(unique(example_label)))
  )

if (!is.finite(max_abs_log2oe_s2) || max_abs_log2oe_s2 == 0) {
  max_abs_log2oe_s2 <- max(abs(nonblood_enrichment_s2$log2_oe), na.rm = TRUE)
}

# ---------------------------------------------------------
# 5. Theme
# ---------------------------------------------------------

s2_base_theme <- theme(
  plot.title = element_text(face = "bold", size = 12, hjust = 0),
  axis.title = element_text(face = "bold", size = 10),
  axis.text = element_text(size = 10, color = "black"),
  axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1),
  legend.title = element_text(face = "bold", size = 10),
  legend.text = element_text(size = 10),
  strip.text = element_text(face = "bold", size = 11),
  panel.grid.minor = element_blank()
)

# =========================================================
# 6A. Panel A
# =========================================================

p_s2A <- ggplot(
  sample_record_counts_s2,
  aes(
    x = Sample_type,
    y = forcats::fct_rev(Cancer_group),
    fill = log10_records
  )
) +
  geom_tile(
    color = "white",
    linewidth = 0.25
  ) +
  scale_fill_gradientn(
    colours = c(
      "#F7FBFF",
      "#C6DBEF",
      "#6BAED6",
      "#2171B5",
      "#08306B"
    ),
    name = "log10(records + 1)"
  ) +
  labs(
    title = "A  Cancer group × sample type record counts",
    x = NULL,
    y = NULL
  ) +
  theme_classic(base_size = 11) +
  s2_base_theme +
  theme(
    legend.position = "right",
    axis.text.x = element_text(
      angle = 30,
      hjust = 1,
      vjust = 1
    ),
    plot.margin = margin(5, 5, 5, 5, unit = "pt")
  )

# =========================================================
# 6B. Panel B
# =========================================================

p_s2B <- ggplot(
  sample_patient_counts_s2,
  aes(
    x = Sample_type,
    y = forcats::fct_rev(Cancer_group),
    fill = n_patients
  )
) +
  geom_tile(
    color = "white",
    linewidth = 0.25
  ) +
  scale_fill_gradientn(
    colours = c(
      "#FFF5F0",
      "#FCBBA1",
      "#FC9272",
      "#FB6A4A",
      "#CB181D"
    ),
    name = "Patients"
  ) +
  labs(
    title = "B  Cancer group × sample type patient counts",
    x = NULL,
    y = NULL
  ) +
  theme_classic(base_size = 11) +
  s2_base_theme +
  theme(
    legend.position = "right",
    axis.text.x = element_text(
      angle = 30,
      hjust = 1,
      vjust = 1
    ),
    plot.margin = margin(5, 5, 5, 5, unit = "pt")
  )

# =========================================================
# 6C. Panel C
# =========================================================

p_s2C <- ggplot(
  sample_composition_s2,
  aes(
    x = proportion,
    y = Sample_type,
    fill = Sample_type
  )
) +
  geom_col(width = 0.78) +
  geom_text(
    aes(
      label = ifelse(
        proportion >= 0.02,
        scales::percent(proportion, accuracy = 0.1),
        ""
      )
    ),
    hjust = -0.05,
    size = 2.5,
    fontface = "bold"
  ) +
  facet_wrap(
    ~ metric,
    nrow = 1,
    scales = "free_x"
  ) +
  scale_x_continuous(
    labels = scales::percent_format(accuracy = 1),
    expand = expansion(mult = c(0, 0.18))
  ) +
  scale_fill_manual(
    values = sample_palette_s2,
    guide = "none"
  ) +
  labs(
    title = "C  Overall sample type composition",
    x = NULL,
    y = NULL
  ) +
  theme_classic(base_size = 11) +
  s2_base_theme +
  theme(
    axis.text.x = element_blank(),
    plot.margin = margin(5, 5, 5, 5, unit = "pt")
  )

# =========================================================
# 6D. Panel D
# =========================================================

p_s2D <- ggplot(
  blood_nonblood_by_cancer_s2,
  aes(
    x = forcats::fct_rev(Cancer_group),
    y = proportion,
    fill = Biospecimen_layer
  )
) +
  geom_col(
    width = 0.80,
    color = "white",
    linewidth = 0.15
  ) +
  coord_flip() +
  scale_y_continuous(
    labels = scales::percent_format(accuracy = 1),
    expand = expansion(mult = c(0, 0.02))
  ) +
  scale_fill_manual(
    values = s2_blood_nonblood_palette,
    name = NULL,
    labels = c(
      "Blood-derived",
      "Non-blood"
    )
  ) +
  labs(
    title = "D  Blood-derived vs non-blood compartmental records",
    x = NULL,
    y = NULL
  ) +
  theme_classic(base_size = 11) +
  s2_base_theme +
  theme(
    axis.text.x = element_text(angle = 0),
    legend.position = "right",
    plot.margin = margin(5, 5, 5, 5, unit = "pt")
  )

# =========================================================
# 6E. Panel E
# =========================================================

p_s2E <- ggplot(
  nonblood_enrichment_s2,
  aes(
    x = Sample_type,
    y = forcats::fct_rev(Cancer_group),
    fill = log2_oe
  )
) +
  geom_tile(
    color = "white",
    linewidth = 0.25
  ) +
  geom_text(
    aes(label = label),
    size = 2.6,
    fontface = "bold",
    color = "black"
  ) +
  scale_fill_gradient2(
    low = "#2166AC",
    mid = "white",
    high = "#B2182B",
    midpoint = 0,
    limits = c(-max_abs_log2oe_s2, max_abs_log2oe_s2),
    oob = scales::squish,
    name = "log2 observed/\nexpected records"
  ) +
  labs(
    title = "E  Non-blood sample type enrichment by cancer group",
    x = NULL,
    y = NULL
  ) +
  theme_classic(base_size = 11) +
  s2_base_theme +
  theme(
    legend.position = "right",
    axis.text.x = element_text(
      angle = 30,
      hjust = 1,
      vjust = 1
    ),
    plot.margin = margin(5, 5, 5, 5, unit = "pt")
  )

# =========================================================
# 6F. Panel F
# =========================================================

p_s2F <- ggplot(
  nonblood_patient_prop_s2,
  aes(
    x = Sample_type,
    y = forcats::fct_rev(Cancer_group),
    fill = patient_proportion
  )
) +
  geom_tile(
    color = "white",
    linewidth = 0.25
  ) +
  geom_text(
    aes(label = label),
    size = 2.6,
    fontface = "bold",
    color = "black"
  ) +
  scale_fill_gradientn(
    colours = c(
      "#F7FCF5",
      "#C7E9C0",
      "#74C476",
      "#31A354",
      "#006D2C"
    ),
    name = "Patients with\nsample (%)"
  ) +
  labs(
    title = "F  Patient proportion with each non-blood sample type",
    x = NULL,
    y = NULL
  ) +
  theme_classic(base_size = 11) +
  s2_base_theme +
  theme(
    legend.position = "right",
    axis.text.x = element_text(
      angle = 30,
      hjust = 1,
      vjust = 1
    ),
    plot.margin = margin(5, 5, 5, 5, unit = "pt")
  )

# =========================================================
# 6G. Panel G
# =========================================================

p_s2G <- ggplot(
  nonblood_profile_s2,
  aes(
    x = forcats::fct_rev(Cancer_group),
    y = proportion,
    fill = Sample_type
  )
) +
  geom_col(
    width = 0.80,
    color = "white",
    linewidth = 0.15
  ) +
  coord_flip() +
  scale_y_continuous(
    labels = scales::percent_format(accuracy = 1),
    expand = expansion(mult = c(0, 0.02))
  ) +
  scale_fill_manual(
    values = sample_palette_s2,
    name = "Non-blood sample type"
  ) +
  labs(
    title = "G  Cancer-specific non-blood compartmental profiles",
    x = NULL,
    y = "Proportion of non-blood records"
  ) +
  theme_classic(base_size = 11) +
  s2_base_theme +
  theme(
    axis.text.x = element_text(angle = 0),
    legend.position = "right",
    legend.title = element_blank(),
    legend.key.height = unit(0.3, "cm"),
    plot.margin = margin(5, 5, 5, 5, unit = "pt")
  )

# =========================================================
# 6H. Panel H
# =========================================================

p_s2H <- ggplot(
  expected_pairs_plot_s2,
  aes(
    x = log2_oe,
    y = example_label,
    fill = Sample_type
  )
) +
  geom_col(
    width = 0.75,
    color = "white",
    linewidth = 0.2
  ) +
  geom_vline(
    xintercept = 0,
    linetype = "dashed",
    color = "grey35",
    linewidth = 0.4
  ) +
  geom_text(
    aes(
      label = paste0(
        "obs=",
        observed_records,
        ", exp=",
        sprintf("%.1f", expected_records)
      )
    ),
    hjust = -0.05,
    size = 2.4,
    fontface = "bold"
  ) +
  scale_fill_manual(
    values = sample_palette_s2,
    guide = "none"
  ) +
  scale_x_continuous(
    expand = expansion(mult = c(0.02, 0.28))
  ) +
  labs(
    title = "H  Expected anatomical enrichments",
    x = "log2 observed/expected non-blood records",
    y = NULL
  ) +
  theme_classic(base_size = 11) +
  s2_base_theme +
  theme(
    axis.text.x = element_text(angle = 0),
    axis.text.y = element_text(
      size = 7.2,
      face = "bold"
    ),
    plot.margin = margin(5, 5, 5, 5, unit = "pt")
  )

# =========================================================
# 7. Combine panels
# =========================================================

s2_row1 <- cowplot::plot_grid(
  p_s2A,
  p_s2B,
  nrow = 1,
  rel_widths = c(1, 1),
  align = "none"
)

s2_row2 <- cowplot::plot_grid(
  p_s2C,
  p_s2D,
  nrow = 1,
  rel_widths = c(1.05, 1),
  align = "none"
)

s2_row3 <- cowplot::plot_grid(
  p_s2E,
  p_s2F,
  nrow = 1,
  rel_widths = c(1, 1),
  align = "none"
)

s2_row4 <- cowplot::plot_grid(
  p_s2G,
  p_s2H,
  nrow = 1,
  rel_widths = c(1.15, 1),
  align = "none"
)

sfig2_final <- cowplot::plot_grid(
  s2_row1,
  s2_row2,
  s2_row3,
  s2_row4,
  ncol = 1,
  rel_heights = c(1.15, 1.05, 1.15, 1.10),
  align = "none"
)

print(sfig2_final)

# =========================================================
# 8. Save
# =========================================================

ggsave(
  filename = out_file,
  plot = sfig2_final,
  width = 13,
  height = 12,
  dpi = 300,
  bg = "white",
  limitsize = FALSE
)

cat("\n=========================================================\n")
cat("Supplementary Figure 2 reproduced successfully.\n")
cat("Output file:\n")
cat("  ", out_file, "\n", sep = "")
cat("=========================================================\n")











