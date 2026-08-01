
# =========================================================
# SupplementaryFigure3_code.R
#
# The Laboratory Evolution of Cancer
#
# Supplementary Figure 3:
# Blood-derived host-system marker composition
#
# This script reproduces Supplementary Figure 3 using the
# de-identified figure-level dataset
# `SupplementaryFigure3_data.rds`.
#
# No raw clinical or laboratory files are required.
#
# Expected input:
#   SupplementaryFigure3_data.rds
#
# Expected output:
#   SupplementaryFigure3_reproduced.png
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

data_file <- "SupplementaryFigure3_data.rds"

if (!file.exists(data_file)) {
  stop("SupplementaryFigure3_data.rds was not found in the working directory.")
}

sfig3 <- readRDS(data_file)

required_elements <- c(
  "record_composition",
  "marker_sample_composition",
  "domain_sample_composition",
  "marker_record_summary",
  "marker_domain_strip",
  "plot_constants"
)

missing_elements <- setdiff(required_elements, names(sfig3))

if (length(missing_elements) > 0) {
  stop(
    "SupplementaryFigure3_data.rds is missing required elements: ",
    paste(missing_elements, collapse = ", ")
  )
}

sample_record_composition_s3 <- sfig3$record_composition
marker_sample_composition_s3 <- sfig3$marker_sample_composition
domain_sample_composition_s3 <- sfig3$domain_sample_composition
marker_record_summary_s3 <- sfig3$marker_record_summary
marker_domain_strip_s3 <- sfig3$marker_domain_strip

plot_constants <- sfig3$plot_constants

sample_type_order_s3 <- plot_constants$sample_type_order
domain_order_s3 <- plot_constants$domain_order
marker_order_s3 <- plot_constants$marker_order
sample_palette_s3 <- plot_constants$sample_palette
domain_palette_s3 <- plot_constants$domain_palette

out_file <- "SupplementaryFigure3_reproduced.png"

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
  sample_record_composition_s3,
  c("Sample_type", "n_records", "n_patients", "n_markers", "n_domains", "record_percent"),
  "record_composition"
)

check_cols(
  marker_sample_composition_s3,
  c("Marker_clean", "Domain", "Sample_type", "n_records", "n_patients", "marker_total_records", "sample_record_percent"),
  "marker_sample_composition"
)

check_cols(
  domain_sample_composition_s3,
  c("Domain", "Sample_type", "n_records", "n_patients", "n_markers", "domain_total_records", "sample_record_percent"),
  "domain_sample_composition"
)

check_cols(
  marker_record_summary_s3,
  c("Marker_clean", "Domain", "n_records", "n_patients"),
  "marker_record_summary"
)

check_cols(
  marker_domain_strip_s3,
  c("Marker_clean", "Domain", "y"),
  "marker_domain_strip"
)

# ---------------------------------------------------------
# 4. Harmonize factors and numeric columns
# ---------------------------------------------------------

sample_record_composition_s3 <- sample_record_composition_s3 %>%
  mutate(
    Sample_type = factor(Sample_type, levels = sample_type_order_s3),
    n_records = as.integer(n_records),
    n_patients = as.integer(n_patients),
    n_markers = as.integer(n_markers),
    n_domains = as.integer(n_domains),
    record_percent = as.numeric(record_percent),
    patient_percent = as.numeric(patient_percent)
  ) %>%
  arrange(Sample_type)

marker_sample_composition_s3 <- marker_sample_composition_s3 %>%
  mutate(
    Marker_clean = factor(Marker_clean, levels = marker_order_s3),
    Domain = factor(Domain, levels = domain_order_s3),
    Sample_type = factor(Sample_type, levels = sample_type_order_s3),
    n_records = as.integer(n_records),
    n_patients = as.integer(n_patients),
    marker_total_records = as.integer(marker_total_records),
    sample_record_percent = as.numeric(sample_record_percent)
  )

domain_sample_composition_s3 <- domain_sample_composition_s3 %>%
  mutate(
    Domain = factor(Domain, levels = domain_order_s3),
    Sample_type = factor(Sample_type, levels = sample_type_order_s3),
    n_records = as.integer(n_records),
    n_patients = as.integer(n_patients),
    n_markers = as.integer(n_markers),
    domain_total_records = as.integer(domain_total_records),
    sample_record_percent = as.numeric(sample_record_percent)
  )

marker_record_summary_s3 <- marker_record_summary_s3 %>%
  mutate(
    Marker_clean = factor(Marker_clean, levels = marker_order_s3),
    Domain = factor(Domain, levels = domain_order_s3),
    n_records = as.integer(n_records),
    n_patients = as.integer(n_patients)
  ) %>%
  arrange(
    Domain,
    desc(n_records)
  )

marker_domain_strip_s3 <- marker_domain_strip_s3 %>%
  mutate(
    Marker_clean = factor(Marker_clean, levels = marker_order_s3),
    Domain = factor(Domain, levels = domain_order_s3),
    y = as.character(y)
  )

# ---------------------------------------------------------
# 5. Theme
# ---------------------------------------------------------

s3_base_theme <- theme(
  plot.title = element_text(
    size = 13,
    face = "bold",
    hjust = 0,
    color = "grey10"
  ),
  axis.title = element_text(
    size = 11,
    face = "bold",
    color = "grey15"
  ),
  axis.text = element_text(
    size = 11,
    face = "bold",
    color = "grey25"
  ),
  legend.title = element_text(
    size = 11,
    face = "bold"
  ),
  legend.text = element_text(
    size = 10,
    face = "bold"
  ),
  plot.background = element_rect(
    fill = "white",
    color = NA
  ),
  panel.background = element_rect(
    fill = "white",
    color = NA
  ),
  panel.grid.major = element_line(
    color = "grey90",
    linewidth = 0.25
  ),
  panel.grid.minor = element_blank()
)

# =========================================================
# 6A. Panel A
# =========================================================

p_s3A <- ggplot(
  sample_record_composition_s3,
  aes(
    x = Sample_type,
    y = n_records,
    fill = Sample_type
  )
) +
  geom_col(
    width = 0.68,
    alpha = 0.92
  ) +
  geom_text(
    aes(
      label = paste0(
        scales::comma(n_records),
        "\n",
        sprintf("%.1f", record_percent),
        "%"
      )
    ),
    vjust = -0.15,
    size = 3.5,
    fontface = "bold",
    color = "grey20",
    lineheight = 0.9
  ) +
  scale_fill_manual(
    values = sample_palette_s3,
    guide = "none"
  ) +
  scale_y_continuous(
    labels = scales::comma,
    expand = expansion(mult = c(0, 0.18))
  ) +
  labs(
    title = "A  Blood-derived record composition",
    x = NULL,
    y = "Laboratory records"
  ) +
  theme_classic(base_size = 12) +
  s3_base_theme +
  theme(
    axis.text.x = element_text(
      angle = 20,
      hjust = 1,
      face = "bold"
    ),
    plot.margin = margin(5, 5, 5, 5, unit = "pt")
  )

# =========================================================
# 6B. Panel B
# =========================================================

p_s3B_main <- ggplot(
  marker_sample_composition_s3,
  aes(
    x = Marker_clean,
    y = n_records,
    fill = Sample_type
  )
) +
  geom_col(
    width = 0.82,
    color = "white",
    linewidth = 0.15
  ) +
  scale_fill_manual(
    values = sample_palette_s3,
    name = "Sample type",
    drop = TRUE
  ) +
  scale_y_continuous(
    labels = scales::comma,
    expand = expansion(mult = c(0, 0.08))
  ) +
  labs(
    title = "B  Marker-level sample composition",
    x = NULL,
    y = "Laboratory records"
  ) +
  theme_classic(base_size = 12) +
  s3_base_theme +
  theme(
    axis.text.x = element_text(
      angle = 65,
      hjust = 1,
      vjust = 1,
      size = 9,
      face = "bold"
    ),
    legend.position = "right",
    plot.margin = margin(5, 5, 0, 5, unit = "pt")
  )

p_s3B_strip <- ggplot(
  marker_domain_strip_s3,
  aes(
    x = Marker_clean,
    y = y,
    fill = Domain
  )
) +
  geom_tile(
    color = "white",
    linewidth = 0.25
  ) +
  scale_fill_manual(
    values = domain_palette_s3,
    guide = "none"
  ) +
  labs(
    x = NULL,
    y = NULL
  ) +
  theme_void(base_size = 12) +
  theme(
    plot.margin = margin(0, 5, 5, 5, unit = "pt")
  )

p_s3B <- cowplot::plot_grid(
  p_s3B_main,
  p_s3B_strip,
  ncol = 1,
  rel_heights = c(1.00, 0.055),
  align = "v"
)

# =========================================================
# 6C. Panel C
# =========================================================

domain_total_labels_s3 <- domain_sample_composition_s3 %>%
  dplyr::group_by(Domain) %>%
  dplyr::summarise(
    n_records = sum(n_records, na.rm = TRUE),
    .groups = "drop"
  )

p_s3C <- ggplot(
  domain_sample_composition_s3,
  aes(
    x = Domain,
    y = n_records,
    fill = Sample_type
  )
) +
  geom_col(
    width = 0.75,
    color = "white",
    linewidth = 0.20
  ) +
  geom_text(
    data = domain_total_labels_s3,
    aes(
      x = Domain,
      y = n_records,
      label = scales::comma(n_records)
    ),
    inherit.aes = FALSE,
    vjust = -0.15,
    size = 2.8,
    fontface = "bold",
    color = "grey20"
  ) +
  scale_fill_manual(
    values = sample_palette_s3,
    name = "Sample type",
    drop = TRUE
  ) +
  scale_y_continuous(
    labels = scales::comma,
    expand = expansion(mult = c(0, 0.15))
  ) +
  labs(
    title = "C  Domain-level sample composition",
    x = NULL,
    y = "Laboratory records"
  ) +
  theme_classic(base_size = 12) +
  s3_base_theme +
  theme(
    axis.text.x = element_text(
      angle = 45,
      hjust = 1,
      vjust = 1,
      size = 10,
      face = "bold"
    ),
    legend.position = "none",
    plot.margin = margin(5, 5, 5, 5, unit = "pt")
  )

# =========================================================
# 6D. Panel D
# =========================================================

p_s3D <- ggplot(
  marker_record_summary_s3,
  aes(
    x = n_records,
    y = fct_rev(Marker_clean),
    fill = Domain
  )
) +
  geom_col(
    width = 0.72,
    alpha = 0.92
  ) +
  geom_text(
    aes(
      label = scales::comma(n_records)
    ),
    hjust = -0.04,
    size = 3.5,
    fontface = "bold",
    color = "grey25"
  ) +
  scale_fill_manual(
    values = domain_palette_s3,
    name = "Domain"
  ) +
  scale_x_continuous(
    labels = scales::comma,
    expand = expansion(mult = c(0, 0.22))
  ) +
  labs(
    title = "D  Laboratory records per marker",
    x = "Laboratory records",
    y = NULL
  ) +
  theme_classic(base_size = 12) +
  s3_base_theme +
  theme(
    axis.text.y = element_text(
      size = 9,
      face = "bold"
    ),
    legend.position = "right",
    plot.margin = margin(5, 5, 5, 5, unit = "pt")
  )

# =========================================================
# 7. Combine panels
# =========================================================

s3_left <- cowplot::plot_grid(
  p_s3A,
  p_s3C,
  ncol = 1,
  rel_heights = c(0.95, 1.05),
  align = "none"
)

s3_right <- cowplot::plot_grid(
  p_s3B,
  p_s3D,
  ncol = 1,
  rel_heights = c(1.05, 1.25),
  align = "none"
)

sfig3_final <- cowplot::plot_grid(
  s3_left,
  s3_right,
  nrow = 1,
  rel_widths = c(0.92, 1.42),
  align = "none"
)

print(sfig3_final)

# =========================================================
# 8. Save
# =========================================================

ggsave(
  filename = out_file,
  plot = sfig3_final,
  width = 12,
  height = 11.2,
  dpi = 300,
  bg = "white",
  limitsize = FALSE
)

cat("\n=========================================================\n")
cat("Supplementary Figure 3 reproduced successfully.\n")
cat("Output file:\n")
cat("  ", out_file, "\n", sep = "")
cat("=========================================================\n")











