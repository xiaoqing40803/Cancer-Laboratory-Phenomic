
# =========================================================
# SupplementaryFigure9_code.R
#
# Supplementary Figure 9:
# Within-patient host-system heterogeneity index
#
# Expected input:
#   SupplementaryFigure9_data.rds
#
# Expected output:
#   SupplementaryFigure9_reproduced.png
# =========================================================

packages <- c(
  "dplyr",
  "tidyr",
  "ggplot2",
  "forcats",
  "stringr",
  "scales",
  "grid",
  "tibble",
  "cowplot",
  "RColorBrewer"
)

invisible(
  lapply(packages, function(pkg) {
    if (!requireNamespace(pkg, quietly = TRUE)) {
      install.packages(pkg)
    }
    library(pkg, character.only = TRUE)
  })
)

if (!requireNamespace("ggrepel", quietly = TRUE)) {
  stop("Package 'ggrepel' is required. Please install.packages('ggrepel').")
}

data_file <- "SupplementaryFigure9_data.rds"

if (!file.exists(data_file)) {
  stop("SupplementaryFigure9_data.rds was not found in the working directory.")
}

sfig9 <- readRDS(data_file)

required_elements <- c(
  "patient_heterogeneity_plot",
  "patient_heterogeneity_scatter",
  "cancer_heterogeneity_summary",
  "high_heterogeneity_examples",
  "domain_profiles_examples",
  "scatter_label_data",
  "plot_constants"
)

missing_elements <- setdiff(required_elements, names(sfig9))

if (length(missing_elements) > 0) {
  stop(
    "SupplementaryFigure9_data.rds is missing required elements: ",
    paste(missing_elements, collapse = ", ")
  )
}

patient_heterogeneity_f <- sfig9$patient_heterogeneity_plot
patient_heterogeneity_scatter_f <- sfig9$patient_heterogeneity_scatter
cancer_heterogeneity_summary_f <- sfig9$cancer_heterogeneity_summary
high_heterogeneity_examples_f <- sfig9$high_heterogeneity_examples
domain_profiles_examples_f <- sfig9$domain_profiles_examples
scatter_label_data_f <- sfig9$scatter_label_data

plot_constants <- sfig9$plot_constants

cancer_order_by_het_f <- plot_constants$cancer_order_by_het
cancer_palette_f <- plot_constants$cancer_palette
domain_order <- plot_constants$domain_order
domain_label_map <- plot_constants$domain_label_map
domain_palette <- plot_constants$domain_palette

out_file <- "SupplementaryFigure9_reproduced.png"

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

# ---------------------------------------------------------
# Column checks
# ---------------------------------------------------------

check_cols(
  patient_heterogeneity_f,
  c(
    "Cancer_group_plot",
    "vulnerability_burden",
    "domain_heterogeneity_sd",
    "high_heterogeneity"
  ),
  "patient_heterogeneity_plot"
)

check_cols(
  cancer_heterogeneity_summary_f,
  c(
    "Cancer_group_plot",
    "n_patients",
    "median_heterogeneity_sd",
    "high_heterogeneity_n",
    "high_heterogeneity_fraction"
  ),
  "cancer_heterogeneity_summary"
)

check_cols(
  domain_profiles_examples_f,
  c(
    "Example_label",
    "Domain_label",
    "domain_score"
  ),
  "domain_profiles_examples"
)

check_cols(
  scatter_label_data_f,
  c(
    "Cancer_group_plot",
    "vulnerability_burden",
    "domain_heterogeneity_sd"
  ),
  "scatter_label_data"
)

# ---------------------------------------------------------
# Harmonize types
# ---------------------------------------------------------

patient_heterogeneity_f <- patient_heterogeneity_f %>%
  mutate(
    Cancer_group_plot = factor(
      as.character(Cancer_group_plot),
      levels = cancer_order_by_het_f
    ),
    vulnerability_burden = as.numeric(vulnerability_burden),
    domain_heterogeneity_sd = as.numeric(domain_heterogeneity_sd),
    domain_heterogeneity_iqr = as.numeric(domain_heterogeneity_iqr),
    high_heterogeneity = as.logical(high_heterogeneity)
  )

patient_heterogeneity_scatter_f <- patient_heterogeneity_scatter_f %>%
  mutate(
    Cancer_group_plot = factor(
      as.character(Cancer_group_plot),
      levels = cancer_order_by_het_f
    ),
    vulnerability_burden = as.numeric(vulnerability_burden),
    domain_heterogeneity_sd = as.numeric(domain_heterogeneity_sd),
    high_heterogeneity = as.logical(high_heterogeneity)
  ) %>%
  arrange(domain_heterogeneity_sd)

cancer_heterogeneity_summary_f <- cancer_heterogeneity_summary_f %>%
  mutate(
    Cancer_group_plot = as.character(Cancer_group_plot),
    n_patients = as.integer(n_patients),
    median_burden = as.numeric(median_burden),
    mean_burden = as.numeric(mean_burden),
    median_heterogeneity_sd = as.numeric(median_heterogeneity_sd),
    mean_heterogeneity_sd = as.numeric(mean_heterogeneity_sd),
    median_heterogeneity_iqr = as.numeric(median_heterogeneity_iqr),
    high_heterogeneity_n = as.integer(high_heterogeneity_n),
    high_heterogeneity_fraction = as.numeric(high_heterogeneity_fraction)
  )

scatter_label_data_f <- scatter_label_data_f %>%
  mutate(
    Cancer_group_plot = factor(
      as.character(Cancer_group_plot),
      levels = cancer_order_by_het_f
    ),
    vulnerability_burden = as.numeric(vulnerability_burden),
    domain_heterogeneity_sd = as.numeric(domain_heterogeneity_sd)
  )

domain_profiles_examples_f <- domain_profiles_examples_f %>%
  mutate(
    Example_label = as.character(Example_label),
    Domain = as.character(Domain),
    Domain_label = as.character(Domain_label),
    Domain_label = factor(
      Domain_label,
      levels = recode(
        domain_order,
        !!!domain_label_map
      )
    ),
    domain_score = as.numeric(domain_score)
  )

example_order_f <- domain_profiles_examples_f %>%
  distinct(Example_label, domain_heterogeneity_sd) %>%
  arrange(desc(domain_heterogeneity_sd)) %>%
  pull(Example_label)

domain_profiles_examples_f <- domain_profiles_examples_f %>%
  mutate(
    Example_label = factor(
      Example_label,
      levels = rev(example_order_f)
    )
  )

# ---------------------------------------------------------
# Theme
# ---------------------------------------------------------

base_theme_f <- theme(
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
    size = 11,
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
    color = "grey92",
    linewidth = 0.25
  ),
  panel.grid.minor = element_blank()
)

# =========================================================
# Panel A
# =========================================================

p_ffA <- ggplot(
  patient_heterogeneity_f,
  aes(
    x = Cancer_group_plot,
    y = domain_heterogeneity_sd,
    fill = Cancer_group_plot
  )
) +
  geom_boxplot(
    width = 0.65,
    outlier.shape = NA,
    alpha = 0.85,
    linewidth = 0.35
  ) +
  geom_jitter(
    aes(
      color = Cancer_group_plot
    ),
    width = 0.18,
    size = 0.45,
    alpha = 0.35,
    stroke = 0,
    show.legend = FALSE
  ) +
  scale_fill_manual(
    values = cancer_palette_f,
    guide = "none"
  ) +
  scale_color_manual(
    values = cancer_palette_f,
    guide = "none"
  ) +
  labs(
    title = "A  Within-patient domain heterogeneity by cancer group",
    x = NULL,
    y = "Domain heterogeneity\nSD across domains"
  ) +
  theme_classic(base_size = 12) +
  base_theme_f +
  theme(
    axis.text.x = element_text(
      angle = 45,
      hjust = 1,
      vjust = 1,
      size = 11,
      face = "bold"
    ),
    plot.margin = margin(5, 8, 5, 5, unit = "pt")
  )

# =========================================================
# Panel B
# =========================================================

p_ffB <- ggplot(
  patient_heterogeneity_scatter_f,
  aes(
    x = vulnerability_burden,
    y = domain_heterogeneity_sd,
    color = Cancer_group_plot
  )
) +
  geom_point(
    size = 1.3,
    alpha = 0.55,
    stroke = 0,
    shape = 16
  ) +
  geom_smooth(
    aes(
      group = 1
    ),
    method = "loess",
    se = TRUE,
    color = "black",
    fill = "grey75",
    linewidth = 0.75,
    alpha = 0.25
  ) +
  ggrepel::geom_text_repel(
    data = scatter_label_data_f,
    aes(
      label = Cancer_group_plot
    ),
    color = "grey10",
    size = 3.3,
    fontface = "bold",
    box.padding = 0.35,
    point.padding = 0.25,
    segment.color = "grey55",
    segment.linewidth = 0.25,
    max.overlaps = Inf,
    inherit.aes = TRUE
  ) +
  scale_color_manual(
    values = cancer_palette_f,
    name = "Cancer group"
  ) +
  labs(
    title = "B  Heterogeneity vs burden",
    x = "Vulnerability burden mean domain score",
    y = "Domain heterogeneity\nSD across domains"
  ) +
  theme_classic(base_size = 12) +
  base_theme_f +
  theme(
    axis.title.x = element_text(
      margin = margin(t = 1, b = 0),
      size = 11,
      face = "bold"
    ),
    legend.position = "none",
    plot.margin = margin(5, 5, 0, 8, unit = "pt")
  )

# =========================================================
# Panel C
# =========================================================

p_ffC <- ggplot(
  cancer_heterogeneity_summary_f %>%
    mutate(
      Cancer_group_plot = factor(
        as.character(Cancer_group_plot),
        levels = rev(cancer_order_by_het_f)
      )
    ),
  aes(
    x = high_heterogeneity_fraction,
    y = Cancer_group_plot,
    fill = Cancer_group_plot
  )
) +
  geom_col(
    width = 0.70,
    alpha = 0.88
  ) +
  geom_text(
    aes(
      label = paste0(
        percent(high_heterogeneity_fraction, accuracy = 1),
        " (n=",
        high_heterogeneity_n,
        ")"
      )
    ),
    hjust = -0.05,
    size = 2.8,
    fontface = "bold",
    color = "grey20"
  ) +
  scale_fill_manual(
    values = cancer_palette_f,
    guide = "none"
  ) +
  scale_x_continuous(
    labels = percent_format(accuracy = 1),
    expand = expansion(mult = c(0, 0.22))
  ) +
  labs(
    title = "C  High-heterogeneity states",
    x = "High-heterogeneity patients",
    y = NULL
  ) +
  theme_classic(base_size = 12) +
  base_theme_f +
  theme(
    axis.text.y = element_text(
      size = 11,
      face = "bold"
    ),
    axis.title.x = element_text(
      margin = margin(t = 1, b = 0),
      size = 11,
      face = "bold"
    ),
    plot.margin = margin(5, 8, 0, 5, unit = "pt")
  )

# =========================================================
# Panel D
# =========================================================

p_ffD <- ggplot(
  domain_profiles_examples_f,
  aes(
    x = Domain_label,
    y = Example_label,
    fill = domain_score
  )
) +
  geom_tile(
    color = "white",
    linewidth = 0.35
  ) +
  scale_fill_viridis_c(
    option = "magma",
    direction = 1,
    name = "Domain\nscore"
  ) +
  labs(
    title = "D  Representative high-heterogeneity patient profiles",
    x = NULL,
    y = NULL
  ) +
  theme_classic(base_size = 12) +
  base_theme_f +
  theme(
    axis.text.x = element_text(
      angle = 45,
      hjust = 1,
      vjust = 1,
      size = 11,
      face = "bold"
    ),
    axis.text.y = element_text(
      size = 11,
      face = "bold"
    ),
    legend.position = "right",
    legend.key.height = unit(1.3, "cm"),
    legend.key.width = unit(0.35, "cm"),
    plot.margin = margin(5, 5, 5, 8, unit = "pt")
  )

# =========================================================
# Combine
# =========================================================

ff_top <- cowplot::plot_grid(
  p_ffA,
  p_ffB,
  nrow = 1,
  rel_widths = c(1.15, 1.00),
  align = "none"
)

ff_bottom <- cowplot::plot_grid(
  p_ffC,
  p_ffD,
  nrow = 1,
  rel_widths = c(0.95, 1.25),
  align = "none"
)

fancyF_final <- cowplot::plot_grid(
  ff_top,
  ff_bottom,
  ncol = 1,
  rel_heights = c(1.00, 1.05),
  align = "none"
)

print(fancyF_final)

ggsave(
  filename = out_file,
  plot = fancyF_final,
  width = 12,
  height = 10,
  dpi = 300,
  bg = "white",
  limitsize = FALSE
)

cat("\n=========================================================\n")
cat("Supplementary Figure 9 reproduced successfully.\n")
cat("Output file:\n")
cat("  ", out_file, "\n", sep = "")
cat("=========================================================\n")













