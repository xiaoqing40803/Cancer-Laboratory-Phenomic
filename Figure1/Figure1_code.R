
# =========================================================
# Figure1_code.R
#
# The Laboratory Evolution of Cancer
# Figure 1: Cohort composition and laboratory data landscape
# across cancer groups
#
# This script reproduces Figure 1 using the de-identified
# figure-level dataset `Figure1_data.rds`.
#
# No raw clinical files are required.
# =========================================================

# ---------------------------------------------------------
# 0. Packages
# ---------------------------------------------------------

packages <- c(
  "dplyr",
  "tidyr",
  "ggplot2",
  "forcats",
  "viridis",
  "scales",
  "stringr",
  "grid",
  "cowplot"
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
# 1. Input and output paths
# ---------------------------------------------------------

data_file <- "Figure1_data.rds"

if (!file.exists(data_file)) {
  stop("Figure1_data.rds was not found in the working directory.")
}

fig1 <- readRDS(data_file)

patient_data <- fig1$patient_data
sample_count_by_group <- fig1$sample_count_by_group
group_order_primary <- fig1$group_order_primary

out_file <- "Figure1_reproduced.png"

# ---------------------------------------------------------
# 2. Common theme and settings
# ---------------------------------------------------------

fig1_base_theme <- theme(
  plot.title = element_text(
    size = 13,
    face = "bold",
    hjust = 0,
    color = "grey10"
  ),
  plot.subtitle = element_text(
    size = 9.5,
    color = "grey35"
  ),
  axis.title = element_text(
    size = 10,
    face = "bold",
    color = "grey15"
  ),
  axis.text = element_text(
    size = 8.5,
    color = "grey20"
  ),
  strip.text = element_text(
    size = 9.5,
    face = "bold"
  ),
  legend.title = element_text(
    size = 9,
    face = "bold"
  ),
  legend.text = element_text(
    size = 8
  ),
  plot.background = element_rect(
    fill = "white",
    color = NA
  ),
  panel.background = element_rect(
    fill = "white",
    color = NA
  )
)

# For horizontal y-axis plots:
# factor levels are drawn from bottom to top, so reverse order.
group_levels_y <- rev(group_order_primary)

# ---------------------------------------------------------
# 3. Figure 1A data
# ---------------------------------------------------------

fig1A_data <- patient_data %>%
  dplyr::filter(
    !is.na(Primary_cancer_group),
    Primary_cancer_group != "Unknown"
  ) %>%
  dplyr::mutate(
    Primary_cancer_group = factor(
      Primary_cancer_group,
      levels = group_levels_y
    ),
    Sex = factor(
      Sex,
      levels = c("Female", "Male")
    )
  )

fig1A_summary <- fig1A_data %>%
  dplyr::group_by(Primary_cancer_group) %>%
  dplyr::summarise(
    n_patients = n_distinct(Patient_ID),
    .groups = "drop"
  ) %>%
  dplyr::mutate(
    Primary_cancer_group = factor(
      Primary_cancer_group,
      levels = group_levels_y
    )
  )

sex_prop_data <- fig1A_data %>%
  dplyr::distinct(Patient_ID, Primary_cancer_group, Sex) %>%
  dplyr::filter(!is.na(Sex)) %>%
  dplyr::count(Primary_cancer_group, Sex, name = "n_sex") %>%
  dplyr::group_by(Primary_cancer_group) %>%
  dplyr::mutate(
    pct = n_sex / sum(n_sex) * 100
  ) %>%
  dplyr::ungroup()

age_data <- fig1A_data %>%
  dplyr::distinct(Patient_ID, Primary_cancer_group, Age) %>%
  dplyr::filter(!is.na(Age))

age_median_data <- age_data %>%
  dplyr::group_by(Primary_cancer_group) %>%
  dplyr::summarise(
    Median_age = median(Age, na.rm = TRUE),
    .groups = "drop"
  )

# ---------------------------------------------------------
# 4. Figure 1A plots
# ---------------------------------------------------------

max_n_patients <- max(fig1A_summary$n_patients, na.rm = TRUE)

p_fig1A_count <- fig1A_summary %>%
  ggplot(
    aes(
      y = Primary_cancer_group,
      x = n_patients,
      fill = n_patients
    )
  ) +
  geom_col(
    width = 0.74,
    alpha = 0.96
  ) +
  geom_text(
    aes(
      x = n_patients + max_n_patients * 0.025,
      label = scales::comma(n_patients)
    ),
    hjust = 0,
    size = 3.5,
    fontface = "bold",
    color = "grey15"
  ) +
  scale_fill_gradientn(
    colors = c("#A6CEE3", "#FDBF6F", "#E31A1C"),
    guide = "none"
  ) +
  scale_x_continuous(
    limits = c(0, max_n_patients * 1.16),
    breaks = scales::pretty_breaks(n = 4),
    expand = c(0, 0)
  ) +
  scale_y_discrete(drop = FALSE) +
  labs(
    title = "Patients",
    x = NULL,
    y = NULL
  ) +
  theme_classic(base_size = 12) +
  theme(
    axis.text.y = element_text(
      size = 11,
      face = "bold",
      color = "grey25"
    ),
    axis.ticks.y = element_blank(),
    axis.line.y = element_blank(),
    axis.text.x = element_text(
      size = 11,
      face = "bold",
      color = "grey25"
    ),
    axis.ticks.x = element_line(color = "grey45", linewidth = 0.25),
    axis.line.x = element_line(color = "grey35", linewidth = 0.3),
    plot.title = element_text(
      size = 12,
      face = "bold",
      hjust = 0.5,
      color = "grey10"
    ),
    plot.margin = ggplot2::margin(4, 2, 4, 2, unit = "pt")
  )

p_fig1A_sex <- sex_prop_data %>%
  ggplot(
    aes(
      y = Primary_cancer_group,
      x = pct,
      fill = Sex
    )
  ) +
  geom_col(
    width = 0.78,
    color = "white",
    linewidth = 0.25
  ) +
  scale_fill_manual(
    values = c(
      "Female" = "#00A6D6",
      "Male" = "#005A9C"
    ),
    name = NULL
  ) +
  scale_x_continuous(
    limits = c(0, 100),
    breaks = c(0, 50, 100),
    labels = c("0", "50", "100%"),
    expand = c(0, 0)
  ) +
  scale_y_discrete(drop = FALSE) +
  labs(
    title = "Biological sex",
    x = NULL,
    y = NULL
  ) +
  theme_classic(base_size = 10) +
  theme(
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    axis.line.y = element_blank(),
    axis.text.x = element_text(
      size = 11,
      face = "bold",
      color = "grey25"
    ),
    axis.ticks.x = element_line(color = "grey45", linewidth = 0.25),
    axis.line.x = element_line(color = "grey35", linewidth = 0.3),
    plot.title = element_text(
      size = 11,
      face = "bold",
      hjust = 0.5,
      color = "grey10"
    ),
    legend.position = "bottom",
    legend.text = element_text(size = 12, face = "bold"),
    legend.key.size = unit(0.28, "cm"),
    plot.margin = ggplot2::margin(6, 14, 6, 0, unit = "pt")
  )

p_fig1A_age <- age_data %>%
  ggplot(
    aes(
      y = Primary_cancer_group,
      x = Age,
      fill = Primary_cancer_group,
      color = Primary_cancer_group
    )
  ) +
  geom_violin(
    scale = "width",
    trim = TRUE,
    width = 0.80,
    alpha = 0.88,
    linewidth = 0.20
  ) +
  geom_point(
    data = age_median_data,
    aes(
      y = Primary_cancer_group,
      x = Median_age
    ),
    inherit.aes = FALSE,
    shape = 23,
    size = 1.8,
    fill = "#F4D03F",
    color = "#F4D03F"
  ) +
  scale_x_continuous(
    limits = c(0, 105),
    breaks = c(0, 50, 100),
    labels = c("0", "50", "100"),
    expand = expansion(mult = c(0.01, 0.04))
  ) +
  scale_y_discrete(drop = FALSE) +
  scale_fill_viridis_d(
    option = "turbo",
    guide = "none"
  ) +
  scale_color_viridis_d(
    option = "turbo",
    guide = "none"
  ) +
  labs(
    title = "Age at diagnosis",
    x = NULL,
    y = NULL
  ) +
  theme_classic(base_size = 12) +
  theme(
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    axis.line.y = element_blank(),
    axis.text.x = element_text(
      size = 11,
      face = "bold",
      color = "grey25"
    ),
    axis.ticks.x = element_line(color = "grey45", linewidth = 0.25),
    axis.line.x = element_line(color = "grey35", linewidth = 0.3),
    panel.grid.major.x = element_line(
      color = "grey84",
      linewidth = 0.28,
      linetype = "dotted"
    ),
    plot.title = element_text(
      size = 12,
      face = "bold",
      hjust = 0.5,
      color = "grey10"
    ),
    plot.margin = ggplot2::margin(6, 12, 6, 8, unit = "pt")
  )

p_fig1A_body <- cowplot::plot_grid(
  p_fig1A_count,
  p_fig1A_sex,
  p_fig1A_age,
  nrow = 1,
  rel_widths = c(2.45, 1.15, 1.20),
  align = "h",
  axis = "tb"
)

p_fig1A <- cowplot::ggdraw() +
  cowplot::draw_label(
    "A  Cohort composition and baseline demographics",
    x = 0,
    y = 1,
    hjust = 0,
    vjust = 1,
    fontface = "bold",
    size = 13
  ) +
  cowplot::draw_plot(
    p_fig1A_body,
    x = 0,
    y = 0,
    width = 1,
    height = 0.91
  )

# ---------------------------------------------------------
# 5. Figure 1B treatment heatmap
# ---------------------------------------------------------

treatment_proportion <- patient_data %>%
  dplyr::filter(
    !is.na(Primary_cancer_group),
    Primary_cancer_group != "Unknown"
  ) %>%
  dplyr::distinct(
    Patient_ID,
    Primary_cancer_group,
    received_chemo,
    received_immuno,
    received_radiotherapy
  ) %>%
  dplyr::group_by(Primary_cancer_group) %>%
  dplyr::summarise(
    total_patients = n_distinct(Patient_ID),
    Chemotherapy = mean(received_chemo, na.rm = TRUE) * 100,
    Immunotherapy = mean(received_immuno, na.rm = TRUE) * 100,
    Radiotherapy = mean(received_radiotherapy, na.rm = TRUE) * 100,
    .groups = "drop"
  ) %>%
  dplyr::mutate(
    Primary_cancer_group = factor(
      Primary_cancer_group,
      levels = group_levels_y
    )
  )

treatment_heatmap_data <- treatment_proportion %>%
  pivot_longer(
    cols = c(Chemotherapy, Immunotherapy, Radiotherapy),
    names_to = "Treatment",
    values_to = "Percent"
  ) %>%
  dplyr::mutate(
    Treatment = factor(
      Treatment,
      levels = c("Chemotherapy", "Immunotherapy", "Radiotherapy")
    ),
    label = ifelse(
      is.na(Percent),
      "",
      sprintf("%.0f", Percent)
    )
  )

p_fig1B <- treatment_heatmap_data %>%
  ggplot(
    aes(
      x = Treatment,
      y = Primary_cancer_group,
      fill = Percent
    )
  ) +
  geom_tile(
    color = "white",
    linewidth = 0.55,
    width = 0.92,
    height = 0.92
  ) +
  geom_text(
    aes(label = label),
    size = 3.5,
    fontface = "bold",
    color = "grey10"
  ) +
  scale_fill_gradientn(
    colors = c("#F7FCFD", "#E0ECF4", "#BFD3E6", "#FDD49E", "#F4A3B8"),
    limits = c(0, 100),
    breaks = c(0, 25, 50, 75, 100),
    labels = function(x) paste0(x, "%"),
    name = "Patients"
  ) +
  scale_x_discrete(
    position = "bottom",
    labels = c(
      "Chemotherapy" = "Chemo",
      "Immunotherapy" = "Immuno",
      "Radiotherapy" = "Radio"
    )
  ) +
  scale_y_discrete(drop = FALSE) +
  labs(
    title = "B  Treatment exposure",
    x = NULL,
    y = NULL
  ) +
  theme_minimal(base_size = 10) +
  fig1_base_theme +
  guides(fill = "none") +
  theme(
    axis.text.x = element_text(
      size = 9,
      face = "bold",
      color = "grey15",
      angle = 0,
      hjust = 0.5,
      vjust = 1
    ),
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    panel.grid = element_blank(),
    legend.position = "bottom",
    legend.title = element_blank(),
    legend.text = element_text(size = 10),
    legend.key.height = unit(0.35, "cm"),
    legend.key.width = unit(0.75, "cm"),
    plot.title = element_text(
      size = 13,
      face = "bold",
      hjust = 0,
      color = "grey10"
    ),
    plot.margin = ggplot2::margin(2, 0, 4, 0, unit = "pt")
  )

# ---------------------------------------------------------
# 6. Figure 1C biospecimen heatmap
# ---------------------------------------------------------

sample_total <- sample_count_by_group %>%
  dplyr::group_by(SAMPLE) %>%
  dplyr::summarise(
    total = sum(count),
    .groups = "drop"
  ) %>%
  dplyr::arrange(desc(total))

top_samples <- sample_total %>%
  dplyr::slice_head(n = 12) %>%
  dplyr::pull(SAMPLE)

sample_count_top <- sample_count_by_group %>%
  dplyr::filter(SAMPLE %in% top_samples) %>%
  dplyr::mutate(
    TCGA_group_merged = factor(
      TCGA_group_merged,
      levels = group_levels_y
    ),
    SAMPLE = factor(
      SAMPLE,
      levels = top_samples
    ),
    label = ifelse(
      count >= 10000,
      scales::comma(count),
      ""
    )
  )

p_fig1C <- sample_count_top %>%
  ggplot(
    aes(
      x = SAMPLE,
      y = TCGA_group_merged,
      fill = count
    )
  ) +
  geom_tile(
    color = "white",
    linewidth = 0.35,
    width = 0.96,
    height = 0.96
  ) +
  geom_text(
    aes(label = label),
    size = 3.5,
    fontface = "bold",
    color = "grey10"
  ) +
  scale_fill_gradientn(
    colors = c("#2166AC", "#67A9CF", "#D1E5F0", "#FFFFBF", "#FDAE61", "#D73027"),
    name = "Records",
    trans = "log10",
    breaks = c(1, 10, 100, 1000, 10000, 100000),
    labels = scales::comma
  ) +
  scale_x_discrete(
    labels = function(x) {
      x %>%
        gsub("_", " ", .) %>%
        stringr::str_replace_all("(?i)whole blood", "Whole blood") %>%
        stringr::str_replace_all("(?i)bone marrow", "Bone marrow") %>%
        stringr::str_replace_all("(?i)pleural effusion", "Pleural effusion") %>%
        stringr::str_replace_all("(?i)cerebrospinal fluid", "Cerebrospinal fluid") %>%
        stringr::str_replace_all("(?i)pericardial effusion", "Pericardial effusion")
    }
  ) +
  scale_y_discrete(drop = FALSE) +
  labs(
    title = "C  Biospecimen distribution across cancer groups",
    x = NULL,
    y = NULL
  ) +
  theme_minimal(base_size = 10) +
  fig1_base_theme +
  theme(
    axis.text.x = element_text(
      angle = 45,
      hjust = 1,
      vjust = 1,
      size = 11,
      face = "bold",
      color = "grey20"
    ),
    axis.text.y = element_text(
      size = 11,
      face = "bold",
      color = "grey25"
    ),
    panel.grid = element_blank(),
    legend.position = "right",
    legend.title = element_text(
      size = 12,
      face = "bold"
    ),
    legend.text = element_text(size = 12),
    legend.key.height = unit(0.45, "cm"),
    legend.key.width = unit(0.35, "cm"),
    plot.title = element_text(
      size = 13,
      face = "bold",
      hjust = 0,
      color = "grey10"
    ),
    plot.margin = ggplot2::margin(4, 8, 6, 8, unit = "pt")
  )

# ---------------------------------------------------------
# 7. Combine Figure 1
# ---------------------------------------------------------

fig1_row1 <- cowplot::plot_grid(
  p_fig1A,
  p_fig1B,
  nrow = 1,
  rel_heights = c(1.2, 1),
  rel_widths = c(2.00, 0.65),
  align = "h",
  axis = "tb"
)

fig1_body <- cowplot::plot_grid(
  fig1_row1,
  p_fig1C,
  ncol = 1,
  rel_heights = c(1.05, 1.03)
)

fig1_new <- cowplot::ggdraw() +
  cowplot::draw_plot(
    fig1_body,
    x = 0,
    y = 0,
    width = 1,
    height = 1
  )

print(fig1_new)

# ---------------------------------------------------------
# 8. Save Figure 1
# ---------------------------------------------------------

ggsave(
  filename = out_file,
  plot = fig1_new,
  width = 12,
  height = 8,
  dpi = 300,
  bg = "white",
  limitsize = FALSE
)

cat("\nFigure 1 reproduced and saved to:\n")
cat("  ", out_file, "\n", sep = "")







