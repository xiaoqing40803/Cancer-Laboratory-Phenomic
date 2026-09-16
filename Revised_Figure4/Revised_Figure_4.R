
# =========================================================
# FINAL Figure 4.
# Locked-source all-40-marker unified-burden version
#
# Purpose:
# - Resolve reviewer concerns about inconsistent burden scales
# - Resolve reviewer concern that Fig.4B omitted markers
#
# Main choices:
# - Source: keylab_windows_locked_group
# - Cancer group: Primary_group_locked
# - Marker universe: all 40 predefined host-system markers
# - Full marker burden:
#     patient-level mean absolute clipped marker z-score
#     across all available predefined host-system markers
# - Cancer-group burden:
#     mean of patient-level full marker burden
# - Fig.4C and Fig.4F Full marker burden use the same variable
#
# Expected audit based on prior run:
# - N markers in Fig.4B = 40
# - N patients in full/sparse comparison = 1052
# - N cancer groups = 15
# - Patient-level Spearman rho ~ 0.846
# - Patient-level Pearson r ~ 0.905
# - Cancer-rank Spearman rho ~ 0.829
# =========================================================


# =========================================================
# 0. Packages
# =========================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(ggplot2)
  library(forcats)
  library(stringr)
  library(scales)
  library(viridis)
  library(cowplot)
  library(grid)
  library(ggrepel)
  library(glmnet)
  library(readr)
})


# =========================================================
# 1. Output directories
# =========================================================

if (!exists("fig_dir")) {
  fig_dir <- file.path("Cancer_laboratory_evolution_outputs", "Figures")
  dir.create(fig_dir, showWarnings = FALSE, recursive = TRUE)
}

if (!exists("rds_dir")) {
  rds_dir <- file.path("Cancer_laboratory_evolution_outputs", "RDS")
  dir.create(rds_dir, showWarnings = FALSE, recursive = TRUE)
}

if (!exists("tab_dir")) {
  tab_dir <- file.path("Cancer_laboratory_evolution_outputs", "Tables")
  dir.create(tab_dir, showWarnings = FALSE, recursive = TRUE)
}

fig4_prefix <- "Figure4_locked_all40_unified_marker_burden"


# =========================================================
# 2. Input checks
# =========================================================

if (!exists("keylab_windows_locked_group")) {
  stop("Object keylab_windows_locked_group does not exist.")
}

lab_raw_fig4 <- keylab_windows_locked_group

required_cols_fig4 <- c(
  "ID",
  "lab_time",
  "lab_std",
  "Primary_group_locked"
)

missing_cols_fig4 <- setdiff(
  required_cols_fig4,
  colnames(lab_raw_fig4)
)

if (length(missing_cols_fig4) > 0) {
  stop(
    paste0(
      "Missing required columns in keylab_windows_locked_group: ",
      paste(missing_cols_fig4, collapse = ", ")
    )
  )
}

if ("lab_value_final" %in% colnames(lab_raw_fig4)) {
  value_col <- "lab_value_final"
} else if ("lab_value_num" %in% colnames(lab_raw_fig4)) {
  value_col <- "lab_value_num"
} else {
  stop("Neither lab_value_final nor lab_value_num exists.")
}


# =========================================================
# 3. Helper functions
# =========================================================

safe_as_numeric <- function(x) {
  suppressWarnings(as.numeric(as.character(x)))
}

winsorize_vec <- function(x, probs = c(0.01, 0.99)) {
  if (all(is.na(x))) return(x)
  qs <- suppressWarnings(
    quantile(
      x,
      probs = probs,
      na.rm = TRUE,
      names = FALSE
    )
  )
  pmin(pmax(x, qs[1]), qs[2])
}

z_score <- function(x) {
  if (all(is.na(x))) return(x)
  s <- sd(x, na.rm = TRUE)
  m <- mean(x, na.rm = TRUE)
  if (is.na(s) || s == 0) {
    return(rep(NA_real_, length(x)))
  }
  (x - m) / s
}

clip_vec <- function(x, lim = 2.5) {
  pmax(pmin(x, lim), -lim)
}


# =========================================================
# 4. All-40 host-system marker dictionary
# =========================================================

host_marker_domain_map <- tibble::tribble(
  ~Marker_clean,          ~Domain,
  "Hemoglobin",           "Hematopoietic",
  "Hematocrit",           "Hematopoietic",
  "RBC",                  "Hematopoietic",
  "WBC",                  "CBC / immune",
  "Neutrophil_abs",       "CBC / immune",
  "Neutrophil_pct",       "CBC / immune",
  "Lymphocyte_abs",       "CBC / immune",
  "Lymphocyte_pct",       "CBC / immune",
  "Monocyte_abs",         "CBC / immune",
  "Monocyte_pct",         "CBC / immune",
  "Platelet",             "Platelet",
  "MPV",                  "Platelet",
  "PDW",                  "Platelet",
  "Plateletcrit",         "Platelet",
  "Albumin",              "Nutrition / protein",
  "Prealbumin",           "Nutrition / protein",
  "CRP",                  "Inflammation",
  "Procalcitonin",        "Inflammation",
  "IL6",                  "Inflammation",
  "PT",                   "Coagulation",
  "INR",                  "Coagulation",
  "APTT",                 "Coagulation",
  "Fibrinogen",           "Coagulation",
  "D_dimer",              "Coagulation",
  "FDP",                  "Coagulation",
  "LDH",                  "Tissue injury / LDH",
  "ALT",                  "Liver injury",
  "AST",                  "Liver injury",
  "GGT",                  "Cholestatic / biliary",
  "ALP",                  "Cholestatic / biliary",
  "Total_bilirubin",      "Bilirubin",
  "Direct_bilirubin",     "Bilirubin",
  "Indirect_bilirubin",   "Bilirubin",
  "Creatinine",           "Renal / metabolic",
  "Urea",                 "Renal / metabolic",
  "Uric_acid",            "Renal / metabolic",
  "Sodium",               "Electrolyte",
  "Potassium",            "Electrolyte",
  "Chloride",             "Electrolyte",
  "Calcium",              "Electrolyte"
)

domain_order <- c(
  "Hematopoietic",
  "CBC / immune",
  "Platelet",
  "Nutrition / protein",
  "Inflammation",
  "Coagulation",
  "Tissue injury / LDH",
  "Liver injury",
  "Cholestatic / biliary",
  "Bilirubin",
  "Renal / metabolic",
  "Electrolyte"
)

domain_palette <- c(
  "Hematopoietic" = "#7B3294",
  "CBC / immune" = "#008837",
  "Platelet" = "#A6611A",
  "Nutrition / protein" = "#5E3C99",
  "Inflammation" = "#D01C8B",
  "Coagulation" = "#E66101",
  "Tissue injury / LDH" = "#1B7837",
  "Liver injury" = "#2166AC",
  "Cholestatic / biliary" = "#4393C3",
  "Bilirubin" = "#92C5DE",
  "Renal / metabolic" = "#4D4D4D",
  "Electrolyte" = "#878787"
)

skewed_host_markers <- c(
  "CRP",
  "Procalcitonin",
  "IL6",
  "D_dimer",
  "FDP",
  "LDH",
  "Uric_acid",
  "Creatinine",
  "Urea",
  "GGT",
  "ALP",
  "Total_bilirubin",
  "Direct_bilirubin",
  "Indirect_bilirubin"
)


# =========================================================
# 5. Clean long data
# =========================================================

lab_fig4_long <- lab_raw_fig4 %>%
  dplyr::mutate(
    ID = as.character(ID),
    Primary_cancer_group = as.character(Primary_group_locked),
    lab_time_fig4 = as.POSIXct(lab_time),
    Marker_clean = as.character(lab_std),
    Value = safe_as_numeric(.data[[value_col]])
  ) %>%
  dplyr::filter(
    !is.na(ID),
    !is.na(Primary_cancer_group),
    Primary_cancer_group != "Unknown",
    !is.na(Marker_clean),
    !is.na(Value)
  ) %>%
  semi_join(
    host_marker_domain_map,
    by = "Marker_clean"
  ) %>%
  left_join(
    host_marker_domain_map,
    by = "Marker_clean"
  ) %>%
  dplyr::mutate(
    Domain = factor(Domain, levels = domain_order)
  )


# =========================================================
# 6. Patient-marker atlas
# =========================================================

patient_host_marker_atlas_fig4_locked_all40 <- lab_fig4_long %>%
  dplyr::group_by(
    ID,
    Primary_cancer_group,
    Marker_clean,
    Domain
  ) %>%
  dplyr::summarise(
    marker_value_median = median(Value, na.rm = TRUE),
    marker_value_mean = mean(Value, na.rm = TRUE),
    N_marker_records = n(),
    first_lab_time = min(lab_time_fig4, na.rm = TRUE),
    last_lab_time = max(lab_time_fig4, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  dplyr::mutate(
    marker_value_transformed = ifelse(
      Marker_clean %in% skewed_host_markers,
      log1p(marker_value_median),
      marker_value_median
    )
  ) %>%
  dplyr::group_by(Marker_clean) %>%
  dplyr::mutate(
    marker_value_winsorized = winsorize_vec(
      marker_value_transformed,
      probs = c(0.01, 0.99)
    ),
    marker_z = z_score(marker_value_winsorized),
    marker_z_clipped = clip_vec(marker_z, lim = 2.5)
  ) %>%
  dplyr::ungroup()

saveRDS(
  patient_host_marker_atlas_fig4_locked_all40,
  file.path(rds_dir, "patient_host_marker_atlas_fig4_locked_all40.rds")
)


# =========================================================
# 7. Cancer-marker atlas
# =========================================================

cancer_group_n_fig4_all40 <- patient_host_marker_atlas_fig4_locked_all40 %>%
  dplyr::distinct(ID, Primary_cancer_group) %>%
  dplyr::count(
    Primary_cancer_group,
    name = "N_group_patients_with_marker_data"
  )

min_patients_per_marker_group <- 5

cancer_host_marker_atlas_fig4_locked_all40 <- patient_host_marker_atlas_fig4_locked_all40 %>%
  dplyr::group_by(
    Primary_cancer_group,
    Marker_clean,
    Domain
  ) %>%
  dplyr::summarise(
    mean_marker_z = mean(marker_z, na.rm = TRUE),
    median_marker_z = median(marker_z, na.rm = TRUE),
    sd_marker_z = sd(marker_z, na.rm = TRUE),
    n_patients_marker = dplyr::n_distinct(ID),
    mean_records_per_patient = mean(N_marker_records, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  dplyr::left_join(
    cancer_group_n_fig4_all40,
    by = "Primary_cancer_group"
  ) %>%
  dplyr::mutate(
    coverage_fraction = n_patients_marker / N_group_patients_with_marker_data,
    se_marker_z = sd_marker_z / sqrt(n_patients_marker),
    lower = mean_marker_z - 1.96 * se_marker_z,
    upper = mean_marker_z + 1.96 * se_marker_z,
    sufficient_n = n_patients_marker >= min_patients_per_marker_group,
    mean_marker_z_plot = ifelse(
      sufficient_n,
      mean_marker_z,
      NA_real_
    ),
    strong_perturbation = sufficient_n &
      !is.na(mean_marker_z_plot) &
      abs(mean_marker_z_plot) >= 0.85
  )

saveRDS(
  cancer_host_marker_atlas_fig4_locked_all40,
  file.path(rds_dir, "cancer_host_marker_atlas_fig4_locked_all40.rds")
)


# =========================================================
# 8. Marker heterogeneity and all-40 marker order
# =========================================================

marker_heterogeneity_fig4_all40 <- cancer_host_marker_atlas_fig4_locked_all40 %>%
  dplyr::filter(sufficient_n) %>%
  dplyr::group_by(Marker_clean, Domain) %>%
  dplyr::summarise(
    marker_heterogeneity = sd(mean_marker_z, na.rm = TRUE),
    mean_abs_group_perturbation = mean(abs(mean_marker_z), na.rm = TRUE),
    max_abs_group_perturbation = max(abs(mean_marker_z), na.rm = TRUE),
    n_groups_available = dplyr::n_distinct(Primary_cancer_group),
    total_patients_with_marker = sum(n_patients_marker, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  dplyr::filter(
    n_groups_available >= 3,
    !is.na(marker_heterogeneity)
  )

marker_order_main <- host_marker_domain_map %>%
  dplyr::left_join(
    marker_heterogeneity_fig4_all40 %>%
      dplyr::select(Marker_clean, marker_heterogeneity),
    by = "Marker_clean"
  ) %>%
  dplyr::mutate(
    Domain = factor(Domain, levels = domain_order)
  ) %>%
  dplyr::arrange(
    Domain,
    desc(marker_heterogeneity),
    Marker_clean
  ) %>%
  dplyr::pull(Marker_clean)

stopifnot(length(marker_order_main) == 40)


# =========================================================
# 9. Full marker burden and sparse-panel analysis
# =========================================================

patient_marker_all40_fig4 <- patient_host_marker_atlas_fig4_locked_all40 %>%
  dplyr::filter(
    Marker_clean %in% marker_order_main,
    !is.na(marker_z_clipped),
    is.finite(marker_z_clipped)
  ) %>%
  dplyr::transmute(
    ID = as.character(ID),
    Primary_cancer_group = as.character(Primary_cancer_group),
    Marker_clean = as.character(Marker_clean),
    Domain = as.character(Domain),
    marker_abs_z = abs(marker_z_clipped)
  )

patient_full_burden_fig4 <- patient_marker_all40_fig4 %>%
  dplyr::group_by(ID, Primary_cancer_group) %>%
  dplyr::summarise(
    full_marker_burden = mean(marker_abs_z, na.rm = TRUE),
    n_markers_available = dplyr::n_distinct(Marker_clean),
    .groups = "drop"
  ) %>%
  dplyr::filter(
    n_markers_available >= 3,
    !is.na(full_marker_burden)
  )

marker_wide_fig4 <- patient_marker_all40_fig4 %>%
  dplyr::semi_join(
    patient_full_burden_fig4 %>% dplyr::select(ID),
    by = "ID"
  ) %>%
  dplyr::select(ID, Marker_clean, marker_abs_z) %>%
  dplyr::group_by(ID, Marker_clean) %>%
  dplyr::summarise(
    marker_abs_z = mean(marker_abs_z, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  tidyr::pivot_wider(
    names_from = Marker_clean,
    values_from = marker_abs_z
  )

model_data_fig4 <- patient_full_burden_fig4 %>%
  dplyr::select(ID, Primary_cancer_group, full_marker_burden) %>%
  dplyr::inner_join(
    marker_wide_fig4,
    by = "ID"
  )

marker_matrix_cols_fig4 <- setdiff(
  colnames(model_data_fig4),
  c("ID", "Primary_cancer_group", "full_marker_burden")
)

marker_matrix_cols_fig4 <- marker_matrix_cols_fig4[
  colSums(
    !is.na(model_data_fig4[, marker_matrix_cols_fig4, drop = FALSE])
  ) > 0
]

model_data_fig4 <- model_data_fig4 %>%
  dplyr::select(
    ID,
    Primary_cancer_group,
    full_marker_burden,
    dplyr::all_of(marker_matrix_cols_fig4)
  )

X_raw_fig4 <- as.matrix(
  model_data_fig4[, marker_matrix_cols_fig4, drop = FALSE]
)

for (j in seq_len(ncol(X_raw_fig4))) {
  med_j <- median(X_raw_fig4[, j], na.rm = TRUE)
  if (is.na(med_j)) med_j <- 0
  X_raw_fig4[is.na(X_raw_fig4[, j]), j] <- med_j
}

y_fig4 <- model_data_fig4$full_marker_burden

set.seed(20260624)

cvfit_fig4_sparse <- cv.glmnet(
  x = X_raw_fig4,
  y = y_fig4,
  family = "gaussian",
  alpha = 0.7,
  nfolds = 10,
  standardize = TRUE,
  type.measure = "mse"
)

lambda_use_fig4_sparse <- cvfit_fig4_sparse$lambda.1se
lambda_label_fig4_sparse <- "1SE"

coef_fig4_sparse <- coef(
  cvfit_fig4_sparse,
  s = lambda_use_fig4_sparse
)

coef_tbl_fig4_sparse <- tibble::tibble(
  Marker_clean = rownames(coef_fig4_sparse),
  coefficient = as.numeric(coef_fig4_sparse[, 1])
) %>%
  dplyr::filter(
    Marker_clean != "(Intercept)",
    coefficient != 0
  ) %>%
  dplyr::mutate(
    abs_coefficient = abs(coefficient)
  ) %>%
  dplyr::arrange(desc(abs_coefficient))

if (nrow(coef_tbl_fig4_sparse) < 3) {
  
  lambda_use_fig4_sparse <- cvfit_fig4_sparse$lambda.min
  lambda_label_fig4_sparse <- "min"
  
  coef_fig4_sparse <- coef(
    cvfit_fig4_sparse,
    s = lambda_use_fig4_sparse
  )
  
  coef_tbl_fig4_sparse <- tibble::tibble(
    Marker_clean = rownames(coef_fig4_sparse),
    coefficient = as.numeric(coef_fig4_sparse[, 1])
  ) %>%
    dplyr::filter(
      Marker_clean != "(Intercept)",
      coefficient != 0
    ) %>%
    dplyr::mutate(
      abs_coefficient = abs(coefficient)
    ) %>%
    dplyr::arrange(desc(abs_coefficient))
}

max_sparse_markers_fig4 <- 12

selected_markers_fig4_sparse <- coef_tbl_fig4_sparse %>%
  dplyr::slice_head(n = max_sparse_markers_fig4) %>%
  dplyr::pull(Marker_clean)

marker_meta_fig4_sparse <- patient_marker_all40_fig4 %>%
  dplyr::group_by(Marker_clean) %>%
  dplyr::summarise(
    Domain = names(sort(table(Domain), decreasing = TRUE))[1],
    patient_coverage = dplyr::n_distinct(ID),
    .groups = "drop"
  )

selected_marker_plot_fig4 <- coef_tbl_fig4_sparse %>%
  dplyr::filter(Marker_clean %in% selected_markers_fig4_sparse) %>%
  dplyr::left_join(
    marker_meta_fig4_sparse,
    by = "Marker_clean"
  ) %>%
  dplyr::mutate(
    Domain = factor(Domain, levels = domain_order),
    Marker_label = str_replace_all(Marker_clean, "_", " "),
    Marker_label = factor(
      Marker_label,
      levels = rev(str_replace_all(Marker_clean, "_", " "))
    )
  )

patient_sparse_burden_fig4 <- patient_marker_all40_fig4 %>%
  dplyr::filter(
    Marker_clean %in% selected_markers_fig4_sparse
  ) %>%
  dplyr::group_by(ID, Primary_cancer_group) %>%
  dplyr::summarise(
    sparse_marker_burden = mean(marker_abs_z, na.rm = TRUE),
    n_sparse_markers_available = dplyr::n_distinct(Marker_clean),
    .groups = "drop"
  ) %>%
  dplyr::filter(
    n_sparse_markers_available >= max(
      2,
      ceiling(length(selected_markers_fig4_sparse) * 0.30)
    )
  )

burden_compare_fig4 <- patient_full_burden_fig4 %>%
  dplyr::inner_join(
    patient_sparse_burden_fig4,
    by = c("ID", "Primary_cancer_group")
  ) %>%
  dplyr::filter(
    !is.na(full_marker_burden),
    !is.na(sparse_marker_burden)
  )

cor_sparse_fig4 <- suppressWarnings(
  cor(
    burden_compare_fig4$full_marker_burden,
    burden_compare_fig4$sparse_marker_burden,
    method = "spearman",
    use = "complete.obs"
  )
)

cor_pearson_fig4 <- suppressWarnings(
  cor(
    burden_compare_fig4$full_marker_burden,
    burden_compare_fig4$sparse_marker_burden,
    method = "pearson",
    use = "complete.obs"
  )
)

cancer_rank_fig4 <- burden_compare_fig4 %>%
  dplyr::group_by(Primary_cancer_group) %>%
  dplyr::summarise(
    N_patients = dplyr::n_distinct(ID),
    fig4C_full_burden_mean = mean(full_marker_burden, na.rm = TRUE),
    sparse_burden_mean = mean(sparse_marker_burden, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  dplyr::filter(N_patients >= 10) %>%
  dplyr::mutate(
    fig4C_full_rank = rank(
      -fig4C_full_burden_mean,
      ties.method = "average"
    ),
    sparse_rank = rank(
      -sparse_burden_mean,
      ties.method = "average"
    )
  ) %>%
  dplyr::arrange(fig4C_full_rank)

rank_cor_fig4 <- suppressWarnings(
  cor(
    cancer_rank_fig4$fig4C_full_rank,
    cancer_rank_fig4$sparse_rank,
    method = "spearman",
    use = "complete.obs"
  )
)


# =========================================================
# 10. Plotting data
# =========================================================

group_order <- cancer_rank_fig4 %>%
  dplyr::arrange(desc(fig4C_full_burden_mean)) %>%
  dplyr::pull(Primary_cancer_group)

group_levels_y <- rev(group_order)

fig4_cancer_burden <- cancer_rank_fig4 %>%
  dplyr::mutate(
    Primary_cancer_group = factor(Primary_cancer_group, levels = group_order),
    Cancer_group_y = factor(as.character(Primary_cancer_group), levels = group_levels_y)
  )

cancer_rank_long_fig4 <- cancer_rank_fig4 %>%
  dplyr::select(
    Primary_cancer_group,
    fig4C_full_burden_mean,
    sparse_burden_mean
  ) %>%
  tidyr::pivot_longer(
    cols = c(fig4C_full_burden_mean, sparse_burden_mean),
    names_to = "Burden_type",
    values_to = "Mean_burden"
  ) %>%
  dplyr::mutate(
    Burden_type = dplyr::recode(
      Burden_type,
      "fig4C_full_burden_mean" = "Full marker burden",
      "sparse_burden_mean" = "Sparse-panel burden"
    ),
    Burden_type = factor(
      Burden_type,
      levels = c("Full marker burden", "Sparse-panel burden")
    ),
    Primary_cancer_group = factor(
      Primary_cancer_group,
      levels = rev(group_order)
    )
  )

fig4_marker_summary <- host_marker_domain_map %>%
  dplyr::left_join(
    marker_heterogeneity_fig4_all40,
    by = c("Marker_clean", "Domain")
  ) %>%
  dplyr::left_join(
    patient_host_marker_atlas_fig4_locked_all40 %>%
      dplyr::group_by(Marker_clean) %>%
      dplyr::summarise(
        total_patients_with_marker_global = dplyr::n_distinct(ID),
        .groups = "drop"
      ),
    by = "Marker_clean"
  ) %>%
  dplyr::mutate(
    Domain = factor(Domain, levels = domain_order)
  )

fig4_bubble_grid <- tidyr::expand_grid(
  Primary_cancer_group = factor(group_order, levels = group_order),
  Marker_clean = factor(marker_order_main, levels = marker_order_main)
)

fig4_bubble_data <- fig4_bubble_grid %>%
  dplyr::left_join(
    cancer_host_marker_atlas_fig4_locked_all40 %>%
      dplyr::mutate(
        Primary_cancer_group = factor(Primary_cancer_group, levels = group_order),
        Marker_clean = factor(Marker_clean, levels = marker_order_main)
      ),
    by = c("Primary_cancer_group", "Marker_clean")
  ) %>%
  dplyr::mutate(
    Cancer_group_y = factor(as.character(Primary_cancer_group), levels = group_levels_y),
    Domain = factor(Domain, levels = domain_order),
    coverage_fraction_plot = ifelse(sufficient_n, coverage_fraction, NA_real_),
    mean_marker_z_plot_clipped = clip_vec(mean_marker_z_plot, lim = 1.8),
    strong_perturbation = ifelse(is.na(strong_perturbation), FALSE, strong_perturbation)
  )


# =========================================================
# 11. Audit tables
# =========================================================

fig4_all40_summary <- tibble::tibble(
  metric = c(
    "N markers in Fig4B marker universe",
    "N patients in locked patient-level full/sparse comparison",
    "N cancer groups in locked ranking comparison",
    "Sparse vs full patient-level Spearman rho",
    "Sparse vs full patient-level Pearson r",
    "Cancer rank Spearman rho full vs sparse",
    "Min Fig4C full marker burden mean",
    "Max Fig4C full marker burden mean",
    "Min sparse-panel burden mean",
    "Max sparse-panel burden mean",
    "Sparse lambda label",
    "N selected sparse markers",
    "Platelet included in Fig4B",
    "Urea/BUN-code included in Fig4B",
    "Creatinine included in Fig4B",
    "Neutrophil_pct included in Fig4B"
  ),
  value = c(
    as.character(length(marker_order_main)),
    as.character(nrow(burden_compare_fig4)),
    as.character(nrow(cancer_rank_fig4)),
    sprintf("%.3f", cor_sparse_fig4),
    sprintf("%.3f", cor_pearson_fig4),
    sprintf("%.3f", rank_cor_fig4),
    sprintf("%.3f", min(cancer_rank_fig4$fig4C_full_burden_mean, na.rm = TRUE)),
    sprintf("%.3f", max(cancer_rank_fig4$fig4C_full_burden_mean, na.rm = TRUE)),
    sprintf("%.3f", min(cancer_rank_fig4$sparse_burden_mean, na.rm = TRUE)),
    sprintf("%.3f", max(cancer_rank_fig4$sparse_burden_mean, na.rm = TRUE)),
    lambda_label_fig4_sparse,
    as.character(length(selected_markers_fig4_sparse)),
    as.character("Platelet" %in% marker_order_main),
    as.character("Urea" %in% marker_order_main),
    as.character("Creatinine" %in% marker_order_main),
    as.character("Neutrophil_pct" %in% marker_order_main)
  )
)

cat("\n==============================\n")
cat("FINAL Figure 4 all-40 unified burden summary\n")
cat("==============================\n")
print(as.data.frame(fig4_all40_summary), row.names = FALSE)

cat("\n==============================\n")
cat("FINAL Figure 4 all-40 full burden ranking\n")
cat("==============================\n")
print(as.data.frame(cancer_rank_fig4), row.names = FALSE)

cat("\n==============================\n")
cat("FINAL Figure 4 all-40 selected sparse markers\n")
cat("==============================\n")
print(as.data.frame(selected_marker_plot_fig4), row.names = FALSE)

readr::write_csv(
  fig4_all40_summary,
  file.path(tab_dir, paste0(fig4_prefix, "_summary.csv"))
)

readr::write_csv(
  fig4_marker_summary,
  file.path(tab_dir, paste0(fig4_prefix, "_panelA_marker_summary.csv"))
)

readr::write_csv(
  fig4_bubble_data,
  file.path(tab_dir, paste0(fig4_prefix, "_panelB_bubble_data.csv"))
)

readr::write_csv(
  fig4_cancer_burden,
  file.path(tab_dir, paste0(fig4_prefix, "_panelC_full_marker_burden.csv"))
)

readr::write_csv(
  selected_marker_plot_fig4,
  file.path(tab_dir, paste0(fig4_prefix, "_panelD_sparse_marker_coefficients.csv"))
)

readr::write_csv(
  burden_compare_fig4,
  file.path(tab_dir, paste0(fig4_prefix, "_panelE_patient_full_sparse_burden.csv"))
)

readr::write_csv(
  cancer_rank_fig4,
  file.path(tab_dir, paste0(fig4_prefix, "_panelF_rank_preservation.csv"))
)


# =========================================================
# 12. Plot theme
# =========================================================

fig4_base_theme <- theme(
  plot.title = element_text(size = 13, face = "bold", hjust = 0, color = "grey10"),
  axis.title = element_text(size = 12, face = "bold", color = "grey15"),
  axis.text = element_text(size = 11, face = "bold", color = "grey20"),
  legend.title = element_text(size = 11, face = "bold"),
  legend.text = element_text(size = 10, face = "bold"),
  plot.background = element_rect(fill = "white", color = NA),
  panel.background = element_rect(fill = "white", color = NA),
  legend.background = element_rect(fill = "white", color = NA),
  legend.box.background = element_rect(fill = "white", color = NA)
)


# =========================================================
# 13A. Panel A
# =========================================================

fig4_marker_summary_plot <- fig4_marker_summary %>%
  dplyr::mutate(
    label_marker = ifelse(
      marker_heterogeneity >= quantile(marker_heterogeneity, 0.82, na.rm = TRUE),
      as.character(Marker_clean),
      NA_character_
    )
  )

p_fig4A <- fig4_marker_summary_plot %>%
  ggplot(
    aes(
      x = total_patients_with_marker_global,
      y = marker_heterogeneity,
      color = Domain,
      size = total_patients_with_marker_global
    )
  ) +
  geom_point(alpha = 0.88) +
  ggrepel::geom_text_repel(
    aes(label = label_marker),
    size = 3.0,
    color = "grey10",
    fontface = "bold",
    max.overlaps = 30,
    na.rm = TRUE
  ) +
  scale_color_manual(values = domain_palette, drop = FALSE, name = NULL) +
  scale_size_continuous(range = c(2.0, 6.0), labels = comma, name = "Patients") +
  scale_x_continuous(labels = comma, expand = expansion(mult = c(0.00, 0.12))) +
  scale_y_continuous(expand = expansion(mult = c(0.08, 0.12))) +
  labs(
    title = "A  Marker coverage and heterogeneity",
    x = "Patients with available marker",
    y = "Cancer-group heterogeneity"
  ) +
  theme_classic(base_size = 12) +
  fig4_base_theme +
  theme(
    panel.grid.major = element_line(color = "grey90", linewidth = 0.25),
    legend.position = "right",
    plot.margin = margin(2, 6, 4, 0, unit = "pt")
  )


# =========================================================
# 13B. Panel B
# =========================================================

p_fig4B <- ggplot(
  fig4_bubble_data,
  aes(
    x = Marker_clean,
    y = Cancer_group_y
  )
) +
  geom_point(
    shape = 21,
    size = 1.0,
    fill = "grey91",
    color = "grey84",
    stroke = 0.10,
    alpha = 0.95
  ) +
  geom_point(
    data = fig4_bubble_data %>% dplyr::filter(!is.na(mean_marker_z_plot_clipped)),
    aes(
      fill = mean_marker_z_plot_clipped,
      size = coverage_fraction_plot
    ),
    shape = 21,
    color = "grey35",
    stroke = 0.13,
    alpha = 0.92
  ) +
  geom_point(
    data = fig4_bubble_data %>% dplyr::filter(strong_perturbation),
    aes(size = coverage_fraction_plot),
    shape = 21,
    fill = NA,
    color = "black",
    stroke = 0.45,
    alpha = 0.95
  ) +
  scale_fill_gradient2(
    low = "#2166AC",
    mid = "#F7F7F7",
    high = "#B2182B",
    midpoint = 0,
    limits = c(-1.8, 1.8),
    oob = scales::squish,
    name = "Mean\nmarker\nz-score"
  ) +
  scale_size_continuous(
    range = c(1.0, 5.0),
    limits = c(0, 1),
    breaks = c(0.25, 0.50, 0.75, 1.00),
    labels = c("25%", "50%", "75%", "100%"),
    name = "Marker\ncoverage"
  ) +
  scale_x_discrete(position = "bottom", drop = FALSE) +
  scale_y_discrete(drop = FALSE) +
  labs(
    title = "B  Host-system marker-level phenomic atlas",
    x = NULL,
    y = NULL
  ) +
  theme_minimal(base_size = 12) +
  fig4_base_theme +
  theme(
    axis.text.x = element_text(
      size = 9.2,
      face = "bold",
      angle = 45,
      hjust = 1,
      vjust = 1,
      color = "grey20"
    ),
    axis.text.y = element_text(
      size = 10.5,
      face = "bold",
      color = "grey25"
    ),
    panel.grid.major = element_line(color = "grey92", linewidth = 0.22),
    panel.grid.minor = element_blank(),
    legend.position = "right",
    legend.box = "vertical",
    plot.margin = margin(4, 8, 12, 4, unit = "pt")
  )


# =========================================================
# 13C. Panel C
# =========================================================

p_fig4C <- fig4_cancer_burden %>%
  ggplot(
    aes(
      x = fig4C_full_burden_mean,
      y = Cancer_group_y
    )
  ) +
  geom_col(
    aes(fill = fig4C_full_burden_mean),
    width = 0.72,
    alpha = 0.92
  ) +
  geom_text(
    aes(label = sprintf("%.2f", fig4C_full_burden_mean)),
    hjust = -0.15,
    size = 3.3,
    fontface = "bold",
    color = "grey15"
  ) +
  scale_fill_viridis_c(
    option = "C",
    begin = 0.18,
    end = 0.90,
    guide = "none"
  ) +
  scale_x_continuous(
    limits = c(0, max(fig4_cancer_burden$fig4C_full_burden_mean, na.rm = TRUE) * 1.14),
    expand = c(0, 0)
  ) +
  labs(
    title = "C  Cancer-group mean full marker burden",
    x = "Mean full marker burden",
    y = NULL
  ) +
  theme_classic(base_size = 12) +
  fig4_base_theme +
  theme(
    axis.line.y = element_blank(),
    axis.ticks.y = element_blank(),
    panel.grid.major.x = element_line(color = "grey88", linewidth = 0.25),
    plot.margin = margin(4, 8, 5, 4, unit = "pt")
  )


# =========================================================
# 13D. Panel D
# =========================================================

p_fig4D <- selected_marker_plot_fig4 %>%
  ggplot(
    aes(
      x = abs_coefficient,
      y = Marker_label,
      fill = Domain
    )
  ) +
  geom_col(width = 0.72, alpha = 0.95) +
  geom_text(
    aes(label = sprintf("%.2f", abs_coefficient)),
    hjust = -0.08,
    size = 3.2,
    fontface = "bold",
    color = "grey20"
  ) +
  scale_fill_manual(values = domain_palette, drop = FALSE, name = NULL) +
  scale_x_continuous(
    limits = c(0, max(selected_marker_plot_fig4$abs_coefficient, na.rm = TRUE) * 1.30),
    breaks = scales::pretty_breaks(n = 4),
    expand = c(0, 0)
  ) +
  labs(
    title = "D  Selected sparse panel",
    x = "Absolute coefficient",
    y = NULL
  ) +
  theme_classic(base_size = 12) +
  fig4_base_theme +
  theme(
    axis.text.y = element_text(size = 10, face = "bold"),
    axis.line.y = element_blank(),
    axis.ticks.y = element_blank(),
    legend.position = "none",
    panel.grid.major.x = element_line(color = "grey88", linewidth = 0.25),
    plot.margin = margin(4, 8, 0, 0, unit = "pt")
  )


# =========================================================
# 13E. Panel E
# =========================================================

p_fig4E <- burden_compare_fig4 %>%
  ggplot(
    aes(
      x = full_marker_burden,
      y = sparse_marker_burden,
      color = Primary_cancer_group
    )
  ) +
  geom_point(size = 1.7, alpha = 0.62) +
  geom_smooth(
    method = "lm",
    se = TRUE,
    color = "black",
    fill = "grey70",
    linewidth = 0.75,
    alpha = 0.25
  ) +
  annotate(
    "text",
    x = -Inf,
    y = Inf,
    hjust = -0.05,
    vjust = 1.30,
    label = paste0(
      "Spearman rho = ",
      sprintf("%.2f", cor_sparse_fig4),
      "\nPearson r = ",
      sprintf("%.2f", cor_pearson_fig4)
    ),
    size = 3.4,
    fontface = "bold",
    color = "grey15"
  ) +
  scale_color_viridis_d(option = "turbo", guide = "none") +
  labs(
    title = "E  Patient-level full vs sparse burden",
    x = "Patient-level full marker burden",
    y = "Patient-level sparse-panel burden"
  ) +
  theme_classic(base_size = 12) +
  fig4_base_theme +
  theme(
    panel.grid.major = element_line(color = "grey90", linewidth = 0.25),
    plot.margin = margin(4, 8, 0, 6, unit = "pt")
  )


# =========================================================
# 13F. Panel F
# =========================================================

p_fig4F <- cancer_rank_long_fig4 %>%
  ggplot(
    aes(
      x = Mean_burden,
      y = Primary_cancer_group,
      color = Burden_type,
      shape = Burden_type
    )
  ) +
  geom_line(
    aes(group = Primary_cancer_group),
    color = "grey70",
    linewidth = 0.60
  ) +
  geom_point(size = 3.0, alpha = 0.95) +
  scale_color_manual(
    values = c(
      "Full marker burden" = "#2166AC",
      "Sparse-panel burden" = "#B2182B"
    ),
    name = NULL
  ) +
  scale_shape_manual(
    values = c(
      "Full marker burden" = 16,
      "Sparse-panel burden" = 17
    ),
    name = NULL
  ) +
  labs(
    title = "F  Cancer ranking preservation",
    x = "Cancer-group mean marker burden",
    y = NULL
  ) +
  annotate(
    "text",
    x = -Inf,
    y = Inf,
    hjust = -0.02,
    vjust = 1.35,
    label = paste0(
      "Rank Spearman rho = ",
      sprintf("%.2f", rank_cor_fig4)
    ),
    size = 3.4,
    fontface = "bold",
    color = "grey15"
  ) +
  theme_classic(base_size = 11) +
  fig4_base_theme +
  theme(
    axis.text.y = element_text(size = 10, face = "bold"),
    axis.line.y = element_blank(),
    axis.ticks.y = element_blank(),
    legend.position = "inside",
    legend.position.inside = c(0.72, 0.18),
    panel.grid.major.x = element_line(color = "grey90", linewidth = 0.2),
    plot.margin = margin(4, 8, 0, 4, unit = "pt")
  )


# =========================================================
# 14. Combine final Figure 4
# =========================================================

fig4_top <- cowplot::plot_grid(
  p_fig4A,
  p_fig4C,
  nrow = 1,
  rel_widths = c(1.25, 0.95),
  align = "h"
)

fig4_bottom <- cowplot::plot_grid(
  p_fig4D,
  p_fig4E,
  p_fig4F,
  nrow = 1,
  rel_widths = c(1.15, 0.85, 1.4),
  align = "h"
)

fig4_final <- cowplot::plot_grid(
  fig4_top,
  p_fig4B,
  fig4_bottom,
  ncol = 1,
  rel_heights = c(1.15, 1.15, 0.95)
) +
  theme(
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA)
  )

#fig4_final


# =========================================================
# 15. Save final Figure 4
# =========================================================

ggsave(
  filename = file.path(fig_dir, paste0(fig4_prefix, ".pdf")),
  plot = fig4_final,
  width = 16.5,
  height = 14.8,
  units = "in",
  device = cairo_pdf,
  bg = "white"
)

ggsave(
  filename = file.path(fig_dir, paste0(fig4_prefix, ".png")),
  plot = fig4_final,
  width = 16.5,
  height = 14.8,
  units = "in",
  dpi = 600,
  bg = "white"
)

ggsave(
  filename = file.path(fig_dir, paste0(fig4_prefix, ".tiff")),
  plot = fig4_final,
  width = 16.5,
  height = 14.8,
  units = "in",
  dpi = 600,
  compression = "lzw",
  bg = "white"
)

saveRDS(
  fig4_final,
  file.path(rds_dir, paste0(fig4_prefix, ".rds"))
)

cat("\nFinal all-40 Figure 4 saved.\n")
cat("Prefix: ", fig4_prefix, "\n", sep = "")
cat("N markers in Fig.4B marker universe: ", length(marker_order_main), "\n", sep = "")
cat("N patients in locked patient-level full/sparse comparison: ", nrow(burden_compare_fig4), "\n", sep = "")
cat("N cancer groups in locked ranking comparison: ", nrow(cancer_rank_fig4), "\n", sep = "")
cat("Patient-level full vs sparse Spearman rho: ", sprintf("%.3f", cor_sparse_fig4), "\n", sep = "")
cat("Patient-level full vs sparse Pearson r: ", sprintf("%.3f", cor_pearson_fig4), "\n", sep = "")
cat("Cancer-rank full vs sparse Spearman rho: ", sprintf("%.3f", rank_cor_fig4), "\n", sep = "")
cat(
  "Fig.4C full marker burden range: ",
  sprintf("%.3f", min(cancer_rank_fig4$fig4C_full_burden_mean, na.rm = TRUE)),
  " to ",
  sprintf("%.3f", max(cancer_rank_fig4$fig4C_full_burden_mean, na.rm = TRUE)),
  "\n",
  sep = ""
)
cat(
  "Sparse-panel burden range: ",
  sprintf("%.3f", min(cancer_rank_fig4$sparse_burden_mean, na.rm = TRUE)),
  " to ",
  sprintf("%.3f", max(cancer_rank_fig4$sparse_burden_mean, na.rm = TRUE)),
  "\n",
  sep = ""
)
cat("Selected sparse markers: ", paste(selected_markers_fig4_sparse, collapse = ", "), "\n", sep = "")
cat("Platelet included in Fig.4B: ", "Platelet" %in% marker_order_main, "\n", sep = "")
cat("Urea/BUN-code included in Fig.4B: ", "Urea" %in% marker_order_main, "\n", sep = "")
cat("Creatinine included in Fig.4B: ", "Creatinine" %in% marker_order_main, "\n", sep = "")
cat("Neutrophil_pct included in Fig.4B: ", "Neutrophil_pct" %in% marker_order_main, "\n", sep = "")
# =========================================================
# Reproduce revised Figure 4 from RDS
# Locked-source all-40-marker unified-burden version
#
# Input:
#   Reviewer_reproducibility/
#     Figure4_locked_all40_unified_marker_burden_repro_package.rds
#
# Output:
#   Reviewer_reproducibility/Figure4_reproduced/
#     Figure4_reproduced_from_RDS.pdf
#     Figure4_reproduced_from_RDS.png
#     Figure4_reproduced_from_RDS.rds
#
# This script uses plot-ready objects stored in the RDS package.
# It does not rerun sparse-panel model fitting, so that the reproduced
# figure exactly matches the revised manuscript figure.
# =========================================================


# =========================================================
# 0. Packages
# =========================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(ggplot2)
  library(stringr)
  library(scales)
  library(viridis)
  library(cowplot)
  library(grid)
  library(ggrepel)
})


# =========================================================
# 1. Paths
# =========================================================

repro_rds_path <- file.path(
  "Reviewer_reproducibility",
  "Figure4_locked_all40_unified_marker_burden_repro_package.rds"
)

out_dir <- file.path(
  "Reviewer_reproducibility",
  "Figure4_reproduced"
)

dir.create(
  out_dir,
  showWarnings = FALSE,
  recursive = TRUE
)

if (!file.exists(repro_rds_path)) {
  stop("Cannot find Figure 4 reproducibility RDS: ", repro_rds_path)
}


# =========================================================
# 2. Load RDS
# =========================================================

fig4_pkg <- readRDS(repro_rds_path)

fig4_marker_summary <- fig4_pkg$plot_ready_objects$fig4_marker_summary
fig4_bubble_data <- fig4_pkg$plot_ready_objects$fig4_bubble_data
fig4_cancer_burden <- fig4_pkg$plot_ready_objects$fig4_cancer_burden
selected_marker_plot_fig4 <- fig4_pkg$plot_ready_objects$selected_marker_plot_fig4
burden_compare_fig4 <- fig4_pkg$plot_ready_objects$burden_compare_fig4
cancer_rank_long_fig4 <- fig4_pkg$plot_ready_objects$cancer_rank_long_fig4
fig4_all40_summary <- fig4_pkg$plot_ready_objects$fig4_all40_summary

domain_palette <- fig4_pkg$constants$domain_palette
domain_order <- fig4_pkg$constants$domain_order
marker_order_main <- fig4_pkg$constants$marker_order_main
selected_markers_fig4_sparse <- fig4_pkg$constants$selected_markers_fig4_sparse

cor_sparse_fig4 <- fig4_pkg$constants$cor_sparse_fig4
cor_pearson_fig4 <- fig4_pkg$constants$cor_pearson_fig4
rank_cor_fig4 <- fig4_pkg$constants$rank_cor_fig4


# =========================================================
# 3. Audit checks
# =========================================================

audit <- fig4_pkg$audit

if (!identical(as.integer(audit$N_markers_in_Fig4B), 40L)) {
  stop("Audit failed: Fig.4B marker universe is not 40.")
}

if (!identical(as.integer(audit$N_patients_full_sparse_comparison), 1052L)) {
  stop("Audit failed: patient-level full/sparse comparison N is not 1052.")
}

if (!identical(as.integer(audit$N_cancer_groups_ranking_comparison), 15L)) {
  stop("Audit failed: cancer-group ranking comparison does not include 15 groups.")
}

if (length(selected_markers_fig4_sparse) != 12) {
  stop("Audit failed: selected sparse marker count is not 12.")
}

required_markers_in_fig4B <- c(
  "Platelet",
  "Urea",
  "Creatinine",
  "Neutrophil_pct"
)

missing_required_markers <- setdiff(
  required_markers_in_fig4B,
  marker_order_main
)

if (length(missing_required_markers) > 0) {
  stop(
    "Audit failed: required markers missing from Fig.4B marker universe: ",
    paste(missing_required_markers, collapse = ", ")
  )
}

message("Figure 4 audit checks passed.")
message("Fig.4B marker universe: ", audit$N_markers_in_Fig4B)
message("Patient-level full/sparse comparison N: ", audit$N_patients_full_sparse_comparison)
message("Cancer groups in ranking comparison: ", audit$N_cancer_groups_ranking_comparison)
message("Patient-level Spearman rho: ", sprintf("%.3f", audit$patient_level_spearman_rho))
message("Patient-level Pearson r: ", sprintf("%.3f", audit$patient_level_pearson_r))
message("Cancer-rank Spearman rho: ", sprintf("%.3f", audit$cancer_rank_spearman_rho))
message("Selected sparse markers: ", paste(selected_markers_fig4_sparse, collapse = ", "))


# =========================================================
# 4. Helper functions and theme
# =========================================================

clip_vec <- function(x, lim = 2.5) {
  pmax(pmin(x, lim), -lim)
}

fig4_base_theme <- theme(
  plot.title = element_text(
    size = 13,
    face = "bold",
    hjust = 0,
    color = "grey10"
  ),
  axis.title = element_text(
    size = 12,
    face = "bold",
    color = "grey15"
  ),
  axis.text = element_text(
    size = 11,
    face = "bold",
    color = "grey20"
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
  legend.background = element_rect(
    fill = "white",
    color = NA
  ),
  legend.box.background = element_rect(
    fill = "white",
    color = NA
  )
)


# =========================================================
# 5. Panel A: marker coverage and heterogeneity
# =========================================================

fig4_marker_summary_plot <- fig4_marker_summary %>%
  dplyr::mutate(
    label_marker = ifelse(
      marker_heterogeneity >= quantile(marker_heterogeneity, 0.82, na.rm = TRUE),
      as.character(Marker_clean),
      NA_character_
    )
  )

p_fig4A <- fig4_marker_summary_plot %>%
  ggplot(
    aes(
      x = total_patients_with_marker_global,
      y = marker_heterogeneity,
      color = Domain,
      size = total_patients_with_marker_global
    )
  ) +
  geom_point(alpha = 0.88) +
  ggrepel::geom_text_repel(
    aes(label = label_marker),
    size = 3.0,
    color = "grey10",
    fontface = "bold",
    max.overlaps = 30,
    na.rm = TRUE
  ) +
  scale_color_manual(
    values = domain_palette,
    drop = FALSE,
    name = NULL
  ) +
  scale_size_continuous(
    range = c(2.0, 6.0),
    labels = comma,
    name = "Patients"
  ) +
  scale_x_continuous(
    labels = comma,
    expand = expansion(mult = c(0.00, 0.12))
  ) +
  scale_y_continuous(
    expand = expansion(mult = c(0.08, 0.12))
  ) +
  labs(
    title = "A  Marker coverage and heterogeneity",
    x = "Patients with available marker",
    y = "Cancer-group heterogeneity"
  ) +
  theme_classic(base_size = 12) +
  fig4_base_theme +
  theme(
    panel.grid.major = element_line(color = "grey90", linewidth = 0.25),
    legend.position = "right",
    plot.margin = margin(2, 6, 4, 0, unit = "pt")
  )


# =========================================================
# 6. Panel B: all-40 marker atlas
# =========================================================

p_fig4B <- ggplot(
  fig4_bubble_data,
  aes(
    x = Marker_clean,
    y = Cancer_group_y
  )
) +
  geom_point(
    shape = 21,
    size = 1.0,
    fill = "grey91",
    color = "grey84",
    stroke = 0.10,
    alpha = 0.95
  ) +
  geom_point(
    data = fig4_bubble_data %>%
      dplyr::filter(!is.na(mean_marker_z_plot_clipped)),
    aes(
      fill = mean_marker_z_plot_clipped,
      size = coverage_fraction_plot
    ),
    shape = 21,
    color = "grey35",
    stroke = 0.13,
    alpha = 0.92
  ) +
  geom_point(
    data = fig4_bubble_data %>%
      dplyr::filter(strong_perturbation),
    aes(size = coverage_fraction_plot),
    shape = 21,
    fill = NA,
    color = "black",
    stroke = 0.45,
    alpha = 0.95
  ) +
  scale_fill_gradient2(
    low = "#2166AC",
    mid = "#F7F7F7",
    high = "#B2182B",
    midpoint = 0,
    limits = c(-1.8, 1.8),
    oob = scales::squish,
    name = "Mean\nmarker\nz-score"
  ) +
  scale_size_continuous(
    range = c(1.0, 5.0),
    limits = c(0, 1),
    breaks = c(0.25, 0.50, 0.75, 1.00),
    labels = c("25%", "50%", "75%", "100%"),
    name = "Marker\ncoverage"
  ) +
  scale_x_discrete(
    position = "bottom",
    drop = FALSE
  ) +
  scale_y_discrete(
    drop = FALSE
  ) +
  labs(
    title = "B  Host-system marker-level phenomic atlas",
    x = NULL,
    y = NULL
  ) +
  theme_minimal(base_size = 12) +
  fig4_base_theme +
  theme(
    axis.text.x = element_text(
      size = 9.2,
      face = "bold",
      angle = 45,
      hjust = 1,
      vjust = 1,
      color = "grey20"
    ),
    axis.text.y = element_text(
      size = 10.5,
      face = "bold",
      color = "grey25"
    ),
    panel.grid.major = element_line(color = "grey92", linewidth = 0.22),
    panel.grid.minor = element_blank(),
    legend.position = "right",
    legend.box = "vertical",
    plot.margin = margin(4, 8, 12, 4, unit = "pt")
  )


# =========================================================
# 7. Panel C: cancer-group mean full marker burden
# =========================================================

p_fig4C <- fig4_cancer_burden %>%
  ggplot(
    aes(
      x = fig4C_full_burden_mean,
      y = Cancer_group_y
    )
  ) +
  geom_col(
    aes(fill = fig4C_full_burden_mean),
    width = 0.72,
    alpha = 0.92
  ) +
  geom_text(
    aes(label = sprintf("%.2f", fig4C_full_burden_mean)),
    hjust = -0.15,
    size = 3.3,
    fontface = "bold",
    color = "grey15"
  ) +
  scale_fill_viridis_c(
    option = "C",
    begin = 0.18,
    end = 0.90,
    guide = "none"
  ) +
  scale_x_continuous(
    limits = c(
      0,
      max(fig4_cancer_burden$fig4C_full_burden_mean, na.rm = TRUE) * 1.14
    ),
    expand = c(0, 0)
  ) +
  labs(
    title = "C  Cancer-group mean full marker burden",
    x = "Mean full marker burden",
    y = NULL
  ) +
  theme_classic(base_size = 12) +
  fig4_base_theme +
  theme(
    axis.line.y = element_blank(),
    axis.ticks.y = element_blank(),
    panel.grid.major.x = element_line(color = "grey88", linewidth = 0.25),
    plot.margin = margin(4, 8, 5, 4, unit = "pt")
  )


# =========================================================
# 8. Panel D: selected sparse panel
# =========================================================

p_fig4D <- selected_marker_plot_fig4 %>%
  ggplot(
    aes(
      x = abs_coefficient,
      y = Marker_label,
      fill = Domain
    )
  ) +
  geom_col(
    width = 0.72,
    alpha = 0.95
  ) +
  geom_text(
    aes(label = sprintf("%.2f", abs_coefficient)),
    hjust = -0.08,
    size = 3.2,
    fontface = "bold",
    color = "grey20"
  ) +
  scale_fill_manual(
    values = domain_palette,
    drop = FALSE,
    name = NULL
  ) +
  scale_x_continuous(
    limits = c(
      0,
      max(selected_marker_plot_fig4$abs_coefficient, na.rm = TRUE) * 1.30
    ),
    breaks = scales::pretty_breaks(n = 4),
    expand = c(0, 0)
  ) +
  labs(
    title = "D  Selected sparse panel",
    x = "Absolute coefficient",
    y = NULL
  ) +
  theme_classic(base_size = 12) +
  fig4_base_theme +
  theme(
    axis.text.y = element_text(size = 10, face = "bold"),
    axis.line.y = element_blank(),
    axis.ticks.y = element_blank(),
    legend.position = "none",
    panel.grid.major.x = element_line(color = "grey88", linewidth = 0.25),
    plot.margin = margin(4, 8, 0, 0, unit = "pt")
  )


# =========================================================
# 9. Panel E: patient-level full vs sparse burden
# =========================================================

p_fig4E <- burden_compare_fig4 %>%
  ggplot(
    aes(
      x = full_marker_burden,
      y = sparse_marker_burden,
      color = Primary_cancer_group
    )
  ) +
  geom_point(
    size = 1.7,
    alpha = 0.62
  ) +
  geom_smooth(
    method = "lm",
    se = TRUE,
    color = "black",
    fill = "grey70",
    linewidth = 0.75,
    alpha = 0.25
  ) +
  annotate(
    "text",
    x = -Inf,
    y = Inf,
    hjust = -0.05,
    vjust = 1.30,
    label = paste0(
      "Spearman rho = ",
      sprintf("%.2f", cor_sparse_fig4),
      "\nPearson r = ",
      sprintf("%.2f", cor_pearson_fig4)
    ),
    size = 3.4,
    fontface = "bold",
    color = "grey15"
  ) +
  scale_color_viridis_d(
    option = "turbo",
    guide = "none"
  ) +
  labs(
    title = "E  Patient-level full vs sparse burden",
    x = "Patient-level full marker burden",
    y = "Patient-level sparse-panel burden"
  ) +
  theme_classic(base_size = 12) +
  fig4_base_theme +
  theme(
    panel.grid.major = element_line(color = "grey90", linewidth = 0.25),
    plot.margin = margin(4, 8, 0, 6, unit = "pt")
  )


# =========================================================
# 10. Panel F: cancer ranking preservation
# =========================================================

p_fig4F <- cancer_rank_long_fig4 %>%
  ggplot(
    aes(
      x = Mean_burden,
      y = Primary_cancer_group,
      color = Burden_type,
      shape = Burden_type
    )
  ) +
  geom_line(
    aes(group = Primary_cancer_group),
    color = "grey70",
    linewidth = 0.60
  ) +
  geom_point(
    size = 3.0,
    alpha = 0.95
  ) +
  scale_color_manual(
    values = c(
      "Full marker burden" = "#2166AC",
      "Sparse-panel burden" = "#B2182B"
    ),
    name = NULL
  ) +
  scale_shape_manual(
    values = c(
      "Full marker burden" = 16,
      "Sparse-panel burden" = 17
    ),
    name = NULL
  ) +
  labs(
    title = "F  Cancer ranking preservation",
    x = "Cancer-group mean marker burden",
    y = NULL
  ) +
  annotate(
    "text",
    x = -Inf,
    y = Inf,
    hjust = -0.02,
    vjust = 1.35,
    label = paste0(
      "Rank Spearman rho = ",
      sprintf("%.2f", rank_cor_fig4)
    ),
    size = 3.4,
    fontface = "bold",
    color = "grey15"
  ) +
  theme_classic(base_size = 11) +
  fig4_base_theme +
  theme(
    axis.text.y = element_text(size = 10, face = "bold"),
    axis.line.y = element_blank(),
    axis.ticks.y = element_blank(),
    legend.position = "inside",
    legend.position.inside = c(0.72, 0.18),
    panel.grid.major.x = element_line(color = "grey90", linewidth = 0.2),
    plot.margin = margin(4, 8, 0, 4, unit = "pt")
  )


# =========================================================
# 11. Combine final Figure 4
# =========================================================

fig4_top <- cowplot::plot_grid(
  p_fig4A,
  p_fig4C,
  nrow = 1,
  rel_widths = c(1.25, 0.95),
  align = "h"
)

fig4_bottom <- cowplot::plot_grid(
  p_fig4D,
  p_fig4E,
  p_fig4F,
  nrow = 1,
  rel_widths = c(1.15, 0.85, 1.4),
  align = "h"
)

fig4_final <- cowplot::plot_grid(
  fig4_top,
  p_fig4B,
  fig4_bottom,
  ncol = 1,
  rel_heights = c(1.15, 1.15, 0.95)
) +
  theme(
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA)
  )


# =========================================================
# 12. Save reproduced Figure 4
# =========================================================

ggsave(
  filename = file.path(out_dir, "Figure4_reproduced_from_RDS.pdf"),
  plot = fig4_final,
  width = 16.5,
  height = 14.8,
  units = "in",
  device = cairo_pdf,
  bg = "white"
)

ggsave(
  filename = file.path(out_dir, "Figure4_reproduced_from_RDS.png"),
  plot = fig4_final,
  width = 16.5,
  height = 14.8,
  units = "in",
  dpi = 600,
  bg = "white"
)

saveRDS(
  fig4_final,
  file = file.path(out_dir, "Figure4_reproduced_from_RDS.rds")
)

write.csv(
  fig4_all40_summary,
  file = file.path(out_dir, "Figure4_reproduced_audit_summary.csv"),
  row.names = FALSE
)

message("Reproduced Figure 4 saved to: ", out_dir)

