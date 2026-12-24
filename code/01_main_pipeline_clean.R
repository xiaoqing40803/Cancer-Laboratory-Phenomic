

# =========================================================
# 01_main_pipeline_clean.R
#
# The Laboratory Evolution of Cancer
# Pan-cancer longitudinal atlas of host-system dynamics
#
# Reproducibility pipeline for reviewer evaluation.
#
# Purpose:
#   This script starts from de-identified input tables and
#   regenerates the main cleaned analysis objects and tabular
#   analysis outputs used in the manuscript.
#
# Part 1 includes:
#   1. Load de-identified raw data
#   2. Build patient-level cohort
#   3. Classify cancer groups
#   4. Clean demographics, BMI and recorded treatment variables
#   5. Standardize laboratory names, units and values
#   6. Build clean longitudinal laboratory dataset
#   7. Build patient-level laboratory summaries
#   8. Calculate conventional laboratory indices
#   9. Construct v2 systemic vulnerability score components
#  10. Construct core and extended systemic vulnerability scores
#  11. Generate winsorized sensitivity scores
#  12. Export Part 1 RDS/CSV outputs and locked-number checks
#
# Notes:
#   - This script does NOT generate manuscript figures.
#   - This script does NOT include cachexia/weight-change analyses.
#   - Treatment variables reflect observed institutional records only.
#   - All paths are relative to project root.
#
# Expected reviewer workflow:
#   setwd("XP_Cancer_reproducibility_package")
#   source("code/01_main_pipeline_clean.R")
#
# =========================================================


# =========================================================
# 0. User options
# =========================================================

clear_workspace <- FALSE

if (clear_workspace) {
  rm(list = ls())
}


# =========================================================
# 1. Project paths
# =========================================================

project_root <- getwd()

data_dir <- file.path(project_root, "data_mock")
out_dir  <- file.path(project_root, "outputs")

qc_dir  <- file.path(out_dir, "QC")
tab_dir <- file.path(out_dir, "Tables")
rds_dir <- file.path(out_dir, "RDS")

dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(qc_dir,  showWarnings = FALSE, recursive = TRUE)
dir.create(tab_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(rds_dir, showWarnings = FALSE, recursive = TRUE)


# =========================================================
# 2. Packages
# =========================================================

packages_main <- c(
  "readxl",
  "openxlsx",
  "writexl",
  "readr",
  "dplyr",
  "tidyr",
  "purrr",
  "stringr",
  "lubridate",
  "forcats",
  "broom",
  "tibble"
)

invisible(
  lapply(packages_main, function(pkg) {
    if (!requireNamespace(pkg, quietly = TRUE)) {
      install.packages(pkg)
    }
    library(pkg, character.only = TRUE)
  })
)


# =========================================================
# 3. Input files
# =========================================================

input_files <- list(
  height_weight = file.path(data_dir, "deidentified_height_weight.xlsx"),
  diagnosis_labtest_1 = file.path(data_dir, "deidentified_diagnosis_labtest_1.xlsx"),
  diagnosis_labtest_2 = file.path(data_dir, "deidentified_diagnosis_labtest_2.xlsx"),
  druglist_1 = file.path(data_dir, "deidentified_druglist_1.xlsx"),
  druglist_2 = file.path(data_dir, "deidentified_druglist_2.xlsx"),
  patientlist = file.path(data_dir, "deidentified_patientlist.xlsx"),
  survival = file.path(data_dir, "deidentified_survival_2026.xlsx")
)

required_input_files_part1 <- unlist(input_files[c(
  "height_weight",
  "diagnosis_labtest_1",
  "diagnosis_labtest_2",
  "druglist_1",
  "druglist_2",
  "patientlist"
)])

missing_input_files_part1 <- required_input_files_part1[
  !file.exists(required_input_files_part1)
]

if (length(missing_input_files_part1) > 0) {
  stop(
    paste0(
      "Missing required de-identified input files:\n",
      paste0("- ", missing_input_files_part1, collapse = "\n"),
      "\n\nPlease place all input files in the `data/` directory."
    )
  )
}


# =========================================================
# 4. Helper functions
# =========================================================

clean_text <- function(x) {
  x %>%
    as.character() %>%
    stringr::str_replace_all("\u3000", " ") %>%
    stringr::str_squish()
}

clean_name_upper <- function(x) {
  x %>%
    clean_text() %>%
    stringr::str_to_upper()
}

clean_unit <- function(x) {
  x %>%
    as.character() %>%
    stringr::str_replace_all("\u3000", " ") %>%
    stringr::str_squish() %>%
    stringr::str_replace_all("μ", "u") %>%
    stringr::str_replace_all("µ", "u") %>%
    stringr::str_replace_all("Ｕ", "U") %>%
    stringr::str_replace_all("ｕ", "u") %>%
    stringr::str_replace_all("／", "/") %>%
    stringr::str_replace_all("ｍ", "m") %>%
    stringr::str_replace_all("Ｍ", "M") %>%
    stringr::str_replace_all("Ｌ", "L") %>%
    stringr::str_replace_all("ｌ", "l") %>%
    stringr::str_replace_all("升", "L") %>%
    stringr::str_replace_all("毫升", "mL") %>%
    stringr::str_replace_all("秒", "s") %>%
    stringr::str_replace_all(" ", "") %>%
    stringr::str_to_lower()
}

parse_lab_numeric <- function(x) {
  x_chr <- as.character(x) %>%
    stringr::str_squish() %>%
    stringr::str_replace_all(",", "") %>%
    stringr::str_replace_all("＞", ">") %>%
    stringr::str_replace_all("＜", "<") %>%
    stringr::str_replace_all("≥", ">=") %>%
    stringr::str_replace_all("≤", "<=") %>%
    stringr::str_replace_all("阴性", NA_character_) %>%
    stringr::str_replace_all("阳性", NA_character_) %>%
    stringr::str_replace_all("未见", NA_character_)
  
  readr::parse_number(x_chr)
}

parse_lab_time_safe <- function(x) {
  x_chr <- as.character(x) %>% stringr::str_squish()
  
  out <- suppressWarnings(lubridate::ymd_hms(x_chr))
  
  idx <- is.na(out)
  if (any(idx)) out[idx] <- suppressWarnings(lubridate::ymd_hm(x_chr[idx]))
  
  idx <- is.na(out)
  if (any(idx)) out[idx] <- suppressWarnings(lubridate::ymd(x_chr[idx]))
  
  idx <- is.na(out)
  if (any(idx)) out[idx] <- suppressWarnings(lubridate::mdy_hms(x_chr[idx]))
  
  idx <- is.na(out)
  if (any(idx)) out[idx] <- suppressWarnings(lubridate::mdy(x_chr[idx]))
  
  out
}

safe_first_nonmissing <- function(x) {
  x2 <- x[!is.na(x)]
  if (length(x2) == 0) return(NA)
  x2[1]
}

safe_median <- function(x) {
  if (all(is.na(x))) return(NA_real_)
  median(x, na.rm = TRUE)
}

safe_q1 <- function(x) {
  if (all(is.na(x))) return(NA_real_)
  as.numeric(quantile(x, 0.25, na.rm = TRUE))
}

safe_q3 <- function(x) {
  if (all(is.na(x))) return(NA_real_)
  as.numeric(quantile(x, 0.75, na.rm = TRUE))
}

safe_min <- function(x) {
  if (all(is.na(x))) return(NA_real_)
  min(x, na.rm = TRUE)
}

safe_max <- function(x) {
  if (all(is.na(x))) return(NA_real_)
  max(x, na.rm = TRUE)
}

robust_z <- function(x) {
  med <- median(x, na.rm = TRUE)
  mad_val <- mad(x, na.rm = TRUE)
  if (is.na(mad_val) || mad_val == 0) {
    return(rep(NA_real_, length(x)))
  }
  (x - med) / mad_val
}

row_mean_min_n <- function(mat, min_n = 1) {
  n_avail <- rowSums(!is.na(mat))
  out <- rowMeans(mat, na.rm = TRUE)
  out[n_avail < min_n] <- NA_real_
  out
}

row_n_available <- function(mat) {
  rowSums(!is.na(mat))
}

winsorize_vec_bounds <- function(x, lower = -5, upper = 5) {
  pmin(pmax(x, lower), upper)
}

write_csv_utf8 <- function(dat, path) {
  readr::write_csv(dat, path, na = "")
}


# =========================================================
# 5. Load de-identified raw data
# =========================================================

cat("\n===== 01_main_pipeline_clean.R Part 1 started =====\n")
cat("\nReading de-identified input files from data directory.\n")

DEM1 <- readxl::read_excel(input_files$height_weight)
DIA1 <- readxl::read_excel(input_files$diagnosis_labtest_1)
DIA2 <- readxl::read_excel(input_files$diagnosis_labtest_2)
Drug1 <- readxl::read_excel(input_files$druglist_1)
Drug2 <- readxl::read_excel(input_files$druglist_2)
PAT1 <- readxl::read_excel(input_files$patientlist)


# =========================================================
# 6. Patient demographics
# =========================================================

PAT1_demo <- PAT1 %>%
  dplyr::select(2:5) %>%
  setNames(c("Name", "Gender_raw", "Age", "ID")) %>%
  dplyr::mutate(
    ID = as.character(ID),
    Name = as.character(Name),
    Gender_raw = stringr::str_trim(as.character(Gender_raw)),
    Age = suppressWarnings(as.numeric(Age)),
    Sex = dplyr::case_when(
      Gender_raw %in% c("男", "Male", "male", "M", "m", "1", "男性") ~ "Male",
      Gender_raw %in% c("女", "Female", "female", "F", "f", "0", "女性") ~ "Female",
      TRUE ~ NA_character_
    )
  ) %>%
  dplyr::distinct(ID, .keep_all = TRUE)

cat("\n[1] PAT1_demo summary:\n")
print(
  PAT1_demo %>%
    dplyr::summarise(
      N = n(),
      N_ID = dplyr::n_distinct(ID),
      N_missing_Age = sum(is.na(Age)),
      N_missing_Sex = sum(is.na(Sex))
    ),
  width = Inf
)


# =========================================================
# 7. Diagnosis/lab records
# =========================================================

DIA1_clean <- DIA1 %>%
  dplyr::select(c(3:8, 10:12, 14:18)) %>%
  setNames(c(
    "Gender", "Age", "ID", "IPID", "PID", "DIAG",
    "Lab", "TIME", "SAMPLE", "CNNAME", "NAME", "DV", "Range", "Unit"
  ))

DIA2_clean <- DIA2 %>%
  dplyr::select(c(3:8, 10:12, 14:18)) %>%
  setNames(c(
    "Gender", "Age", "ID", "IPID", "PID", "DIAG",
    "Lab", "TIME", "SAMPLE", "CNNAME", "NAME", "DV", "Range", "Unit"
  ))

DIA_all <- dplyr::bind_rows(DIA1_clean, DIA2_clean) %>%
  dplyr::mutate(
    ID = as.character(ID),
    DIAG = clean_text(DIAG),
    Gender = clean_text(Gender),
    Gender = dplyr::case_when(
      Gender == "男" ~ 1,
      Gender == "女" ~ 0,
      TRUE ~ NA_real_
    ),
    SAMPLE = clean_text(SAMPLE)
  ) %>%
  dplyr::filter(stringr::str_detect(DIAG, "瘤|癌"))

DIA_all <- DIA_all %>%
  dplyr::filter(SAMPLE %in% c(
    "穿刺液", "分泌物", "粪便", "腹水", "骨髓", "灌洗液", "脑脊液", "尿液",
    "全血", "痰", "心包积液", "胸水", "血浆", "血清", "咽拭子", "组织"
  )) %>%
  dplyr::mutate(
    SAMPLE = dplyr::recode(
      SAMPLE,
      "穿刺液" = "Puncture_fluid",
      "分泌物" = "Secretion",
      "粪便" = "Feces",
      "腹水" = "Ascites",
      "骨髓" = "Bone_marrow",
      "灌洗液" = "Lavage_fluid",
      "脑脊液" = "Cerebrospinal_fluid",
      "尿液" = "Urine",
      "全血" = "Whole_blood",
      "痰" = "Sputum",
      "心包积液" = "Pericardial_effusion",
      "胸水" = "Pleural_effusion",
      "血浆" = "Plasma",
      "血清" = "Serum",
      "咽拭子" = "Throat_swab",
      "组织" = "Tissue"
    )
  )

cat("\n[2] DIA_all dimensions after malignant diagnosis and sample filtering:\n")
print(dim(DIA_all))


# =========================================================
# 8. Cancer classification
# =========================================================

classify_cancer_group <- function(df) {
  
  df1 <- df %>%
    dplyr::mutate(
      DIAG = stringr::str_trim(as.character(DIAG)),
      TCGA_type = dplyr::case_when(
        
        str_detect(DIAG, "肺腺癌") ~ "LUAD",
        str_detect(DIAG, "肺鳞癌|肺鳞状") ~ "LUSC",
        str_detect(DIAG, "小细胞肺") ~ "SCLC_nonTCGA",
        str_detect(DIAG, "肺|支气管") ~ "Lung_NOS",
        
        str_detect(DIAG, "右乳外下象限恶性肿瘤术后|左乳|右乳|乳腺|乳房") ~ "BRCA",
        
        str_detect(DIAG, "食管|食道") ~ "ESCA",
        str_detect(DIAG, "胃|贲门") ~ "STAD",
        str_detect(DIAG, "结肠|回盲") ~ "COAD",
        str_detect(DIAG, "直肠") ~ "READ",
        str_detect(DIAG, "阑尾") ~ "Appendix_CRC_like",
        str_detect(DIAG, "肛管|肛门") ~ "Anal_nonTCGA",
        str_detect(DIAG, "十二指肠|小肠|空肠|回肠") ~ "Small_intestine_nonTCGA",
        
        str_detect(DIAG, "肝细胞|肝癌|肝恶性|肝肿瘤|肝") ~ "LIHC",
        str_detect(DIAG, "胆管|胆囊|胆道|壶腹|胆") ~ "CHOL",
        str_detect(DIAG, "胰腺|胰") ~ "PAAD",
        
        str_detect(DIAG, "鼻咽") ~ "HNSC_Nasopharynx",
        str_detect(DIAG, "下咽|梨状窝|口咽|咽|喉|口腔|舌|牙龈|颊|唇|腭|口底|颈部|声门|扁桃体|声带") ~ "HNSC",
        str_detect(DIAG, "鼻腔|鼻窦|上颌窦|筛窦|额窦|蝶窦") ~ "HNSC_Sinonasal",
        str_detect(DIAG, "腮腺|颌下腺|下颌下腺|舌下腺|涎腺|唾液腺") ~ "Salivary_gland_nonTCGA",
        str_detect(DIAG, "甲状腺") ~ "THCA",
        
        str_detect(DIAG, "胶质母") ~ "GBM",
        str_detect(DIAG, "WHO ?3级|WHO III|间变|少突胶质|星形细胞|胶质瘤") ~ "LGG",
        str_detect(DIAG, "脑|颅内|脑膜|枕叶|颞叶|额叶|顶叶|小脑|颅底|颅") ~ "CNS_NOS",
        
        str_detect(DIAG, "前列腺") ~ "PRAD",
        str_detect(DIAG, "膀胱") ~ "BLCA",
        str_detect(DIAG, "肾透明") ~ "KIRC",
        str_detect(DIAG, "肾乳头") ~ "KIRP",
        str_detect(DIAG, "嫌色") ~ "KICH",
        str_detect(DIAG, "肾盂|输尿管") ~ "Upper_tract_urothelial_nonTCGA",
        str_detect(DIAG, "后尿道恶性肿瘤|尿道恶性肿瘤") ~ "Urethral_or_urothelial_nonTCGA",
        str_detect(DIAG, "肾") ~ "Kidney_NOS",
        str_detect(DIAG, "睾丸") ~ "TGCT",
        str_detect(DIAG, "阴茎") ~ "Penile_nonTCGA",
        
        str_detect(DIAG, "卵巢") ~ "OV",
        str_detect(DIAG, "输卵管") ~ "OV_Fallopian_tube",
        str_detect(DIAG, "宫颈|子宫颈") ~ "CESC",
        str_detect(DIAG, "子宫内膜|内膜") ~ "UCEC",
        str_detect(DIAG, "子宫肉瘤") ~ "UCS",
        str_detect(DIAG, "子宫") ~ "Uterus_NOS",
        str_detect(DIAG, "外阴|阴道") ~ "Gynecologic_NOS",
        
        str_detect(DIAG, "肿瘤性病理性骨折|颈椎肿瘤性病理性骨折|胸椎恶性肿瘤|多发骨继发|骨继发|脊柱肿瘤|颈椎|胸椎|腰椎") ~ 
          "Bone_metastasis_or_bone_tumor_NOS",
        str_detect(DIAG, "骨肉瘤|软骨肉瘤|尤文|骨恶性|骨肿瘤") ~ "SARC_Bone",
        str_detect(DIAG, "软组织|肉瘤|脂肪肉瘤|平滑肌肉瘤|横纹肌肉瘤|滑膜肉瘤|纤维肉瘤") ~ "SARC",
        str_detect(DIAG, "下肢|上肢|右下肢|左下肢|右上肢|左上肢|大腿|小腿|足|手臂|前臂") ~ 
          "SARC_or_Bone_NOS",
        
        str_detect(DIAG, "胸膜|间皮瘤") ~ "MESO",
        str_detect(DIAG, "胸腺") ~ "THYM",
        str_detect(DIAG, "纵膈|纵隔") ~ "Mediastinal_nonTCGA",
        str_detect(DIAG, "胸部恶性肿瘤") ~ "Thoracic_NOS",
        
        str_detect(DIAG, "弥漫大B|DLBCL") ~ "DLBC",
        str_detect(DIAG, "淋巴|霍奇金|非霍奇金") ~ "Lymphoma_NOS",
        str_detect(DIAG, "急性髓系|AML|白血病") ~ "LAML",
        str_detect(DIAG, "骨髓瘤|浆细胞") ~ "Myeloma_nonTCGA",
        
        str_detect(DIAG, "黑色素") ~ "SKCM",
        str_detect(DIAG, "皮肤") ~ "Skin_NOS",
        
        str_detect(DIAG, "神经内分泌") ~ "Neuroendocrine_nonTCGA",
        
        str_detect(DIAG, "恶性肿瘤复发|肿瘤复发") ~ "Recurrence_NOS",
        str_detect(DIAG, "多发骨继发|骨继发|继发|转移") ~ "Metastasis_NOS",
        str_detect(DIAG, "原发灶不明|来源不明|不明原发") ~ "CUP",
        
        str_detect(DIAG, "随诊检查|随访|复查") ~ "Malignant_NOS_Followup",
        str_detect(DIAG, "恶性肿瘤术后恢复期|术后恢复期") ~ "Malignant_NOS_Postoperative",
        str_detect(DIAG, "放射治疗|放疗|化学治疗|化疗|免疫治疗|靶向治疗|介入治疗|支持治疗|维持治疗|中医治疗|联合治疗|灌注治疗|同位素治疗") ~ 
          "Malignant_NOS_Treatment",
        
        str_detect(DIAG, "胆脂瘤") ~ "Benign_or_non_malignant",
        
        str_detect(DIAG, "恶性肿瘤") ~ "Malignant_NOS",
        str_detect(DIAG, "腹腔|腹膜癌|腹膜|盆腔") ~ "Abdominal_NOS",
        
        TRUE ~ "Other/Unclassified"
      )
    )
  
  nos_types <- c(
    "Malignant_NOS_Treatment",
    "Malignant_NOS_Postoperative",
    "Malignant_NOS_Followup",
    "Malignant_NOS",
    "Recurrence_NOS",
    "Metastasis_NOS",
    "CUP",
    "Other/Unclassified",
    "Abdominal_NOS"
  )
  
  patient_tcga <- df1 %>%
    dplyr::filter(
      !is.na(ID),
      !is.na(TCGA_type),
      !TCGA_type %in% nos_types,
      TCGA_type != "Benign_or_non_malignant"
    ) %>%
    dplyr::group_by(ID) %>%
    dplyr::summarise(
      TCGA_type_patient = dplyr::first(TCGA_type),
      .groups = "drop"
    )
  
  df2 <- df1 %>%
    dplyr::left_join(patient_tcga, by = "ID") %>%
    dplyr::mutate(
      TCGA_type_final = dplyr::case_when(
        TCGA_type %in% nos_types & !is.na(TCGA_type_patient) ~ TCGA_type_patient,
        TRUE ~ TCGA_type
      )
    )
  
  df3 <- df2 %>%
    dplyr::mutate(
      TCGA_group_final = dplyr::case_when(
        
        TCGA_type_final %in% c("LUAD", "LUSC", "Lung_NOS", "SCLC_nonTCGA") ~ "Lung",
        TCGA_type_final %in% c("BRCA") ~ "Breast",
        TCGA_type_final %in% c("ESCA") ~ "Esophageal",
        TCGA_type_final %in% c("STAD") ~ "Gastric/Cardia",
        
        TCGA_type_final %in% c("COAD", "READ", "Appendix_CRC_like", "Anal_nonTCGA") ~ 
          "Colorectal/Anal",
        TCGA_type_final %in% c("Small_intestine_nonTCGA") ~ "Small intestine",
        
        TCGA_type_final %in% c("LIHC", "CHOL") ~ "Hepatobiliary",
        TCGA_type_final %in% c("PAAD") ~ "Pancreatic",
        
        TCGA_type_final %in% c(
          "HNSC", 
          "HNSC_Nasopharynx", 
          "HNSC_Sinonasal", 
          "Salivary_gland_nonTCGA", 
          "THCA"
        ) ~ "Head and neck",
        
        TCGA_type_final %in% c("GBM", "LGG", "CNS_NOS") ~ "CNS",
        
        TCGA_type_final %in% c(
          "PRAD", "BLCA", "KIRC", "KIRP", "KICH", "Kidney_NOS",
          "Upper_tract_urothelial_nonTCGA",
          "Urethral_or_urothelial_nonTCGA",
          "TGCT", "Penile_nonTCGA"
        ) ~ "Genitourinary",
        
        TCGA_type_final %in% c(
          "OV", "OV_Fallopian_tube", "Peritoneal_carcinoma",
          "CESC", "UCEC", "UCS", "Uterus_NOS", "Gynecologic_NOS"
        ) ~ "Gynecologic",
        
        TCGA_type_final %in% c(
          "SARC", "SARC_Bone", "SARC_or_Bone_NOS",
          "Bone_metastasis_or_bone_tumor_NOS"
        ) ~ "Sarcoma/Bone",
        
        TCGA_type_final %in% c("MESO", "THYM", "Mediastinal_nonTCGA", "Thoracic_NOS") ~ 
          "Thoracic non-lung",
        
        TCGA_type_final %in% c("DLBC", "Lymphoma_NOS", "LAML", "Myeloma_nonTCGA") ~ 
          "Hematologic",
        
        TCGA_type_final %in% c("SKCM", "Skin_NOS") ~ "Skin/Melanoma",
        TCGA_type_final %in% c("Neuroendocrine_nonTCGA") ~ "Neuroendocrine",
        
        TCGA_type_final %in% c("Malignant_NOS_Treatment") ~ "Malignant NOS treatment",
        TCGA_type_final %in% c("Malignant_NOS_Postoperative") ~ "Malignant NOS postoperative",
        TCGA_type_final %in% c("Malignant_NOS_Followup") ~ "Malignant NOS follow-up",
        TCGA_type_final %in% c("Malignant_NOS") ~ "Malignant NOS",
        TCGA_type_final %in% c("Recurrence_NOS") ~ "Recurrence NOS",
        TCGA_type_final %in% c("Metastasis_NOS", "CUP", "Abdominal_NOS") ~ 
          "Metastatic/Unknown primary",
        
        TCGA_type_final %in% c("Benign_or_non_malignant") ~ "Benign/Non-malignant",
        
        TRUE ~ "Other/Unclassified"
      )
    )
  
  df4 <- df3 %>%
    dplyr::mutate(
      TCGA_group_merged = dplyr::case_when(
        
        TCGA_group_final == "Lung" ~ "Lung",
        TCGA_group_final == "Breast" ~ "Breast",
        TCGA_group_final == "Hepatobiliary" ~ "Hepatobiliary",
        TCGA_group_final == "Esophageal" ~ "Esophageal",
        TCGA_group_final == "Gastric/Cardia" ~ "Gastric/Cardia",
        TCGA_group_final == "Pancreatic" ~ "Pancreatic",
        TCGA_group_final == "Head and neck" ~ "Head and neck",
        TCGA_group_final == "Genitourinary" ~ "Genitourinary",
        TCGA_group_final == "Gynecologic" ~ "Gynecologic",
        TCGA_group_final == "Sarcoma/Bone" ~ "Sarcoma/Bone",
        TCGA_group_final == "Thoracic non-lung" ~ "Thoracic non-lung",
        TCGA_group_final == "CNS" ~ "CNS",
        TCGA_group_final == "Hematologic" ~ "Hematologic",
        
        TCGA_group_final %in% c("Colorectal/Anal", "Small intestine") ~ 
          "Colorectal/Intestinal",
        
        str_detect(TCGA_group_final, "NOS|Unknown|Unclassified|Recurrence|Malignant") ~ 
          "Other/Unclassified",
        
        TCGA_group_final %in% c("Skin/Melanoma") ~ "Other/Unclassified",
        TCGA_group_final %in% c("Neuroendocrine") ~ "Other/Unclassified",
        
        TCGA_group_final %in% c("Benign/Non-malignant") ~ "Benign/Non-malignant",
        
        TRUE ~ "Other/Unclassified"
      )
    )
  
  df4
}

DIA3_4 <- classify_cancer_group(DIA_all)

stopifnot("TCGA_type" %in% names(DIA3_4))
stopifnot("TCGA_type_final" %in% names(DIA3_4))
stopifnot("TCGA_group_final" %in% names(DIA3_4))
stopifnot("TCGA_group_merged" %in% names(DIA3_4))

cat("\n[3] DIA3_4 dimensions after cancer classification:\n")
print(dim(DIA3_4))


# =========================================================
# 9. Primary cancer group per patient
# =========================================================

patient_primary_group <- DIA3_4 %>%
  dplyr::filter(
    !is.na(ID),
    !is.na(TCGA_group_merged),
    TCGA_group_merged != "Benign/Non-malignant"
  ) %>%
  dplyr::mutate(ID = as.character(ID)) %>%
  dplyr::group_by(ID, TCGA_group_merged) %>%
  dplyr::summarise(
    N_records_group = n(),
    .groups = "drop"
  ) %>%
  dplyr::arrange(ID, desc(N_records_group)) %>%
  dplyr::group_by(ID) %>%
  dplyr::slice(1) %>%
  dplyr::ungroup() %>%
  dplyr::select(
    ID,
    Primary_cancer_group = TCGA_group_merged,
    N_records_group
  )

group_order_primary <- patient_primary_group %>%
  dplyr::count(Primary_cancer_group, sort = TRUE) %>%
  dplyr::pull(Primary_cancer_group)

patient_group_counts <- patient_primary_group %>%
  dplyr::count(Primary_cancer_group, name = "N_patients", sort = TRUE) %>%
  dplyr::mutate(Percent = 100 * N_patients / sum(N_patients))

cat("\n[4] Primary cancer group summary:\n")
print(patient_group_counts, n = 100, width = Inf)


# =========================================================
# 10. BMI from height/weight file
# =========================================================

DEM_patient_summary <- DEM1 %>%
  dplyr::select(c(3:8, 10:11)) %>%
  setNames(c("Gender", "Age", "ID", "IPID", "PID", "DIAG", "HEIGHT", "WEIGHT")) %>%
  dplyr::mutate(
    ID = as.character(ID),
    HEIGHT = suppressWarnings(as.numeric(HEIGHT)),
    WEIGHT = suppressWarnings(as.numeric(WEIGHT))
  ) %>%
  dplyr::filter(
    !is.na(ID),
    !is.na(HEIGHT),
    !is.na(WEIGHT),
    HEIGHT > 50,
    HEIGHT < 230,
    WEIGHT > 20,
    WEIGHT < 250
  ) %>%
  dplyr::group_by(ID) %>%
  dplyr::summarise(
    N_height_weight_records = n(),
    HEIGHT_median = median(HEIGHT, na.rm = TRUE),
    WEIGHT_median = median(WEIGHT, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  dplyr::mutate(
    HEIGHT_m = HEIGHT_median / 100,
    BMI = WEIGHT_median / (HEIGHT_m ^ 2),
    BMI_category = dplyr::case_when(
      is.na(BMI) ~ NA_character_,
      BMI < 18.5 ~ "Underweight",
      BMI >= 18.5 & BMI < 24 ~ "Normal",
      BMI >= 24 & BMI < 28 ~ "Overweight",
      BMI >= 28 ~ "Obese",
      TRUE ~ NA_character_
    )
  )


# =========================================================
# 11. Recorded treatment exposure variables
# =========================================================
# These variables indicate observed institutional records of
# chemotherapy, immunotherapy, or radiotherapy in the available EHR.
# They do not distinguish treatment line, intent, regimen, dose,
# completion status, or treatment outside the institution.

Drug_all <- dplyr::bind_rows(
  Drug1 %>%
    dplyr::select(c(5:8, 10:12)) %>%
    setNames(c("ID", "ORDER_SN", "IPID", "PID", "ORDER_TYPE", "ORDER_CODE", "ORDER_CONTENT")),
  Drug2 %>%
    dplyr::select(c(5:8, 10:12)) %>%
    setNames(c("ID", "ORDER_SN", "IPID", "PID", "ORDER_TYPE", "ORDER_CODE", "ORDER_CONTENT"))
) %>%
  dplyr::mutate(
    ID = as.character(ID),
    ORDER_TYPE = as.character(ORDER_TYPE),
    ORDER_CONTENT = as.character(ORDER_CONTENT)
  ) %>%
  dplyr::filter(!is.na(ID), !is.na(ORDER_CONTENT), ORDER_CONTENT != "")

chemo_keywords <- c(
  "紫杉醇", "多西他赛", "白蛋白结合型紫杉醇", "顺铂", "卡铂", "奈达铂", "奥沙利铂",
  "吉西他滨", "培美曲塞", "依托泊苷", "伊立替康", "拓扑替康", "长春瑞滨", "长春新碱",
  "环磷酰胺", "异环磷酰胺", "阿霉素", "表阿霉素", "吡柔比星", "米托蒽醌",
  "氟尿嘧啶", "卡培他滨", "替吉奥", "阿糖胞苷", "甲氨蝶呤", "羟基脲",
  "硼替佐米", "来那度胺", "沙利度胺", "地西他滨", "阿扎胞苷",
  "伊马替尼", "吉非替尼", "厄洛替尼", "奥希替尼", "克唑替尼", "阿来替尼",
  "索拉非尼", "舒尼替尼", "阿帕替尼", "安罗替尼", "仑伐替尼"
)

immuno_keywords <- c(
  "信迪利单抗", "帕博利珠单抗", "纳武利尤单抗", "特瑞普利单抗", "卡瑞利珠单抗",
  "替雷利珠单抗", "度伐利尤单抗", "阿替利珠单抗", "伊匹木单抗", "普雷利珠单抗",
  "PD-1", "PD-L1", "CTLA-4"
)

radiotherapy_keywords <- c(
  "放疗", "放射治疗", "γ刀", "伽马刀", "X刀", "射波刀", "托姆刀",
  "调强放疗", "三维适形", "质子治疗", "重离子治疗"
)

patient_treatment_summary <- Drug_all %>%
  dplyr::mutate(
    is_chemo = ORDER_TYPE %in% c("XY", "ZCY", "ZT") &
      stringr::str_detect(ORDER_CONTENT, paste(chemo_keywords, collapse = "|")),
    is_immuno = ORDER_TYPE %in% c("XY", "ZCY", "ZT") &
      stringr::str_detect(ORDER_CONTENT, paste(immuno_keywords, collapse = "|")),
    is_radiotherapy = ORDER_TYPE %in% c("CZ", "JC", "ZT") &
      stringr::str_detect(ORDER_CONTENT, paste(radiotherapy_keywords, collapse = "|"))
  ) %>%
  dplyr::group_by(ID) %>%
  dplyr::summarise(
    received_chemo = any(is_chemo, na.rm = TRUE),
    received_immuno = any(is_immuno, na.rm = TRUE),
    received_radiotherapy = any(is_radiotherapy, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  dplyr::mutate(
    Treatment_category = dplyr::case_when(
      received_chemo & received_immuno & received_radiotherapy ~ "Chemo + Immuno + Radiotherapy",
      received_chemo & received_immuno & !received_radiotherapy ~ "Chemo + Immuno",
      received_chemo & !received_immuno & received_radiotherapy ~ "Chemo + Radiotherapy",
      !received_chemo & received_immuno & received_radiotherapy ~ "Immuno + Radiotherapy",
      received_chemo & !received_immuno & !received_radiotherapy ~ "Chemotherapy only",
      !received_chemo & received_immuno & !received_radiotherapy ~ "Immunotherapy only",
      !received_chemo & !received_immuno & received_radiotherapy ~ "Radiotherapy only",
      TRUE ~ "No observed institutional record of chemotherapy, immunotherapy, or radiotherapy"
    )
  )


# =========================================================
# 12. Patient-level clinical table
# =========================================================

table1_patient_data <- PAT1_demo %>%
  dplyr::left_join(patient_primary_group, by = "ID") %>%
  dplyr::left_join(DEM_patient_summary, by = "ID") %>%
  dplyr::left_join(patient_treatment_summary, by = "ID") %>%
  dplyr::mutate(
    Primary_cancer_group = tidyr::replace_na(Primary_cancer_group, "Unknown"),
    received_chemo = tidyr::replace_na(received_chemo, FALSE),
    received_immuno = tidyr::replace_na(received_immuno, FALSE),
    received_radiotherapy = tidyr::replace_na(received_radiotherapy, FALSE),
    Treatment_category = tidyr::replace_na(
      Treatment_category,
      "No observed institutional record of chemotherapy, immunotherapy, or radiotherapy"
    )
  )


# =========================================================
# 13. Laboratory field cleaning
# Note:
#   Object names containing "0_24m" are retained for consistency with
#   earlier analysis objects. Explicit baseline-aligned 0-24 month
#   filtering is applied in Part 2 after deriving each patient's
#   laboratory baseline.
# =========================================================

lab_clean_0_24m <- DIA3_4 %>%
  dplyr::mutate(
    ID = as.character(ID),
    NAME_raw = as.character(NAME),
    CNNAME_raw = as.character(CNNAME),
    Unit_raw = as.character(Unit),
    DV_raw = as.character(DV),
    SAMPLE_raw = as.character(SAMPLE),
    TIME_raw = as.character(TIME),
    
    NAME_clean = clean_text(NAME_raw),
    NAME_upper = clean_name_upper(NAME_raw),
    CNNAME_clean = clean_text(CNNAME_raw),
    Unit_clean = clean_text(Unit_raw),
    Unit_std0 = clean_unit(Unit_raw),
    
    lab_value_num = parse_lab_numeric(DV_raw),
    lab_time = parse_lab_time_safe(TIME_raw)
  )


# =========================================================
# 14. Standardize laboratory names
# =========================================================

lab_mapped_0_24m <- lab_clean_0_24m %>%
  dplyr::mutate(
    lab_std = dplyr::case_when(
      
      str_detect(CNNAME_clean, "降钙素原") ~ "Procalcitonin",
      str_detect(CNNAME_clean, "血小板压积") ~ "Plateletcrit",
      
      NAME_upper == "WBC" & str_detect(CNNAME_clean, "白细胞") &
        !str_detect(CNNAME_clean, "尿|脑脊液|胸水|腹水|浆膜腔") ~ "WBC",
      
      NAME_upper == "RBC" & str_detect(CNNAME_clean, "红细胞") &
        !str_detect(CNNAME_clean, "尿|脑脊液|胸水|腹水|浆膜腔") ~ "RBC",
      
      NAME_upper %in% c("HGB", "HB") & str_detect(CNNAME_clean, "血红蛋白") &
        !str_detect(CNNAME_clean, "糖化|平均|网织|抗碱|果糖|MCH|MCHC") ~ "Hemoglobin",
      
      NAME_upper == "HCT" & str_detect(CNNAME_clean, "红细胞压积|红细胞比积|血细胞比容") ~ "Hematocrit",
      
      NAME_upper %in% c("PLT", "PLT-I", "PLT-O") & str_detect(CNNAME_clean, "血小板") &
        !str_detect(CNNAME_clean, "压积|体积|分布|聚集|功能|免疫|粘附") ~ "Platelet",
      
      NAME_upper == "MPV" & str_detect(CNNAME_clean, "平均血小板体积") ~ "MPV",
      NAME_upper == "PDW" & str_detect(CNNAME_clean, "血小板.*分布宽度|血小板体积分布宽度") ~ "PDW",
      
      NAME_upper %in% c("NEU#", "NE#", "NEUT#") | str_detect(CNNAME_clean, "中性粒细胞绝对值") ~ "Neutrophil_abs",
      NAME_upper %in% c("NEU%", "NE%", "NEUT%") | str_detect(CNNAME_clean, "中性粒细胞百分比") ~ "Neutrophil_pct",
      NAME_upper %in% c("LYM#", "LY#", "LYMPH#") | str_detect(CNNAME_clean, "淋巴细胞绝对值") ~ "Lymphocyte_abs",
      NAME_upper %in% c("LYM%", "LY%", "LYMPH%") | str_detect(CNNAME_clean, "淋巴细胞百分比") ~ "Lymphocyte_pct",
      NAME_upper %in% c("MONO#", "MO#") | str_detect(CNNAME_clean, "单核细胞绝对值") ~ "Monocyte_abs",
      NAME_upper %in% c("MONO%", "MO%", "DH%") | str_detect(CNNAME_clean, "单核细胞百分比") ~ "Monocyte_pct",
      
      NAME_upper == "ALT" & str_detect(CNNAME_clean, "丙氨酸|谷丙") ~ "ALT",
      NAME_upper == "AST" & str_detect(CNNAME_clean, "天门冬|天冬|谷草") ~ "AST",
      NAME_upper == "ALP" & str_detect(CNNAME_clean, "碱性磷酸") ~ "ALP",
      NAME_upper %in% c("GGT", "Γ-GT", "Υ-GT", "R-GT", "γ-GT") | str_detect(CNNAME_clean, "谷氨酰|转肽酶") ~ "GGT",
      NAME_upper %in% c("TBIL", "TB", "TBIL.") | str_detect(CNNAME_clean, "总胆红素") ~ "Total_bilirubin",
      NAME_upper %in% c("DBIL", "CBIL", "DB", "DBIL.") | str_detect(CNNAME_clean, "直接胆红素") ~ "Direct_bilirubin",
      NAME_upper %in% c("IBIL", "IB", "IBIL.") | str_detect(CNNAME_clean, "间接胆红素") ~ "Indirect_bilirubin",
      
      NAME_upper %in% c("ALB", "ALB.") & str_detect(CNNAME_clean, "白蛋白") &
        !str_detect(CNNAME_clean, "尿|微量|前白蛋白|球蛋白|白蛋白/球蛋白|白蛋白肌酐") ~ "Albumin",
      
      NAME_upper == "PA" & str_detect(CNNAME_clean, "前白蛋白") ~ "Prealbumin",
      
      NAME_upper %in% c("CR", "CREA", "CRE", "CREATININE") |
        (str_detect(CNNAME_clean, "肌酐") & !str_detect(CNNAME_clean, "尿|比值|白蛋白|蛋白")) ~ "Creatinine",
      
      NAME_upper %in% c("UREA", "BUN", "UREA-N") | str_detect(CNNAME_clean, "尿素|尿素氮") ~ "Urea",
      NAME_upper %in% c("UA", "URIC", "URICACID") | str_detect(CNNAME_clean, "尿酸") ~ "Uric_acid",
      NAME_upper %in% c("NA", "NA+") | str_detect(CNNAME_clean, "^钠|钠离子") ~ "Sodium",
      NAME_upper %in% c("K", "K+") & str_detect(CNNAME_clean, "^钾|钾离子") ~ "Potassium",
      NAME_upper %in% c("CL", "CL-") | str_detect(CNNAME_clean, "^氯|氯离子") ~ "Chloride",
      NAME_upper %in% c("CA", "CA2+") & str_detect(CNNAME_clean, "^钙|钙离子") ~ "Calcium",
      NAME_upper == "LDH" | str_detect(CNNAME_clean, "乳酸脱氢酶") ~ "LDH",
      
      NAME_upper == "PT" & str_detect(CNNAME_clean, "凝血酶原时间") ~ "PT",
      NAME_upper %in% c("PT-INR", "INR") | str_detect(CNNAME_clean, "国际标准化比值") ~ "INR",
      NAME_upper == "APTT" | str_detect(CNNAME_clean, "活化部分凝血活酶时间") ~ "APTT",
      NAME_upper %in% c("FIB", "FBG") & str_detect(CNNAME_clean, "纤维蛋白原") &
        !str_detect(CNNAME_clean, "降解产物|FDP|功能") ~ "Fibrinogen",
      NAME_upper %in% c("D-D", "D-DIMER", "DD") | str_detect(CNNAME_clean, "D-二聚体|D二聚体") ~ "D_dimer",
      NAME_upper == "FDP" | str_detect(CNNAME_clean, "纤维蛋白原降解产物") ~ "FDP",
      
      NAME_upper %in% c("CRP", "HSCRP") | str_detect(CNNAME_clean, "C反应蛋白|超敏C反应蛋白|高敏C反应蛋白") ~ "CRP",
      NAME_upper %in% c("IL-6", "IL6") | str_detect(CNNAME_clean, "白细胞介素-6|白介素6") ~ "IL6",
      
      NAME_upper == "AFP" & str_detect(CNNAME_clean, "甲胎蛋白") & !str_detect(CNNAME_clean, "异质体|比率") ~ "AFP",
      NAME_upper == "CEA" & str_detect(CNNAME_clean, "癌胚抗原") ~ "CEA",
      NAME_upper == "CA125" | str_detect(CNNAME_clean, "CA-?125|糖类抗原125") ~ "CA125",
      NAME_upper == "CA199" | str_detect(CNNAME_clean, "CA19.?9|CA199|糖类抗原19") ~ "CA199",
      NAME_upper == "CA153" | str_detect(CNNAME_clean, "CA15.?3|CA153") ~ "CA153",
      NAME_upper == "CA724" | str_detect(CNNAME_clean, "CA72.?4|CA724") ~ "CA724",
      NAME_upper %in% c("CYFRA21-1", "CYFRA211", "CYFRA") | str_detect(CNNAME_clean, "细胞角蛋白19片段") ~ "CYFRA21_1",
      NAME_upper == "NSE" & str_detect(CNNAME_clean, "神经元特异性") ~ "NSE",
      NAME_upper %in% c("SCC", "SCCA") | str_detect(CNNAME_clean, "鳞状细胞癌相关抗原|鳞状上皮细胞癌抗原|磷癌相关抗原") ~ "SCC",
      NAME_upper %in% c("TPSA", "PSA") | str_detect(CNNAME_clean, "总前列腺特异性抗原") ~ "Total_PSA",
      NAME_upper %in% c("FPSA", "FREE-PSA", "F-PSA") | str_detect(CNNAME_clean, "游离前列腺特异") ~ "Free_PSA",
      NAME_upper == "HE4" | str_detect(CNNAME_clean, "人附睾蛋白4|附睾分泌蛋白") ~ "HE4",
      
      TRUE ~ NA_character_
    )
  ) %>%
  dplyr::filter(!is.na(lab_std))


# =========================================================
# 15. Unit standardization
# =========================================================

key_labs_0_24m_long2 <- lab_mapped_0_24m %>%
  dplyr::mutate(
    lab_value_std = lab_value_num,
    lab_unit_std = dplyr::case_when(
      lab_std %in% c("WBC", "Platelet", "Neutrophil_abs", "Lymphocyte_abs", "Monocyte_abs") &
        Unit_std0 %in% c("10^9/l", "g/l") ~ "10^9/L",
      lab_std == "RBC" & Unit_std0 %in% c("10^12/l", "t/l") ~ "10^12/L",
      lab_std == "Hemoglobin" & Unit_std0 == "g/l" ~ "g/L",
      lab_std %in% c("Hematocrit", "Plateletcrit", "Neutrophil_pct", "Lymphocyte_pct", "Monocyte_pct", "PDW") &
        Unit_std0 == "%" ~ "%",
      lab_std == "MPV" & Unit_std0 == "fl" ~ "fL",
      lab_std %in% c("ALT", "AST", "ALP", "GGT", "LDH") & Unit_std0 %in% c("u/l", "iu/l") ~ "U/L",
      lab_std == "Albumin" & Unit_std0 == "g/l" ~ "g/L",
      lab_std == "Prealbumin" & Unit_std0 == "mg/l" ~ "mg/L",
      lab_std %in% c("Creatinine", "Total_bilirubin", "Direct_bilirubin", "Indirect_bilirubin", "Uric_acid") &
        Unit_std0 == "umol/l" ~ "umol/L",
      lab_std %in% c("Urea", "Sodium", "Potassium", "Chloride", "Calcium") &
        Unit_std0 == "mmol/l" ~ "mmol/L",
      lab_std %in% c("PT", "APTT") & Unit_std0 == "s" ~ "s",
      lab_std == "INR" ~ "ratio",
      lab_std == "Fibrinogen" & Unit_std0 == "g/l" ~ "g/L",
      lab_std %in% c("D_dimer", "FDP", "CRP") & Unit_std0 == "mg/l" ~ "mg/L",
      lab_std == "IL6" & Unit_std0 == "pg/ml" ~ "pg/mL",
      lab_std == "Procalcitonin" & Unit_std0 == "ng/ml" ~ "ng/mL",
      lab_std %in% c("AFP", "CEA", "NSE", "SCC", "Total_PSA", "Free_PSA", "CYFRA21_1") &
        Unit_std0 %in% c("ng/ml", "ug/l") ~ "ng/mL",
      lab_std %in% c("CA125", "CA199", "CA153", "CA724") &
        Unit_std0 %in% c("u/ml", "ku/l") ~ "U/mL",
      lab_std == "HE4" & Unit_std0 == "pmol/l" ~ "pmol/L",
      TRUE ~ NA_character_
    )
  )


# =========================================================
# 16. Clean longitudinal laboratory dataset v2
# =========================================================

cbc_labs <- c(
  "WBC", "RBC", "Hemoglobin", "Hematocrit", "Platelet", "Plateletcrit",
  "MPV", "PDW", "Neutrophil_abs", "Neutrophil_pct",
  "Lymphocyte_abs", "Lymphocyte_pct", "Monocyte_abs", "Monocyte_pct"
)

biochem_labs <- c(
  "ALT", "AST", "ALP", "GGT", "Total_bilirubin", "Direct_bilirubin",
  "Indirect_bilirubin", "Albumin", "Prealbumin", "Creatinine", "Urea",
  "Uric_acid", "Sodium", "Potassium", "Chloride", "Calcium", "LDH"
)

coag_labs <- c("PT", "INR", "APTT", "Fibrinogen", "D_dimer", "FDP")
inflammation_labs <- c("CRP", "Procalcitonin", "IL6")

tumor_marker_labs <- c(
  "AFP", "CEA", "CA125", "CA199", "CA153", "CA724",
  "CYFRA21_1", "NSE", "SCC", "Total_PSA", "Free_PSA", "HE4"
)

key_labs_0_24m_clean_v2 <- key_labs_0_24m_long2 %>%
  dplyr::mutate(
    lab_domain_clean = dplyr::case_when(
      lab_std %in% cbc_labs ~ "CBC",
      lab_std %in% biochem_labs ~ "Biochemistry",
      lab_std %in% coag_labs ~ "Coagulation",
      lab_std %in% inflammation_labs ~ "Inflammation",
      lab_std %in% tumor_marker_labs ~ "Tumor_marker",
      TRUE ~ "Other"
    ),
    sample_allowed = dplyr::case_when(
      lab_domain_clean == "CBC" & SAMPLE == "Whole_blood" ~ TRUE,
      lab_domain_clean == "Biochemistry" & SAMPLE %in% c("Serum", "Plasma") ~ TRUE,
      lab_domain_clean == "Coagulation" & SAMPLE == "Plasma" ~ TRUE,
      lab_domain_clean == "Inflammation" & SAMPLE %in% c("Serum", "Plasma", "Whole_blood") ~ TRUE,
      lab_domain_clean == "Tumor_marker" & SAMPLE %in% c("Serum", "Plasma") ~ TRUE,
      TRUE ~ FALSE
    ),
    unit_allowed = dplyr::case_when(
      lab_std %in% c("WBC", "Platelet", "Neutrophil_abs", "Lymphocyte_abs", "Monocyte_abs") & lab_unit_std == "10^9/L" ~ TRUE,
      lab_std == "RBC" & lab_unit_std == "10^12/L" ~ TRUE,
      lab_std == "Hemoglobin" & lab_unit_std == "g/L" ~ TRUE,
      lab_std == "Hematocrit" & (lab_unit_std == "%" | is.na(lab_unit_std)) ~ TRUE,
      lab_std %in% c("Plateletcrit", "Neutrophil_pct", "Lymphocyte_pct", "Monocyte_pct", "PDW") & lab_unit_std == "%" ~ TRUE,
      lab_std == "MPV" & lab_unit_std == "fL" ~ TRUE,
      lab_std %in% c("ALT", "AST", "ALP", "GGT", "LDH") & lab_unit_std == "U/L" ~ TRUE,
      lab_std == "Albumin" & lab_unit_std == "g/L" ~ TRUE,
      lab_std == "Prealbumin" & lab_unit_std == "mg/L" ~ TRUE,
      lab_std %in% c("Creatinine", "Total_bilirubin", "Direct_bilirubin", "Indirect_bilirubin", "Uric_acid") & lab_unit_std == "umol/L" ~ TRUE,
      lab_std %in% c("Urea", "Sodium", "Potassium", "Chloride", "Calcium") & lab_unit_std == "mmol/L" ~ TRUE,
      lab_std %in% c("PT", "APTT") & lab_unit_std == "s" ~ TRUE,
      lab_std == "INR" & lab_unit_std == "ratio" ~ TRUE,
      lab_std == "Fibrinogen" & lab_unit_std == "g/L" ~ TRUE,
      lab_std %in% c("D_dimer", "FDP", "CRP") & lab_unit_std == "mg/L" ~ TRUE,
      lab_std == "Procalcitonin" & lab_unit_std == "ng/mL" ~ TRUE,
      lab_std == "IL6" & lab_unit_std == "pg/mL" ~ TRUE,
      lab_std %in% c("AFP", "CEA", "NSE", "SCC", "Total_PSA", "Free_PSA", "CYFRA21_1") & lab_unit_std == "ng/mL" ~ TRUE,
      lab_std %in% c("CA125", "CA199", "CA153", "CA724") & lab_unit_std == "U/mL" ~ TRUE,
      lab_std == "HE4" & lab_unit_std == "pmol/L" ~ TRUE,
      TRUE ~ FALSE
    ),
    lab_value_clean = dplyr::case_when(
      lab_std == "Hematocrit" & lab_value_std > 1 & lab_value_std <= 100 ~ lab_value_std / 100,
      TRUE ~ lab_value_std
    ),
    value_allowed = dplyr::case_when(
      is.na(lab_value_clean) ~ FALSE,
      lab_std == "WBC" & dplyr::between(lab_value_clean, 0, 500) ~ TRUE,
      lab_std == "RBC" & dplyr::between(lab_value_clean, 0, 10) ~ TRUE,
      lab_std == "Hemoglobin" & dplyr::between(lab_value_clean, 0, 250) ~ TRUE,
      lab_std == "Hematocrit" & dplyr::between(lab_value_clean, 0, 1) ~ TRUE,
      lab_std == "Platelet" & dplyr::between(lab_value_clean, 0, 2000) ~ TRUE,
      lab_std == "Plateletcrit" & dplyr::between(lab_value_clean, 0, 2) ~ TRUE,
      lab_std == "MPV" & dplyr::between(lab_value_clean, 0, 30) ~ TRUE,
      lab_std == "PDW" & dplyr::between(lab_value_clean, 0, 100) ~ TRUE,
      lab_std %in% c("Neutrophil_abs", "Lymphocyte_abs", "Monocyte_abs") & dplyr::between(lab_value_clean, 0, 200) ~ TRUE,
      lab_std %in% c("Neutrophil_pct", "Lymphocyte_pct", "Monocyte_pct") & dplyr::between(lab_value_clean, 0, 100) ~ TRUE,
      lab_std %in% c("ALT", "AST", "ALP", "GGT", "LDH") & dplyr::between(lab_value_clean, 0, 10000) ~ TRUE,
      lab_std %in% c("Total_bilirubin", "Direct_bilirubin", "Indirect_bilirubin") & dplyr::between(lab_value_clean, 0, 2000) ~ TRUE,
      lab_std == "Albumin" & dplyr::between(lab_value_clean, 0, 80) ~ TRUE,
      lab_std == "Prealbumin" & dplyr::between(lab_value_clean, 0, 1000) ~ TRUE,
      lab_std == "Creatinine" & dplyr::between(lab_value_clean, 0, 3000) ~ TRUE,
      lab_std == "Urea" & dplyr::between(lab_value_clean, 0, 100) ~ TRUE,
      lab_std == "Uric_acid" & dplyr::between(lab_value_clean, 0, 3000) ~ TRUE,
      lab_std %in% c("Sodium", "Potassium", "Chloride", "Calcium") & dplyr::between(lab_value_clean, 0, 250) ~ TRUE,
      lab_std %in% c("PT", "APTT") & dplyr::between(lab_value_clean, 0, 300) ~ TRUE,
      lab_std == "INR" & dplyr::between(lab_value_clean, 0, 20) ~ TRUE,
      lab_std == "Fibrinogen" & dplyr::between(lab_value_clean, 0, 30) ~ TRUE,
      lab_std %in% c("D_dimer", "FDP") & dplyr::between(lab_value_clean, 0, 1000) ~ TRUE,
      lab_std == "CRP" & dplyr::between(lab_value_clean, 0, 1000) ~ TRUE,
      lab_std == "Procalcitonin" & dplyr::between(lab_value_clean, 0, 500) ~ TRUE,
      lab_std == "IL6" & dplyr::between(lab_value_clean, 0, 100000) ~ TRUE,
      lab_std %in% tumor_marker_labs & lab_value_clean >= 0 ~ TRUE,
      TRUE ~ FALSE
    )
  ) %>%
  dplyr::filter(sample_allowed, unit_allowed, value_allowed) %>%
  dplyr::mutate(
    lab_value_final = lab_value_clean,
    lab_unit_final = dplyr::case_when(
      lab_std == "Hematocrit" ~ "proportion",
      TRUE ~ lab_unit_std
    )
  )

cat("\n[5] key_labs_0_24m_clean_v2 summary:\n")
print(
  key_labs_0_24m_clean_v2 %>%
    dplyr::summarise(
      N_records = n(),
      N_patients = dplyr::n_distinct(ID),
      N_groups = dplyr::n_distinct(TCGA_group_merged),
      N_markers_all = dplyr::n_distinct(lab_std)
    ),
  width = Inf
)


# =========================================================
# 17. Patient-level laboratory summaries
# =========================================================

clean_v2_labs_patient_summary <- key_labs_0_24m_clean_v2 %>%
  dplyr::arrange(ID, lab_std, lab_time) %>%
  dplyr::group_by(ID, lab_std) %>%
  dplyr::summarise(
    n_tests = n(),
    first_time = safe_first_nonmissing(lab_time),
    first_value = safe_first_nonmissing(lab_value_final),
    median_value = safe_median(lab_value_final),
    min_value = safe_min(lab_value_final),
    max_value = safe_max(lab_value_final),
    q1_value = safe_q1(lab_value_final),
    q3_value = safe_q3(lab_value_final),
    unit_final = safe_first_nonmissing(lab_unit_final),
    .groups = "drop"
  )

clean_v2_labs_patient_wide_median <- clean_v2_labs_patient_summary %>%
  dplyr::select(ID, lab_std, median_value) %>%
  tidyr::pivot_wider(
    names_from = lab_std,
    values_from = median_value,
    names_prefix = "clean_lab_median_"
  )

clean_v2_labs_patient_wide_first <- clean_v2_labs_patient_summary %>%
  dplyr::select(ID, lab_std, first_value) %>%
  tidyr::pivot_wider(
    names_from = lab_std,
    values_from = first_value,
    names_prefix = "clean_lab_first_"
  )

table1_patient_data_with_clean_labs_v2 <- table1_patient_data %>%
  dplyr::left_join(clean_v2_labs_patient_wide_median, by = "ID") %>%
  dplyr::left_join(clean_v2_labs_patient_wide_first, by = "ID")


# =========================================================
# 18. Derived conventional systemic indices
# =========================================================

analysis_patient_lab <- table1_patient_data_with_clean_labs_v2 %>%
  dplyr::mutate(
    ID = as.character(ID),
    
    NLR = clean_lab_median_Neutrophil_abs / clean_lab_median_Lymphocyte_abs,
    PLR = clean_lab_median_Platelet / clean_lab_median_Lymphocyte_abs,
    LMR = clean_lab_median_Lymphocyte_abs / clean_lab_median_Monocyte_abs,
    SII = clean_lab_median_Platelet * clean_lab_median_Neutrophil_abs / clean_lab_median_Lymphocyte_abs,
    dNLR = clean_lab_median_Neutrophil_abs /
      (clean_lab_median_WBC - clean_lab_median_Neutrophil_abs),
    
    # PNI uses albumin in g/L and absolute lymphocyte count in 10^9/L.
    PNI = clean_lab_median_Albumin + 5 * clean_lab_median_Lymphocyte_abs,
    
    CAR = clean_lab_median_CRP / clean_lab_median_Albumin,
    FAR = clean_lab_median_Fibrinogen / clean_lab_median_Albumin,
    
    log_CRP = log1p(clean_lab_median_CRP),
    log_Procalcitonin = log1p(clean_lab_median_Procalcitonin),
    log_IL6 = log1p(clean_lab_median_IL6),
    log_D_dimer = log1p(clean_lab_median_D_dimer),
    log_FDP = log1p(clean_lab_median_FDP),
    log_LDH = log1p(clean_lab_median_LDH),
    log_CEA = log1p(clean_lab_median_CEA),
    log_CA199 = log1p(clean_lab_median_CA199),
    log_AFP = log1p(clean_lab_median_AFP),
    log_CA125 = log1p(clean_lab_median_CA125),
    log_CA724 = log1p(clean_lab_median_CA724),
    log_SCC = log1p(clean_lab_median_SCC),
    log_NSE = log1p(clean_lab_median_NSE),
    log_CYFRA21_1 = log1p(clean_lab_median_CYFRA21_1)
  ) %>%
  dplyr::mutate(
    dplyr::across(
      c(
        NLR, PLR, LMR, SII, dNLR, PNI, CAR, FAR,
        log_CRP, log_Procalcitonin, log_IL6, log_D_dimer,
        log_FDP, log_LDH, log_CEA, log_CA199, log_AFP,
        log_CA125, log_CA724, log_SCC, log_NSE, log_CYFRA21_1
      ),
      ~ ifelse(is.infinite(.x) | is.nan(.x), NA_real_, .x)
    )
  )


# =========================================================
# 19. Original v2 systemic vulnerability modules
# =========================================================

analysis_patient_lab_modules_v2 <- analysis_patient_lab %>%
  dplyr::mutate(
    z_Hemoglobin = robust_z(clean_lab_median_Hemoglobin),
    z_Hematocrit = robust_z(clean_lab_median_Hematocrit),
    z_Albumin = robust_z(clean_lab_median_Albumin),
    z_PNI = robust_z(PNI),
    
    z_NLR = robust_z(NLR),
    z_PLR = robust_z(PLR),
    z_SII = robust_z(SII),
    
    z_CRP = robust_z(log_CRP),
    z_Procalcitonin = robust_z(log_Procalcitonin),
    z_IL6 = robust_z(log_IL6),
    
    z_D_dimer = robust_z(log_D_dimer),
    z_Fibrinogen = robust_z(clean_lab_median_Fibrinogen),
    
    z_LDH = robust_z(log_LDH)
  ) %>%
  dplyr::mutate(
    N_heme_markers = row_n_available(cbind(z_Hemoglobin, z_Hematocrit)),
    Hematopoietic_impairment_v2 = row_mean_min_n(cbind(-z_Hemoglobin, -z_Hematocrit), min_n = 1),
    
    N_cbc_inflammation_markers = row_n_available(cbind(z_NLR, z_PLR, z_SII)),
    CBC_inflammatory_burden_v2 = row_mean_min_n(cbind(z_NLR, z_PLR, z_SII), min_n = 2),
    
    N_acute_inflammation_markers = row_n_available(cbind(z_CRP, z_Procalcitonin, z_IL6)),
    Acute_inflammatory_burden_v2 = row_mean_min_n(cbind(z_CRP, z_Procalcitonin, z_IL6), min_n = 1),
    
    N_coagulation_markers = row_n_available(cbind(z_D_dimer, z_Fibrinogen)),
    Coagulation_burden_v2 = row_mean_min_n(cbind(z_D_dimer, z_Fibrinogen), min_n = 1),
    
    N_nutrition_markers = row_n_available(cbind(z_Albumin, z_PNI)),
    Nutritional_depletion_v2 = row_mean_min_n(cbind(-z_Albumin, -z_PNI), min_n = 1),
    
    N_LDH_markers = row_n_available(cbind(z_LDH)),
    LDH_burden_proxy_v2 = z_LDH,
    
    N_core_modules_available = row_n_available(
      cbind(
        Hematopoietic_impairment_v2,
        CBC_inflammatory_burden_v2,
        Nutritional_depletion_v2,
        Coagulation_burden_v2
      )
    ),
    
    Core_systemic_vulnerability_v2 = row_mean_min_n(
      cbind(
        Hematopoietic_impairment_v2,
        CBC_inflammatory_burden_v2,
        Nutritional_depletion_v2,
        Coagulation_burden_v2
      ),
      min_n = 3
    ),
    
    N_extended_modules_available = row_n_available(
      cbind(
        Hematopoietic_impairment_v2,
        CBC_inflammatory_burden_v2,
        Nutritional_depletion_v2,
        Coagulation_burden_v2,
        Acute_inflammatory_burden_v2,
        LDH_burden_proxy_v2
      )
    ),
    
    Extended_systemic_vulnerability_v2 = row_mean_min_n(
      cbind(
        Hematopoietic_impairment_v2,
        CBC_inflammatory_burden_v2,
        Nutritional_depletion_v2,
        Coagulation_burden_v2,
        Acute_inflammatory_burden_v2,
        LDH_burden_proxy_v2
      ),
      min_n = 4
    )
  ) %>%
  dplyr::mutate(
    dplyr::across(
      c(
        Hematopoietic_impairment_v2,
        CBC_inflammatory_burden_v2,
        Acute_inflammatory_burden_v2,
        Coagulation_burden_v2,
        Nutritional_depletion_v2,
        LDH_burden_proxy_v2,
        Core_systemic_vulnerability_v2,
        Extended_systemic_vulnerability_v2
      ),
      ~ ifelse(is.nan(.x) | is.infinite(.x), NA_real_, .x)
    )
  )


# =========================================================
# 20. Score summaries and cancer-group ranking
# =========================================================

module_vars_v2 <- c(
  "Hematopoietic_impairment_v2",
  "CBC_inflammatory_burden_v2",
  "Acute_inflammatory_burden_v2",
  "Coagulation_burden_v2",
  "Nutritional_depletion_v2",
  "LDH_burden_proxy_v2",
  "Core_systemic_vulnerability_v2",
  "Extended_systemic_vulnerability_v2"
)

module_summary_v2 <- purrr::map_dfr(module_vars_v2, function(v) {
  x <- analysis_patient_lab_modules_v2[[v]]
  tibble::tibble(
    Module = v,
    N_available = sum(!is.na(x)),
    Availability_pct = mean(!is.na(x)) * 100,
    Median = safe_median(x),
    Q1 = safe_q1(x),
    Q3 = safe_q3(x),
    Min = safe_min(x),
    Max = safe_max(x)
  )
})

score_group_ranking_v2 <- analysis_patient_lab_modules_v2 %>%
  dplyr::filter(!is.na(Primary_cancer_group)) %>%
  dplyr::group_by(Primary_cancer_group) %>%
  dplyr::summarise(
    N_patients = dplyr::n_distinct(ID),
    N_core = sum(!is.na(Core_systemic_vulnerability_v2)),
    Pct_core = mean(!is.na(Core_systemic_vulnerability_v2)) * 100,
    Core_median = safe_median(Core_systemic_vulnerability_v2),
    Core_Q1 = safe_q1(Core_systemic_vulnerability_v2),
    Core_Q3 = safe_q3(Core_systemic_vulnerability_v2),
    N_extended = sum(!is.na(Extended_systemic_vulnerability_v2)),
    Pct_extended = mean(!is.na(Extended_systemic_vulnerability_v2)) * 100,
    Extended_median = safe_median(Extended_systemic_vulnerability_v2),
    Extended_Q1 = safe_q1(Extended_systemic_vulnerability_v2),
    Extended_Q3 = safe_q3(Extended_systemic_vulnerability_v2),
    .groups = "drop"
  ) %>%
  dplyr::mutate(
    Core_rank = dplyr::dense_rank(desc(Core_median)),
    Extended_rank = dplyr::dense_rank(desc(Extended_median))
  ) %>%
  dplyr::arrange(Core_rank)


# =========================================================
# 21. Winsorized sensitivity scores
# =========================================================

analysis_patient_lab_modules_v2_winsor <- analysis_patient_lab_modules_v2 %>%
  dplyr::mutate(
    wz_Hemoglobin = winsorize_vec_bounds(z_Hemoglobin),
    wz_Hematocrit = winsorize_vec_bounds(z_Hematocrit),
    wz_Albumin = winsorize_vec_bounds(z_Albumin),
    wz_PNI = winsorize_vec_bounds(z_PNI),
    wz_NLR = winsorize_vec_bounds(z_NLR),
    wz_PLR = winsorize_vec_bounds(z_PLR),
    wz_SII = winsorize_vec_bounds(z_SII),
    wz_CRP = winsorize_vec_bounds(z_CRP),
    wz_Procalcitonin = winsorize_vec_bounds(z_Procalcitonin),
    wz_IL6 = winsorize_vec_bounds(z_IL6),
    wz_D_dimer = winsorize_vec_bounds(z_D_dimer),
    wz_Fibrinogen = winsorize_vec_bounds(z_Fibrinogen),
    wz_LDH = winsorize_vec_bounds(z_LDH)
  ) %>%
  dplyr::mutate(
    Hematopoietic_impairment_w5 = row_mean_min_n(cbind(-wz_Hemoglobin, -wz_Hematocrit), min_n = 1),
    CBC_inflammatory_burden_w5 = row_mean_min_n(cbind(wz_NLR, wz_PLR, wz_SII), min_n = 2),
    Acute_inflammatory_burden_w5 = row_mean_min_n(cbind(wz_CRP, wz_Procalcitonin, wz_IL6), min_n = 1),
    Coagulation_burden_w5 = row_mean_min_n(cbind(wz_D_dimer, wz_Fibrinogen), min_n = 1),
    Nutritional_depletion_w5 = row_mean_min_n(cbind(-wz_Albumin, -wz_PNI), min_n = 1),
    LDH_burden_proxy_w5 = wz_LDH,
    
    Core_systemic_vulnerability_w5 = row_mean_min_n(
      cbind(
        Hematopoietic_impairment_w5,
        CBC_inflammatory_burden_w5,
        Nutritional_depletion_w5,
        Coagulation_burden_w5
      ),
      min_n = 3
    ),
    
    Extended_systemic_vulnerability_w5 = row_mean_min_n(
      cbind(
        Hematopoietic_impairment_w5,
        CBC_inflammatory_burden_w5,
        Nutritional_depletion_w5,
        Coagulation_burden_w5,
        Acute_inflammatory_burden_w5,
        LDH_burden_proxy_w5
      ),
      min_n = 4
    )
  )

score_winsor_cor <- analysis_patient_lab_modules_v2_winsor %>%
  dplyr::summarise(
    N_core_complete = sum(!is.na(Core_systemic_vulnerability_v2) & !is.na(Core_systemic_vulnerability_w5)),
    Core_Pearson = cor(Core_systemic_vulnerability_v2, Core_systemic_vulnerability_w5, use = "complete.obs"),
    Core_Spearman = cor(Core_systemic_vulnerability_v2, Core_systemic_vulnerability_w5, method = "spearman", use = "complete.obs"),
    N_extended_complete = sum(!is.na(Extended_systemic_vulnerability_v2) & !is.na(Extended_systemic_vulnerability_w5)),
    Extended_Pearson = cor(Extended_systemic_vulnerability_v2, Extended_systemic_vulnerability_w5, use = "complete.obs"),
    Extended_Spearman = cor(Extended_systemic_vulnerability_v2, Extended_systemic_vulnerability_w5, method = "spearman", use = "complete.obs")
  )


# =========================================================
# 22. Locked patient-level objects for downstream analyses
# =========================================================

patient_primary_group <- patient_primary_group %>%
  dplyr::mutate(
    ID = as.character(ID),
    Primary_cancer_group = as.character(Primary_cancer_group)
  ) %>%
  dplyr::filter(!is.na(ID), ID != "") %>%
  dplyr::distinct(ID, .keep_all = TRUE)

locked_ids <- patient_primary_group %>%
  dplyr::distinct(ID)

score_patient_final <- analysis_patient_lab_modules_v2 %>%
  dplyr::mutate(ID = as.character(ID)) %>%
  dplyr::semi_join(locked_ids, by = "ID") %>%
  dplyr::arrange(ID) %>%
  dplyr::distinct(ID, .keep_all = TRUE) %>%
  dplyr::select(-dplyr::any_of("Primary_cancer_group")) %>%
  dplyr::left_join(
    patient_primary_group %>%
      dplyr::select(ID, Primary_cancer_group),
    by = "ID"
  )

module_patient_checkB2 <- analysis_patient_lab_modules_v2_winsor %>%
  dplyr::mutate(ID = as.character(ID)) %>%
  dplyr::semi_join(locked_ids, by = "ID") %>%
  dplyr::arrange(ID) %>%
  dplyr::distinct(ID, .keep_all = TRUE) %>%
  dplyr::select(-dplyr::any_of("Primary_cancer_group")) %>%
  dplyr::left_join(
    patient_primary_group %>%
      dplyr::select(ID, Primary_cancer_group),
    by = "ID"
  )

ppg_fig2 <- patient_primary_group %>%
  dplyr::distinct(ID, Primary_cancer_group)

ppg_fig3 <- patient_primary_group %>%
  dplyr::distinct(ID, Primary_cancer_group)


# =========================================================
# 23. Part 1 locked-number checks
# =========================================================

locked_cohort_check <- patient_primary_group %>%
  dplyr::summarise(
    N_patients = dplyr::n_distinct(ID),
    N_groups = dplyr::n_distinct(Primary_cancer_group)
  )

score_cols_expected <- tibble::tribble(
  ~metric, ~column, ~expected_N,
  "Hematopoietic impairment", "Hematopoietic_impairment_v2", 1046,
  "CBC inflammatory burden", "CBC_inflammatory_burden_v2", 1045,
  "Nutritional depletion", "Nutritional_depletion_v2", 1012,
  "Coagulation burden", "Coagulation_burden_v2", 873,
  "Acute inflammatory burden", "Acute_inflammatory_burden_v2", 558,
  "LDH burden proxy", "LDH_burden_proxy_v2", 599,
  "Core systemic vulnerability", "Core_systemic_vulnerability_v2", 1023,
  "Extended systemic vulnerability", "Extended_systemic_vulnerability_v2", 922
)

score_availability_lock <- score_cols_expected %>%
  dplyr::rowwise() %>%
  dplyr::mutate(
    column_exists = column %in% colnames(score_patient_final),
    observed_N = if (column_exists) {
      sum(!is.na(score_patient_final[[column]]))
    } else {
      NA_integer_
    },
    matches_expected = observed_N == expected_N
  ) %>%
  dplyr::ungroup()

locked_patient_objects <- c(
  "patient_primary_group",
  "score_patient_final",
  "module_patient_checkB2",
  "ppg_fig2",
  "ppg_fig3"
)

locked_patient_summary <- lapply(locked_patient_objects, function(obj_name) {
  obj <- get(obj_name)
  tibble::tibble(
    object = obj_name,
    n_rows = nrow(obj),
    n_unique_ID = dplyr::n_distinct(as.character(obj$ID)),
    n_groups = dplyr::n_distinct(as.character(obj$Primary_cancer_group))
  )
}) %>%
  dplyr::bind_rows()

part1_locked_number_summary <- tibble::tibble(
  Item = c(
    "Final patient-level cohort",
    "Cancer groups",
    "Core systemic vulnerability availability",
    "Extended systemic vulnerability availability"
  ),
  Observed = c(
    as.character(locked_cohort_check$N_patients),
    as.character(locked_cohort_check$N_groups),
    paste0(
      score_availability_lock$observed_N[
        score_availability_lock$metric == "Core systemic vulnerability"
      ],
      " / ",
      locked_cohort_check$N_patients
    ),
    paste0(
      score_availability_lock$observed_N[
        score_availability_lock$metric == "Extended systemic vulnerability"
      ],
      " / ",
      locked_cohort_check$N_patients
    )
  ),
  Expected = c(
    "1062",
    "15",
    "1023 / 1062",
    "922 / 1062"
  )
)

cat("\n===== Part 1 locked cohort check =====\n")
print(locked_cohort_check, width = Inf)

cat("\n===== Part 1 locked patient object summary =====\n")
print(locked_patient_summary, n = 50, width = Inf)

cat("\n===== Part 1 score/component availability lock =====\n")
print(score_availability_lock, n = 50, width = Inf)

cat("\n===== Part 1 compact locked number summary =====\n")
print(part1_locked_number_summary, n = 50, width = Inf)


# =========================================================
# 24. Export Part 1 outputs
# =========================================================

write_csv_utf8(
  patient_group_counts,
  file.path(tab_dir, "part1_patient_counts_by_primary_cancer_group.csv")
)

write_csv_utf8(
  module_summary_v2,
  file.path(tab_dir, "part1_score_component_summary_v2.csv")
)

write_csv_utf8(
  score_group_ranking_v2,
  file.path(tab_dir, "part1_score_group_ranking_v2.csv")
)

write_csv_utf8(
  score_winsor_cor,
  file.path(tab_dir, "part1_winsorized_score_correlation.csv")
)

write_csv_utf8(
  score_availability_lock,
  file.path(qc_dir, "part1_score_availability_lock.csv")
)

write_csv_utf8(
  locked_patient_summary,
  file.path(qc_dir, "part1_locked_patient_object_summary.csv")
)

write_csv_utf8(
  part1_locked_number_summary,
  file.path(qc_dir, "part1_locked_number_summary.csv")
)

saveRDS(
  list(
    patient_primary_group = patient_primary_group,
    table1_patient_data = table1_patient_data,
    key_labs_0_24m_clean_v2 = key_labs_0_24m_clean_v2,
    clean_v2_labs_patient_summary = clean_v2_labs_patient_summary,
    analysis_patient_lab = analysis_patient_lab,
    analysis_patient_lab_modules_v2 = analysis_patient_lab_modules_v2,
    analysis_patient_lab_modules_v2_winsor = analysis_patient_lab_modules_v2_winsor,
    score_patient_final = score_patient_final,
    module_patient_checkB2 = module_patient_checkB2,
    ppg_fig2 = ppg_fig2,
    ppg_fig3 = ppg_fig3,
    module_summary_v2 = module_summary_v2,
    score_group_ranking_v2 = score_group_ranking_v2,
    score_winsor_cor = score_winsor_cor,
    score_availability_lock = score_availability_lock,
    part1_locked_number_summary = part1_locked_number_summary
  ),
  file = file.path(rds_dir, "part1_core_lab_score_analysis_objects.rds")
)

cat("\n===== 01_main_pipeline_clean.R Part 1 completed successfully =====\n")
cat("Part 1 outputs written to:\n")
cat("- ", tab_dir, "\n", sep = "")
cat("- ", qc_dir, "\n", sep = "")
cat("- ", file.path(rds_dir, "part1_core_lab_score_analysis_objects.rds"), "\n", sep = "")


# =========================================================
# Part 2.
#
# Adds:
#   25. Longitudinal 40-marker / 12-domain host-system objects
#   26. Baseline-window systemic vulnerability scores
#   27. Patient-time marker/domain/global burden objects
#   28. De-identified survival analysis object
#   29. Baseline-window KM/Cox/C-index analyses
#   30. 12-month landmark survival models
#   31. Cancer-stratified Cox models using baseline-window core score
#   32. Locked-number checks
#   33. Export Part 2 outputs
#
# Notes:
#   - No figure rendering is performed.
#   - Main survival analyses use baseline-window scores only.
#   - Observation-period median scores from Part 1 are retained for
#     static atlas analyses but are not used for main Fig. 6 survival.
# =========================================================


# =========================================================
# 25. Additional packages for Part 2
# =========================================================

packages_part2 <- c(
  "survival",
  "broom",
  "forcats"
)

invisible(
  lapply(packages_part2, function(pkg) {
    if (!requireNamespace(pkg, quietly = TRUE)) {
      install.packages(pkg)
    }
    library(pkg, character.only = TRUE)
  })
)

cat("\n===== 01_main_pipeline_clean.R Part 2 started =====\n")


# =========================================================
# 26. Helper functions for Part 2
# =========================================================

z_std_fig6 <- function(x) {
  x <- as.numeric(x)
  s <- sd(x, na.rm = TRUE)
  m <- mean(x, na.rm = TRUE)
  if (!is.finite(s) || s == 0) {
    return(rep(NA_real_, length(x)))
  }
  as.numeric((x - m) / s)
}

get_cindex_fig6 <- function(fit) {
  s <- summary(fit)
  as.numeric(s$concordance[1])
}

get_cindex_se_fig6 <- function(fit) {
  s <- summary(fit)
  as.numeric(s$concordance[2])
}

safe_se <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) <= 1) return(NA_real_)
  sd(x) / sqrt(length(x))
}

clip_vec <- function(x, lim = 2.5) {
  pmax(pmin(x, lim), -lim)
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

fit_single_cox_fig6 <- function(dat, exposure, label, covariates) {
  
  dat_model <- dat %>%
    dplyr::filter(
      !is.na(OS_time_months),
      !is.na(OS_event),
      OS_time_months > 0,
      !is.na(.data[[exposure]])
    )
  
  dat_model[[paste0(exposure, "_z")]] <- z_std_fig6(dat_model[[exposure]])
  exposure_z <- paste0(exposure, "_z")
  
  covariates_use <- covariates[covariates %in% colnames(dat_model)]
  
  covariates_use <- covariates_use[
    purrr::map_lgl(covariates_use, function(cc) {
      x <- dat_model[[cc]]
      if (is.factor(x) || is.character(x) || is.logical(x)) {
        dplyr::n_distinct(x[!is.na(x)]) >= 2
      } else {
        sum(!is.na(x)) >= 10 && sd(as.numeric(x), na.rm = TRUE) > 0
      }
    })
  ]
  
  formula_txt <- paste0(
    "survival::Surv(OS_time_months, OS_event) ~ ",
    exposure_z,
    ifelse(
      length(covariates_use) > 0,
      paste0(" + ", paste(covariates_use, collapse = " + ")),
      ""
    )
  )
  
  fit <- tryCatch(
    survival::coxph(
      as.formula(formula_txt),
      data = dat_model
    ),
    error = function(e) NULL
  )
  
  if (is.null(fit)) {
    return(
      tibble::tibble(
        term = exposure_z,
        estimate = NA_real_,
        conf.low = NA_real_,
        conf.high = NA_real_,
        p.value = NA_real_,
        Variable_label = label,
        N_model = nrow(dat_model),
        Events_model = sum(dat_model$OS_event == 1, na.rm = TRUE)
      )
    )
  }
  
  broom::tidy(
    fit,
    exponentiate = TRUE,
    conf.int = TRUE
  ) %>%
    dplyr::filter(term == exposure_z) %>%
    dplyr::mutate(
      Variable_label = label,
      N_model = fit$n,
      Events_model = fit$nevent
    )
}


# =========================================================
# 27. Host-system marker domain definition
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


# =========================================================
# 28. Baseline-aligned longitudinal host-system source
# =========================================================

time_breaks <- c(0, 3, 6, 12, 24.0001)

time_labels <- c(
  "0-3 m",
  "3-6 m",
  "6-12 m",
  "12-24 m"
)

time_midpoint_map <- tibble::tibble(
  time_window = factor(time_labels, levels = time_labels),
  time_mid_month = c(1.5, 4.5, 9, 18),
  time_order = seq_along(time_labels)
)

keylab_baseline_time_part2 <- key_labs_0_24m_clean_v2 %>%
  dplyr::mutate(
    ID = as.character(ID),
    lab_time_part2 = parse_lab_time_safe(lab_time)
  ) %>%
  dplyr::filter(
    !is.na(ID),
    !is.na(lab_time_part2)
  ) %>%
  dplyr::group_by(ID) %>%
  dplyr::mutate(
    baseline_time_part2 = min(lab_time_part2, na.rm = TRUE),
    months_from_baseline_part2 = as.numeric(
      difftime(
        lab_time_part2,
        baseline_time_part2,
        units = "days"
      )
    ) / 30.44
  ) %>%
  dplyr::ungroup()

lab_fig5_long <- keylab_baseline_time_part2 %>%
  dplyr::mutate(
    ID = as.character(ID),
    Primary_cancer_group = as.character(TCGA_group_merged),
    Marker_clean = as.character(lab_std),
    Value = suppressWarnings(as.numeric(lab_value_final)),
    months_from_baseline = suppressWarnings(as.numeric(months_from_baseline_part2))
  ) %>%
  dplyr::filter(
    !is.na(ID),
    !is.na(Primary_cancer_group),
    Primary_cancer_group != "Unknown",
    !is.na(Marker_clean),
    !is.na(Value),
    !is.na(months_from_baseline),
    months_from_baseline >= 0,
    months_from_baseline <= 24
  ) %>%
  dplyr::semi_join(
    host_marker_domain_map,
    by = c("Marker_clean" = "Marker_clean")
  ) %>%
  dplyr::left_join(
    host_marker_domain_map,
    by = c("Marker_clean" = "Marker_clean")
  ) %>%
  dplyr::mutate(
    Domain = factor(Domain, levels = domain_order),
    time_window = cut(
      months_from_baseline,
      breaks = time_breaks,
      labels = time_labels,
      include.lowest = TRUE,
      right = FALSE
    )
  ) %>%
  dplyr::filter(!is.na(time_window)) %>%
  dplyr::mutate(
    time_window = factor(time_window, levels = time_labels)
  ) %>%
  dplyr::left_join(
    time_midpoint_map,
    by = "time_window"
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

lab_fig5_z <- lab_fig5_long %>%
  dplyr::mutate(
    Value_transformed = ifelse(
      Marker_clean %in% skewed_host_markers,
      log1p(Value),
      Value
    )
  ) %>%
  dplyr::group_by(Marker_clean) %>%
  dplyr::mutate(
    Value_winsorized = winsorize_vec(
      Value_transformed,
      probs = c(0.01, 0.99)
    ),
    marker_z = z_std_fig6(Value_winsorized),
    marker_z_clipped = clip_vec(marker_z, lim = 2.5)
  ) %>%
  dplyr::ungroup()


# =========================================================
# 29. Baseline-window systemic vulnerability scores
# =========================================================
# These scores are used for the main survival analyses.
# They are constructed from the 0-3 month baseline window after
# laboratory baseline and do not use the full 0-24 month median scores.

baseline_score_window_months <- 3

baseline_labs_0_3m <- keylab_baseline_time_part2 %>%
  dplyr::mutate(
    ID = as.character(ID),
    months_from_baseline_part2 = suppressWarnings(as.numeric(months_from_baseline_part2))
  ) %>%
  dplyr::filter(
    !is.na(ID),
    !is.na(lab_std),
    !is.na(lab_value_final),
    !is.na(months_from_baseline_part2),
    months_from_baseline_part2 >= 0,
    months_from_baseline_part2 <= baseline_score_window_months
  )

baseline_labs_patient_summary_0_3m <- baseline_labs_0_3m %>%
  dplyr::arrange(ID, lab_std, lab_time_part2) %>%
  dplyr::group_by(ID, lab_std) %>%
  dplyr::summarise(
    n_tests_baseline = n(),
    baseline_first_time = safe_first_nonmissing(lab_time_part2),
    baseline_first_value = safe_first_nonmissing(lab_value_final),
    baseline_median_value = safe_median(lab_value_final),
    baseline_min_value = safe_min(lab_value_final),
    baseline_max_value = safe_max(lab_value_final),
    unit_final = safe_first_nonmissing(lab_unit_final),
    .groups = "drop"
  )

baseline_labs_patient_wide_median_0_3m <- baseline_labs_patient_summary_0_3m %>%
  dplyr::select(ID, lab_std, baseline_median_value) %>%
  tidyr::pivot_wider(
    names_from = lab_std,
    values_from = baseline_median_value,
    names_prefix = "baseline_lab_median_"
  )

table1_patient_data_with_baseline_labs_v2 <- table1_patient_data %>%
  dplyr::left_join(
    baseline_labs_patient_wide_median_0_3m,
    by = "ID"
  )

analysis_patient_lab_baseline <- table1_patient_data_with_baseline_labs_v2 %>%
  dplyr::mutate(
    ID = as.character(ID),
    
    NLR = baseline_lab_median_Neutrophil_abs / baseline_lab_median_Lymphocyte_abs,
    PLR = baseline_lab_median_Platelet / baseline_lab_median_Lymphocyte_abs,
    LMR = baseline_lab_median_Lymphocyte_abs / baseline_lab_median_Monocyte_abs,
    SII = baseline_lab_median_Platelet * baseline_lab_median_Neutrophil_abs / baseline_lab_median_Lymphocyte_abs,
    dNLR = baseline_lab_median_Neutrophil_abs /
      (baseline_lab_median_WBC - baseline_lab_median_Neutrophil_abs),
    
    PNI = baseline_lab_median_Albumin + 5 * baseline_lab_median_Lymphocyte_abs,
    
    CAR = baseline_lab_median_CRP / baseline_lab_median_Albumin,
    FAR = baseline_lab_median_Fibrinogen / baseline_lab_median_Albumin,
    
    log_CRP = log1p(baseline_lab_median_CRP),
    log_Procalcitonin = log1p(baseline_lab_median_Procalcitonin),
    log_IL6 = log1p(baseline_lab_median_IL6),
    log_D_dimer = log1p(baseline_lab_median_D_dimer),
    log_FDP = log1p(baseline_lab_median_FDP),
    log_LDH = log1p(baseline_lab_median_LDH)
  ) %>%
  dplyr::mutate(
    dplyr::across(
      c(
        NLR, PLR, LMR, SII, dNLR, PNI, CAR, FAR,
        log_CRP, log_Procalcitonin, log_IL6, log_D_dimer,
        log_FDP, log_LDH
      ),
      ~ ifelse(is.infinite(.x) | is.nan(.x), NA_real_, .x)
    )
  )

analysis_patient_lab_modules_baseline_v2 <- analysis_patient_lab_baseline %>%
  dplyr::mutate(
    z_Hemoglobin = robust_z(baseline_lab_median_Hemoglobin),
    z_Hematocrit = robust_z(baseline_lab_median_Hematocrit),
    z_Albumin = robust_z(baseline_lab_median_Albumin),
    z_PNI = robust_z(PNI),
    
    z_NLR = robust_z(NLR),
    z_PLR = robust_z(PLR),
    z_SII = robust_z(SII),
    
    z_CRP = robust_z(log_CRP),
    z_Procalcitonin = robust_z(log_Procalcitonin),
    z_IL6 = robust_z(log_IL6),
    
    z_D_dimer = robust_z(log_D_dimer),
    z_Fibrinogen = robust_z(baseline_lab_median_Fibrinogen),
    
    z_LDH = robust_z(log_LDH)
  ) %>%
  dplyr::mutate(
    Hematopoietic_impairment_baseline_v2 = row_mean_min_n(
      cbind(-z_Hemoglobin, -z_Hematocrit),
      min_n = 1
    ),
    
    CBC_inflammatory_burden_baseline_v2 = row_mean_min_n(
      cbind(z_NLR, z_PLR, z_SII),
      min_n = 2
    ),
    
    Acute_inflammatory_burden_baseline_v2 = row_mean_min_n(
      cbind(z_CRP, z_Procalcitonin, z_IL6),
      min_n = 1
    ),
    
    Coagulation_burden_baseline_v2 = row_mean_min_n(
      cbind(z_D_dimer, z_Fibrinogen),
      min_n = 1
    ),
    
    Nutritional_depletion_baseline_v2 = row_mean_min_n(
      cbind(-z_Albumin, -z_PNI),
      min_n = 1
    ),
    
    LDH_burden_proxy_baseline_v2 = z_LDH,
    
    N_core_modules_available_baseline = row_n_available(
      cbind(
        Hematopoietic_impairment_baseline_v2,
        CBC_inflammatory_burden_baseline_v2,
        Nutritional_depletion_baseline_v2,
        Coagulation_burden_baseline_v2
      )
    ),
    
    Core_systemic_vulnerability_baseline_v2 = row_mean_min_n(
      cbind(
        Hematopoietic_impairment_baseline_v2,
        CBC_inflammatory_burden_baseline_v2,
        Nutritional_depletion_baseline_v2,
        Coagulation_burden_baseline_v2
      ),
      min_n = 3
    ),
    
    N_extended_modules_available_baseline = row_n_available(
      cbind(
        Hematopoietic_impairment_baseline_v2,
        CBC_inflammatory_burden_baseline_v2,
        Nutritional_depletion_baseline_v2,
        Coagulation_burden_baseline_v2,
        Acute_inflammatory_burden_baseline_v2,
        LDH_burden_proxy_baseline_v2
      )
    ),
    
    Extended_systemic_vulnerability_baseline_v2 = row_mean_min_n(
      cbind(
        Hematopoietic_impairment_baseline_v2,
        CBC_inflammatory_burden_baseline_v2,
        Nutritional_depletion_baseline_v2,
        Coagulation_burden_baseline_v2,
        Acute_inflammatory_burden_baseline_v2,
        LDH_burden_proxy_baseline_v2
      ),
      min_n = 4
    )
  ) %>%
  dplyr::mutate(
    dplyr::across(
      c(
        Hematopoietic_impairment_baseline_v2,
        CBC_inflammatory_burden_baseline_v2,
        Acute_inflammatory_burden_baseline_v2,
        Coagulation_burden_baseline_v2,
        Nutritional_depletion_baseline_v2,
        LDH_burden_proxy_baseline_v2,
        Core_systemic_vulnerability_baseline_v2,
        Extended_systemic_vulnerability_baseline_v2
      ),
      ~ ifelse(is.nan(.x) | is.infinite(.x), NA_real_, .x)
    )
  )

baseline_module_vars_v2 <- c(
  "Hematopoietic_impairment_baseline_v2",
  "CBC_inflammatory_burden_baseline_v2",
  "Acute_inflammatory_burden_baseline_v2",
  "Coagulation_burden_baseline_v2",
  "Nutritional_depletion_baseline_v2",
  "LDH_burden_proxy_baseline_v2",
  "Core_systemic_vulnerability_baseline_v2",
  "Extended_systemic_vulnerability_baseline_v2"
)

module_summary_baseline_v2 <- purrr::map_dfr(baseline_module_vars_v2, function(v) {
  x <- analysis_patient_lab_modules_baseline_v2[[v]]
  tibble::tibble(
    Module = v,
    N_available = sum(!is.na(x)),
    Availability_pct = mean(!is.na(x)) * 100,
    Median = safe_median(x),
    Q1 = safe_q1(x),
    Q3 = safe_q3(x),
    Min = safe_min(x),
    Max = safe_max(x)
  )
})

score_patient_baseline_final <- analysis_patient_lab_modules_baseline_v2 %>%
  dplyr::mutate(ID = as.character(ID)) %>%
  dplyr::semi_join(locked_ids, by = "ID") %>%
  dplyr::arrange(ID) %>%
  dplyr::distinct(ID, .keep_all = TRUE) %>%
  dplyr::select(-dplyr::any_of("Primary_cancer_group")) %>%
  dplyr::left_join(
    patient_primary_group %>%
      dplyr::select(ID, Primary_cancer_group),
    by = "ID"
  )

cat("\n===== Baseline-window score availability =====\n")
print(module_summary_baseline_v2, n = 50, width = Inf)


# =========================================================
# 30. Patient-time marker/domain/global burden objects
# =========================================================

patient_time_marker_atlas_fig5 <- lab_fig5_z %>%
  dplyr::group_by(
    ID,
    Primary_cancer_group,
    time_window,
    time_mid_month,
    time_order,
    Marker_clean,
    Domain
  ) %>%
  dplyr::summarise(
    marker_z_median = median(marker_z, na.rm = TRUE),
    marker_z_mean = mean(marker_z, na.rm = TRUE),
    n_records = n(),
    .groups = "drop"
  ) %>%
  dplyr::mutate(
    marker_z_median_clipped = clip_vec(marker_z_median, lim = 2.5)
  )

patient_time_domain_atlas_fig5 <- patient_time_marker_atlas_fig5 %>%
  dplyr::group_by(
    ID,
    Primary_cancer_group,
    time_window,
    time_mid_month,
    time_order,
    Domain
  ) %>%
  dplyr::summarise(
    domain_score = mean(marker_z_median, na.rm = TRUE),
    domain_burden = mean(abs(marker_z_median), na.rm = TRUE),
    n_markers_available = dplyr::n_distinct(Marker_clean),
    n_marker_records = sum(n_records, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  dplyr::filter(
    !is.na(domain_score),
    !is.na(domain_burden)
  )

min_patients_per_cancer_time_domain <- 5

cancer_time_domain_atlas_fig5 <- patient_time_domain_atlas_fig5 %>%
  dplyr::group_by(
    Primary_cancer_group,
    time_window,
    time_mid_month,
    time_order,
    Domain
  ) %>%
  dplyr::summarise(
    mean_domain_score = mean(domain_score, na.rm = TRUE),
    median_domain_score = median(domain_score, na.rm = TRUE),
    se_domain_score = safe_se(domain_score),
    mean_domain_burden = mean(domain_burden, na.rm = TRUE),
    median_domain_burden = median(domain_burden, na.rm = TRUE),
    se_domain_burden = safe_se(domain_burden),
    n_patients = dplyr::n_distinct(ID),
    mean_markers_available = mean(n_markers_available, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  dplyr::mutate(
    sufficient_n = n_patients >= min_patients_per_cancer_time_domain,
    mean_domain_score_plot = ifelse(sufficient_n, mean_domain_score, NA_real_),
    mean_domain_burden_plot = ifelse(sufficient_n, mean_domain_burden, NA_real_),
    lower_score = mean_domain_score - 1.96 * se_domain_score,
    upper_score = mean_domain_score + 1.96 * se_domain_score,
    lower_burden = mean_domain_burden - 1.96 * se_domain_burden,
    upper_burden = mean_domain_burden + 1.96 * se_domain_burden
  )

patient_time_global_burden_fig5 <- patient_time_domain_atlas_fig5 %>%
  dplyr::group_by(
    ID,
    Primary_cancer_group,
    time_window,
    time_mid_month,
    time_order
  ) %>%
  dplyr::summarise(
    host_system_burden = mean(abs(domain_score), na.rm = TRUE),
    host_system_domain_burden = mean(domain_burden, na.rm = TRUE),
    n_domains_available = dplyr::n_distinct(Domain),
    .groups = "drop"
  ) %>%
  dplyr::filter(n_domains_available >= 2)

cancer_time_burden_atlas_fig5 <- patient_time_global_burden_fig5 %>%
  dplyr::group_by(
    Primary_cancer_group,
    time_window,
    time_mid_month,
    time_order
  ) %>%
  dplyr::summarise(
    mean_host_system_burden = mean(host_system_burden, na.rm = TRUE),
    se_host_system_burden = safe_se(host_system_burden),
    mean_host_system_domain_burden = mean(host_system_domain_burden, na.rm = TRUE),
    n_patients = dplyr::n_distinct(ID),
    .groups = "drop"
  ) %>%
  dplyr::mutate(
    sufficient_n = n_patients >= min_patients_per_cancer_time_domain,
    mean_host_system_burden_plot = ifelse(sufficient_n, mean_host_system_burden, NA_real_),
    lower = mean_host_system_burden - 1.96 * se_host_system_burden,
    upper = mean_host_system_burden + 1.96 * se_host_system_burden
  )


# =========================================================
# 31. De-identified survival analysis object using baseline-window scores
# =========================================================

if (!file.exists(input_files$survival)) {
  stop(paste0("Missing required survival file: ", input_files$survival))
}

survival_ready_checkB2 <- readxl::read_excel(input_files$survival) %>%
  dplyr::mutate(
    ID = as.character(ID),
    OS_months = suppressWarnings(as.numeric(OS_months)),
    OS_event = suppressWarnings(as.integer(OS_event)),
    follow_status = as.character(follow_status),
    survival_age = suppressWarnings(as.numeric(survival_age))
  ) %>%
  dplyr::distinct(ID, .keep_all = TRUE)

survival_analysis_base_baseline_fig6 <- score_patient_baseline_final %>%
  dplyr::mutate(ID = as.character(ID)) %>%
  dplyr::arrange(ID) %>%
  dplyr::distinct(ID, .keep_all = TRUE) %>%
  dplyr::left_join(
    survival_ready_checkB2 %>%
      dplyr::select(ID, OS_months, OS_event, follow_status, survival_age),
    by = "ID"
  ) %>%
  dplyr::mutate(
    OS_time_months = OS_months,
    Age_num = suppressWarnings(as.numeric(Age)),
    Age_num = ifelse(is.na(Age_num), survival_age, Age_num),
    Sex_factor = factor(Sex),
    Primary_cancer_group = factor(Primary_cancer_group),
    received_chemo = as.logical(received_chemo),
    received_immuno = as.logical(received_immuno),
    received_radiotherapy = as.logical(received_radiotherapy),
    received_chemo = ifelse(is.na(received_chemo), FALSE, received_chemo),
    received_immuno = ifelse(is.na(received_immuno), FALSE, received_immuno),
    received_radiotherapy = ifelse(is.na(received_radiotherapy), FALSE, received_radiotherapy)
  ) %>%
  dplyr::filter(
    !is.na(ID),
    !is.na(OS_time_months),
    OS_time_months > 0,
    !is.na(OS_event),
    is.na(follow_status) | follow_status != "Lost_to_followup"
  ) %>%
  dplyr::distinct(ID, .keep_all = TRUE)

cat("\n===== Baseline-window survival analysis object =====\n")
print(
  survival_analysis_base_baseline_fig6 %>%
    dplyr::summarise(
      N = dplyr::n_distinct(ID),
      Events = sum(OS_event == 1, na.rm = TRUE),
      N_core_baseline = sum(!is.na(Core_systemic_vulnerability_baseline_v2)),
      N_extended_baseline = sum(!is.na(Extended_systemic_vulnerability_baseline_v2))
    ),
  width = Inf
)


# =========================================================
# 32. Baseline-window KM and Cox models
# =========================================================

covariates_baseline_fig6 <- c(
  "Age_num",
  "Sex_factor",
  "Primary_cancer_group",
  "received_chemo",
  "received_immuno",
  "received_radiotherapy"
)

baseline_exposures_baseline_fig6B <- tibble::tribble(
  ~exposure, ~label,
  "Core_systemic_vulnerability_baseline_v2", "Core systemic vulnerability",
  "Extended_systemic_vulnerability_baseline_v2", "Extended systemic vulnerability",
  "Hematopoietic_impairment_baseline_v2", "Hematopoietic impairment",
  "CBC_inflammatory_burden_baseline_v2", "CBC inflammatory burden",
  "Acute_inflammatory_burden_baseline_v2", "Acute inflammatory burden",
  "Coagulation_burden_baseline_v2", "Coagulation burden",
  "Nutritional_depletion_baseline_v2", "Nutritional depletion",
  "LDH_burden_proxy_baseline_v2", "LDH burden"
) %>%
  dplyr::filter(exposure %in% colnames(survival_analysis_base_baseline_fig6))

cox_baseline_results_baseline_fig6B <- purrr::map2_dfr(
  baseline_exposures_baseline_fig6B$exposure,
  baseline_exposures_baseline_fig6B$label,
  ~ fit_single_cox_fig6(
    dat = survival_analysis_base_baseline_fig6,
    exposure = .x,
    label = .y,
    covariates = covariates_baseline_fig6
  )
) %>%
  dplyr::mutate(
    HR_label = sprintf("%.2f (%.2f-%.2f)", estimate, conf.low, conf.high),
    P_label = ifelse(
      is.na(p.value),
      "P=NA",
      ifelse(
        p.value < 0.001,
        "P<0.001",
        paste0("P=", sprintf("%.3f", p.value))
      )
    )
  )

km_core_baseline_table_fig6A <- survival_analysis_base_baseline_fig6 %>%
  dplyr::filter(
    !is.na(Core_systemic_vulnerability_baseline_v2),
    !is.na(OS_time_months),
    OS_time_months > 0,
    !is.na(OS_event)
  ) %>%
  dplyr::mutate(
    Core_baseline_tertile = dplyr::ntile(Core_systemic_vulnerability_baseline_v2, 3),
    Core_baseline_tertile = factor(
      Core_baseline_tertile,
      levels = c(1, 2, 3),
      labels = c("Low", "Intermediate", "High")
    )
  )

fit_km_core_baseline_fig6A <- survival::survfit(
  survival::Surv(OS_time_months, OS_event) ~ Core_baseline_tertile,
  data = km_core_baseline_table_fig6A
)

km_core_baseline_logrank_fig6A <- survival::survdiff(
  survival::Surv(OS_time_months, OS_event) ~ Core_baseline_tertile,
  data = km_core_baseline_table_fig6A
)

km_core_baseline_logrank_p_fig6A <- 1 - pchisq(
  km_core_baseline_logrank_fig6A$chisq,
  df = length(km_core_baseline_logrank_fig6A$n) - 1
)

km_core_baseline_summary_fig6A <- km_core_baseline_table_fig6A %>%
  dplyr::group_by(Core_baseline_tertile) %>%
  dplyr::summarise(
    N = dplyr::n_distinct(ID),
    Events = sum(OS_event == 1, na.rm = TRUE),
    Median_score = median(Core_systemic_vulnerability_baseline_v2, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  dplyr::mutate(
    Logrank_p = km_core_baseline_logrank_p_fig6A
  )

cat("\n===== Baseline-window Cox results =====\n")
print(cox_baseline_results_baseline_fig6B, n = 50, width = Inf)

cat("\n===== Baseline-window KM tertile summary =====\n")
print(km_core_baseline_summary_fig6A, n = 50, width = Inf)


# =========================================================
# 33. Baseline-window C-index models
# =========================================================

cindex_data_baseline_fig6 <- survival_analysis_base_baseline_fig6 %>%
  dplyr::filter(
    !is.na(OS_time_months),
    OS_time_months > 0,
    !is.na(OS_event),
    !is.na(Age_num),
    !is.na(Sex_factor),
    !is.na(Primary_cancer_group)
  ) %>%
  dplyr::mutate(
    core_z = z_std_fig6(Core_systemic_vulnerability_baseline_v2),
    extended_z = z_std_fig6(Extended_systemic_vulnerability_baseline_v2),
    heme_z = z_std_fig6(Hematopoietic_impairment_baseline_v2),
    cbc_inflam_z = z_std_fig6(CBC_inflammatory_burden_baseline_v2),
    acute_inflam_z = z_std_fig6(Acute_inflammatory_burden_baseline_v2),
    coag_z = z_std_fig6(Coagulation_burden_baseline_v2),
    nutrition_z = z_std_fig6(Nutritional_depletion_baseline_v2),
    ldh_z = z_std_fig6(LDH_burden_proxy_baseline_v2)
  )

cindex_complete_baseline_fig6 <- cindex_data_baseline_fig6 %>%
  dplyr::filter(
    !is.na(core_z),
    !is.na(extended_z),
    !is.na(heme_z),
    !is.na(cbc_inflam_z),
    !is.na(coag_z),
    !is.na(nutrition_z)
  )

fit_cindex_clinical_baseline_fig6 <- survival::coxph(
  survival::Surv(OS_time_months, OS_event) ~
    Age_num + Sex_factor + Primary_cancer_group +
    received_chemo + received_immuno + received_radiotherapy,
  data = cindex_complete_baseline_fig6
)

fit_cindex_core_baseline_fig6 <- survival::coxph(
  survival::Surv(OS_time_months, OS_event) ~
    Age_num + Sex_factor + Primary_cancer_group +
    received_chemo + received_immuno + received_radiotherapy +
    core_z,
  data = cindex_complete_baseline_fig6
)

fit_cindex_extended_baseline_fig6 <- survival::coxph(
  survival::Surv(OS_time_months, OS_event) ~
    Age_num + Sex_factor + Primary_cancer_group +
    received_chemo + received_immuno + received_radiotherapy +
    extended_z,
  data = cindex_complete_baseline_fig6
)

fit_cindex_domain_baseline_fig6 <- survival::coxph(
  survival::Surv(OS_time_months, OS_event) ~
    Age_num + Sex_factor + Primary_cancer_group +
    received_chemo + received_immuno + received_radiotherapy +
    heme_z + cbc_inflam_z + coag_z + nutrition_z,
  data = cindex_complete_baseline_fig6
)

cindex_summary_baseline_fig6C <- tibble::tibble(
  Model = c(
    "Available clinical covariates",
    "Clinical + baseline-window core vulnerability",
    "Clinical + baseline-window extended vulnerability",
    "Clinical + baseline-window core domains"
  ),
  C_index = c(
    get_cindex_fig6(fit_cindex_clinical_baseline_fig6),
    get_cindex_fig6(fit_cindex_core_baseline_fig6),
    get_cindex_fig6(fit_cindex_extended_baseline_fig6),
    get_cindex_fig6(fit_cindex_domain_baseline_fig6)
  ),
  SE = c(
    get_cindex_se_fig6(fit_cindex_clinical_baseline_fig6),
    get_cindex_se_fig6(fit_cindex_core_baseline_fig6),
    get_cindex_se_fig6(fit_cindex_extended_baseline_fig6),
    get_cindex_se_fig6(fit_cindex_domain_baseline_fig6)
  )
) %>%
  dplyr::mutate(
    lower = C_index - 1.96 * SE,
    upper = C_index + 1.96 * SE,
    Delta_vs_clinical = C_index - C_index[Model == "Available clinical covariates"]
  )

cat("\n===== Baseline-window C-index summary =====\n")
print(cindex_summary_baseline_fig6C, n = 50, width = Inf)


# =========================================================
# 34. 12-month landmark survival models
# =========================================================

landmark_months_fig6 <- 12

patient_prelandmark_features_fig6 <- patient_time_global_burden_fig5 %>%
  dplyr::mutate(
    ID = as.character(ID),
    time_window = as.character(time_window)
  ) %>%
  dplyr::filter(
    time_window %in% c("0-3 m", "3-6 m", "6-12 m")
  ) %>%
  dplyr::group_by(ID) %>%
  dplyr::summarise(
    burden_0_3m = mean(host_system_burden[time_window == "0-3 m"], na.rm = TRUE),
    burden_3_6m = mean(host_system_burden[time_window == "3-6 m"], na.rm = TRUE),
    burden_6_12m = mean(host_system_burden[time_window == "6-12 m"], na.rm = TRUE),
    n_prelandmark_windows = dplyr::n_distinct(time_window),
    median_domains_available = median(n_domains_available, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  dplyr::mutate(
    burden_0_3m = ifelse(is.nan(burden_0_3m), NA_real_, burden_0_3m),
    burden_3_6m = ifelse(is.nan(burden_3_6m), NA_real_, burden_3_6m),
    burden_6_12m = ifelse(is.nan(burden_6_12m), NA_real_, burden_6_12m),
    prelandmark_burden_change = burden_6_12m - burden_0_3m,
    prelandmark_mean_burden = rowMeans(
      cbind(burden_0_3m, burden_3_6m, burden_6_12m),
      na.rm = TRUE
    ),
    prelandmark_mean_burden = ifelse(
      is.nan(prelandmark_mean_burden),
      NA_real_,
      prelandmark_mean_burden
    )
  ) %>%
  dplyr::distinct(ID, .keep_all = TRUE)

patient_prelandmark_traj_matrix_fig6 <- patient_prelandmark_features_fig6 %>%
  dplyr::filter(
    n_prelandmark_windows >= 2,
    !is.na(burden_0_3m)
  ) %>%
  dplyr::select(
    ID,
    burden_0_3m,
    burden_3_6m,
    burden_6_12m
  ) %>%
  dplyr::distinct(ID, .keep_all = TRUE)

traj_cols_prelandmark_fig6 <- c(
  "burden_0_3m",
  "burden_3_6m",
  "burden_6_12m"
)

traj_mat_prelandmark_fig6 <- patient_prelandmark_traj_matrix_fig6 %>%
  dplyr::select(dplyr::all_of(traj_cols_prelandmark_fig6)) %>%
  as.matrix()

rownames(traj_mat_prelandmark_fig6) <- patient_prelandmark_traj_matrix_fig6$ID

row_mean_prelandmark_fig6 <- rowMeans(
  traj_mat_prelandmark_fig6,
  na.rm = TRUE
)

for (i in seq_len(nrow(traj_mat_prelandmark_fig6))) {
  idx <- is.na(traj_mat_prelandmark_fig6[i, ])
  if (any(idx)) {
    traj_mat_prelandmark_fig6[i, idx] <- row_mean_prelandmark_fig6[i]
  }
}

traj_mat_scaled_prelandmark_fig6 <- t(scale(t(traj_mat_prelandmark_fig6)))
traj_mat_scaled_prelandmark_fig6[is.na(traj_mat_scaled_prelandmark_fig6)] <- 0

set.seed(20260706)

k_prelandmark_traj_fig6 <- 3

if (nrow(traj_mat_scaled_prelandmark_fig6) <= k_prelandmark_traj_fig6) {
  stop("Too few patients for pre-landmark trajectory clustering.")
}

km_prelandmark_traj_fig6 <- kmeans(
  traj_mat_scaled_prelandmark_fig6,
  centers = k_prelandmark_traj_fig6,
  nstart = 100,
  iter.max = 100
)

patient_prelandmark_traj_cluster_fig6 <- patient_prelandmark_traj_matrix_fig6 %>%
  dplyr::select(ID) %>%
  dplyr::mutate(
    prelandmark_traj_cluster = km_prelandmark_traj_fig6$cluster
  ) %>%
  dplyr::distinct(ID, .keep_all = TRUE)

prelandmark_centers_fig6 <- as.data.frame(km_prelandmark_traj_fig6$centers) %>%
  tibble::rownames_to_column("prelandmark_traj_cluster") %>%
  dplyr::mutate(
    prelandmark_traj_cluster = as.integer(prelandmark_traj_cluster)
  ) %>%
  tidyr::pivot_longer(
    cols = dplyr::all_of(traj_cols_prelandmark_fig6),
    names_to = "time_window",
    values_to = "center_scaled"
  ) %>%
  dplyr::mutate(
    time_order = match(time_window, traj_cols_prelandmark_fig6)
  )

prelandmark_shape_stats_fig6 <- prelandmark_centers_fig6 %>%
  dplyr::arrange(prelandmark_traj_cluster, time_order) %>%
  dplyr::group_by(prelandmark_traj_cluster) %>%
  dplyr::summarise(
    v1 = center_scaled[time_order == 1][1],
    v3 = center_scaled[time_order == 3][1],
    slope = v3 - v1,
    .groups = "drop"
  )

increasing_cluster_fig6 <- prelandmark_shape_stats_fig6 %>%
  dplyr::arrange(desc(slope)) %>%
  dplyr::slice(1) %>%
  dplyr::pull(prelandmark_traj_cluster)

decreasing_cluster_fig6 <- prelandmark_shape_stats_fig6 %>%
  dplyr::arrange(slope) %>%
  dplyr::slice(1) %>%
  dplyr::pull(prelandmark_traj_cluster)

stable_cluster_fig6 <- setdiff(
  prelandmark_shape_stats_fig6$prelandmark_traj_cluster,
  c(increasing_cluster_fig6, decreasing_cluster_fig6)
)

prelandmark_cluster_label_fig6 <- tibble::tibble(
  prelandmark_traj_cluster = c(
    stable_cluster_fig6,
    decreasing_cluster_fig6,
    increasing_cluster_fig6
  ),
  Prelandmark_trajectory_archetype = c(
    "Stable pre-landmark burden",
    "Improving pre-landmark burden",
    "Worsening pre-landmark burden"
  )
)

patient_prelandmark_traj_cluster_fig6 <- patient_prelandmark_traj_cluster_fig6 %>%
  dplyr::left_join(
    prelandmark_cluster_label_fig6,
    by = "prelandmark_traj_cluster"
  ) %>%
  dplyr::mutate(
    Prelandmark_trajectory_archetype = factor(
      Prelandmark_trajectory_archetype,
      levels = c(
        "Stable pre-landmark burden",
        "Improving pre-landmark burden",
        "Worsening pre-landmark burden"
      )
    )
  ) %>%
  dplyr::distinct(ID, .keep_all = TRUE)

longitudinal_survival_fig6 <- survival_analysis_base_baseline_fig6 %>%
  dplyr::distinct(ID, .keep_all = TRUE) %>%
  dplyr::left_join(
    patient_prelandmark_features_fig6 %>%
      dplyr::select(
        ID,
        burden_0_3m,
        burden_3_6m,
        burden_6_12m,
        prelandmark_mean_burden,
        prelandmark_burden_change,
        n_prelandmark_windows
      ),
    by = "ID"
  ) %>%
  dplyr::left_join(
    patient_prelandmark_traj_cluster_fig6 %>%
      dplyr::select(
        ID,
        Prelandmark_trajectory_archetype
      ),
    by = "ID"
  ) %>%
  dplyr::filter(
    OS_time_months > landmark_months_fig6,
    !is.na(burden_0_3m),
    !is.na(OS_event),
    !is.na(Prelandmark_trajectory_archetype)
  ) %>%
  dplyr::mutate(
    OS_time_landmark_months = OS_time_months - landmark_months_fig6,
    OS_event_landmark = OS_event
  ) %>%
  dplyr::distinct(ID, .keep_all = TRUE)


fit_prelandmark_continuous_cox_fig6 <- function(exposure, label) {
  
  dat <- longitudinal_survival_fig6 %>%
    dplyr::filter(
      !is.na(.data[[exposure]]),
      OS_time_landmark_months > 0,
      !is.na(OS_event_landmark)
    ) %>%
    dplyr::mutate(
      exposure_z = z_std_fig6(.data[[exposure]])
    )
  
  covariates_use <- c(
    "Age_num",
    "Sex_factor",
    "Primary_cancer_group",
    "received_chemo",
    "received_immuno",
    "received_radiotherapy"
  )
  
  covariates_use <- covariates_use[covariates_use %in% colnames(dat)]
  
  covariates_use <- covariates_use[
    purrr::map_lgl(covariates_use, function(cc) {
      x <- dat[[cc]]
      if (is.factor(x) || is.character(x) || is.logical(x)) {
        dplyr::n_distinct(x[!is.na(x)]) >= 2
      } else {
        sum(!is.na(x)) >= 10 && sd(as.numeric(x), na.rm = TRUE) > 0
      }
    })
  ]
  
  formula_txt <- paste0(
    "survival::Surv(OS_time_landmark_months, OS_event_landmark) ~ exposure_z",
    ifelse(
      length(covariates_use) > 0,
      paste0(" + ", paste(covariates_use, collapse = " + ")),
      ""
    )
  )
  
  fit <- tryCatch(
    survival::coxph(
      as.formula(formula_txt),
      data = dat
    ),
    error = function(e) NULL
  )
  
  if (is.null(fit)) return(tibble::tibble())
  
  broom::tidy(
    fit,
    exponentiate = TRUE,
    conf.int = TRUE
  ) %>%
    dplyr::filter(term == "exposure_z") %>%
    dplyr::mutate(
      Variable_label = label,
      Model_type = "Pre-landmark continuous feature",
      N_model = fit$n,
      Events_model = fit$nevent
    )
}

prelandmark_continuous_exposures_fig6D <- tibble::tribble(
  ~exposure, ~label,
  "burden_0_3m", "Early burden, 0-3 months",
  "burden_6_12m", "Pre-landmark burden, 6-12 months",
  "prelandmark_mean_burden", "Mean pre-landmark burden",
  "prelandmark_burden_change", "Pre-landmark burden change"
)

cox_prelandmark_continuous_fig6D <- purrr::map2_dfr(
  prelandmark_continuous_exposures_fig6D$exposure,
  prelandmark_continuous_exposures_fig6D$label,
  fit_prelandmark_continuous_cox_fig6
)

trajectory_cox_data_fig6D <- longitudinal_survival_fig6 %>%
  dplyr::mutate(
    Prelandmark_trajectory_archetype = forcats::fct_relevel(
      Prelandmark_trajectory_archetype,
      "Stable pre-landmark burden"
    )
  )

fit_prelandmark_traj_cox_fig6D <- tryCatch(
  survival::coxph(
    survival::Surv(OS_time_landmark_months, OS_event_landmark) ~
      Prelandmark_trajectory_archetype + Age_num + Sex_factor + Primary_cancer_group +
      received_chemo + received_immuno + received_radiotherapy,
    data = trajectory_cox_data_fig6D
  ),
  error = function(e) NULL
)

if (!is.null(fit_prelandmark_traj_cox_fig6D)) {
  
  cox_prelandmark_trajectory_fig6D <- broom::tidy(
    fit_prelandmark_traj_cox_fig6D,
    exponentiate = TRUE,
    conf.int = TRUE
  ) %>%
    dplyr::filter(stringr::str_detect(term, "^Prelandmark_trajectory_archetype")) %>%
    dplyr::mutate(
      Variable_label = stringr::str_replace(term, "^Prelandmark_trajectory_archetype", ""),
      Variable_label = paste0("Trajectory: ", Variable_label),
      Model_type = "Pre-landmark trajectory archetype",
      N_model = fit_prelandmark_traj_cox_fig6D$n,
      Events_model = fit_prelandmark_traj_cox_fig6D$nevent
    )
  
} else {
  
  cox_prelandmark_trajectory_fig6D <- tibble::tibble()
}

cox_prelandmark_results_fig6D <- dplyr::bind_rows(
  cox_prelandmark_continuous_fig6D,
  cox_prelandmark_trajectory_fig6D
) %>%
  dplyr::mutate(
    HR_label = sprintf("%.2f (%.2f-%.2f)", estimate, conf.low, conf.high)
  )


# =========================================================
# 35. Cancer-stratified Cox models using baseline-window core score
# =========================================================

min_patients_cancer_stratified_fig6 <- 30
min_events_cancer_stratified_fig6 <- 10
exclude_other_unclassified_panelF_fig6 <- TRUE

cancer_stratified_data_summary_baseline_fig6 <- survival_analysis_base_baseline_fig6 %>%
  dplyr::filter(
    !is.na(Core_systemic_vulnerability_baseline_v2),
    !is.na(Primary_cancer_group)
  )

if (exclude_other_unclassified_panelF_fig6) {
  cancer_stratified_data_summary_baseline_fig6 <- cancer_stratified_data_summary_baseline_fig6 %>%
    dplyr::filter(as.character(Primary_cancer_group) != "Other/Unclassified")
}

cancer_stratified_data_summary_baseline_fig6 <- cancer_stratified_data_summary_baseline_fig6 %>%
  dplyr::group_by(Primary_cancer_group) %>%
  dplyr::summarise(
    N_patients = dplyr::n_distinct(ID),
    N_events = sum(OS_event == 1, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  dplyr::filter(
    N_patients >= min_patients_cancer_stratified_fig6,
    N_events >= min_events_cancer_stratified_fig6
  )

fit_cancer_stratified_core_baseline_fig6 <- function(cancer_i) {
  
  dat <- survival_analysis_base_baseline_fig6 %>%
    dplyr::filter(
      as.character(Primary_cancer_group) == as.character(cancer_i),
      !is.na(Core_systemic_vulnerability_baseline_v2),
      !is.na(OS_time_months),
      OS_time_months > 0,
      !is.na(OS_event)
    ) %>%
    dplyr::mutate(
      core_z = z_std_fig6(Core_systemic_vulnerability_baseline_v2),
      Sex_factor = factor(Sex_factor)
    )
  
  covariates_use <- c("Age_num", "Sex_factor")
  
  covariates_use <- covariates_use[covariates_use %in% colnames(dat)]
  
  covariates_use <- covariates_use[
    purrr::map_lgl(covariates_use, function(cc) {
      x <- dat[[cc]]
      if (is.factor(x) || is.character(x)) {
        dplyr::n_distinct(x[!is.na(x)]) >= 2
      } else {
        sum(!is.na(x)) >= 10 && sd(as.numeric(x), na.rm = TRUE) > 0
      }
    })
  ]
  
  formula_txt <- paste0(
    "survival::Surv(OS_time_months, OS_event) ~ core_z",
    ifelse(
      length(covariates_use) > 0,
      paste0(" + ", paste(covariates_use, collapse = " + ")),
      ""
    )
  )
  
  fit <- tryCatch(
    suppressWarnings(
      survival::coxph(
        as.formula(formula_txt),
        data = dat
      )
    ),
    error = function(e) NULL
  )
  
  if (is.null(fit)) {
    return(
      tibble::tibble(
        Primary_cancer_group = as.character(cancer_i),
        term = "core_z",
        estimate = NA_real_,
        conf.low = NA_real_,
        conf.high = NA_real_,
        p.value = NA_real_,
        N_model = nrow(dat),
        Events_model = sum(dat$OS_event == 1, na.rm = TRUE),
        Model_covariates = paste(covariates_use, collapse = " + ")
      )
    )
  }
  
  broom::tidy(
    fit,
    exponentiate = TRUE,
    conf.int = TRUE
  ) %>%
    dplyr::filter(term == "core_z") %>%
    dplyr::mutate(
      Primary_cancer_group = as.character(cancer_i),
      N_model = fit$n,
      Events_model = fit$nevent,
      Model_covariates = paste(covariates_use, collapse = " + ")
    )
}

cox_cancer_stratified_baseline_fig6F <- purrr::map_dfr(
  as.character(cancer_stratified_data_summary_baseline_fig6$Primary_cancer_group),
  fit_cancer_stratified_core_baseline_fig6
) %>%
  dplyr::left_join(
    cancer_stratified_data_summary_baseline_fig6 %>%
      dplyr::mutate(Primary_cancer_group = as.character(Primary_cancer_group)),
    by = "Primary_cancer_group"
  ) %>%
  dplyr::mutate(
    N_model = ifelse(is.na(N_model), N_patients, N_model),
    Events_model = ifelse(is.na(Events_model), N_events, Events_model),
    HR_label = ifelse(
      is.na(estimate),
      "NA",
      sprintf("%.2f (%.2f-%.2f)", estimate, conf.low, conf.high)
    ),
    P_label = ifelse(
      is.na(p.value),
      "P=NA",
      ifelse(
        p.value < 0.001,
        "P<0.001",
        paste0("P=", sprintf("%.3f", p.value))
      )
    )
  ) %>%
  dplyr::arrange(desc(estimate))


# =========================================================
# 36. Part 2 locked-number checks
# =========================================================

part2_longitudinal_object_summary <- tibble::tibble(
  object = c(
    "lab_fig5_long",
    "patient_time_marker_atlas_fig5",
    "patient_time_domain_atlas_fig5",
    "cancer_time_domain_atlas_fig5",
    "patient_time_global_burden_fig5",
    "cancer_time_burden_atlas_fig5"
  ),
  n_rows = c(
    nrow(lab_fig5_long),
    nrow(patient_time_marker_atlas_fig5),
    nrow(patient_time_domain_atlas_fig5),
    nrow(cancer_time_domain_atlas_fig5),
    nrow(patient_time_global_burden_fig5),
    nrow(cancer_time_burden_atlas_fig5)
  ),
  n_unique_ID = c(
    dplyr::n_distinct(lab_fig5_long$ID),
    dplyr::n_distinct(patient_time_marker_atlas_fig5$ID),
    dplyr::n_distinct(patient_time_domain_atlas_fig5$ID),
    NA_integer_,
    dplyr::n_distinct(patient_time_global_burden_fig5$ID),
    NA_integer_
  )
)

part2_survival_object_summary <- tibble::tibble(
  object = c(
    "survival_ready_checkB2",
    "survival_analysis_base_baseline_fig6",
    "cindex_complete_baseline_fig6",
    "longitudinal_survival_fig6"
  ),
  n_rows = c(
    nrow(survival_ready_checkB2),
    nrow(survival_analysis_base_baseline_fig6),
    nrow(cindex_complete_baseline_fig6),
    nrow(longitudinal_survival_fig6)
  ),
  n_unique_ID = c(
    dplyr::n_distinct(survival_ready_checkB2$ID),
    dplyr::n_distinct(survival_analysis_base_baseline_fig6$ID),
    dplyr::n_distinct(cindex_complete_baseline_fig6$ID),
    dplyr::n_distinct(longitudinal_survival_fig6$ID)
  ),
  n_events = c(
    sum(survival_ready_checkB2$OS_event == 1, na.rm = TRUE),
    sum(survival_analysis_base_baseline_fig6$OS_event == 1, na.rm = TRUE),
    sum(cindex_complete_baseline_fig6$OS_event == 1, na.rm = TRUE),
    sum(longitudinal_survival_fig6$OS_event_landmark == 1, na.rm = TRUE)
  ),
  n_censored = c(
    sum(survival_ready_checkB2$OS_event == 0, na.rm = TRUE),
    sum(survival_analysis_base_baseline_fig6$OS_event == 0, na.rm = TRUE),
    sum(cindex_complete_baseline_fig6$OS_event == 0, na.rm = TRUE),
    sum(longitudinal_survival_fig6$OS_event_landmark == 0, na.rm = TRUE)
  )
)

cat("\n===== Part 2 longitudinal object summary =====\n")
print(part2_longitudinal_object_summary, n = 50, width = Inf)

cat("\n===== Part 2 survival object summary =====\n")
print(part2_survival_object_summary, n = 50, width = Inf)


# =========================================================
# 37. Export Part 2 outputs
# =========================================================

write_csv_utf8(
  part2_longitudinal_object_summary,
  file.path(qc_dir, "part2_longitudinal_object_summary.csv")
)

write_csv_utf8(
  part2_survival_object_summary,
  file.path(qc_dir, "part2_survival_object_summary.csv")
)

write_csv_utf8(
  baseline_labs_patient_summary_0_3m,
  file.path(tab_dir, "baseline_labs_patient_summary_0_3m.csv")
)

write_csv_utf8(
  module_summary_baseline_v2,
  file.path(tab_dir, "baseline_window_score_component_summary_v2.csv")
)

write_csv_utf8(
  score_patient_baseline_final,
  file.path(tab_dir, "baseline_window_score_patient_final.csv")
)

write_csv_utf8(
  patient_time_marker_atlas_fig5,
  file.path(tab_dir, "patient_time_marker_atlas_fig5.csv")
)

write_csv_utf8(
  patient_time_domain_atlas_fig5,
  file.path(tab_dir, "patient_time_domain_atlas_fig5.csv")
)

write_csv_utf8(
  cancer_time_domain_atlas_fig5,
  file.path(tab_dir, "cancer_time_domain_atlas_fig5.csv")
)

write_csv_utf8(
  patient_time_global_burden_fig5,
  file.path(tab_dir, "patient_time_global_burden_fig5.csv")
)

write_csv_utf8(
  cancer_time_burden_atlas_fig5,
  file.path(tab_dir, "cancer_time_burden_atlas_fig5.csv")
)

write_csv_utf8(
  survival_analysis_base_baseline_fig6,
  file.path(tab_dir, "figure6_survival_analysis_base_table_baseline_window_scores.csv")
)

write_csv_utf8(
  km_core_baseline_summary_fig6A,
  file.path(tab_dir, "figure6_panelA_baseline_window_km_tertile_summary.csv")
)

write_csv_utf8(
  cox_baseline_results_baseline_fig6B,
  file.path(tab_dir, "figure6_panelB_baseline_window_cox_results.csv")
)

write_csv_utf8(
  cindex_summary_baseline_fig6C,
  file.path(tab_dir, "figure6_panelC_baseline_window_cindex_summary.csv")
)

write_csv_utf8(
  cindex_complete_baseline_fig6,
  file.path(tab_dir, "figure6_panelC_baseline_window_cindex_complete_case_table.csv")
)

write_csv_utf8(
  patient_prelandmark_features_fig6,
  file.path(tab_dir, "figure6_prelandmark_longitudinal_features.csv")
)

write_csv_utf8(
  patient_prelandmark_traj_cluster_fig6,
  file.path(tab_dir, "figure6_prelandmark_patient_trajectory_archetypes.csv")
)

write_csv_utf8(
  longitudinal_survival_fig6,
  file.path(tab_dir, "figure6_prelandmark_landmark_survival_table.csv")
)

write_csv_utf8(
  cox_prelandmark_results_fig6D,
  file.path(tab_dir, "figure6_panelD_prelandmark_cox_results.csv")
)

write_csv_utf8(
  cox_cancer_stratified_baseline_fig6F,
  file.path(tab_dir, "figure6_panelF_baseline_window_cancer_stratified_core_cox_age_sex_adjusted.csv")
)

saveRDS(
  list(
    lab_fig5_long = lab_fig5_long,
    lab_fig5_z = lab_fig5_z,
    baseline_labs_patient_summary_0_3m = baseline_labs_patient_summary_0_3m,
    analysis_patient_lab_baseline = analysis_patient_lab_baseline,
    analysis_patient_lab_modules_baseline_v2 = analysis_patient_lab_modules_baseline_v2,
    module_summary_baseline_v2 = module_summary_baseline_v2,
    score_patient_baseline_final = score_patient_baseline_final,
    patient_time_marker_atlas_fig5 = patient_time_marker_atlas_fig5,
    patient_time_domain_atlas_fig5 = patient_time_domain_atlas_fig5,
    cancer_time_domain_atlas_fig5 = cancer_time_domain_atlas_fig5,
    patient_time_global_burden_fig5 = patient_time_global_burden_fig5,
    cancer_time_burden_atlas_fig5 = cancer_time_burden_atlas_fig5,
    survival_ready_checkB2 = survival_ready_checkB2,
    survival_analysis_base_baseline_fig6 = survival_analysis_base_baseline_fig6,
    km_core_baseline_table_fig6A = km_core_baseline_table_fig6A,
    km_core_baseline_summary_fig6A = km_core_baseline_summary_fig6A,
    cox_baseline_results_baseline_fig6B = cox_baseline_results_baseline_fig6B,
    cindex_complete_baseline_fig6 = cindex_complete_baseline_fig6,
    cindex_summary_baseline_fig6C = cindex_summary_baseline_fig6C,
    patient_prelandmark_features_fig6 = patient_prelandmark_features_fig6,
    patient_prelandmark_traj_cluster_fig6 = patient_prelandmark_traj_cluster_fig6,
    longitudinal_survival_fig6 = longitudinal_survival_fig6,
    cox_prelandmark_results_fig6D = cox_prelandmark_results_fig6D,
    cox_cancer_stratified_baseline_fig6F = cox_cancer_stratified_baseline_fig6F,
    part2_longitudinal_object_summary = part2_longitudinal_object_summary,
    part2_survival_object_summary = part2_survival_object_summary
  ),
  file = file.path(rds_dir, "part2_baseline_window_longitudinal_survival_analysis_objects.rds")
)

writeLines(
  capture.output(sessionInfo()),
  con = file.path(qc_dir, "sessionInfo.txt")
)

cat("\n===== 01_main_pipeline_clean.R Part 2 completed successfully =====\n")
cat("Part 2 outputs written to:\n")
cat("- ", tab_dir, "\n", sep = "")
cat("- ", qc_dir, "\n", sep = "")
cat("- ", file.path(rds_dir, "part2_baseline_window_longitudinal_survival_analysis_objects.rds"), "\n", sep = "")
cat("\nThe clean reproducibility pipeline completed successfully.\n")


