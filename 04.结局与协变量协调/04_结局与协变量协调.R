suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(tidyr)
  library(stringr)
  library(purrr)
  library(tibble)
})

find_project_root <- function() {
  cwd <- normalizePath(getwd(), winslash = "/", mustWork = FALSE)
  if (basename(cwd) == "04.结局与协变量协调") {
    return(dirname(cwd))
  }
  cwd
}

PROJECT_ROOT <- find_project_root()
WORK_DIR <- file.path(PROJECT_ROOT, "04.结局与协变量协调")
CLEAN_DIR <- file.path(WORK_DIR, "clean")
TABLE_DIR <- file.path(WORK_DIR, "table")
PLOT_DIR <- file.path(WORK_DIR, "plot")

dir.create(CLEAN_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(TABLE_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(PLOT_DIR, recursive = TRUE, showWarnings = FALSE)

config <- list(
  charls_path = file.path(PROJECT_ROOT, "02.CHARLS听力数据整理", "clean", "charls_2015_analysis.csv"),
  nhanes_self_path = file.path(PROJECT_ROOT, "03.NHANES听力数据整理", "clean", "nhanes_hearing_self_analysis.csv"),
  nhanes_audio_path = file.path(PROJECT_ROOT, "03.NHANES听力数据整理", "clean", "nhanes_audiometry_validation.csv"),
  age_min = 60L
)

analysis_vars <- c(
  "unique_id", "source_dataset", "study", "country", "source_wave", "id",
  "hearing_loss_self_main", "hearing_loss_self_strict", "hearing_aid_use",
  "age", "age_group", "sex", "education_group", "marital_status",
  "smoking", "alcohol_use", "phys_active", "hypertension_history",
  "diabetes_history", "self_rated_health", "depression_score",
  "sleep_duration", "sbp", "height_cm", "weight_kg", "waist_cm",
  "bmi", "whtr", "hba1c", "fpg", "tg", "hdl", "ldl", "tc",
  "creatinine", "uric_acid", "cystatin_c", "crp",
  "adl_4_score", "adl_6_score", "iadl_3_score", "iadl_5_score",
  "mobility_score", "word_recall_total", "immediate_recall",
  "delayed_recall", "orientation_score", "serial7_score", "drawing_task",
  "life_satisfaction", "social_activity", "stroke_history",
  "heart_disease_history", "lung_disease_history", "kidney_disease_history",
  "arthritis_history", "psychiatric_history", "asthma_history",
  "cancer_history", "liver_disease_history", "digestive_disease_history",
  "memory_problem_history", "hospital_last_year", "doctor_visit_last_month",
  "doctor_visit_count_last_month", "oop_doctor_last_month",
  "oop_hospital_last_year", "public_health_insurance", "residence_rural",
  "hukou_rural", "hukou_status", "household_size", "coupled_household",
  "currently_working", "labor_force_status", "work_limitation_health",
  "financial_assets", "nonhousing_wealth", "total_wealth"
)

nhanes_specific_vars <- c(
  "race_ethnicity", "pir", "strata", "psu", "weight_int", "weight_mec",
  "weight_fasting", "bp_medication", "noise_work", "noise_recreation",
  "hearing_protection_use", "hearing_loss_pta20", "hearing_loss_pta35",
  "pta4_right", "pta4_left", "pta4_better",
  "family_size", "thyroid_problem_history", "gout_history",
  "hospital_count_last_year", "doctor_visit_last_year",
  "doctor_visit_count_last_year", "usual_place_care",
  "mental_health_visit_last_year", "health_insurance_coverage",
  "private_health_insurance", "medicare_coverage", "medicaid_coverage",
  "prescription_coverage", "uninsured_last_year", "work_hours_last_week",
  "work_full_time", "nhanes_pfq_walk_equipment",
  "nhanes_pfq_memory_limitation", "nhanes_pfq_any_limitation",
  "nhanes_pfq_activity_difficulty_count", "nhanes_dlq_hearing_disability",
  "nhanes_dlq_cognitive_disability", "nhanes_dlq_mobility_disability",
  "nhanes_dlq_adl_disability", "nhanes_dlq_errands_disability",
  "nhanes_dlq_disability_count"
)

clean_text <- function(x) {
  x <- as.character(x)
  x <- str_squish(x)
  x[x %in% c("", "NA", "NaN", "NULL")] <- NA_character_
  x
}

strip_numeric_prefix <- function(x) {
  x <- clean_text(x)
  str_replace(x, "^[0-9]+\\.", "")
}

standardize_education <- function(x) {
  raw <- clean_text(x)
  low <- str_to_lower(raw)

  case_when(
    raw %in% c("低", "中", "高") ~ raw,
    str_detect(low, "^<high school$|less than|illiterate|primary|elementary") ~ "低",
    str_detect(low, "high school|secondary|middle school|ged|vocational") ~ "中",
    str_detect(low, "college|university|tertiary|bachelor|master|doctor") ~ "高",
    TRUE ~ NA_character_
  )
}

standardize_marital <- function(x) {
  raw <- clean_text(x)
  low <- str_to_lower(raw)

  case_when(
    raw %in% c("已婚/同居", "离婚/分居", "丧偶", "未婚") ~ raw,
    str_detect(low, "married|partner") ~ "已婚/同居",
    str_detect(low, "divorced|separated") ~ "离婚/分居",
    str_detect(low, "widowed") ~ "丧偶",
    str_detect(low, "never") ~ "未婚",
    TRUE ~ NA_character_
  )
}

standardize_smoking <- function(x) {
  raw <- clean_text(x)
  low <- str_to_lower(raw)

  case_when(
    raw %in% c("从不吸烟", "既往吸烟", "当前吸烟") ~ raw,
    str_detect(low, "never") ~ "从不吸烟",
    str_detect(low, "former") ~ "既往吸烟",
    str_detect(low, "current") ~ "当前吸烟",
    TRUE ~ NA_character_
  )
}

standardize_alcohol <- function(x) {
  raw <- clean_text(x)
  low <- str_to_lower(raw)

  case_when(
    raw %in% c("从不饮酒", "既往饮酒", "当前饮酒") ~ raw,
    str_detect(low, "never") ~ "从不饮酒",
    str_detect(low, "former") ~ "既往饮酒",
    str_detect(low, "current") ~ "当前饮酒",
    TRUE ~ NA_character_
  )
}

standardize_self_rated_health <- function(x) {
  raw <- strip_numeric_prefix(x)
  low <- str_to_lower(raw)

  case_when(
    str_detect(low, "^excellent$") ~ "Excellent",
    str_detect(low, "^very good$") ~ "Very good",
    str_detect(low, "^good$") ~ "Good",
    str_detect(low, "^fair$") ~ "Fair",
    str_detect(low, "^poor$") ~ "Poor",
    TRUE ~ NA_character_
  )
}

standardize_binary_numeric <- function(x) {
  out <- suppressWarnings(as.integer(as.numeric(x)))
  out[!out %in% c(0L, 1L)] <- NA_integer_
  out
}

add_missing_columns <- function(df, cols) {
  missing_cols <- setdiff(cols, names(df))
  for (nm in missing_cols) {
    df[[nm]] <- NA
  }
  df
}

read_input <- function(path) {
  if (!file.exists(path)) {
    return(NULL)
  }
  readr::read_csv(path, show_col_types = FALSE, progress = FALSE)
}

standardize_dataset <- function(df, dataset_name) {
  if (is.null(df)) {
    return(NULL)
  }

  df <- add_missing_columns(df, c(analysis_vars, nhanes_specific_vars, "wave", "cycle"))

  source_wave_vec <- if ("wave" %in% names(df) && any(!is.na(df$wave))) {
    df$wave
  } else {
    df$cycle
  }

  df |>
    mutate(
      source_dataset = dataset_name,
      source_wave = clean_text(source_wave_vec),
      id = clean_text(id),
      strata = clean_text(strata),
      psu = clean_text(psu),
      unique_id = paste(dataset_name, id, sep = "_"),
      hearing_loss_self_main = standardize_binary_numeric(hearing_loss_self_main),
      hearing_loss_self_strict = standardize_binary_numeric(hearing_loss_self_strict),
      hearing_aid_use = standardize_binary_numeric(hearing_aid_use),
      phys_active = standardize_binary_numeric(phys_active),
      hypertension_history = standardize_binary_numeric(hypertension_history),
      diabetes_history = standardize_binary_numeric(diabetes_history),
      social_activity = standardize_binary_numeric(social_activity),
      stroke_history = standardize_binary_numeric(stroke_history),
      heart_disease_history = standardize_binary_numeric(heart_disease_history),
      lung_disease_history = standardize_binary_numeric(lung_disease_history),
      kidney_disease_history = standardize_binary_numeric(kidney_disease_history),
      arthritis_history = standardize_binary_numeric(arthritis_history),
      psychiatric_history = standardize_binary_numeric(psychiatric_history),
      asthma_history = standardize_binary_numeric(asthma_history),
      cancer_history = standardize_binary_numeric(cancer_history),
      liver_disease_history = standardize_binary_numeric(liver_disease_history),
      digestive_disease_history = standardize_binary_numeric(digestive_disease_history),
      memory_problem_history = standardize_binary_numeric(memory_problem_history),
      hospital_last_year = standardize_binary_numeric(hospital_last_year),
      doctor_visit_last_month = standardize_binary_numeric(doctor_visit_last_month),
      public_health_insurance = standardize_binary_numeric(public_health_insurance),
      residence_rural = standardize_binary_numeric(residence_rural),
      hukou_rural = standardize_binary_numeric(hukou_rural),
      coupled_household = standardize_binary_numeric(coupled_household),
      currently_working = standardize_binary_numeric(currently_working),
      work_limitation_health = standardize_binary_numeric(work_limitation_health),
      sex = clean_text(sex),
      age_group = clean_text(age_group),
      education_group = standardize_education(education_group),
      marital_status = standardize_marital(marital_status),
      smoking = standardize_smoking(smoking),
      alcohol_use = standardize_alcohol(alcohol_use),
      self_rated_health = standardize_self_rated_health(self_rated_health)
    ) |>
    select(any_of(c(analysis_vars, nhanes_specific_vars)))
}

input_status <- function(paths) {
  imap_dfr(paths, function(path, input_name) {
    exists <- file.exists(path)
    if (!exists) {
      return(tibble(
        input_name = input_name,
        path = normalizePath(path, winslash = "/", mustWork = FALSE),
        exists = FALSE,
        n_rows = NA_integer_,
        n_cols = NA_integer_,
        last_write_time = NA_character_
      ))
    }

    df0 <- readr::read_csv(path, n_max = 0, show_col_types = FALSE, progress = FALSE)
    info <- file.info(path)
    tibble(
      input_name = input_name,
      path = normalizePath(path, winslash = "/", mustWork = TRUE),
      exists = TRUE,
      n_rows = length(readr::read_lines(path, progress = FALSE)) - 1L,
      n_cols = ncol(df0),
      last_write_time = as.character(info$mtime)
    )
  })
}

build_sample_flow <- function(df) {
  df |>
    group_by(source_dataset) |>
    summarise(
      input_rows = n(),
      age_nonmissing = sum(!is.na(age)),
      age_ge_60 = sum(!is.na(age) & age >= 60),
      main_outcome_nonmissing = sum(!is.na(hearing_loss_self_main)),
      strict_outcome_nonmissing = sum(!is.na(hearing_loss_self_strict)),
      analysis_rows = sum(!is.na(age) & age >= 60 & !is.na(hearing_loss_self_main)),
      .groups = "drop"
    )
}

build_missing_summary <- function(df, vars) {
  df |>
    select(any_of(c("source_dataset", vars))) |>
    pivot_longer(
      -source_dataset,
      names_to = "variable",
      values_to = "value",
      values_transform = list(value = as.character)
    ) |>
    group_by(source_dataset, variable) |>
    summarise(
      n_total = n(),
      n_missing = sum(is.na(value) | value == ""),
      pct_missing = round(n_missing / n_total * 100, 2),
      .groups = "drop"
    ) |>
    arrange(source_dataset, desc(pct_missing), variable)
}

build_variable_map <- function() {
  tribble(
    ~standard_name, ~label_cn, ~role, ~charls_source, ~nhanes_source, ~comparability, ~note,
    "hearing_loss_self_main", "自评听力损失主结局", "outcome", "DA039: fair/poor", "AUQ054: a little trouble or worse", "近似可比", "两库均为自评听力，但回答选项和语义不同",
    "hearing_loss_self_strict", "自评听力损失严格结局", "outcome", "DA039: poor", "AUQ054: moderate trouble/a lot of trouble/deaf", "近似可比", "用于敏感性分析",
    "hearing_aid_use", "助听器使用", "outcome_related", "DA038", "hearing aid/device related variable", "近似可比", "CHARLS 当前缺失比例极高，慎用",
    "age", "年龄", "demographic", "r3agey", "RIDAGEYR", "完全可比", "连续年龄，单位为岁",
    "age_group", "年龄组", "demographic", "derived", "derived", "完全可比", "统一为 60-69/70-79/80+",
    "sex", "性别", "demographic", "ragender", "RIAGENDR", "完全可比", "统一为 Male/Female",
    "education_group", "教育水平", "socioeconomic", "raeducl", "DMDEDUC2", "近似可比", "统一为低/中/高，但两库教育制度不同",
    "marital_status", "婚姻状态", "socioeconomic", "r3mstat", "DMDMARTL/DMDMARTZ", "近似可比", "统一为已婚/同居、丧偶、离婚/分居、未婚",
    "smoking", "吸烟状态", "lifestyle", "r3smokev/r3smoken", "SMQ020/SMQ040", "近似可比", "统一为从不/既往/当前吸烟",
    "alcohol_use", "饮酒状态", "lifestyle", "r3drinkev/r3drinkl", "ALQ variables", "近似可比", "统一为从不/既往/当前饮酒，NHANES 缺失较多",
    "phys_active", "体力活动", "lifestyle", "r3vgact_c/r3mdact_c/r3ltact_c", "PAQ variables", "近似可比", "统一为是否有体力活动，问卷口径不同",
    "hypertension_history", "高血压史", "medical_history", "r3hibpe", "BPQ020 or measured BP derived", "近似可比", "以既往诊断/问卷为主",
    "diabetes_history", "糖尿病史", "medical_history", "r3diabe", "DIQ010", "近似可比", "以既往诊断/问卷为主",
    "self_rated_health", "自评健康", "health_status", "r3shlta", "HUQ010", "近似可比", "统一为 Excellent/Very good/Good/Fair/Poor",
    "depression_score", "抑郁评分", "mental_health", "r3cesd10", "PHQ-9 derived score", "近似可比", "量表不同，后续更适合标准化或分层",
    "sleep_duration", "睡眠时长", "lifestyle", NA, "SLD variables", "不可比", "CHARLS 当前未找到可直接对齐变量",
    "sbp", "收缩压", "biomarker", "r3systo", "BPX derived", "近似可比", "测量流程和权重不同",
    "height_cm", "身高", "anthropometry", "r3mheight", "BMXHT", "近似可比", "单位统一为 cm",
    "weight_kg", "体重", "anthropometry", "r3mweight", "BMXWT", "近似可比", "单位统一为 kg",
    "waist_cm", "腰围", "anthropometry", "r3mwaist", "BMXWAIST", "近似可比", "单位统一为 cm",
    "bmi", "BMI", "derived", "r3mbmi/derived", "BMXBMI/derived", "近似可比", "统一为 kg/m2",
    "whtr", "腰围身高比", "derived", "derived", "derived", "近似可比", "后续非线性分析主暴露",
    "hba1c", "糖化血红蛋白", "biomarker", "bl_hbalc", "GHB", "近似可比", "实验室平台不同",
    "fpg", "空腹血糖", "biomarker", "bl_glu", "GLU fasting", "近似可比", "注意空腹权重和单位",
    "tg", "甘油三酯", "biomarker", "bl_tg", "TRIGLY", "近似可比", "注意单位和空腹状态",
    "hdl", "HDL 胆固醇", "biomarker", "bl_hdl", "HDL", "近似可比", "实验室平台不同",
    "ldl", "LDL 胆固醇", "biomarker", "bl_ldl", "LDL", "近似可比", "实验室平台不同",
    "tc", "总胆固醇", "biomarker", "bl_cho", "TCHOL", "近似可比", "实验室平台不同",
    "creatinine", "肌酐", "biomarker", "bl_crea", "CREAT", "近似可比", "实验室平台不同",
    "uric_acid", "尿酸", "biomarker", "bl_ua", "URXUAS", "近似可比", "实验室平台不同",
    "cystatin_c", "胱抑素 C", "biomarker", "bl_cysc", NA, "不可比", "NHANES 当前整理结果为缺失",
    "crp", "C 反应蛋白", "biomarker", "bl_crp", "CRP", "近似可比", "实验室平台不同",
    "adl_4_score", "4项ADL困难评分", "function_status", "r3adla_c", NA, "仅CHARLS", "用于中国老年样本功能状态增强建模",
    "adl_6_score", "6项ADL困难评分", "function_status", "r3adlab_c", NA, "仅CHARLS", "用于中国老年样本功能状态增强建模",
    "iadl_3_score", "3项IADL困难评分", "function_status", "r3iadla", NA, "仅CHARLS", "用于中国老年样本功能状态增强建模",
    "iadl_5_score", "5项IADL困难评分", "function_status", "r3iadlza", NA, "仅CHARLS", "用于中国老年样本功能状态增强建模",
    "mobility_score", "行动能力困难评分", "function_status", "r3mobilsev", NA, "仅CHARLS", "用于中国老年样本功能状态增强建模",
    "word_recall_total", "词语回忆总分", "cognition", "r3tr20", NA, "仅CHARLS", "认知功能变量，缺失较功能变量更高",
    "immediate_recall", "即时词语回忆", "cognition", "r3imrc", NA, "仅CHARLS", "认知功能变量",
    "delayed_recall", "延迟词语回忆", "cognition", "r3dlrc", NA, "仅CHARLS", "认知功能变量",
    "orientation_score", "时间定向评分", "cognition", "r3orient", NA, "仅CHARLS", "认知功能变量",
    "serial7_score", "连续减7评分", "cognition", "r3ser7", NA, "仅CHARLS", "认知功能变量，缺失相对较高",
    "drawing_task", "画图任务", "cognition", "r3draw", NA, "仅CHARLS", "认知功能变量",
    "life_satisfaction", "生活满意度", "psychosocial", "r3satlife", NA, "仅CHARLS", "社会心理状态变量",
    "social_activity", "参加社会活动", "psychosocial", "r3socwk", NA, "仅CHARLS", "二分类社会参与变量",
    "stroke_history", "中风史", "medical_history", "r3stroke", "MCQ160F", "近似可比", "两库均为医生告知/既往诊断口径",
    "heart_disease_history", "心脏病史", "medical_history", "r3hearte", "MCQ160B/C/D/E", "近似可比", "NHANES 合并心衰、冠心病、心绞痛、心梗",
    "lung_disease_history", "肺病史", "medical_history", "r3lunge", "MCQ160G/K/P", "近似可比", "NHANES 合并肺气肿、慢性支气管炎、COPD",
    "kidney_disease_history", "肾病史", "medical_history", "r3kidneye", NA, "仅CHARLS", "扩展慢病史",
    "arthritis_history", "关节炎史", "medical_history", "r3arthre", "MCQ160A", "近似可比", "两库均为既往诊断口径",
    "psychiatric_history", "精神疾病史", "medical_history", "r3psyche", NA, "仅CHARLS", "扩展慢病史",
    "asthma_history", "哮喘史", "medical_history", "r3asthmae", "MCQ010", "近似可比", "两库均为既往诊断口径",
    "cancer_history", "癌症史", "medical_history", "r3cancre", "MCQ220", "近似可比", "两库均为既往诊断口径",
    "liver_disease_history", "肝病史", "medical_history", "r3livere", "MCQ160L", "近似可比", "两库均为既往诊断口径",
    "digestive_disease_history", "消化系统疾病史", "medical_history", "r3digeste", NA, "仅CHARLS", "扩展慢病史",
    "memory_problem_history", "记忆问题史", "medical_history", "r3memrye", NA, "仅CHARLS", "扩展慢病史",
    "hospital_last_year", "过去一年住院", "healthcare_use", "r3hosp1y", "HUQ071", "近似可比", "两库均为过去一年住院",
    "doctor_visit_last_month", "过去一月门诊", "healthcare_use", "r3doctor1m", NA, "仅CHARLS", "医疗利用变量",
    "doctor_visit_count_last_month", "过去一月门诊次数", "healthcare_use", "r3doctim1m", NA, "仅CHARLS", "医疗利用变量",
    "oop_doctor_last_month", "过去一月门诊自付费用", "healthcare_use", "r3oopdoc1m", NA, "仅CHARLS", "右偏费用变量，后续用log1p派生",
    "oop_hospital_last_year", "过去一年住院自付费用", "healthcare_use", "r3oophos1y", NA, "仅CHARLS", "右偏费用变量，后续用log1p派生",
    "public_health_insurance", "公共医疗保险覆盖", "healthcare_use", "r3higov", "HIQ031/032 public plans or HIQ260", "近似可比", "NHANES 合并 Medicare、Medicaid、州/政府保险等",
    "residence_rural", "农村居住地", "socioeconomic", "h3rural", NA, "仅CHARLS", "城乡差异分析变量",
    "hukou_rural", "农村户口", "socioeconomic", "r3rural2", NA, "仅CHARLS", "户口差异分析变量",
    "hukou_status", "户口类型", "socioeconomic", "r3hukou", NA, "仅CHARLS", "分类户口变量",
    "household_size", "家庭人数", "socioeconomic", "h3hhres", "DMDHHSIZ", "近似可比", "NHANES 2015-2016 可用，P 周期缺失",
    "coupled_household", "家庭中有配偶/伴侣", "socioeconomic", "h3cpl", NA, "仅CHARLS", "家庭结构变量",
    "currently_working", "当前工作", "work_status", "r3work", "OCD150", "近似可比", "NHANES 基于过去一周工作状态",
    "labor_force_status", "劳动状态", "work_status", "r3lbrf_c", "OCD150", "近似可比", "两库分类口径不同，适合样本内模型",
    "work_limitation_health", "健康限制工作", "work_status", "r3hlthlm", "PFQ049/PFQ051", "近似可比", "NHANES PFQ 仅 2015-2016 可用",
    "financial_assets", "金融资产", "wealth", "h3atotfa", NA, "仅CHARLS", "财富变量，缺失较高且右偏",
    "nonhousing_wealth", "非住房财富", "wealth", "h3atotf", NA, "仅CHARLS", "财富变量，缺失较高且右偏",
    "total_wealth", "总财富", "wealth", "h3atotb", NA, "仅CHARLS", "财富变量，缺失最高，谨慎解释",
    "race_ethnicity", "种族/族裔", "nhanes_specific", NA, "RIDRETH variables", "仅NHANES", "仅用于美国样本内扩展分析",
    "noise_work", "职业噪声暴露", "nhanes_specific", NA, "AUQ noise variable", "仅NHANES", "仅用于 NHANES 扩展分析",
    "noise_recreation", "娱乐噪声暴露", "nhanes_specific", NA, "AUQ noise variable", "仅NHANES", "仅用于 NHANES 扩展分析",
    "hearing_loss_pta20", "纯音测听听损 >20 dB", "nhanes_validation", NA, "AUX derived", "仅NHANES", "客观结局验证，不纳入中美自评主分析",
    "hearing_loss_pta35", "纯音测听听损 >35 dB", "nhanes_validation", NA, "AUX derived", "仅NHANES", "严格客观结局验证"
    , "family_size", "家庭规模", "nhanes_specific", NA, "DMDFMSIZ", "仅NHANES", "NHANES 2015-2016 可用，P 周期缺失",
    "thyroid_problem_history", "甲状腺疾病史", "nhanes_specific", NA, "MCQ160M", "仅NHANES", "扩展共病变量",
    "gout_history", "痛风史", "nhanes_specific", NA, "MCQ160N", "仅NHANES", "扩展共病变量，P 周期可能缺失",
    "hospital_count_last_year", "过去一年住院次数", "nhanes_specific", NA, "HUD080", "仅NHANES", "2015-2016 可用",
    "doctor_visit_last_year", "过去一年门诊/就医", "nhanes_specific", NA, "HUQ051", "仅NHANES", "由过去一年就医次数派生",
    "doctor_visit_count_last_year", "过去一年门诊/就医次数分组", "nhanes_specific", NA, "HUQ051", "仅NHANES", "NHANES 为分组编码，不是精确次数",
    "usual_place_care", "有固定就医地点", "nhanes_specific", NA, "HUQ030", "仅NHANES", "医疗可及性变量",
    "mental_health_visit_last_year", "过去一年心理健康就诊", "nhanes_specific", NA, "HUQ090", "仅NHANES", "医疗利用变量",
    "health_insurance_coverage", "任意医保覆盖", "nhanes_specific", NA, "HIQ011", "仅NHANES", "保险覆盖总变量",
    "private_health_insurance", "私人医保覆盖", "nhanes_specific", NA, "HIQ031A/HIQ032A", "仅NHANES", "保险类型变量",
    "medicare_coverage", "Medicare 覆盖", "nhanes_specific", NA, "HIQ031B/HIQ032B/HIQ260", "仅NHANES", "美国医保类型",
    "medicaid_coverage", "Medicaid 覆盖", "nhanes_specific", NA, "HIQ031D/HIQ032D", "仅NHANES", "美国医保类型",
    "prescription_coverage", "处方药覆盖", "nhanes_specific", NA, "HIQ270", "仅NHANES", "医保待遇变量",
    "uninsured_last_year", "过去一年曾无医保", "nhanes_specific", NA, "HIQ210", "仅NHANES", "医疗保障不稳定性",
    "work_hours_last_week", "过去一周工作时长", "nhanes_specific", NA, "OCQ180", "仅NHANES", "工作负荷变量",
    "work_full_time", "通常全职工作", "nhanes_specific", NA, "OCQ210", "仅NHANES", "工作状态变量",
    "nhanes_pfq_walk_equipment", "因健康问题需设备行走", "nhanes_specific", NA, "PFQ054", "仅NHANES", "PFQ 仅 2015-2016 可用",
    "nhanes_pfq_memory_limitation", "记忆/困惑导致受限", "nhanes_specific", NA, "PFQ057", "仅NHANES", "PFQ 仅 2015-2016 可用",
    "nhanes_pfq_any_limitation", "PFQ任一活动受限", "nhanes_specific", NA, "PFQ049/051/054/057/059", "仅NHANES", "PFQ 仅 2015-2016 可用",
    "nhanes_pfq_activity_difficulty_count", "PFQ活动困难计数", "nhanes_specific", NA, "PFQ061A-T", "仅NHANES", "PFQ 仅 2015-2016 可用",
    "nhanes_dlq_hearing_disability", "DLQ严重听力困难", "nhanes_specific", NA, "DLQ010", "仅NHANES", "DLQ 仅 2015-2016 可用",
    "nhanes_dlq_cognitive_disability", "DLQ严重认知困难", "nhanes_specific", NA, "DLQ040", "仅NHANES", "DLQ 仅 2015-2016 可用",
    "nhanes_dlq_mobility_disability", "DLQ严重行走困难", "nhanes_specific", NA, "DLQ050", "仅NHANES", "DLQ 仅 2015-2016 可用",
    "nhanes_dlq_adl_disability", "DLQ穿衣/洗澡困难", "nhanes_specific", NA, "DLQ060", "仅NHANES", "DLQ 仅 2015-2016 可用",
    "nhanes_dlq_errands_disability", "DLQ独自办事困难", "nhanes_specific", NA, "DLQ080", "仅NHANES", "DLQ 仅 2015-2016 可用",
    "nhanes_dlq_disability_count", "DLQ残疾困难计数", "nhanes_specific", NA, "DLQ010/020/040/050/060/080", "仅NHANES", "DLQ 仅 2015-2016 可用"
  )
}

build_outcome_definition_table <- function() {
  tribble(
    ~dataset, ~outcome, ~source_variable, ~positive_definition, ~analysis_role, ~note,
    "CHARLS", "hearing_loss_self_main", "DA039", "fair 或 poor 记为 1", "主结局", "自评听力，适合中国老年样本主分析",
    "CHARLS", "hearing_loss_self_strict", "DA039", "poor 记为 1", "敏感性结局", "严格定义，减少轻度自评差异影响",
    "NHANES", "hearing_loss_self_main", "AUQ054", "a little trouble/moderate trouble/a lot of trouble/deaf 记为 1", "主结局", "自评听力，适合美国老年样本主分析",
    "NHANES", "hearing_loss_self_strict", "AUQ054", "moderate trouble/a lot of trouble/deaf 记为 1", "敏感性结局", "严格定义，便于与 CHARLS strict 对照",
    "NHANES", "hearing_loss_pta20", "AUX pure-tone audiometry", "better-ear PTA4 > 20 dB 记为 1", "客观验证结局", "仅 NHANES，主要为 70+ 子样本",
    "NHANES", "hearing_loss_pta35", "AUX pure-tone audiometry", "better-ear PTA4 > 35 dB 记为 1", "严格客观验证结局", "仅 NHANES，主要为 70+ 子样本"
  )
}

main <- function() {
  paths <- c(
    charls_2015 = config$charls_path,
    nhanes_self = config$nhanes_self_path,
    nhanes_audiometry = config$nhanes_audio_path
  )

  status_tbl <- input_status(paths)
  write_csv(status_tbl, file.path(TABLE_DIR, "harmonized_input_status.csv"))

  charls_raw <- read_input(config$charls_path)
  nhanes_self_raw <- read_input(config$nhanes_self_path)
  nhanes_audio_raw <- read_input(config$nhanes_audio_path)

  charls_std <- standardize_dataset(charls_raw, "CHARLS")
  nhanes_self_std <- standardize_dataset(nhanes_self_raw, "NHANES")
  nhanes_audio_std <- standardize_dataset(nhanes_audio_raw, "NHANES_AUDIOMETRY")

  combined <- bind_rows(compact(list(charls_std, nhanes_self_std))) |>
    filter(!is.na(age), age >= config$age_min)

  analysis_df <- combined |>
    filter(!is.na(hearing_loss_self_main)) |>
    select(any_of(analysis_vars), any_of(nhanes_specific_vars))

  audio_df <- nhanes_audio_std |>
    filter(!is.na(age), age >= config$age_min) |>
    select(any_of(analysis_vars), any_of(nhanes_specific_vars))

  variable_map <- build_variable_map()
  outcome_tbl <- build_outcome_definition_table()
  sample_flow <- build_sample_flow(combined)
  missing_summary <- build_missing_summary(combined, c(analysis_vars, nhanes_specific_vars))

  write_csv(combined, file.path(CLEAN_DIR, "hearing_harmonized_combined.csv"))
  write_csv(analysis_df, file.path(CLEAN_DIR, "hearing_harmonized_analysis.csv"))
  write_csv(audio_df, file.path(CLEAN_DIR, "nhanes_audiometry_harmonized_validation.csv"))

  write_csv(variable_map, file.path(TABLE_DIR, "harmonized_variable_dictionary.csv"))
  write_csv(variable_map, file.path(TABLE_DIR, "variable_harmonization_map.csv"))
  write_csv(outcome_tbl, file.path(TABLE_DIR, "outcome_definition_compare.csv"))
  write_csv(sample_flow, file.path(TABLE_DIR, "harmonized_sample_flow.csv"))
  write_csv(missing_summary, file.path(TABLE_DIR, "harmonized_missing_summary.csv"))

  message("Outcome and covariate harmonization completed.")
  message("Combined rows: ", nrow(combined))
  message("Analysis rows with main outcome: ", nrow(analysis_df))
  message("NHANES audiometry validation rows: ", nrow(audio_df))
  message("Output: ", normalizePath(WORK_DIR, winslash = "/", mustWork = TRUE))
}

main()
