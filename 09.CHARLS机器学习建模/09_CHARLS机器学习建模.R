suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(tidyr)
  library(stringr)
  library(purrr)
  library(tibble)
  library(ggplot2)
  library(data.table)
  library(mlr3)
  library(mlr3learners)
  library(mlr3pipelines)
  library(mlr3extralearners)
  library(mlr3tuning)
  library(paradox)
  library(pROC)
})

find_project_root <- function() {
  cwd <- normalizePath(getwd(), winslash = "/", mustWork = FALSE)
  if (basename(cwd) == "09.CHARLS机器学习建模") {
    return(dirname(cwd))
  }
  cwd
}

PROJECT_ROOT <- find_project_root()
source(file.path(PROJECT_ROOT, "00_plot_style.R"))
WORK_DIR <- file.path(PROJECT_ROOT, "09.CHARLS机器学习建模")
CLEAN_DIR <- file.path(WORK_DIR, "clean")
TABLE_DIR <- file.path(WORK_DIR, "table")
PLOT_DIR <- file.path(WORK_DIR, "plot")
MODEL_DIR <- file.path(WORK_DIR, "model")

dir.create(CLEAN_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(TABLE_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(PLOT_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(MODEL_DIR, recursive = TRUE, showWarnings = FALSE)

config <- list(
  derived_analysis_path = file.path(PROJECT_ROOT, "05.派生指标构建", "clean", "hearing_derived_analysis.csv"),
  seed = 20260427L,
  train_ratio = 0.70,
  cv_folds = 3L,
  tuning_folds = 2L,
  tuning_evals = 3L,
  tuning_evals_by_model = c(
    decision_tree = 3L,
    random_forest = 2L,
    xgboost = 3L,
    lightgbm = 3L,
    catboost = 3L
  ),
  permutation_repeats = 1L,
  target = "hearing_loss",
  cv_model_ids = c("featureless", "regularized_logistic"),
  tuned_model_ids = c(
    "decision_tree", "random_forest",
    "xgboost", "lightgbm", "catboost"
  )
)

set.seed(config$seed)
if (requireNamespace("lgr", quietly = TRUE)) {
  lgr::get_logger("mlr3")$set_threshold("warn")
}

base_raw_predictors <- c(
  "age", "sex", "education_group", "marital_status",
  "smoking", "alcohol_use", "phys_active",
  "hypertension_enhanced", "diabetes_enhanced", "self_rated_health",
  "depression_score", "sbp",
  "bmi", "waist_cm", "whtr",
  "hba1c", "fpg", "tg", "hdl", "ldl", "tc",
  "creatinine", "uric_acid", "crp",
  "tyg", "aip", "vai", "egfr_ckdepi_2021",
  "ckd_egfr_lt60", "dyslipidemia_any", "metabolic_risk_count"
)

functional_predictors <- c(
  "adl_4_score", "adl_6_score", "iadl_3_score", "iadl_5_score",
  "mobility_score", "functional_limitation_count",
  "adl_iadl_limitation_count", "any_functional_limitation",
  "functional_limitation_burden_group"
)

cognition_predictors <- c(
  "word_recall_total", "immediate_recall", "delayed_recall",
  "orientation_score", "serial7_score", "drawing_task",
  "cognition_total_score", "cognition_mean_score", "cognition_z",
  "low_cognition_quartile"
)

comorbidity_predictors <- c(
  "stroke_history", "heart_disease_history", "lung_disease_history",
  "kidney_disease_history", "arthritis_history", "psychiatric_history",
  "asthma_history", "cancer_history", "liver_disease_history",
  "digestive_disease_history", "memory_problem_history",
  "comorbidity_count", "expanded_comorbidity_count",
  "severe_comorbidity_count", "comorbidity_burden_group",
  "expanded_comorbidity_burden_group"
)

healthcare_social_wealth_predictors <- c(
  "life_satisfaction", "social_activity", "hospital_last_year",
  "doctor_visit_last_month", "doctor_visit_count_last_month",
  "doctor_visit_any", "healthcare_use_count", "healthcare_use_any",
  "log_oop_doctor_last_month",
  "log_oop_hospital_last_year", "public_health_insurance",
  "residence_rural", "hukou_rural", "hukou_status", "household_size",
  "coupled_household", "currently_working", "labor_force_status",
  "work_limitation_health", "log_financial_assets",
  "log_nonhousing_wealth", "financial_assets_quartile",
  "nonhousing_wealth_quartile", "social_vulnerability_count"
)

raw_predictors <- unique(c(
  base_raw_predictors,
  functional_predictors,
  cognition_predictors,
  comorbidity_predictors,
  healthcare_social_wealth_predictors
))

base_engineered_predictors <- c(
  "age_sq", "age_group_ml",
  "bmi_sq", "bmi_group_asia",
  "whtr_sq", "whtr_group",
  "waist_bmi_ratio",
  "non_hdl", "tc_hdl_ratio", "tg_hdl_ratio", "ldl_hdl_ratio",
  "log_tg", "log_crp",
  "depression_high",
  "age_whtr", "age_depression_score",
  "metabolic_hypertension_combo",
  "cardiometabolic_burden",
  "obesity_hypertension_combo"
)

extended_engineered_predictors <- c(
  "functional_limitation_high", "age_functional_limitation",
  "age_cognition_z", "cognition_function_combo",
  "comorbidity_function_combo", "healthcare_comorbidity_combo",
  "social_wealth_risk"
)

engineered_predictors <- unique(c(base_engineered_predictors, extended_engineered_predictors))

categorical_predictors <- c(
  "sex", "education_group", "marital_status", "smoking", "alcohol_use",
  "phys_active", "hypertension_enhanced", "diabetes_enhanced",
  "self_rated_health", "ckd_egfr_lt60", "dyslipidemia_any",
  "age_group_ml", "bmi_group_asia", "whtr_group",
  "depression_high", "metabolic_hypertension_combo",
  "obesity_hypertension_combo", "any_functional_limitation",
  "low_cognition_quartile", "social_activity", "stroke_history",
  "heart_disease_history", "lung_disease_history", "kidney_disease_history",
  "arthritis_history", "psychiatric_history", "asthma_history",
  "cancer_history", "liver_disease_history", "digestive_disease_history",
  "memory_problem_history", "hospital_last_year", "doctor_visit_last_month",
  "doctor_visit_any", "healthcare_use_any", "public_health_insurance",
  "residence_rural", "hukou_rural",
  "hukou_status", "coupled_household", "currently_working",
  "labor_force_status", "work_limitation_health", "financial_assets_quartile",
  "nonhousing_wealth_quartile", "functional_limitation_high",
  "cognition_function_combo", "comorbidity_function_combo",
  "healthcare_comorbidity_combo", "social_wealth_risk",
  "comorbidity_burden_group", "expanded_comorbidity_burden_group",
  "functional_limitation_burden_group"
)

feature_set_specs <- tribble(
  ~feature_set_id, ~feature_set_label_cn, ~groups,
  "base", "基础变量", list(c("base_raw", "base_engineered")),
  "base_function", "基础+功能状态", list(c("base_raw", "base_engineered", "functional", "extended_engineered")),
  "base_cognition", "基础+认知", list(c("base_raw", "base_engineered", "cognition", "extended_engineered")),
  "base_comorbidity", "基础+扩展共病", list(c("base_raw", "base_engineered", "comorbidity", "extended_engineered")),
  "base_social_wealth", "基础+医疗/社会/财富", list(c("base_raw", "base_engineered", "healthcare_social_wealth", "extended_engineered")),
  "full_extended", "全变量扩展", list(c("base_raw", "base_engineered", "functional", "cognition", "comorbidity", "healthcare_social_wealth", "extended_engineered"))
)

feature_group_dictionary <- bind_rows(
  tibble(variable = base_raw_predictors, feature_group = "base_raw", feature_group_label_cn = "基础原始变量"),
  tibble(variable = base_engineered_predictors, feature_group = "base_engineered", feature_group_label_cn = "基础派生变量"),
  tibble(variable = functional_predictors, feature_group = "functional", feature_group_label_cn = "功能状态变量"),
  tibble(variable = cognition_predictors, feature_group = "cognition", feature_group_label_cn = "认知功能变量"),
  tibble(variable = comorbidity_predictors, feature_group = "comorbidity", feature_group_label_cn = "扩展共病变量"),
  tibble(variable = healthcare_social_wealth_predictors, feature_group = "healthcare_social_wealth", feature_group_label_cn = "医疗/社会/财富变量"),
  tibble(variable = extended_engineered_predictors, feature_group = "extended_engineered", feature_group_label_cn = "扩展交互/组合变量")
) |>
  distinct(variable, feature_group, .keep_all = TRUE)

predictor_dictionary <- tribble(
  ~variable, ~label_cn,
  "age", "年龄",
  "sex", "性别",
  "education_group", "教育水平",
  "marital_status", "婚姻状态",
  "smoking", "吸烟状态",
  "alcohol_use", "饮酒状态",
  "phys_active", "体力活动",
  "hypertension_enhanced", "高血压",
  "diabetes_enhanced", "糖尿病",
  "self_rated_health", "自评健康",
  "depression_score", "抑郁评分",
  "sbp", "收缩压",
  "bmi", "BMI",
  "waist_cm", "腰围",
  "whtr", "腰围身高比",
  "hba1c", "糖化血红蛋白",
  "fpg", "空腹血糖",
  "tg", "甘油三酯",
  "hdl", "HDL 胆固醇",
  "ldl", "LDL 胆固醇",
  "tc", "总胆固醇",
  "creatinine", "肌酐",
  "uric_acid", "尿酸",
  "crp", "C 反应蛋白",
  "tyg", "TyG 指数",
  "aip", "血浆致动脉硬化指数",
  "vai", "内脏脂肪指数",
  "egfr_ckdepi_2021", "eGFR",
  "ckd_egfr_lt60", "eGFR<60",
  "dyslipidemia_any", "任一血脂异常",
  "metabolic_risk_count", "代谢风险数量",
  "age_sq", "年龄平方项",
  "age_group_ml", "年龄分层",
  "bmi_sq", "BMI 平方项",
  "bmi_group_asia", "BMI 亚洲标准分层",
  "whtr_sq", "腰围身高比平方项",
  "whtr_group", "腰围身高比分层",
  "waist_bmi_ratio", "腰围/BMI 比值",
  "non_hdl", "非 HDL 胆固醇",
  "tc_hdl_ratio", "总胆固醇/HDL 比值",
  "tg_hdl_ratio", "甘油三酯/HDL 比值",
  "ldl_hdl_ratio", "LDL/HDL 比值",
  "log_tg", "甘油三酯对数",
  "log_crp", "C 反应蛋白对数",
  "depression_high", "抑郁高风险",
  "age_whtr", "年龄×腰围身高比",
  "age_depression_score", "年龄×抑郁评分",
  "metabolic_hypertension_combo", "代谢风险与高血压组合",
  "cardiometabolic_burden", "心代谢负担",
  "obesity_hypertension_combo", "中心性肥胖与高血压组合",
  "adl_4_score", "4项ADL困难评分",
  "adl_6_score", "6项ADL困难评分",
  "iadl_3_score", "3项IADL困难评分",
  "iadl_5_score", "5项IADL困难评分",
  "mobility_score", "行动能力困难评分",
  "functional_limitation_count", "功能受限总分",
  "adl_iadl_limitation_count", "ADL/IADL受限总分",
  "any_functional_limitation", "任一功能受限",
  "functional_limitation_burden_group", "功能受限负担分组",
  "word_recall_total", "词语回忆总分",
  "immediate_recall", "即时词语回忆",
  "delayed_recall", "延迟词语回忆",
  "orientation_score", "时间定向评分",
  "serial7_score", "连续减7评分",
  "drawing_task", "画图任务",
  "cognition_total_score", "认知总分",
  "cognition_mean_score", "认知平均分",
  "cognition_z", "认知标准化分数",
  "low_cognition_quartile", "认知最低四分位",
  "stroke_history", "中风史",
  "heart_disease_history", "心脏病史",
  "lung_disease_history", "肺病史",
  "kidney_disease_history", "肾病史",
  "arthritis_history", "关节炎史",
  "psychiatric_history", "精神疾病史",
  "asthma_history", "哮喘史",
  "cancer_history", "癌症史",
  "liver_disease_history", "肝病史",
  "digestive_disease_history", "消化系统疾病史",
  "memory_problem_history", "记忆问题史",
  "comorbidity_count", "慢病数量",
  "expanded_comorbidity_count", "扩展慢病数量",
  "severe_comorbidity_count", "重点慢病数量",
  "comorbidity_burden_group", "慢病负担分组",
  "expanded_comorbidity_burden_group", "扩展慢病负担分组",
  "life_satisfaction", "生活满意度",
  "social_activity", "参加社会活动",
  "hospital_last_year", "过去一年住院",
  "doctor_visit_last_month", "过去一月门诊",
  "doctor_visit_count_last_month", "过去一月门诊次数",
  "doctor_visit_any", "任一门诊/就医",
  "healthcare_use_count", "医疗利用数量",
  "healthcare_use_any", "任一医疗利用",
  "log_oop_doctor_last_month", "门诊自付费用对数",
  "log_oop_hospital_last_year", "住院自付费用对数",
  "public_health_insurance", "公共医保覆盖",
  "residence_rural", "农村居住地",
  "hukou_rural", "农村户口",
  "hukou_status", "户口类型",
  "household_size", "家庭人数",
  "coupled_household", "家庭中有配偶/伴侣",
  "currently_working", "当前工作",
  "labor_force_status", "劳动状态",
  "work_limitation_health", "健康限制工作",
  "log_financial_assets", "金融资产对数",
  "log_nonhousing_wealth", "非住房财富对数",
  "financial_assets_quartile", "金融资产四分位",
  "nonhousing_wealth_quartile", "非住房财富四分位",
  "social_vulnerability_count", "社会脆弱性计数",
  "functional_limitation_high", "功能受限高分",
  "age_functional_limitation", "年龄×功能受限",
  "age_cognition_z", "年龄×认知标准化分数",
  "cognition_function_combo", "认知与功能组合",
  "comorbidity_function_combo", "共病与功能组合",
  "healthcare_comorbidity_combo", "医疗利用与共病组合",
  "social_wealth_risk", "社会财富风险组合"
)

learner_dictionary <- tribble(
  ~model_id, ~model_label_cn,
  "featureless", "基线模型",
  "regularized_logistic", "正则化 Logistic",
  "decision_tree", "决策树",
  "random_forest", "随机森林",
  "xgboost", "XGBoost",
  "lightgbm", "LightGBM",
  "catboost", "CatBoost"
)

label_predictor <- function(variable) {
  base <- str_remove(variable, "_missing$")
  hit <- predictor_dictionary |>
    filter(.data$variable == !!base) |>
    pull(.data$label_cn)
  label <- if (length(hit) == 0 || is.na(hit[[1]])) base else hit[[1]]
  if (str_detect(variable, "_missing$")) {
    return(paste0(label, "缺失指示"))
  }
  label
}

label_model <- function(model_id) {
  hit <- learner_dictionary |>
    filter(.data$model_id == !!model_id) |>
    pull(.data$model_label_cn)
  if (length(hit) == 0 || is.na(hit[[1]])) model_id else hit[[1]]
}

read_required <- function(path) {
  if (!file.exists(path)) {
    stop(sprintf("Input not found: %s. Please run step 05 first.", path))
  }
  readr::read_csv(path, show_col_types = FALSE, progress = FALSE)
}

recode_burden_group <- function(x) {
  recode(
    as.character(x),
    "0项" = "zero",
    "1项" = "one",
    "2项" = "two",
    "1-2项" = "one_two",
    ">=3项" = "three_plus",
    .default = NA_character_
  )
}

recode_factor_values <- function(df) {
  binary_vars <- intersect(
    c(
      "phys_active", "hypertension_enhanced", "diabetes_enhanced",
      "ckd_egfr_lt60", "dyslipidemia_any", "any_functional_limitation",
      "low_cognition_quartile", "social_activity", "stroke_history",
      "heart_disease_history", "lung_disease_history", "kidney_disease_history",
      "arthritis_history", "psychiatric_history", "asthma_history",
      "cancer_history", "liver_disease_history", "digestive_disease_history",
      "memory_problem_history", "hospital_last_year", "doctor_visit_last_month",
      "doctor_visit_any", "healthcare_use_any", "public_health_insurance",
      "residence_rural", "hukou_rural",
      "coupled_household", "currently_working", "work_limitation_health"
    ),
    names(df)
  )

  df |>
    mutate(
      sex = recode(as.character(sex), Female = "female", Male = "male", .default = NA_character_),
      education_group = recode(as.character(education_group), "低" = "low", "中" = "middle", "高" = "high", .default = NA_character_),
      marital_status = recode(
        as.character(marital_status),
        "已婚/同居" = "married_partnered",
        "离婚/分居" = "divorced_separated",
        "丧偶" = "widowed",
        "未婚" = "never_married",
        .default = NA_character_
      ),
      smoking = recode(
        as.character(smoking),
        "从不吸烟" = "never",
        "既往吸烟" = "former",
        "当前吸烟" = "current",
        .default = NA_character_
      ),
      alcohol_use = recode(
        as.character(alcohol_use),
        "从不饮酒" = "never",
        "既往饮酒" = "former",
        "当前饮酒" = "current",
        .default = NA_character_
      ),
      self_rated_health = str_to_lower(str_replace_all(as.character(self_rated_health), " ", "_")),
      comorbidity_burden_group = recode_burden_group(comorbidity_burden_group),
      expanded_comorbidity_burden_group = recode_burden_group(expanded_comorbidity_burden_group),
      functional_limitation_burden_group = recode_burden_group(functional_limitation_burden_group),
      across(
        all_of(binary_vars),
        \(x) case_when(
          is.na(x) ~ NA_character_,
          as.numeric(x) == 1 ~ "yes",
          as.numeric(x) == 0 ~ "no",
          TRUE ~ NA_character_
        )
      ),
      hukou_status = case_when(
        is.na(hukou_status) ~ NA_character_,
        str_detect(hukou_status, "农业") ~ "agricultural",
        str_detect(hukou_status, "非农业") ~ "non_agricultural",
        str_detect(hukou_status, "统一") ~ "unified_residence",
        str_detect(hukou_status, "无") ~ "no_hukou",
        TRUE ~ "other"
      ),
      labor_force_status = case_when(
        is.na(labor_force_status) ~ NA_character_,
        str_detect(labor_force_status, "农业自雇") ~ "agri_self_employed",
        str_detect(labor_force_status, "农业雇员") ~ "agri_employed",
        str_detect(labor_force_status, "非农就业") ~ "non_agri_employed",
        str_detect(labor_force_status, "非农自雇") ~ "non_agri_self_employed",
        str_detect(labor_force_status, "家庭经营") ~ "family_business",
        str_detect(labor_force_status, "失业") ~ "unemployed",
        str_detect(labor_force_status, "退休") ~ "retired",
        str_detect(labor_force_status, "从未工作") ~ "never_worked",
        TRUE ~ "other"
      )
    )
}

add_charls_engineered_features <- function(df) {
  df |>
    mutate(
      age_sq = age^2,
      age_group_ml = case_when(
        is.na(age) ~ NA_character_,
        age < 65 ~ "60_64",
        age < 75 ~ "65_74",
        age < 85 ~ "75_84",
        TRUE ~ "85_plus"
      ),
      bmi_sq = bmi^2,
      bmi_group_asia = case_when(
        is.na(bmi) ~ NA_character_,
        bmi < 18.5 ~ "underweight",
        bmi < 24 ~ "normal",
        bmi < 28 ~ "overweight",
        TRUE ~ "obesity"
      ),
      whtr_sq = whtr^2,
      whtr_group = case_when(
        is.na(whtr) ~ NA_character_,
        whtr < 0.50 ~ "low",
        whtr < 0.60 ~ "moderate",
        TRUE ~ "high"
      ),
      waist_bmi_ratio = if_else(!is.na(waist_cm) & !is.na(bmi) & bmi > 0, waist_cm / bmi, NA_real_),
      non_hdl = if_else(!is.na(tc) & !is.na(hdl), tc - hdl, NA_real_),
      tc_hdl_ratio = if_else(!is.na(tc) & !is.na(hdl) & hdl > 0, tc / hdl, NA_real_),
      tg_hdl_ratio = if_else(!is.na(tg) & !is.na(hdl) & hdl > 0, tg / hdl, NA_real_),
      ldl_hdl_ratio = if_else(!is.na(ldl) & !is.na(hdl) & hdl > 0, ldl / hdl, NA_real_),
      log_tg = if_else(!is.na(tg) & tg > 0, log(tg), NA_real_),
      log_crp = if_else(!is.na(crp) & crp >= 0, log1p(crp), NA_real_),
      depression_high = case_when(
        is.na(depression_score) ~ NA_character_,
        depression_score >= 10 ~ "yes",
        TRUE ~ "no"
      ),
      age_whtr = if_else(!is.na(age) & !is.na(whtr), age * whtr, NA_real_),
      age_depression_score = if_else(!is.na(age) & !is.na(depression_score), age * depression_score, NA_real_),
      metabolic_hypertension_combo = case_when(
        is.na(metabolic_risk_count) | is.na(hypertension_enhanced) ~ NA_character_,
        metabolic_risk_count >= 2 & hypertension_enhanced == "yes" ~ "metabolic_high_with_htn",
        metabolic_risk_count >= 2 & hypertension_enhanced == "no" ~ "metabolic_high_no_htn",
        metabolic_risk_count < 2 & hypertension_enhanced == "yes" ~ "metabolic_low_with_htn",
        TRUE ~ "metabolic_low_no_htn"
      ),
      cardiometabolic_burden = rowSums(
        cbind(
          as.integer(hypertension_enhanced == "yes"),
          as.integer(diabetes_enhanced == "yes"),
          as.integer(dyslipidemia_any == "yes"),
          as.integer(ckd_egfr_lt60 == "yes"),
          as.integer(!is.na(whtr) & whtr >= 0.50)
        ),
        na.rm = TRUE
      ),
      obesity_hypertension_combo = case_when(
        is.na(whtr) | is.na(hypertension_enhanced) ~ NA_character_,
        whtr >= 0.50 & hypertension_enhanced == "yes" ~ "central_obesity_with_htn",
        whtr >= 0.50 & hypertension_enhanced == "no" ~ "central_obesity_no_htn",
        whtr < 0.50 & hypertension_enhanced == "yes" ~ "no_central_obesity_with_htn",
        TRUE ~ "no_central_obesity_no_htn"
      ),
      functional_limitation_high = case_when(
        is.na(functional_limitation_count) ~ NA_character_,
        functional_limitation_count >= stats::quantile(functional_limitation_count, 0.75, na.rm = TRUE) ~ "yes",
        TRUE ~ "no"
      ),
      age_functional_limitation = if_else(
        !is.na(age) & !is.na(functional_limitation_count),
        age * functional_limitation_count,
        NA_real_
      ),
      age_cognition_z = if_else(
        !is.na(age) & !is.na(cognition_z),
        age * cognition_z,
        NA_real_
      ),
      cognition_function_combo = case_when(
        is.na(low_cognition_quartile) | is.na(functional_limitation_high) ~ NA_character_,
        low_cognition_quartile == "yes" & functional_limitation_high == "yes" ~ "low_cognition_high_function_limitation",
        low_cognition_quartile == "yes" & functional_limitation_high == "no" ~ "low_cognition_low_function_limitation",
        low_cognition_quartile == "no" & functional_limitation_high == "yes" ~ "normal_cognition_high_function_limitation",
        TRUE ~ "normal_cognition_low_function_limitation"
      ),
      comorbidity_function_combo = case_when(
        is.na(expanded_comorbidity_count) | is.na(functional_limitation_high) ~ NA_character_,
        expanded_comorbidity_count >= 3 & functional_limitation_high == "yes" ~ "high_comorbidity_high_function_limitation",
        expanded_comorbidity_count >= 3 & functional_limitation_high == "no" ~ "high_comorbidity_low_function_limitation",
        expanded_comorbidity_count < 3 & functional_limitation_high == "yes" ~ "low_comorbidity_high_function_limitation",
        TRUE ~ "low_comorbidity_low_function_limitation"
      ),
      healthcare_comorbidity_combo = case_when(
        is.na(healthcare_use_count) | is.na(expanded_comorbidity_count) ~ NA_character_,
        healthcare_use_count > 0 & expanded_comorbidity_count >= 3 ~ "healthcare_use_high_comorbidity",
        healthcare_use_count > 0 & expanded_comorbidity_count < 3 ~ "healthcare_use_low_comorbidity",
        healthcare_use_count == 0 & expanded_comorbidity_count >= 3 ~ "no_healthcare_use_high_comorbidity",
        TRUE ~ "no_healthcare_use_low_comorbidity"
      ),
      social_wealth_risk = case_when(
        is.na(social_vulnerability_count) | is.na(financial_assets_quartile) ~ NA_character_,
        social_vulnerability_count >= 3 & financial_assets_quartile %in% c("Q1", "Q2") ~ "high_social_low_wealth",
        social_vulnerability_count >= 3 ~ "high_social_not_low_wealth",
        financial_assets_quartile %in% c("Q1", "Q2") ~ "low_social_low_wealth",
        TRUE ~ "low_social_not_low_wealth"
      )
    )
}

prepare_charls_dataset <- function(df) {
  analysis_df <- df |>
    filter(source_dataset == "CHARLS") |>
    filter(!is.na(hearing_loss_self_main), hearing_loss_self_main %in% c(0, 1)) |>
    select(any_of(c("unique_id", "hearing_loss_self_main", raw_predictors))) |>
    recode_factor_values() |>
    add_charls_engineered_features() |>
    mutate(
      hearing_loss = factor(
        if_else(hearing_loss_self_main == 1, "Yes", "No"),
        levels = c("No", "Yes")
      )
    )

  available_predictors <- intersect(c(raw_predictors, engineered_predictors), names(analysis_df))
  missing_rates <- analysis_df |>
    summarise(across(all_of(available_predictors), \(x) mean(is.na(x)))) |>
    pivot_longer(everything(), names_to = "variable", values_to = "missing_rate")

  missing_indicator_vars <- missing_rates |>
    filter(missing_rate >= 0.05) |>
    pull(variable)

  for (var in missing_indicator_vars) {
    analysis_df[[paste0(var, "_missing")]] <- as.integer(is.na(analysis_df[[var]]))
  }

  available_predictors <- c(available_predictors, paste0(missing_indicator_vars, "_missing"))

  present_categorical_predictors <- intersect(categorical_predictors, names(analysis_df))

  analysis_df <- analysis_df |>
    mutate(across(all_of(present_categorical_predictors), \(x) factor(x))) |>
    mutate(across(ends_with("_missing"), as.numeric))

  list(
    data = analysis_df |> select(any_of(c("unique_id", config$target, available_predictors))),
    predictors = available_predictors,
    predictor_groups = tibble(variable = available_predictors) |>
      mutate(base_variable = str_remove(variable, "_missing$")) |>
      left_join(feature_group_dictionary, by = c("base_variable" = "variable")) |>
      mutate(
        feature_group = if_else(str_detect(variable, "_missing$"), "missing_indicator", feature_group),
        feature_group_label_cn = if_else(str_detect(variable, "_missing$"), "缺失指示变量", feature_group_label_cn)
      ),
    missing_summary = missing_rates |>
      mutate(
        label_cn = map_chr(variable, label_predictor),
        missing_pct = round(missing_rate * 100, 2),
        missing_indicator_created = variable %in% missing_indicator_vars
      ) |>
      arrange(desc(missing_rate), variable)
  )
}

predictors_for_feature_set <- function(feature_set_id, prepared) {
  spec <- feature_set_specs |>
    filter(.data$feature_set_id == !!feature_set_id)
  if (nrow(spec) != 1L) {
    stop(sprintf("Unknown feature_set_id: %s", feature_set_id))
  }

  groups <- unlist(spec$groups[[1]], use.names = FALSE)
  base_vars <- prepared$predictor_groups |>
    filter(feature_group %in% groups) |>
    pull(variable)
  missing_vars <- paste0(base_vars, "_missing")
  intersect(unique(c(base_vars, missing_vars)), prepared$predictors)
}

prepare_feature_set_data <- function(prepared, feature_set_id) {
  predictors <- predictors_for_feature_set(feature_set_id, prepared)
  list(
    data = prepared$data |> select(any_of(c("unique_id", config$target, predictors))),
    predictors = predictors
  )
}

evaluate_feature_sets <- function(prepared, base_split) {
  candidate_learners <- c("regularized_logistic", "random_forest", "xgboost")
  measures <- msrs(c("classif.auc", "classif.bacc", "classif.logloss"))

  map_dfr(feature_set_specs$feature_set_id, function(feature_set_id) {
    fs <- prepare_feature_set_data(prepared, feature_set_id)
    task_fs <- make_task(fs$data)
    split_fs <- list(train = base_split$train, test = base_split$test)
    fs_label <- feature_set_specs |>
      filter(.data$feature_set_id == !!feature_set_id) |>
      pull(feature_set_label_cn)

    map_dfr(candidate_learners, function(model_id) {
      learner <- make_pipeline_learner(model_id)
      res <- safe_train_predict(task_fs, learner, split_fs$train, split_fs$test, measures)
      if (!isTRUE(res$ok)) {
        return(tibble(
          feature_set_id = feature_set_id,
          feature_set_label_cn = fs_label,
          model_id = model_id,
          model_label_cn = label_model(model_id),
          n_predictors = length(fs$predictors),
          status = "failed",
          error = res$error,
          measure = NA_character_,
          value = NA_real_
        ))
      }

      scores_to_tibble(res$scores) |>
        mutate(
          feature_set_id = .env$feature_set_id,
          feature_set_label_cn = .env$fs_label,
          model_id = .env$model_id,
          model_label_cn = label_model(.env$model_id),
          n_predictors = length(fs$predictors),
          status = "ok",
          error = NA_character_,
          .before = 1
        )
    })
  })
}

make_task <- function(df) {
  task <- TaskClassif$new(
    id = "charls_hearing_loss",
    backend = as.data.table(df |> select(-unique_id)),
    target = config$target,
    positive = "Yes"
  )
  task$col_roles$stratum <- config$target
  task
}

set_params_if_present <- function(learner, values) {
  for (nm in names(values)) {
    if (nm %in% learner$param_set$ids()) {
      learner$param_set$values[[nm]] <- values[[nm]]
    }
  }
  learner
}

make_base_learner <- function(model_id) {
  learner <- switch(
    model_id,
    featureless = lrn("classif.featureless", predict_type = "prob"),
    regularized_logistic = set_params_if_present(
      lrn("classif.cv_glmnet", predict_type = "prob"),
      list(alpha = 1, nfolds = 3, type.measure = "auc", s = "lambda.min", standardize = TRUE)
    ),
    decision_tree = set_params_if_present(
      lrn("classif.rpart", predict_type = "prob"),
        list(cp = 0.005, minsplit = 40, xval = 0)
    ),
    random_forest = set_params_if_present(
      lrn("classif.ranger", predict_type = "prob"),
        list(num.trees = 80, mtry.ratio = 0.35, min.node.size = 15, importance = "permutation", num.threads = 1, seed = config$seed)
    ),
    xgboost = set_params_if_present(
      lrn("classif.xgboost", predict_type = "prob"),
      list(
        nrounds = 40, eta = 0.05, max_depth = 3, min_child_weight = 5,
        subsample = 0.85, colsample_bytree = 0.85, eval_metric = "auc",
        nthread = 1, verbose = 0, verbosity = 0, seed = config$seed
      )
    ),
    lightgbm = set_params_if_present(
      lrn("classif.lightgbm", predict_type = "prob"),
      list(
        objective = "binary", num_iterations = 40, learning_rate = 0.05,
        num_leaves = 15, min_data_in_leaf = 20, feature_fraction = 0.85,
        bagging_fraction = 0.85, bagging_freq = 1, num_threads = 1,
        verbose = -1, seed = config$seed
      )
    ),
    catboost = set_params_if_present(
      lrn("classif.catboost", predict_type = "prob"),
      list(
        iterations = 40, learning_rate = 0.05, depth = 4,
        l2_leaf_reg = 5, random_seed = config$seed, thread_count = 1,
        logging_level = "Silent", allow_writing_files = FALSE
      )
    ),
    stop(sprintf("Unknown model_id: %s", model_id))
  )

  learner
}

make_pipeline_learner <- function(model_id) {
  if (!model_id %in% learner_dictionary$model_id) {
    stop(sprintf("Unknown model_id: %s", model_id))
  }

  base <- make_base_learner(model_id)
  graph <- po("imputemedian", affect_columns = selector_type("numeric")) %>>%
    po("imputemode", affect_columns = selector_type("factor")) %>>%
    po("removeconstants", id = "removeconstants_pre") %>>%
    po("encode", method = "treatment") %>>%
    po("removeconstants", id = "removeconstants_post") %>>%
    base

  learner <- as_learner(graph)
  learner$id <- model_id
  learner
}

make_tuning_search_space <- function(model_id) {
  switch(
    model_id,
    regularized_logistic = ps(
      classif.cv_glmnet.alpha = p_dbl(0, 1)
    ),
    decision_tree = ps(
      classif.rpart.cp = p_dbl(0.0005, 0.03),
      classif.rpart.minsplit = p_int(20, 120),
      classif.rpart.maxdepth = p_int(2, 8)
    ),
    random_forest = ps(
      classif.ranger.num.trees = p_int(60, 120),
      classif.ranger.mtry.ratio = p_dbl(0.25, 0.70),
      classif.ranger.min.node.size = p_int(8, 50),
      classif.ranger.sample.fraction = p_dbl(0.60, 0.90)
    ),
    xgboost = ps(
      classif.xgboost.nrounds = p_int(40, 100),
      classif.xgboost.eta = p_dbl(0.01, 0.15),
      classif.xgboost.max_depth = p_int(2, 5),
      classif.xgboost.min_child_weight = p_dbl(1, 12),
      classif.xgboost.subsample = p_dbl(0.60, 1.00),
      classif.xgboost.colsample_bytree = p_dbl(0.60, 1.00)
    ),
    lightgbm = ps(
      classif.lightgbm.num_iterations = p_int(40, 100),
      classif.lightgbm.learning_rate = p_dbl(0.01, 0.15),
      classif.lightgbm.num_leaves = p_int(7, 31),
      classif.lightgbm.min_data_in_leaf = p_int(10, 80),
      classif.lightgbm.feature_fraction = p_dbl(0.60, 1.00),
      classif.lightgbm.bagging_fraction = p_dbl(0.60, 1.00)
    ),
    catboost = ps(
      classif.catboost.iterations = p_int(40, 100),
      classif.catboost.learning_rate = p_dbl(0.01, 0.15),
      classif.catboost.depth = p_int(3, 6),
      classif.catboost.l2_leaf_reg = p_dbl(1, 10)
    ),
    NULL
  )
}

tuning_evals_for <- function(model_id) {
  model_evals <- config$tuning_evals_by_model[[model_id]]
  if (is.null(model_evals) || is.na(model_evals)) {
    return(config$tuning_evals)
  }
  as.integer(model_evals)
}

make_tuned_learner <- function(model_id) {
  learner <- make_pipeline_learner(model_id)
  if (!model_id %in% config$tuned_model_ids) {
    return(learner)
  }

  search_space <- make_tuning_search_space(model_id)
  if (is.null(search_space)) {
    return(learner)
  }

  at <- auto_tuner(
    tuner = tnr("random_search"),
    learner = learner,
    resampling = rsmp("cv", folds = config$tuning_folds),
    measure = msr("classif.auc"),
    terminator = trm("evals", n_evals = tuning_evals_for(model_id)),
    search_space = search_space,
    store_tuning_instance = TRUE,
    store_benchmark_result = FALSE,
    store_models = FALSE,
    id = paste0(model_id, "_tuned")
  )
  at$id <- model_id
  at
}

extract_tuning_archive <- function(learner, model_id) {
  if (!inherits(learner, "AutoTuner") || is.null(learner$tuning_instance)) {
    return(tibble())
  }

  archive <- tryCatch(
    as.data.table(learner$tuning_instance$archive),
    error = function(e) data.table()
  )
  if (nrow(archive) == 0L) {
    return(tibble())
  }

  as_tibble(archive) |>
    mutate(
      model_id = .env$model_id,
      model_label_cn = label_model(.env$model_id),
      .before = 1
    )
}

extract_tuning_best <- function(learner, model_id) {
  if (!inherits(learner, "AutoTuner") || is.null(learner$tuning_result)) {
    return(tibble())
  }

  result <- tryCatch(as.data.frame(learner$tuning_result), error = function(e) data.frame())
  if (nrow(result) == 0L) {
    return(tibble())
  }

  as_tibble(result) |>
    mutate(
      model_id = .env$model_id,
      model_label_cn = label_model(.env$model_id),
      .before = 1
    )
}

safe_resample <- function(task, learner, measures) {
  tryCatch(
    {
      rr <- resample(
        task,
        learner$clone(deep = TRUE),
        rsmp("cv", folds = config$cv_folds),
        store_models = FALSE
      )
      scores <- rr$aggregate(measures)
      list(ok = TRUE, scores = scores, error = NA_character_)
    },
    error = function(e) list(ok = FALSE, scores = NULL, error = conditionMessage(e))
  )
}

safe_train_predict <- function(task, learner, train_ids, test_ids, measures) {
  tryCatch(
    {
      lrn_fit <- learner$clone(deep = TRUE)
      lrn_fit$train(task, row_ids = train_ids)
      pred <- lrn_fit$predict(task, row_ids = test_ids)
      scores <- pred$score(measures)
      list(ok = TRUE, learner = lrn_fit, prediction = pred, scores = scores, error = NA_character_)
    },
    error = function(e) list(ok = FALSE, learner = NULL, prediction = NULL, scores = NULL, error = conditionMessage(e))
  )
}

scores_to_tibble <- function(scores, prefix = NULL) {
  tibble(
    measure = names(scores),
    value = as.numeric(scores)
  ) |>
    mutate(measure = if (!is.null(prefix)) paste0(prefix, measure) else measure)
}

extract_prediction_table <- function(pred, model_key) {
  model_label <- label_model(model_key)

  tibble(
    row_id = pred$row_ids,
    truth = as.character(pred$truth),
    response = as.character(pred$response),
    prob_No = pred$prob[, "No"],
    prob_Yes = pred$prob[, "Yes"],
    model_id = model_key,
    model_label_cn = model_label
  )
}

build_roc_table <- function(prediction_tbl) {
  prediction_tbl |>
    group_split(model_id, model_label_cn) |>
    map_dfr(function(df) {
      if (length(unique(df$truth)) < 2) {
        return(tibble())
      }

      roc_obj <- pROC::roc(
        response = factor(df$truth, levels = c("No", "Yes")),
        predictor = df$prob_Yes,
        levels = c("No", "Yes"),
        direction = "<",
        quiet = TRUE
      )
      coords <- pROC::coords(
        roc_obj,
        x = "all",
        ret = c("specificity", "sensitivity"),
        transpose = FALSE
      ) |>
        as_tibble()

      coords |>
        transmute(
          model_id = df$model_id[[1]],
          model_label_cn = df$model_label_cn[[1]],
          fpr = 1 - specificity,
          tpr = sensitivity
        )
    })
}

permutation_importance <- function(task, fitted_learner, test_ids, baseline_auc, predictors, n_repeats = 3L) {
  test_data <- as.data.frame(task$data(rows = test_ids))
  target <- config$target

  map_dfr(predictors, function(var) {
    if (!var %in% names(test_data)) {
      return(tibble())
    }

    auc_values <- map_dbl(seq_len(n_repeats), function(rep_id) {
      perm_data <- test_data
      perm_data[[var]] <- sample(perm_data[[var]], size = nrow(perm_data), replace = FALSE)

      perm_task <- TaskClassif$new(
        id = paste0("perm_", var, "_", rep_id),
        backend = as.data.table(perm_data),
        target = target,
        positive = "Yes"
      )

      pred <- fitted_learner$predict(perm_task)
      as.numeric(pred$score(msr("classif.auc")))
    })

    tibble(
      variable = var,
      label_cn = label_predictor(var),
      baseline_auc = baseline_auc,
      permuted_auc_mean = mean(auc_values, na.rm = TRUE),
      importance_auc_drop = baseline_auc - permuted_auc_mean,
      permuted_auc_sd = stats::sd(auc_values, na.rm = TRUE),
      n_repeats = n_repeats
    )
  }) |>
    arrange(desc(importance_auc_drop))
}

summarize_group_importance <- function(importance_tbl, predictor_groups) {
  group_lookup <- predictor_groups |>
    mutate(
      base_variable = coalesce(.data$base_variable, str_remove(.data$variable, "_missing$")),
      feature_group = coalesce(.data$feature_group, "unclassified"),
      feature_group_label_cn = coalesce(.data$feature_group_label_cn, "未分组变量")
    ) |>
    select(variable, base_variable, feature_group, feature_group_label_cn)

  importance_tbl |>
    left_join(group_lookup, by = "variable") |>
    mutate(
      feature_group = coalesce(.data$feature_group, "unclassified"),
      feature_group_label_cn = coalesce(.data$feature_group_label_cn, "未分组变量"),
      importance_auc_drop_positive = pmax(.data$importance_auc_drop, 0)
    ) |>
    group_by(best_model_id, best_model_label_cn, feature_group, feature_group_label_cn) |>
    summarise(
      n_predictors = n(),
      total_auc_drop = sum(.data$importance_auc_drop, na.rm = TRUE),
      positive_auc_drop = sum(.data$importance_auc_drop_positive, na.rm = TRUE),
      mean_auc_drop = mean(.data$importance_auc_drop, na.rm = TRUE),
      max_auc_drop = max(.data$importance_auc_drop, na.rm = TRUE),
      top_predictors = paste(head(.data$label_cn[order(.data$importance_auc_drop, decreasing = TRUE)], 5), collapse = "; "),
      .groups = "drop"
    ) |>
    group_by(best_model_id, best_model_label_cn) |>
    mutate(
      positive_auc_drop_share = {
        total_positive_drop <- sum(.data$positive_auc_drop, na.rm = TRUE)
        if (total_positive_drop > 0) .data$positive_auc_drop / total_positive_drop else NA_real_
      }
    ) |>
    ungroup() |>
    arrange(desc(.data$positive_auc_drop), desc(.data$total_auc_drop))
}

plot_auc_bar <- function(test_perf) {
  plot_df <- test_perf |>
    filter(measure == "classif.auc") |>
    mutate(
      model_label_cn = factor(model_label_cn, levels = model_label_cn[order(value)]),
      value_label = sprintf("%.3f", value)
    )

  p <- ggplot(plot_df, aes(x = model_label_cn, y = value, fill = model_label_cn)) +
    geom_col(width = 0.68, show.legend = FALSE, color = "grey25", linewidth = 0.2) +
    geom_text(aes(label = value_label), hjust = -0.12, size = 3.6) +
    coord_flip(ylim = c(0, min(1, max(plot_df$value, na.rm = TRUE) * 1.12))) +
    labs(
      x = NULL,
      y = "测试集 AUC",
      title = "CHARLS 听力损失机器学习模型测试集 AUC",
      subtitle = "所有模型均使用 mlr3 pipeline 完成插补、编码与建模"
    ) +
    theme_minimal(base_family = "Microsoft YaHei") +
    theme(plot.title = element_text(face = "bold"))

  ggsave(file.path(PLOT_DIR, "charls_ml_test_auc_bar.png"), p, width = 8, height = 5.4, dpi = 320)
  invisible(p)
}

plot_roc_curves <- function(roc_tbl, test_perf) {
  auc_tbl <- test_perf |>
    filter(measure == "classif.auc") |>
    transmute(model_id, auc_label = sprintf("%s AUC=%.3f", model_label_cn, value))

  plot_df <- roc_tbl |>
    left_join(auc_tbl, by = "model_id")

  p <- ggplot(plot_df, aes(x = fpr, y = tpr, color = auc_label)) +
    geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "grey55") +
    geom_line(linewidth = 0.75) +
    labs(
      x = "1 - Specificity",
      y = "Sensitivity",
      color = NULL,
      title = "CHARLS 听力损失模型 ROC 曲线",
      subtitle = "测试集表现"
    ) +
    theme_minimal(base_family = "Microsoft YaHei") +
    theme(
      plot.title = element_text(face = "bold"),
      legend.position = "right"
    )

  ggsave(file.path(PLOT_DIR, "charls_ml_test_roc_curves.png"), p, width = 8.5, height = 6, dpi = 320)
  invisible(p)
}

plot_permutation_importance <- function(importance_tbl, best_label) {
  plot_df <- importance_tbl |>
    slice_max(importance_auc_drop, n = 20, with_ties = FALSE) |>
    mutate(label_cn = factor(label_cn, levels = rev(label_cn)))

  p <- ggplot(plot_df, aes(x = importance_auc_drop, y = label_cn)) +
    geom_col(width = 0.68, fill = "#4169A8") +
    labs(
      x = "置换后 AUC 下降",
      y = NULL,
      title = "CHARLS 最佳模型变量重要性",
      subtitle = paste0(best_label, "；基于测试集置换重要性，重复 ", config$permutation_repeats, " 次")
    ) +
    theme_minimal(base_family = "Microsoft YaHei") +
    theme(plot.title = element_text(face = "bold"))

  ggsave(file.path(PLOT_DIR, "charls_ml_permutation_importance.png"), p, width = 8.2, height = 6.2, dpi = 320)
  invisible(p)
}

plot_group_importance <- function(group_importance_tbl, best_label) {
  use_positive_drop <- any(group_importance_tbl$positive_auc_drop > 0, na.rm = TRUE)

  plot_df <- group_importance_tbl |>
    mutate(
      plot_value = if (use_positive_drop) .data$positive_auc_drop else .data$total_auc_drop,
      feature_group_label_cn = factor(
        .data$feature_group_label_cn,
        levels = rev(.data$feature_group_label_cn[order(.data$plot_value, decreasing = TRUE)])
      ),
      share_label = if_else(
        is.na(.data$positive_auc_drop_share),
        "",
        scales::percent(.data$positive_auc_drop_share, accuracy = 0.1)
      )
    )

  p <- ggplot(plot_df, aes(x = plot_value, y = feature_group_label_cn)) +
    geom_col(width = 0.68, fill = "#5B7F95") +
    geom_text(aes(label = share_label), hjust = -0.08, size = 3.4) +
    coord_cartesian(xlim = c(0, max(plot_df$plot_value, na.rm = TRUE) * 1.18)) +
    labs(
      x = "组内置换 AUC 下降合计",
      y = NULL,
      title = "CHARLS 最佳模型变量域级贡献",
      subtitle = paste0(best_label, "；由单变量置换重要性按变量域汇总")
    ) +
    theme_minimal(base_family = "Microsoft YaHei") +
    theme(plot.title = element_text(face = "bold"))

  ggsave(file.path(PLOT_DIR, "charls_ml_permutation_importance_by_group.png"), p, width = 8.4, height = 5.6, dpi = 320)
  invisible(p)
}

main <- function() {
  source_df <- read_required(config$derived_analysis_path)
  prepared <- prepare_charls_dataset(source_df)
  task <- make_task(prepared$data)

  split <- partition(task, ratio = config$train_ratio)
  split_tbl <- tibble(
    row_id = seq_len(task$nrow),
    unique_id = prepared$data$unique_id,
    split = case_when(
      row_id %in% split$train ~ "train",
      row_id %in% split$test ~ "test",
      TRUE ~ NA_character_
    ),
    hearing_loss = as.character(prepared$data[[config$target]])
  )

  message("Evaluating CHARLS feature-set ablation...")
  feature_set_ablation <- evaluate_feature_sets(prepared, split)
  write_csv(feature_set_ablation, file.path(TABLE_DIR, "charls_ml_feature_set_ablation.csv"))
  message("Feature-set ablation completed.")

  measures <- msrs(c(
    "classif.auc", "classif.acc", "classif.bacc",
    "classif.sensitivity", "classif.specificity", "classif.logloss"
  ))

  model_ids <- learner_dictionary$model_id
  learners <- set_names(map(model_ids, make_tuned_learner), model_ids)

  status_rows <- list()
  cv_rows <- list()
  test_rows <- list()
  prediction_rows <- list()
  fitted_learners <- list()
  tuning_archive_rows <- list()
  tuning_best_rows <- list()

  for (model_id in model_ids) {
    message("Training mlr3 model: ", model_id)
    learner <- learners[[model_id]]
    model_label <- label_model(model_id)

    train_res <- safe_train_predict(task, learner, split$train, split$test, measures)

    cv_status <- "not_tuned"
    cv_error <- NA_character_
    cv_res <- list(ok = NA, scores = NULL, error = NA_character_)
    if (model_id %in% config$cv_model_ids) {
      cv_res <- safe_resample(task, learner, measures)
      cv_status <- case_when(
        isTRUE(cv_res$ok) ~ "cv_ok",
        isFALSE(cv_res$ok) ~ "cv_failed",
        TRUE ~ "not_tuned"
      )
      cv_error <- cv_res$error
    }
    if (model_id %in% config$tuned_model_ids) {
      cv_status <- if_else(train_res$ok, "tuned", "failed")
      cv_error <- train_res$error
    }

    status_rows[[model_id]] <- tibble(
      model_id = model_id,
      model_label_cn = model_label,
      tuning_status = cv_status,
      test_status = if_else(train_res$ok, "ok", "failed"),
      tuning_error = cv_error,
      test_error = train_res$error
    )

    if (isTRUE(cv_res$ok)) {
      cv_rows[[model_id]] <- scores_to_tibble(cv_res$scores) |>
        mutate(
          model_id = .env$model_id,
          model_label_cn = .env$model_label,
          note = paste0(config$cv_folds, "-fold CV without mlr3 tuning"),
          .before = 1
        )
    }

    if (isTRUE(train_res$ok)) {
      if (model_id %in% config$tuned_model_ids) {
        tuning_archive_rows[[model_id]] <- extract_tuning_archive(train_res$learner, model_id)
        tuning_best_rows[[model_id]] <- extract_tuning_best(train_res$learner, model_id)

        if (nrow(tuning_best_rows[[model_id]]) > 0 && "classif.auc" %in% names(tuning_best_rows[[model_id]])) {
          cv_rows[[model_id]] <- tibble(
            model_id = model_id,
            model_label_cn = model_label,
            measure = "classif.auc",
            value = as.numeric(tuning_best_rows[[model_id]][["classif.auc"]][[1]]),
            note = paste0(config$tuning_folds, "-fold CV best score during mlr3 tuning")
          )
        }
      }

      test_rows[[model_id]] <- scores_to_tibble(train_res$scores) |>
        mutate(model_id = .env$model_id, model_label_cn = .env$model_label, .before = 1)
      prediction_rows[[model_id]] <- extract_prediction_table(train_res$prediction, model_id)
      fitted_learners[[model_id]] <- train_res$learner
    }
  }

  status_tbl <- bind_rows(status_rows)
  cv_perf <- bind_rows(cv_rows)
  test_perf <- bind_rows(test_rows)
  tuning_archive_tbl <- bind_rows(tuning_archive_rows)
  tuning_best_tbl <- bind_rows(tuning_best_rows)
  test_predictions <- bind_rows(prediction_rows) |>
    left_join(split_tbl |> select(row_id, unique_id), by = "row_id") |>
    relocate(unique_id, .after = row_id)

  if (nrow(test_perf) == 0) {
    stop("All mlr3 learners failed. See charls_ml_training_status.csv for details.")
  }

  best_model_id <- test_perf |>
    filter(measure == "classif.auc") |>
    arrange(desc(value)) |>
    slice(1) |>
    pull(model_id)

  best_auc <- test_perf |>
    filter(model_id == best_model_id, measure == "classif.auc") |>
    pull(value)

  importance_tbl <- permutation_importance(
    task = task,
    fitted_learner = fitted_learners[[best_model_id]],
    test_ids = split$test,
    baseline_auc = best_auc,
    predictors = prepared$predictors,
    n_repeats = config$permutation_repeats
  ) |>
    mutate(
      best_model_id = .env$best_model_id,
      best_model_label_cn = label_model(.env$best_model_id),
      .before = 1
    )

  group_importance_tbl <- summarize_group_importance(importance_tbl, prepared$predictor_groups)

  roc_tbl <- build_roc_table(test_predictions)

  write_csv(prepared$data, file.path(CLEAN_DIR, "charls_ml_analysis_dataset.csv"))
  write_csv(split_tbl, file.path(CLEAN_DIR, "charls_ml_train_test_split.csv"))
  write_csv(test_predictions, file.path(CLEAN_DIR, "charls_ml_test_predictions.csv"))
  write_csv(roc_tbl, file.path(CLEAN_DIR, "charls_ml_test_roc_curve_points.csv"))

  write_csv(status_tbl, file.path(TABLE_DIR, "charls_ml_training_status.csv"))
  write_csv(prepared$missing_summary, file.path(TABLE_DIR, "charls_ml_predictor_missing_summary.csv"))
  write_csv(learner_dictionary, file.path(TABLE_DIR, "charls_ml_learner_dictionary.csv"))
  write_csv(predictor_dictionary, file.path(TABLE_DIR, "charls_ml_predictor_dictionary.csv"))
  write_csv(feature_group_dictionary, file.path(TABLE_DIR, "charls_ml_feature_group_dictionary.csv"))
  write_csv(
    prepared$predictor_groups |>
      mutate(label_cn = map_chr(variable, label_predictor)) |>
      select(variable, label_cn, base_variable, feature_group, feature_group_label_cn),
    file.path(TABLE_DIR, "charls_ml_available_predictor_groups.csv")
  )
  write_csv(
    feature_set_specs |>
      transmute(
        feature_set_id,
        feature_set_label_cn,
        groups = map_chr(groups, paste, collapse = "; ")
      ),
    file.path(TABLE_DIR, "charls_ml_feature_set_specs.csv")
  )
  write_csv(feature_set_ablation, file.path(TABLE_DIR, "charls_ml_feature_set_ablation.csv"))
  write_csv(cv_perf, file.path(TABLE_DIR, "charls_ml_performance_cv.csv"))
  write_csv(test_perf, file.path(TABLE_DIR, "charls_ml_performance_test.csv"))
  write_csv(tuning_archive_tbl, file.path(TABLE_DIR, "charls_ml_tuning_archive.csv"))
  write_csv(tuning_best_tbl, file.path(TABLE_DIR, "charls_ml_tuning_best_params.csv"))
  write_csv(importance_tbl, file.path(TABLE_DIR, "charls_ml_permutation_importance.csv"))
  write_csv(group_importance_tbl, file.path(TABLE_DIR, "charls_ml_permutation_importance_by_group.csv"))

  saveRDS(fitted_learners[[best_model_id]], file.path(MODEL_DIR, "charls_best_mlr3_learner.rds"))

  plot_auc_bar(test_perf)
  plot_roc_curves(roc_tbl, test_perf)
  plot_permutation_importance(importance_tbl, label_model(best_model_id))
  plot_group_importance(group_importance_tbl, label_model(best_model_id))

  message("CHARLS mlr3 machine learning completed.")
  message("Rows: ", nrow(prepared$data))
  message("Train rows: ", length(split$train))
  message("Test rows: ", length(split$test))
  message("Best model by test AUC: ", best_model_id, " (", round(best_auc, 4), ")")
  message("Output: ", normalizePath(WORK_DIR, winslash = "/", mustWork = TRUE))
}

main()
