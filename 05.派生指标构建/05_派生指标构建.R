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
  if (basename(cwd) == "05.派生指标构建") {
    return(dirname(cwd))
  }
  cwd
}

PROJECT_ROOT <- find_project_root()
WORK_DIR <- file.path(PROJECT_ROOT, "05.派生指标构建")
CLEAN_DIR <- file.path(WORK_DIR, "clean")
TABLE_DIR <- file.path(WORK_DIR, "table")
PLOT_DIR <- file.path(WORK_DIR, "plot")

dir.create(CLEAN_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(TABLE_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(PLOT_DIR, recursive = TRUE, showWarnings = FALSE)

config <- list(
  harmonized_analysis_path = file.path(PROJECT_ROOT, "04.结局与协变量协调", "clean", "hearing_harmonized_analysis.csv"),
  audiometry_validation_path = file.path(PROJECT_ROOT, "04.结局与协变量协调", "clean", "nhanes_audiometry_harmonized_validation.csv")
)

safe_divide <- function(x, y) {
  ifelse(!is.na(x) & !is.na(y) & y != 0, x / y, NA_real_)
}

safe_log <- function(x, base = exp(1)) {
  out <- rep(NA_real_, length(x))
  ok <- !is.na(x) & x > 0
  out[ok] <- log(x[ok], base = base)
  out
}

safe_log1p_nonnegative <- function(x) {
  out <- rep(NA_real_, length(x))
  ok <- !is.na(x) & x >= 0
  out[ok] <- log1p(x[ok])
  out
}

row_sum_if_any <- function(...) {
  mat <- cbind(...)
  all_missing <- apply(mat, 1, function(z) all(is.na(z)))
  out <- rowSums(mat, na.rm = TRUE)
  out[all_missing] <- NA_real_
  as.numeric(out)
}

row_mean_if_any <- function(...) {
  mat <- cbind(...)
  all_missing <- apply(mat, 1, function(z) all(is.na(z)))
  out <- rowMeans(mat, na.rm = TRUE)
  out[all_missing] <- NA_real_
  as.numeric(out)
}

z_score_by_source <- function(x, source) {
  ave(
    x,
    source,
    FUN = function(v) {
      if (sum(!is.na(v)) < 3L || is.na(stats::sd(v, na.rm = TRUE)) || stats::sd(v, na.rm = TRUE) == 0) {
        return(rep(NA_real_, length(v)))
      }
      as.numeric(scale(v))
    }
  )
}

ntile_by_source <- function(x, source, n = 4L) {
  out <- rep(NA_character_, length(x))
  for (src in unique(source)) {
    idx <- which(source == src & !is.na(x))
    if (length(idx) < n) {
      next
    }
    q <- dplyr::ntile(x[idx], n)
    out[idx] <- paste0("Q", q)
  }
  out
}

mgdl_tg_to_mmol <- function(x) x / 88.57
mgdl_chol_to_mmol <- function(x) x / 38.67

derive_bmi_category <- function(bmi) {
  case_when(
    is.na(bmi) ~ NA_character_,
    bmi < 18.5 ~ "Underweight",
    bmi < 25 ~ "Normal",
    bmi < 30 ~ "Overweight",
    TRUE ~ "Obesity"
  )
}

derive_egfr_2021 <- function(creatinine, age, sex) {
  scr <- suppressWarnings(as.numeric(creatinine))
  age <- suppressWarnings(as.numeric(age))
  sex <- as.character(sex)

  k <- case_when(
    sex == "Female" ~ 0.7,
    sex == "Male" ~ 0.9,
    TRUE ~ NA_real_
  )
  alpha <- case_when(
    sex == "Female" ~ -0.241,
    sex == "Male" ~ -0.302,
    TRUE ~ NA_real_
  )
  sex_factor <- ifelse(sex == "Female", 1.012, 1)

  scr_k <- safe_divide(scr, k)
  142 * pmin(scr_k, 1, na.rm = FALSE)^alpha * pmax(scr_k, 1, na.rm = FALSE)^(-1.200) *
    0.9938^age * sex_factor
}

derive_vai <- function(waist_cm, bmi, tg, hdl, sex) {
  tg_mmol <- mgdl_tg_to_mmol(tg)
  hdl_mmol <- mgdl_chol_to_mmol(hdl)

  male <- sex == "Male"
  female <- sex == "Female"

  out <- rep(NA_real_, length(bmi))
  out[male] <- safe_divide(waist_cm[male], 39.68 + 1.88 * bmi[male]) *
    safe_divide(tg_mmol[male], 1.03) *
    safe_divide(1.31, hdl_mmol[male])
  out[female] <- safe_divide(waist_cm[female], 36.58 + 1.89 * bmi[female]) *
    safe_divide(tg_mmol[female], 0.81) *
    safe_divide(1.52, hdl_mmol[female])
  out
}

add_derived_variables <- function(df) {
  df |>
    mutate(
      tg_mmol_l = mgdl_tg_to_mmol(tg),
      hdl_mmol_l = mgdl_chol_to_mmol(hdl),
      age_10y = age / 10,
      bmi_category_who = derive_bmi_category(bmi),
      central_obesity_whtr05 = case_when(
        is.na(whtr) ~ NA_integer_,
        whtr >= 0.5 ~ 1L,
        TRUE ~ 0L
      ),
      whtr_category = case_when(
        is.na(whtr) ~ NA_character_,
        whtr < 0.5 ~ "<0.50",
        whtr < 0.6 ~ "0.50-0.59",
        TRUE ~ ">=0.60"
      ),
      tyg = if_else(!is.na(tg) & !is.na(fpg) & tg > 0 & fpg > 0, log(tg * fpg / 2), NA_real_),
      aip = safe_log(safe_divide(tg_mmol_l, hdl_mmol_l), base = 10),
      vai = derive_vai(waist_cm, bmi, tg, hdl, sex),
      egfr_ckdepi_2021 = derive_egfr_2021(creatinine, age, sex),
      ckd_egfr_lt60 = case_when(
        is.na(egfr_ckdepi_2021) ~ NA_integer_,
        egfr_ckdepi_2021 < 60 ~ 1L,
        TRUE ~ 0L
      ),
      hypertension_enhanced = case_when(
        hypertension_history == 1L | (!is.na(sbp) & sbp >= 140) ~ 1L,
        hypertension_history == 0L & (is.na(sbp) | sbp < 140) ~ 0L,
        TRUE ~ NA_integer_
      ),
      diabetes_enhanced = case_when(
        diabetes_history == 1L | (!is.na(fpg) & fpg >= 126) | (!is.na(hba1c) & hba1c >= 6.5) ~ 1L,
        diabetes_history == 0L &
          (is.na(fpg) | fpg < 126) &
          (is.na(hba1c) | hba1c < 6.5) ~ 0L,
        TRUE ~ NA_integer_
      ),
      low_hdl = case_when(
        sex == "Male" & !is.na(hdl) & hdl < 40 ~ 1L,
        sex == "Female" & !is.na(hdl) & hdl < 50 ~ 1L,
        sex %in% c("Male", "Female") & !is.na(hdl) ~ 0L,
        TRUE ~ NA_integer_
      ),
      high_tg = case_when(
        is.na(tg) ~ NA_integer_,
        tg >= 150 ~ 1L,
        TRUE ~ 0L
      ),
      high_ldl = case_when(
        is.na(ldl) ~ NA_integer_,
        ldl >= 130 ~ 1L,
        TRUE ~ 0L
      ),
      high_tc = case_when(
        is.na(tc) ~ NA_integer_,
        tc >= 200 ~ 1L,
        TRUE ~ 0L
      ),
      dyslipidemia_any = case_when(
        high_tg == 1L | high_ldl == 1L | high_tc == 1L | low_hdl == 1L ~ 1L,
        high_tg == 0L & high_ldl == 0L & high_tc == 0L & low_hdl == 0L ~ 0L,
        TRUE ~ NA_integer_
      ),
      metabolic_risk_count = rowSums(
        cbind(
          central_obesity_whtr05 == 1L,
          hypertension_enhanced == 1L,
          diabetes_enhanced == 1L,
          dyslipidemia_any == 1L
        ),
        na.rm = TRUE
      ),
      metabolic_risk_count = if_else(
        is.na(central_obesity_whtr05) & is.na(hypertension_enhanced) &
          is.na(diabetes_enhanced) & is.na(dyslipidemia_any),
        NA_real_,
        as.numeric(metabolic_risk_count)
      ),
      nhanes_disability_count = row_sum_if_any(
        nhanes_pfq_activity_difficulty_count,
        nhanes_dlq_cognitive_disability,
        nhanes_dlq_mobility_disability,
        nhanes_dlq_adl_disability,
        nhanes_dlq_errands_disability
      ),
      nhanes_any_disability = case_when(
        nhanes_pfq_any_limitation == 1L | nhanes_disability_count > 0 ~ 1L,
        nhanes_pfq_any_limitation == 0L & (is.na(nhanes_disability_count) | nhanes_disability_count == 0) ~ 0L,
        is.na(nhanes_pfq_any_limitation) & !is.na(nhanes_disability_count) & nhanes_disability_count == 0 ~ 0L,
        TRUE ~ NA_integer_
      ),
      functional_limitation_count = case_when(
        source_dataset == "NHANES" ~ nhanes_disability_count,
        TRUE ~ row_sum_if_any(adl_6_score, iadl_5_score, mobility_score)
      ),
      adl_iadl_limitation_count = row_sum_if_any(adl_6_score, iadl_5_score),
      any_functional_limitation = case_when(
        source_dataset == "NHANES" ~ nhanes_any_disability,
        is.na(functional_limitation_count) ~ NA_integer_,
        functional_limitation_count > 0 ~ 1L,
        TRUE ~ 0L
      ),
      cognition_total_score = row_sum_if_any(
        immediate_recall, delayed_recall, orientation_score, serial7_score, drawing_task
      ),
      cognition_mean_score = row_mean_if_any(
        immediate_recall, delayed_recall, orientation_score, serial7_score, drawing_task
      ),
      cognition_z = z_score_by_source(cognition_total_score, source_dataset),
      low_cognition_quartile = case_when(
        is.na(cognition_total_score) ~ NA_integer_,
        source_dataset == "CHARLS" & cognition_total_score <=
          quantile(cognition_total_score[source_dataset == "CHARLS"], 0.25, na.rm = TRUE) ~ 1L,
        source_dataset == "CHARLS" ~ 0L,
        TRUE ~ NA_integer_
      ),
      comorbidity_count = row_sum_if_any(
        hypertension_history, diabetes_history, stroke_history,
        heart_disease_history, lung_disease_history, kidney_disease_history,
        arthritis_history, psychiatric_history, asthma_history, cancer_history,
        liver_disease_history, digestive_disease_history, memory_problem_history
      ),
      expanded_comorbidity_count = row_sum_if_any(
        hypertension_enhanced, diabetes_enhanced, ckd_egfr_lt60, dyslipidemia_any,
        stroke_history, heart_disease_history, lung_disease_history,
        kidney_disease_history, arthritis_history, psychiatric_history,
        asthma_history, cancer_history, liver_disease_history,
        digestive_disease_history, memory_problem_history,
        thyroid_problem_history, gout_history
      ),
      severe_comorbidity_count = row_sum_if_any(
        stroke_history, heart_disease_history, lung_disease_history,
        kidney_disease_history, cancer_history
      ),
      comorbidity_burden_group = case_when(
        is.na(comorbidity_count) ~ NA_character_,
        comorbidity_count == 0 ~ "0项",
        comorbidity_count == 1 ~ "1项",
        comorbidity_count == 2 ~ "2项",
        TRUE ~ ">=3项"
      ),
      expanded_comorbidity_burden_group = case_when(
        is.na(expanded_comorbidity_count) ~ NA_character_,
        expanded_comorbidity_count == 0 ~ "0项",
        expanded_comorbidity_count == 1 ~ "1项",
        expanded_comorbidity_count == 2 ~ "2项",
        TRUE ~ ">=3项"
      ),
      doctor_visit_any = coalesce(doctor_visit_last_month, doctor_visit_last_year),
      healthcare_use_count = row_sum_if_any(
        hospital_last_year, doctor_visit_any
      ),
      healthcare_use_any = case_when(
        is.na(healthcare_use_count) ~ NA_integer_,
        healthcare_use_count > 0 ~ 1L,
        TRUE ~ 0L
      ),
      nhanes_healthcare_access_count = row_sum_if_any(
        usual_place_care, health_insurance_coverage, prescription_coverage
      ),
      nhanes_healthcare_instability_count = row_sum_if_any(
        as.integer(usual_place_care == 0L),
        as.integer(health_insurance_coverage == 0L),
        uninsured_last_year
      ),
      nhanes_healthcare_instability_any = case_when(
        is.na(nhanes_healthcare_instability_count) ~ NA_integer_,
        nhanes_healthcare_instability_count > 0 ~ 1L,
        TRUE ~ 0L
      ),
      functional_limitation_burden_group = case_when(
        is.na(functional_limitation_count) ~ NA_character_,
        functional_limitation_count == 0 ~ "0项",
        functional_limitation_count <= 2 ~ "1-2项",
        TRUE ~ ">=3项"
      ),
      log_oop_doctor_last_month = safe_log1p_nonnegative(oop_doctor_last_month),
      log_oop_hospital_last_year = safe_log1p_nonnegative(oop_hospital_last_year),
      log_financial_assets = safe_log1p_nonnegative(financial_assets),
      log_nonhousing_wealth = safe_log1p_nonnegative(nonhousing_wealth),
      log_total_wealth = safe_log1p_nonnegative(total_wealth),
      financial_assets_quartile = ntile_by_source(financial_assets, source_dataset, n = 4L),
      nonhousing_wealth_quartile = ntile_by_source(nonhousing_wealth, source_dataset, n = 4L),
      social_vulnerability_count = row_sum_if_any(
        as.integer(residence_rural == 1L),
        as.integer(hukou_rural == 1L),
        as.integer(coupled_household == 0L),
        as.integer(currently_working == 0L),
        as.integer(social_activity == 0L),
        as.integer(public_health_insurance == 0L)
      ),
      log_crp = safe_log(crp),
      log_tg = safe_log(tg),
      log_fpg = safe_log(fpg),
      log_uric_acid = safe_log(uric_acid)
    )
}

derived_variable_dictionary <- function() {
  tribble(
    ~variable, ~label_cn, ~formula_or_definition, ~note,
    "age_10y", "年龄每 10 岁", "age / 10", "用于回归模型中更直观解释 OR",
    "bmi_category_who", "WHO BMI 分组", "<18.5, 18.5-24.9, 25.0-29.9, >=30", "用于描述性和敏感性分析",
    "central_obesity_whtr05", "中心性肥胖 WHtR>=0.5", "whtr >= 0.5", "WHtR 主暴露的二分类版本",
    "whtr_category", "WHtR 三分类", "<0.50, 0.50-0.59, >=0.60", "用于趋势和描述性分析",
    "tg_mmol_l", "甘油三酯 mmol/L", "tg / 88.57", "由 mg/dL 转换，用于 VAI/AIP",
    "hdl_mmol_l", "HDL mmol/L", "hdl / 38.67", "由 mg/dL 转换，用于 VAI/AIP",
    "tyg", "TyG 指数", "ln(TG[mg/dL] * FPG[mg/dL] / 2)", "胰岛素抵抗替代指标",
    "aip", "血浆致动脉硬化指数", "log10(TG[mmol/L] / HDL[mmol/L])", "非传统血脂指标",
    "vai", "内脏脂肪指数", "sex-specific VAI formula", "基于腰围、BMI、TG、HDL",
    "egfr_ckdepi_2021", "eGFR CKD-EPI 2021", "race-free CKD-EPI creatinine equation", "基于肌酐、年龄、性别",
    "ckd_egfr_lt60", "eGFR<60", "egfr_ckdepi_2021 < 60", "肾功能下降标志",
    "hypertension_enhanced", "增强高血压定义", "history=1 或 SBP>=140", "结合病史和测量值",
    "diabetes_enhanced", "增强糖尿病定义", "history=1 或 FPG>=126 或 HbA1c>=6.5", "结合病史和实验室指标",
    "low_hdl", "低 HDL", "Male<40, Female<50 mg/dL", "血脂异常组分",
    "high_tg", "高甘油三酯", "TG>=150 mg/dL", "血脂异常组分",
    "high_ldl", "高 LDL", "LDL>=130 mg/dL", "血脂异常组分",
    "high_tc", "高总胆固醇", "TC>=200 mg/dL", "血脂异常组分",
    "dyslipidemia_any", "任一血脂异常", "high_tg/high_ldl/high_tc/low_hdl 任一为 1", "心血管代谢风险标志",
    "metabolic_risk_count", "代谢风险数量", "WHtR中心性肥胖、高血压、糖尿病、血脂异常计数", "0-4 个风险组分",
    "nhanes_disability_count", "NHANES非听力功能/残疾计数", "PFQ活动困难计数 + DLQ非听力残疾困难计数", "NHANES-only 功能状态补充指标；排除 DLQ 听力困难以避免结局泄漏，PFQ/DLQ 仅 2015-2016 可用",
    "nhanes_any_disability", "NHANES任一功能/残疾受限", "PFQ任一活动受限或 PFQ/DLQ 计数>0", "NHANES-only 二分类功能状态",
    "functional_limitation_count", "功能受限总分", "CHARLS: ADL6 + IADL5 + mobility；NHANES: PFQ + DLQ", "source-specific 聚合功能状态指标，跨库尺度不完全等价",
    "adl_iadl_limitation_count", "ADL/IADL受限总分", "ADL6 + IADL5", "CHARLS-only 日常生活功能指标",
    "any_functional_limitation", "任一功能受限", "functional_limitation_count > 0 或 NHANES PFQ/DLQ 任一受限", "source-specific 二分类功能状态",
    "cognition_total_score", "认知总分", "immediate + delayed + orientation + serial7 + drawing", "CHARLS-only 认知功能聚合指标",
    "cognition_mean_score", "认知平均分", "认知可用项目均值", "降低部分认知项缺失影响",
    "cognition_z", "认知总分标准化值", "source_dataset 内 z-score", "用于模型中的标准化认知指标",
    "low_cognition_quartile", "认知最低四分位", "CHARLS 认知总分 <= P25", "CHARLS-only 认知低分组",
    "comorbidity_count", "慢病数量", "高血压、糖尿病及 CHARLS 扩展慢病史计数", "增强共病负担刻画",
    "expanded_comorbidity_count", "扩展慢病数量", "增强高血压/糖尿病、CKD、血脂异常及扩展慢病计数", "综合慢病负担，NHANES 额外纳入甲状腺疾病和痛风",
    "severe_comorbidity_count", "重点慢病数量", "中风、心脏病、肺病、肾病、癌症计数", "更聚焦严重共病",
    "comorbidity_burden_group", "慢病负担分组", "comorbidity_count: 0项, 1项, 2项, >=3项", "用于描述性亚组和扩展调整",
    "expanded_comorbidity_burden_group", "扩展慢病负担分组", "expanded_comorbidity_count: 0项, 1项, 2项, >=3项", "用于描述性亚组和敏感性分析",
    "doctor_visit_any", "任一门诊/就医", "CHARLS 过去一月门诊；NHANES 过去一年就医", "source-specific 医疗利用二分类指标",
    "healthcare_use_count", "医疗利用数量", "过去一年住院 + doctor_visit_any", "source-specific 医疗利用指标",
    "healthcare_use_any", "任一医疗利用", "healthcare_use_count > 0", "source-specific 医疗利用二分类指标",
    "nhanes_healthcare_access_count", "NHANES医疗可及性计数", "固定就医地点 + 任意医保 + 处方药覆盖", "NHANES-only 医疗可及性补充指标",
    "nhanes_healthcare_instability_count", "NHANES医疗保障不稳定计数", "无固定就医地点 + 无医保 + 过去一年曾无医保", "NHANES-only 医疗保障脆弱性指标",
    "nhanes_healthcare_instability_any", "NHANES任一医疗保障不稳定", "nhanes_healthcare_instability_count > 0", "NHANES-only 医疗保障脆弱性二分类指标",
    "functional_limitation_burden_group", "功能受限负担分组", "functional_limitation_count: 0项, 1-2项, >=3项", "source-specific 功能受限分组，跨库尺度不完全等价",
    "log_oop_doctor_last_month", "log1p(门诊自付费用)", "ln(1 + oop_doctor_last_month)", "右偏费用变量转换",
    "log_oop_hospital_last_year", "log1p(住院自付费用)", "ln(1 + oop_hospital_last_year)", "右偏费用变量转换",
    "log_financial_assets", "log1p(金融资产)", "ln(1 + financial_assets)", "右偏财富变量转换",
    "log_nonhousing_wealth", "log1p(非住房财富)", "ln(1 + nonhousing_wealth)", "右偏财富变量转换",
    "log_total_wealth", "log1p(总财富)", "ln(1 + total_wealth)", "总财富缺失较高，谨慎使用",
    "financial_assets_quartile", "金融资产四分位", "source_dataset 内 ntile(financial_assets, 4)", "CHARLS-only 财富分层",
    "nonhousing_wealth_quartile", "非住房财富四分位", "source_dataset 内 ntile(nonhousing_wealth, 4)", "CHARLS-only 财富分层",
    "social_vulnerability_count", "社会脆弱性计数", "农村、农村户口、无配偶、不工作、无社会活动、无医保计数", "CHARLS-only 社会经济/社会参与聚合指标",
    "log_crp", "log(CRP)", "ln(crp)", "右偏变量转换",
    "log_tg", "log(TG)", "ln(tg)", "右偏变量转换",
    "log_fpg", "log(FPG)", "ln(fpg)", "右偏变量转换",
    "log_uric_acid", "log(尿酸)", "ln(uric_acid)", "右偏变量转换"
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

build_distribution_summary <- function(df, vars) {
  safe_min <- function(x) if (sum(!is.na(x)) > 0L) min(x, na.rm = TRUE) else NA_real_
  safe_max <- function(x) if (sum(!is.na(x)) > 0L) max(x, na.rm = TRUE) else NA_real_
  safe_median <- function(x) if (sum(!is.na(x)) > 0L) median(x, na.rm = TRUE) else NA_real_
  safe_quantile <- function(x, p) {
    if (sum(!is.na(x)) > 0L) as.numeric(quantile(x, p, na.rm = TRUE, names = FALSE)) else NA_real_
  }

  df |>
    select(any_of(c("source_dataset", vars))) |>
    pivot_longer(-source_dataset, names_to = "variable", values_to = "value") |>
    mutate(value = suppressWarnings(as.numeric(value))) |>
    group_by(source_dataset, variable) |>
    summarise(
      n_total = n(),
      n_nonmissing = sum(!is.na(value)),
      min = safe_min(value),
      p01 = safe_quantile(value, 0.01),
      p05 = safe_quantile(value, 0.05),
      median = safe_median(value),
      p95 = safe_quantile(value, 0.95),
      p99 = safe_quantile(value, 0.99),
      max = safe_max(value),
      .groups = "drop"
    ) |>
    arrange(source_dataset, variable)
}

read_required <- function(path) {
  if (!file.exists(path)) {
    stop(sprintf("Input not found: %s. Please run step 04 first.", path))
  }
  readr::read_csv(path, show_col_types = FALSE, progress = FALSE)
}

main <- function() {
  analysis_df <- read_required(config$harmonized_analysis_path)
  audio_df <- read_required(config$audiometry_validation_path)

  analysis_derived <- add_derived_variables(analysis_df)
  audio_derived <- add_derived_variables(audio_df)

  derived_vars <- derived_variable_dictionary()$variable
  numeric_derived_vars <- intersect(
    derived_vars,
    names(analysis_derived)[vapply(analysis_derived, is.numeric, logical(1))]
  )

  write_csv(analysis_derived, file.path(CLEAN_DIR, "hearing_derived_analysis.csv"))
  write_csv(audio_derived, file.path(CLEAN_DIR, "nhanes_audiometry_derived_validation.csv"))

  write_csv(derived_variable_dictionary(), file.path(TABLE_DIR, "derived_variable_dictionary.csv"))
  write_csv(
    build_missing_summary(analysis_derived, derived_vars),
    file.path(TABLE_DIR, "derived_missing_summary.csv")
  )
  write_csv(
    build_distribution_summary(analysis_derived, numeric_derived_vars),
    file.path(TABLE_DIR, "derived_distribution_summary.csv")
  )

  message("Derived indicator construction completed.")
  message("Analysis rows: ", nrow(analysis_derived))
  message("NHANES audiometry validation rows: ", nrow(audio_derived))
  message("Output: ", normalizePath(WORK_DIR, winslash = "/", mustWork = TRUE))
}

main()
