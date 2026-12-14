suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(tidyr)
  library(stringr)
  library(purrr)
  library(tibble)
  library(ggplot2)
  library(survey)
})

options(survey.lonely.psu = "adjust")

find_project_root <- function() {
  cwd <- normalizePath(getwd(), winslash = "/", mustWork = FALSE)
  if (basename(cwd) == "06.加权描述性分析") {
    return(dirname(cwd))
  }
  cwd
}

PROJECT_ROOT <- find_project_root()
source(file.path(PROJECT_ROOT, "00_plot_style.R"))
WORK_DIR <- file.path(PROJECT_ROOT, "06.加权描述性分析")
CLEAN_DIR <- file.path(WORK_DIR, "clean")
TABLE_DIR <- file.path(WORK_DIR, "table")
PLOT_DIR <- file.path(WORK_DIR, "plot")

dir.create(CLEAN_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(TABLE_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(PLOT_DIR, recursive = TRUE, showWarnings = FALSE)

config <- list(
  derived_analysis_path = file.path(PROJECT_ROOT, "05.派生指标构建", "clean", "hearing_derived_analysis.csv"),
  outcome = "hearing_loss_self_main"
)

label_dictionary <- tribble(
  ~variable, ~label_cn,
  "source_dataset", "数据库",
  "source_wave", "调查周期",
  "hearing_loss_self_main", "自评听力损失",
  "hearing_loss_self_strict", "严格自评听力损失",
  "age", "年龄",
  "age_group", "年龄组",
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
  "bmi_category_who", "BMI 分组",
  "waist_cm", "腰围",
  "whtr", "腰围身高比",
  "whtr_category", "腰围身高比分组",
  "central_obesity_whtr05", "中心性肥胖",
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
  "asthma_history", "哮喘史",
  "arthritis_history", "关节炎史",
  "stroke_history", "中风史",
  "heart_disease_history", "心脏病史",
  "lung_disease_history", "肺病史",
  "liver_disease_history", "肝病史",
  "cancer_history", "癌症史",
  "thyroid_problem_history", "甲状腺疾病史",
  "gout_history", "痛风史",
  "comorbidity_count", "慢病数量",
  "expanded_comorbidity_count", "扩展慢病数量",
  "severe_comorbidity_count", "重点慢病数量",
  "comorbidity_burden_group", "慢病负担分组",
  "expanded_comorbidity_burden_group", "扩展慢病负担分组",
  "hospital_last_year", "过去一年住院",
  "hospital_count_last_year", "过去一年住院次数",
  "doctor_visit_last_month", "过去一月门诊",
  "doctor_visit_count_last_month", "过去一月门诊次数",
  "doctor_visit_last_year", "过去一年就医",
  "doctor_visit_count_last_year", "过去一年就医次数分组",
  "doctor_visit_any", "任一门诊/就医",
  "healthcare_use_count", "医疗利用数量",
  "healthcare_use_any", "任一医疗利用",
  "usual_place_care", "有固定就医地点",
  "mental_health_visit_last_year", "过去一年心理健康就诊",
  "health_insurance_coverage", "任意医保覆盖",
  "private_health_insurance", "私人医保覆盖",
  "public_health_insurance", "公共医保覆盖",
  "medicare_coverage", "Medicare 覆盖",
  "medicaid_coverage", "Medicaid 覆盖",
  "prescription_coverage", "处方药覆盖",
  "uninsured_last_year", "过去一年曾无医保",
  "nhanes_healthcare_access_count", "NHANES医疗可及性计数",
  "nhanes_healthcare_instability_count", "NHANES医疗保障不稳定计数",
  "nhanes_healthcare_instability_any", "NHANES任一医疗保障不稳定",
  "currently_working", "当前工作",
  "labor_force_status", "劳动力状态",
  "work_limitation_health", "健康限制工作",
  "work_hours_last_week", "过去一周工作时长",
  "work_full_time", "通常全职工作",
  "functional_limitation_count", "功能受限总分",
  "functional_limitation_burden_group", "功能受限负担分组",
  "any_functional_limitation", "任一功能受限",
  "nhanes_disability_count", "NHANES非听力功能/残疾计数",
  "nhanes_any_disability", "NHANES任一功能/残疾受限",
  "nhanes_pfq_walk_equipment", "需设备行走",
  "nhanes_pfq_memory_limitation", "记忆/困惑受限",
  "nhanes_pfq_any_limitation", "PFQ任一活动受限",
  "nhanes_pfq_activity_difficulty_count", "PFQ活动困难计数",
  "nhanes_dlq_cognitive_disability", "DLQ严重认知困难",
  "nhanes_dlq_mobility_disability", "DLQ严重行走困难",
  "nhanes_dlq_adl_disability", "DLQ穿衣/洗澡困难",
  "nhanes_dlq_errands_disability", "DLQ独自办事困难",
  "race_ethnicity", "种族/族裔",
  "pir", "家庭贫困收入比",
  "noise_work", "职业噪声暴露",
  "noise_recreation", "娱乐噪声暴露"
)

continuous_vars <- c(
  "age", "bmi", "waist_cm", "whtr", "sbp", "hba1c", "fpg",
  "tg", "hdl", "ldl", "tc", "creatinine", "uric_acid", "crp",
  "tyg", "aip", "vai", "egfr_ckdepi_2021", "metabolic_risk_count",
  "comorbidity_count", "expanded_comorbidity_count", "severe_comorbidity_count",
  "hospital_count_last_year", "doctor_visit_count_last_month",
  "doctor_visit_count_last_year", "healthcare_use_count",
  "nhanes_healthcare_access_count", "nhanes_healthcare_instability_count",
  "work_hours_last_week", "functional_limitation_count", "nhanes_disability_count",
  "nhanes_pfq_activity_difficulty_count"
)

categorical_vars <- c(
  "age_group", "sex", "education_group", "marital_status", "smoking",
  "alcohol_use", "phys_active", "hypertension_enhanced",
  "diabetes_enhanced", "self_rated_health", "bmi_category_who",
  "whtr_category", "central_obesity_whtr05", "ckd_egfr_lt60",
  "dyslipidemia_any", "comorbidity_burden_group",
  "expanded_comorbidity_burden_group", "asthma_history", "arthritis_history",
  "stroke_history", "heart_disease_history", "lung_disease_history",
  "liver_disease_history", "cancer_history", "thyroid_problem_history",
  "gout_history", "hospital_last_year", "doctor_visit_last_month",
  "doctor_visit_last_year", "doctor_visit_any", "healthcare_use_any",
  "usual_place_care", "mental_health_visit_last_year",
  "health_insurance_coverage", "private_health_insurance",
  "public_health_insurance", "medicare_coverage", "medicaid_coverage",
  "prescription_coverage", "uninsured_last_year",
  "nhanes_healthcare_instability_any", "currently_working",
  "labor_force_status", "work_limitation_health", "work_full_time",
  "functional_limitation_burden_group", "any_functional_limitation",
  "nhanes_any_disability", "nhanes_pfq_walk_equipment",
  "nhanes_pfq_memory_limitation", "nhanes_pfq_any_limitation",
  "nhanes_dlq_cognitive_disability", "nhanes_dlq_mobility_disability",
  "nhanes_dlq_adl_disability", "nhanes_dlq_errands_disability",
  "race_ethnicity", "noise_work", "noise_recreation"
)

subgroup_vars <- c(
  "age_group", "sex", "education_group", "smoking", "alcohol_use",
  "hypertension_enhanced", "diabetes_enhanced", "bmi_category_who",
  "whtr_category", "central_obesity_whtr05", "comorbidity_burden_group",
  "expanded_comorbidity_burden_group", "healthcare_use_any",
  "public_health_insurance", "any_functional_limitation",
  "functional_limitation_burden_group"
)

manuscript_baseline_continuous_vars <- c(
  "age", "depression_score", "sbp", "bmi", "waist_cm", "whtr",
  "hba1c", "fpg", "tg", "hdl", "ldl", "egfr_ckdepi_2021",
  "comorbidity_count"
)

manuscript_baseline_categorical_vars <- c(
  "sex", "education_group", "marital_status", "smoking", "alcohol_use",
  "phys_active", "self_rated_health", "hypertension_enhanced",
  "diabetes_enhanced", "central_obesity_whtr05", "public_health_insurance",
  "any_functional_limitation"
)

nhanes_weight_year_fraction <- function(source_wave) {
  case_when(
    source_wave == "2015-2016" ~ 2 / 5.2,
    source_wave == "2017-March 2020 pre-pandemic" ~ 3.2 / 5.2,
    TRUE ~ NA_real_
  )
}

label_var <- function(variable) {
  hit <- label_dictionary |>
    filter(.data$variable == !!variable) |>
    pull(.data$label_cn)
  if (length(hit) == 0 || is.na(hit[[1]])) variable else hit[[1]]
}

as_labelled_level <- function(x) {
  x <- as.character(x)
  case_when(
    is.na(x) | x == "" ~ NA_character_,
    x == "0" ~ "否",
    x == "1" ~ "是",
    x == "Male" ~ "男性",
    x == "Female" ~ "女性",
    x == "CHARLS" ~ "CHARLS（中国）",
    x == "NHANES" ~ "NHANES（美国）",
    x == "working" ~ "正在工作",
    x == "has_job_not_at_work" ~ "有工作但暂未工作",
    x == "looking_for_work" ~ "正在找工作",
    x == "not_working" ~ "未工作",
    TRUE ~ x
  )
}

fmt_mean_sd <- function(mean, sd) {
  ifelse(is.na(mean), NA_character_, sprintf("%.2f (%.2f)", mean, sd))
}

fmt_median_iqr <- function(median, q1, q3) {
  ifelse(is.na(median), NA_character_, sprintf("%.2f [%.2f, %.2f]", median, q1, q3))
}

fmt_n_pct <- function(n, pct) {
  ifelse(is.na(n), NA_character_, sprintf("%s (%.1f%%)", n, pct))
}

add_analysis_weights <- function(df) {
  df |>
    mutate(
      nhanes_weight_fraction = if_else(
        source_dataset == "NHANES",
        nhanes_weight_year_fraction(source_wave),
        NA_real_
      ),
      nhanes_weight_mec_5_2yr = if_else(
        source_dataset == "NHANES" & !is.na(weight_mec) & weight_mec > 0,
        weight_mec * nhanes_weight_fraction,
        NA_real_
      ),
      nhanes_weight_fasting_5_2yr = if_else(
        source_dataset == "NHANES" & !is.na(weight_fasting) & weight_fasting > 0,
        weight_fasting * nhanes_weight_fraction,
        NA_real_
      ),
      outcome_label = case_when(
        .data[[config$outcome]] == 1 ~ "听力损失",
        .data[[config$outcome]] == 0 ~ "未听力损失",
        TRUE ~ NA_character_
      )
    )
}

read_required <- function(path) {
  if (!file.exists(path)) {
    stop(sprintf("Input not found: %s. Please run step 05 first.", path))
  }
  readr::read_csv(path, show_col_types = FALSE, progress = FALSE)
}

make_nhanes_design <- function(df, weight_var = "nhanes_weight_mec_5_2yr") {
  design_df <- df |>
    filter(
      source_dataset == "NHANES",
      !is.na(.data[[weight_var]]),
      .data[[weight_var]] > 0,
      !is.na(strata),
      !is.na(psu)
    ) |>
    mutate(
      strata = as.factor(strata),
      psu = as.factor(psu)
    )

  if (nrow(design_df) == 0) {
    return(NULL)
  }

  survey::svydesign(
    ids = ~psu,
    strata = ~strata,
    weights = stats::as.formula(paste0("~", weight_var)),
    nest = TRUE,
    data = design_df
  )
}

build_sample_structure <- function(df) {
  df |>
    group_by(source_dataset, source_wave) |>
    summarise(
      n = n(),
      n_main_outcome_observed = sum(!is.na(.data[[config$outcome]])),
      n_main_outcome_positive = sum(.data[[config$outcome]] == 1, na.rm = TRUE),
      pct_main_outcome_positive_unweighted = round(
        n_main_outcome_positive / n_main_outcome_observed * 100,
        2
      ),
      n_mec_weight_available = sum(!is.na(nhanes_weight_mec_5_2yr) & nhanes_weight_mec_5_2yr > 0),
      n_fasting_weight_available = sum(!is.na(nhanes_weight_fasting_5_2yr) & nhanes_weight_fasting_5_2yr > 0),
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
      label_cn = label_var(first(variable)),
      n_total = n(),
      n_missing = sum(is.na(value) | value == ""),
      pct_missing = round(n_missing / n_total * 100, 2),
      .groups = "drop"
    ) |>
    arrange(source_dataset, desc(pct_missing), variable)
}

unweighted_prevalence <- function(df, group_vars = character()) {
  if (length(group_vars) == 0) {
    grouped <- df |> mutate(.overall = "总体")
    group_vars <- ".overall"
  } else {
    grouped <- df
  }

  grouped |>
    filter(!is.na(.data[[config$outcome]])) |>
    group_by(across(all_of(group_vars))) |>
    summarise(
      n_unweighted = n(),
      n_event_unweighted = sum(.data[[config$outcome]] == 1, na.rm = TRUE),
      prevalence = n_event_unweighted / n_unweighted,
      se = sqrt(prevalence * (1 - prevalence) / n_unweighted),
      ci_lower = pmax(0, prevalence - 1.96 * se),
      ci_upper = pmin(1, prevalence + 1.96 * se),
      .groups = "drop"
    )
}

weighted_prevalence_overall <- function(design) {
  if (is.null(design)) {
    return(tibble())
  }

  res <- survey::svymean(
    stats::as.formula(paste0("~", config$outcome)),
    design,
    na.rm = TRUE
  )

  prevalence <- as.numeric(coef(res)[[1]])
  se <- as.numeric(survey::SE(res)[[1]])

  tibble(
    .overall = "总体",
    n_unweighted = nrow(design$variables),
    n_event_unweighted = sum(design$variables[[config$outcome]] == 1, na.rm = TRUE),
    prevalence = prevalence,
    se = se,
    ci_lower = pmax(0, prevalence - 1.96 * se),
    ci_upper = pmin(1, prevalence + 1.96 * se)
  )
}

weighted_prevalence_by <- function(design, group_var) {
  if (is.null(design)) {
    return(tibble())
  }

  design_vars <- design$variables |>
    mutate(.group_value = as_labelled_level(.data[[group_var]])) |>
    filter(!is.na(.group_value), !is.na(.data[[config$outcome]]))

  if (nrow(design_vars) == 0 || length(unique(design_vars$.group_value)) == 0) {
    return(tibble())
  }

  design2 <- survey::svydesign(
    ids = ~psu,
    strata = ~strata,
    weights = ~nhanes_weight_mec_5_2yr,
    nest = TRUE,
    data = design_vars
  )

  res <- tryCatch(
    survey::svyby(
      stats::as.formula(paste0("~", config$outcome)),
      ~.group_value,
      design2,
      survey::svymean,
      na.rm = TRUE,
      vartype = "se",
      drop.empty.groups = TRUE
    ),
    error = function(e) NULL
  )

  if (is.null(res) || nrow(res) == 0) {
    return(tibble())
  }

  se_col <- intersect(c(paste0("se.", config$outcome), "se"), names(res))
  se_values <- if (length(se_col) > 0) {
    as.numeric(res[[se_col[[1]]]])
  } else {
    rep(NA_real_, nrow(res))
  }

  tibble(
    .group_value = as.character(res$.group_value),
    n_unweighted = map_int(res$.group_value, \(x) sum(design_vars$.group_value == x, na.rm = TRUE)),
    n_event_unweighted = map_int(
      res$.group_value,
      \(x) sum(design_vars$.group_value == x & design_vars[[config$outcome]] == 1, na.rm = TRUE)
    ),
    prevalence = as.numeric(res[[config$outcome]]),
    se = se_values,
    ci_lower = pmax(0, prevalence - 1.96 * se),
    ci_upper = pmin(1, prevalence + 1.96 * se)
  )
}

build_prevalence_tables <- function(df) {
  nhanes_design <- make_nhanes_design(df)

  overall_charls <- df |>
    filter(source_dataset == "CHARLS") |>
    unweighted_prevalence() |>
    mutate(
      source_dataset = "CHARLS",
      subgroup_variable = "overall",
      subgroup_label_cn = "总体",
      subgroup_level = .overall,
      estimate_method = "unweighted"
    )

  overall_nhanes <- weighted_prevalence_overall(nhanes_design) |>
    mutate(
      source_dataset = "NHANES",
      subgroup_variable = "overall",
      subgroup_label_cn = "总体",
      subgroup_level = .overall,
      estimate_method = "survey_weighted_mec_5_2yr"
    )

  subgroup_tbl <- map_dfr(subgroup_vars, function(var) {
    charls_part <- df |>
      filter(source_dataset == "CHARLS") |>
      mutate(.group_value = as_labelled_level(.data[[var]])) |>
      filter(!is.na(.group_value)) |>
      unweighted_prevalence(".group_value") |>
      mutate(
        source_dataset = "CHARLS",
        subgroup_variable = var,
        subgroup_label_cn = label_var(var),
        subgroup_level = .group_value,
        estimate_method = "unweighted"
      )

    nhanes_part <- weighted_prevalence_by(nhanes_design, var) |>
      mutate(
        source_dataset = "NHANES",
        subgroup_variable = var,
        subgroup_label_cn = label_var(var),
        subgroup_level = .group_value,
        estimate_method = "survey_weighted_mec_5_2yr"
      )

    bind_rows(charls_part, nhanes_part)
  })

  bind_rows(overall_charls, overall_nhanes, subgroup_tbl) |>
    transmute(
      source_dataset,
      source_dataset_label = as_labelled_level(source_dataset),
      estimate_method,
      subgroup_variable,
      subgroup_label_cn,
      subgroup_level,
      n_unweighted,
      n_event_unweighted,
      prevalence = round(prevalence, 5),
      prevalence_pct = round(prevalence * 100, 2),
      se = round(se, 5),
      ci_lower = round(ci_lower, 5),
      ci_upper = round(ci_upper, 5),
      ci_lower_pct = round(ci_lower * 100, 2),
      ci_upper_pct = round(ci_upper * 100, 2)
    ) |>
    arrange(subgroup_variable, source_dataset, subgroup_level)
}

continuous_unweighted_summary <- function(df, dataset_name, hearing_status = NULL) {
  map_dfr(continuous_vars, function(var) {
    if (!var %in% names(df)) {
      return(tibble())
    }

    x <- suppressWarnings(as.numeric(df[[var]]))
    n_nonmissing <- sum(!is.na(x))

    tibble(
      source_dataset = dataset_name,
      hearing_status = hearing_status,
      estimate_method = "unweighted",
      variable = var,
      label_cn = label_var(var),
      n_unweighted = length(x),
      n_nonmissing = n_nonmissing,
      mean = if_else(n_nonmissing > 0, mean(x, na.rm = TRUE), NA_real_),
      sd = if_else(n_nonmissing > 1, stats::sd(x, na.rm = TRUE), NA_real_),
      median = if_else(n_nonmissing > 0, stats::median(x, na.rm = TRUE), NA_real_),
      q1 = if_else(n_nonmissing > 0, as.numeric(stats::quantile(x, 0.25, na.rm = TRUE, names = FALSE)), NA_real_),
      q3 = if_else(n_nonmissing > 0, as.numeric(stats::quantile(x, 0.75, na.rm = TRUE, names = FALSE)), NA_real_),
      weighted_mean = NA_real_,
      weighted_se = NA_real_
    )
  })
}

continuous_weighted_summary <- function(design, dataset_name, hearing_status = NULL) {
  if (is.null(design)) {
    return(tibble())
  }

  map_dfr(continuous_vars, function(var) {
    if (!var %in% names(design$variables)) {
      return(tibble())
    }

    x <- suppressWarnings(as.numeric(design$variables[[var]]))
    n_nonmissing <- sum(!is.na(x))

    res <- if (n_nonmissing > 0) {
      tryCatch(
        survey::svymean(stats::as.formula(paste0("~", var)), design, na.rm = TRUE),
        error = function(e) NULL
      )
    } else {
      NULL
    }

    tibble(
      source_dataset = dataset_name,
      hearing_status = hearing_status,
      estimate_method = "survey_weighted_mec_5_2yr",
      variable = var,
      label_cn = label_var(var),
      n_unweighted = length(x),
      n_nonmissing = n_nonmissing,
      mean = if_else(n_nonmissing > 0, mean(x, na.rm = TRUE), NA_real_),
      sd = if_else(n_nonmissing > 1, stats::sd(x, na.rm = TRUE), NA_real_),
      median = if_else(n_nonmissing > 0, stats::median(x, na.rm = TRUE), NA_real_),
      q1 = if_else(n_nonmissing > 0, as.numeric(stats::quantile(x, 0.25, na.rm = TRUE, names = FALSE)), NA_real_),
      q3 = if_else(n_nonmissing > 0, as.numeric(stats::quantile(x, 0.75, na.rm = TRUE, names = FALSE)), NA_real_),
      weighted_mean = if (!is.null(res)) as.numeric(coef(res)[[1]]) else NA_real_,
      weighted_se = if (!is.null(res)) as.numeric(survey::SE(res)[[1]]) else NA_real_
    )
  })
}

categorical_unweighted_summary <- function(df, dataset_name, hearing_status = NULL) {
  map_dfr(categorical_vars, function(var) {
    if (!var %in% names(df)) {
      return(tibble())
    }

    tmp <- df |>
      mutate(.level = as_labelled_level(.data[[var]])) |>
      filter(!is.na(.level))

    if (nrow(tmp) == 0) {
      return(tibble())
    }

    tmp |>
      count(.level, name = "n_unweighted") |>
      mutate(
        source_dataset = dataset_name,
        hearing_status = hearing_status,
        estimate_method = "unweighted",
        variable = var,
        label_cn = label_var(var),
        n_total_nonmissing = sum(n_unweighted),
        pct = n_unweighted / n_total_nonmissing * 100,
        weighted_count = NA_real_,
        weighted_pct = NA_real_
      ) |>
      transmute(
        source_dataset, hearing_status, estimate_method,
        variable, label_cn,
        level = .level,
        n_unweighted,
        n_total_nonmissing,
        pct,
        weighted_count,
        weighted_pct
      )
  })
}

categorical_weighted_summary <- function(design, dataset_name, hearing_status = NULL) {
  if (is.null(design)) {
    return(tibble())
  }

  map_dfr(categorical_vars, function(var) {
    if (!var %in% names(design$variables)) {
      return(tibble())
    }

    design_vars <- design$variables |>
      mutate(.level = as_labelled_level(.data[[var]])) |>
      filter(!is.na(.level))

    if (nrow(design_vars) == 0) {
      return(tibble())
    }

    design2 <- survey::svydesign(
      ids = ~psu,
      strata = ~strata,
      weights = ~nhanes_weight_mec_5_2yr,
      nest = TRUE,
      data = design_vars
    )

    weighted_counts <- tryCatch(
      as.data.frame(survey::svytable(~.level, design2)),
      error = function(e) NULL
    )

    if (is.null(weighted_counts) || nrow(weighted_counts) == 0) {
      return(tibble())
    }

    names(weighted_counts) <- c("level", "weighted_count")
    unweighted_counts <- design_vars |>
      count(.level, name = "n_unweighted") |>
      rename(level = .level)

    weighted_counts |>
      as_tibble() |>
      mutate(
        weighted_pct = weighted_count / sum(weighted_count) * 100
      ) |>
      left_join(unweighted_counts, by = "level") |>
      mutate(
        source_dataset = dataset_name,
        hearing_status = hearing_status,
        estimate_method = "survey_weighted_mec_5_2yr",
        variable = var,
        label_cn = label_var(var),
        n_total_nonmissing = sum(n_unweighted, na.rm = TRUE),
        pct = n_unweighted / n_total_nonmissing * 100
      ) |>
      transmute(
        source_dataset, hearing_status, estimate_method,
        variable, label_cn,
        level,
        n_unweighted,
        n_total_nonmissing,
        pct,
        weighted_count,
        weighted_pct
      )
  })
}

subset_design_by_outcome <- function(design, outcome_value) {
  if (is.null(design)) {
    return(NULL)
  }

  design_vars <- design$variables |>
    filter(!is.na(.data[[config$outcome]]), .data[[config$outcome]] == outcome_value)

  if (nrow(design_vars) == 0) {
    return(NULL)
  }

  survey::svydesign(
    ids = ~psu,
    strata = ~strata,
    weights = ~nhanes_weight_mec_5_2yr,
    nest = TRUE,
    data = design_vars
  )
}

build_table1 <- function(df) {
  nhanes_design <- make_nhanes_design(df)

  continuous_overall <- bind_rows(
    continuous_unweighted_summary(df |> filter(source_dataset == "CHARLS"), "CHARLS", "总体"),
    continuous_weighted_summary(nhanes_design, "NHANES", "总体")
  )

  categorical_overall <- bind_rows(
    categorical_unweighted_summary(df |> filter(source_dataset == "CHARLS"), "CHARLS", "总体"),
    categorical_weighted_summary(nhanes_design, "NHANES", "总体")
  )

  continuous_by_hearing <- map_dfr(c(0, 1), function(outcome_value) {
    hearing_status <- if_else(outcome_value == 1, "听力损失", "未听力损失")
    bind_rows(
      continuous_unweighted_summary(
        df |> filter(source_dataset == "CHARLS", .data[[config$outcome]] == outcome_value),
        "CHARLS",
        hearing_status
      ),
      continuous_weighted_summary(
        subset_design_by_outcome(nhanes_design, outcome_value),
        "NHANES",
        hearing_status
      )
    )
  })

  categorical_by_hearing <- map_dfr(c(0, 1), function(outcome_value) {
    hearing_status <- if_else(outcome_value == 1, "听力损失", "未听力损失")
    bind_rows(
      categorical_unweighted_summary(
        df |> filter(source_dataset == "CHARLS", .data[[config$outcome]] == outcome_value),
        "CHARLS",
        hearing_status
      ),
      categorical_weighted_summary(
        subset_design_by_outcome(nhanes_design, outcome_value),
        "NHANES",
        hearing_status
      )
    )
  })

  list(
    continuous_overall = continuous_overall |>
      mutate(
        mean_sd = fmt_mean_sd(mean, sd),
        median_iqr = fmt_median_iqr(median, q1, q3),
        weighted_mean_se = if_else(
          is.na(weighted_mean),
          NA_character_,
          sprintf("%.2f (SE %.2f)", weighted_mean, weighted_se)
        )
      ),
    categorical_overall = categorical_overall |>
      mutate(
        n_pct = fmt_n_pct(n_unweighted, pct),
        weighted_pct = round(weighted_pct, 2)
      ),
    continuous_by_hearing = continuous_by_hearing |>
      mutate(
        mean_sd = fmt_mean_sd(mean, sd),
        median_iqr = fmt_median_iqr(median, q1, q3),
        weighted_mean_se = if_else(
          is.na(weighted_mean),
          NA_character_,
          sprintf("%.2f (SE %.2f)", weighted_mean, weighted_se)
        )
      ),
    categorical_by_hearing = categorical_by_hearing |>
      mutate(
        n_pct = fmt_n_pct(n_unweighted, pct),
        weighted_pct = round(weighted_pct, 2)
      )
  )
}

build_manuscript_table1 <- function(df, table1) {
  group_layout <- tribble(
    ~source_dataset, ~hearing_status, ~column_name, ~column_order,
    "CHARLS", "总体", "CHARLS_总体", 1L,
    "CHARLS", "未听力损失", "CHARLS_未听力损失", 2L,
    "CHARLS", "听力损失", "CHARLS_听力损失", 3L,
    "NHANES", "总体", "NHANES_总体", 4L,
    "NHANES", "未听力损失", "NHANES_未听力损失", 5L,
    "NHANES", "听力损失", "NHANES_听力损失", 6L
  )

  group_columns <- group_layout$column_name

  sample_counts <- bind_rows(
    df |>
      group_by(source_dataset) |>
      summarise(n_value = n(), .groups = "drop") |>
      mutate(hearing_status = "总体"),
    df |>
      filter(!is.na(.data[[config$outcome]])) |>
      mutate(hearing_status = if_else(.data[[config$outcome]] == 1, "听力损失", "未听力损失")) |>
      count(source_dataset, hearing_status, name = "n_value")
  ) |>
    left_join(group_layout, by = c("source_dataset", "hearing_status")) |>
    mutate(n_value = as.character(n_value)) |>
    select(column_name, n_value) |>
    pivot_wider(names_from = column_name, values_from = n_value) |>
    mutate(
      section = "样本量",
      row_type = "sample_size",
      variable = "sample_size",
      label_cn = "样本量, n",
      level = NA_character_,
      row_label = "样本量, n",
      section_order = 0L,
      variable_order = 0L,
      level_order = 0L
    )

  continuous_combined <- bind_rows(
    table1$continuous_overall,
    table1$continuous_by_hearing
  ) |>
    filter(.data$variable %in% manuscript_baseline_continuous_vars) |>
    left_join(group_layout, by = c("source_dataset", "hearing_status")) |>
    mutate(
      display_value = if_else(
        .data$source_dataset == "NHANES" & !is.na(.data$weighted_mean),
        sprintf("%.2f (SE %.2f)", .data$weighted_mean, .data$weighted_se),
        .data$mean_sd
      ),
      section = "连续变量",
      row_type = "continuous",
      level = NA_character_,
      row_label = .data$label_cn,
      section_order = 1L,
      variable_order = match(.data$variable, manuscript_baseline_continuous_vars),
      level_order = 0L
    ) |>
    select(
      section, row_type, variable, label_cn, level, row_label,
      section_order, variable_order, level_order, column_name, display_value
    ) |>
    pivot_wider(names_from = column_name, values_from = display_value)

  categorical_combined <- bind_rows(
    table1$categorical_overall,
    table1$categorical_by_hearing
  ) |>
    filter(.data$variable %in% manuscript_baseline_categorical_vars) |>
    left_join(group_layout, by = c("source_dataset", "hearing_status")) |>
    mutate(
      display_value = if_else(
        .data$source_dataset == "NHANES" & !is.na(.data$weighted_pct),
        sprintf("%s (%.1f%%)", .data$n_unweighted, .data$weighted_pct),
        .data$n_pct
      )
    )

  categorical_headers <- categorical_combined |>
    distinct(.data$variable, .data$label_cn) |>
    mutate(
      section = "分类变量",
      row_type = "categorical_header",
      level = NA_character_,
      row_label = .data$label_cn,
      section_order = 2L,
      variable_order = match(.data$variable, manuscript_baseline_categorical_vars),
      level_order = 0L
    )

  for (col in group_columns) {
    categorical_headers[[col]] <- NA_character_
  }

  categorical_levels <- categorical_combined |>
    distinct(.data$variable, .data$level, .keep_all = TRUE) |>
    group_by(.data$variable) |>
    mutate(level_order = row_number()) |>
    ungroup() |>
    transmute(
      section = "分类变量",
      row_type = "categorical_level",
      variable,
      label_cn,
      level,
      row_label = paste0("  ", level),
      section_order = 2L,
      variable_order = match(.data$variable, manuscript_baseline_categorical_vars),
      level_order
    ) |>
    left_join(
      categorical_combined |>
        select(.data$variable, .data$level, .data$column_name, .data$display_value),
      by = c("variable", "level")
    ) |>
    pivot_wider(names_from = column_name, values_from = display_value)

  bind_rows(
    sample_counts,
    continuous_combined,
    categorical_headers,
    categorical_levels
  ) |>
    mutate(
      across(all_of(group_columns), ~replace_na(as.character(.x), ""))
    ) |>
    arrange(.data$section_order, .data$variable_order, .data$level_order, .data$row_type) |>
    select(
      .data$section,
      .data$row_type,
      .data$variable,
      .data$label_cn,
      .data$level,
      .data$row_label,
      all_of(group_columns)
    )
}

plot_prevalence_overall <- function(prevalence_tbl) {
  plot_df <- prevalence_tbl |>
    filter(subgroup_variable == "overall") |>
    mutate(source_dataset_label = factor(source_dataset_label, levels = c("CHARLS（中国）", "NHANES（美国）")))

  ggplot(plot_df, aes(x = source_dataset_label, y = prevalence_pct, fill = source_dataset_label)) +
    geom_col(width = 0.62, color = "grey25", linewidth = 0.2, show.legend = FALSE) +
    geom_errorbar(aes(ymin = ci_lower_pct, ymax = ci_upper_pct), width = 0.16, linewidth = 0.5) +
    geom_text(aes(label = sprintf("%.1f%%", prevalence_pct)), vjust = -0.9, size = 4) +
    scale_fill_manual(values = c("CHARLS（中国）" = "#4169A8", "NHANES（美国）" = "#D77A30")) +
    coord_cartesian(ylim = c(0, max(plot_df$ci_upper_pct, na.rm = TRUE) * 1.18)) +
    labs(
      x = NULL,
      y = "自评听力损失患病率（%）",
      title = "中美老年人自评听力损失患病率",
      subtitle = "CHARLS 为未加权估计；NHANES 为复杂抽样 MEC 权重估计"
    ) +
    theme_minimal(base_family = "Microsoft YaHei") +
    theme(
      plot.title = element_text(face = "bold"),
      panel.grid.major.x = element_blank()
    )
}

plot_prevalence_subgroup <- function(prevalence_tbl, subgroup_var, file_name, title) {
  plot_df <- prevalence_tbl |>
    filter(subgroup_variable == !!subgroup_var) |>
    mutate(source_dataset_label = factor(source_dataset_label, levels = c("CHARLS（中国）", "NHANES（美国）")))

  if (nrow(plot_df) == 0) {
    return(invisible(NULL))
  }

  p <- ggplot(plot_df, aes(x = subgroup_level, y = prevalence_pct, color = source_dataset_label, group = source_dataset_label)) +
    geom_point(position = position_dodge(width = 0.35), size = 2.4) +
    geom_errorbar(
      aes(ymin = ci_lower_pct, ymax = ci_upper_pct),
      width = 0.14,
      position = position_dodge(width = 0.35)
    ) +
    geom_line(position = position_dodge(width = 0.35), linewidth = 0.5) +
    scale_color_manual(values = c("CHARLS（中国）" = "#4169A8", "NHANES（美国）" = "#D77A30")) +
    labs(
      x = label_var(subgroup_var),
      y = "自评听力损失患病率（%）",
      color = NULL,
      title = title,
      subtitle = "CHARLS 为未加权估计；NHANES 为复杂抽样 MEC 权重估计"
    ) +
    theme_minimal(base_family = "Microsoft YaHei") +
    theme(
      plot.title = element_text(face = "bold"),
      panel.grid.minor = element_blank(),
      legend.position = "top"
    )

  ggsave(file.path(PLOT_DIR, file_name), p, width = 8.5, height = 5.2, dpi = 320)
  invisible(p)
}

plot_whtr_distribution <- function(df) {
  plot_df <- df |>
    filter(!is.na(whtr), !is.na(outcome_label), whtr >= 0.3, whtr <= 0.9) |>
    mutate(source_dataset_label = as_labelled_level(source_dataset))

  p <- ggplot(plot_df, aes(x = whtr, fill = outcome_label)) +
    geom_density(alpha = 0.35, linewidth = 0.4) +
    facet_wrap(~source_dataset_label, scales = "free_y") +
    geom_vline(xintercept = 0.5, linetype = "dashed", color = "grey30") +
    scale_fill_manual(values = c("未听力损失" = "#7AA6A1", "听力损失" = "#D77A30")) +
    labs(
      x = "腰围身高比（WHtR）",
      y = "密度",
      fill = NULL,
      title = "WHtR 在听力损失与非听力损失人群中的分布",
      subtitle = "虚线为 WHtR=0.5；该图为未加权密度，仅用于探索性展示"
    ) +
    theme_minimal(base_family = "Microsoft YaHei") +
    theme(
      plot.title = element_text(face = "bold"),
      legend.position = "top"
    )

  ggsave(file.path(PLOT_DIR, "whtr_distribution_by_dataset_hearing.png"), p, width = 9, height = 5.2, dpi = 320)
  invisible(p)
}

main <- function() {
  analysis_df <- read_required(config$derived_analysis_path) |>
    add_analysis_weights()

  write_csv(analysis_df, file.path(CLEAN_DIR, "hearing_weighted_descriptive_analysis_input.csv"))
  write_csv(label_dictionary, file.path(TABLE_DIR, "descriptive_variable_labels.csv"))

  sample_structure <- build_sample_structure(analysis_df)
  missing_summary <- build_missing_summary(analysis_df, c(config$outcome, continuous_vars, categorical_vars))
  prevalence_tbl <- build_prevalence_tables(analysis_df)
  table1 <- build_table1(analysis_df)
  manuscript_table1 <- build_manuscript_table1(analysis_df, table1)

  write_csv(sample_structure, file.path(TABLE_DIR, "sample_structure.csv"))
  write_csv(missing_summary, file.path(TABLE_DIR, "descriptive_missing_summary.csv"))
  write_csv(prevalence_tbl, file.path(TABLE_DIR, "hearing_prevalence_overall_and_subgroups.csv"))
  write_csv(table1$continuous_overall, file.path(TABLE_DIR, "table1_continuous_overall.csv"))
  write_csv(table1$categorical_overall, file.path(TABLE_DIR, "table1_categorical_overall.csv"))
  write_csv(table1$continuous_by_hearing, file.path(TABLE_DIR, "table1_continuous_by_hearing_status.csv"))
  write_csv(table1$categorical_by_hearing, file.path(TABLE_DIR, "table1_categorical_by_hearing_status.csv"))
  write_csv(manuscript_table1, file.path(TABLE_DIR, "table1_manuscript_baseline.csv"))

  p_overall <- plot_prevalence_overall(prevalence_tbl)
  ggsave(file.path(PLOT_DIR, "hearing_prevalence_overall.png"), p_overall, width = 7.2, height = 5, dpi = 320)
  plot_prevalence_subgroup(prevalence_tbl, "age_group", "hearing_prevalence_by_age_group.png", "不同年龄组的自评听力损失患病率")
  plot_prevalence_subgroup(prevalence_tbl, "sex", "hearing_prevalence_by_sex.png", "不同性别的自评听力损失患病率")
  plot_prevalence_subgroup(prevalence_tbl, "whtr_category", "hearing_prevalence_by_whtr_category.png", "不同 WHtR 分组的自评听力损失患病率")
  plot_prevalence_subgroup(prevalence_tbl, "comorbidity_burden_group", "hearing_prevalence_by_comorbidity_burden.png", "不同慢病负担分组的自评听力损失患病率")
  plot_prevalence_subgroup(prevalence_tbl, "expanded_comorbidity_burden_group", "hearing_prevalence_by_expanded_comorbidity_burden.png", "不同扩展慢病负担分组的自评听力损失患病率")
  plot_prevalence_subgroup(prevalence_tbl, "healthcare_use_any", "hearing_prevalence_by_healthcare_use.png", "不同医疗利用状态的自评听力损失患病率")
  plot_prevalence_subgroup(prevalence_tbl, "public_health_insurance", "hearing_prevalence_by_public_insurance.png", "不同公共医保覆盖状态的自评听力损失患病率")
  plot_prevalence_subgroup(prevalence_tbl, "any_functional_limitation", "hearing_prevalence_by_functional_limitation.png", "不同功能受限状态的自评听力损失患病率")
  plot_prevalence_subgroup(prevalence_tbl, "functional_limitation_burden_group", "hearing_prevalence_by_functional_limitation_burden.png", "不同功能受限负担分组的自评听力损失患病率")
  plot_whtr_distribution(analysis_df)

  message("Weighted descriptive analysis completed.")
  message("Rows: ", nrow(analysis_df))
  message("Output: ", normalizePath(WORK_DIR, winslash = "/", mustWork = TRUE))
}

main()
