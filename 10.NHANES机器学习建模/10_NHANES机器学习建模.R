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
  library(pROC)
})

find_project_root <- function() {
  cwd <- normalizePath(getwd(), winslash = "/", mustWork = FALSE)
  if (basename(cwd) == "10.NHANES机器学习建模") {
    return(dirname(cwd))
  }
  cwd
}

PROJECT_ROOT <- find_project_root()
source(file.path(PROJECT_ROOT, "00_plot_style.R"))
WORK_DIR <- file.path(PROJECT_ROOT, "10.NHANES机器学习建模")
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
  permutation_repeats = 1L,
  target = "hearing_loss",
  cv_model_ids = c("featureless", "regularized_logistic", "decision_tree", "random_forest")
)

set.seed(config$seed)
if (requireNamespace("lgr", quietly = TRUE)) {
  lgr::get_logger("mlr3")$set_threshold("warn")
}

raw_predictors <- c(
  "age", "sex", "race_ethnicity", "education_group", "marital_status", "pir",
  "smoking", "alcohol_use", "phys_active",
  "bp_medication", "hypertension_enhanced", "diabetes_enhanced", "self_rated_health",
  "depression_score", "sleep_duration", "sbp",
  "bmi", "waist_cm", "whtr",
  "hba1c", "fpg", "tg", "hdl", "ldl", "tc",
  "creatinine", "uric_acid", "crp",
  "tyg", "aip", "vai", "egfr_ckdepi_2021",
  "ckd_egfr_lt60", "dyslipidemia_any", "metabolic_risk_count",
  "asthma_history", "arthritis_history", "stroke_history",
  "heart_disease_history", "lung_disease_history", "liver_disease_history",
  "cancer_history", "thyroid_problem_history", "gout_history",
  "comorbidity_count", "expanded_comorbidity_count", "severe_comorbidity_count",
  "comorbidity_burden_group", "expanded_comorbidity_burden_group",
  "hospital_last_year", "hospital_count_last_year", "doctor_visit_last_year",
  "doctor_visit_count_last_year", "doctor_visit_any", "healthcare_use_count",
  "healthcare_use_any",
  "usual_place_care", "mental_health_visit_last_year",
  "health_insurance_coverage", "private_health_insurance",
  "public_health_insurance", "medicare_coverage", "medicaid_coverage",
  "prescription_coverage", "uninsured_last_year",
  "nhanes_healthcare_access_count", "nhanes_healthcare_instability_count",
  "nhanes_healthcare_instability_any",
  "currently_working", "labor_force_status", "work_limitation_health",
  "work_hours_last_week", "work_full_time",
  "functional_limitation_count", "any_functional_limitation",
  "functional_limitation_burden_group",
  "nhanes_disability_count", "nhanes_any_disability",
  "nhanes_pfq_walk_equipment", "nhanes_pfq_memory_limitation",
  "nhanes_pfq_any_limitation", "nhanes_pfq_activity_difficulty_count",
  "nhanes_dlq_cognitive_disability",
  "nhanes_dlq_mobility_disability", "nhanes_dlq_adl_disability",
  "nhanes_dlq_errands_disability",
  "noise_work", "noise_recreation", "hearing_protection_use"
)

categorical_predictors <- c(
  "sex", "race_ethnicity", "education_group", "marital_status", "smoking",
  "alcohol_use", "phys_active", "bp_medication", "hypertension_enhanced",
  "diabetes_enhanced", "self_rated_health", "ckd_egfr_lt60",
  "dyslipidemia_any", "asthma_history", "arthritis_history", "stroke_history",
  "heart_disease_history", "lung_disease_history", "liver_disease_history",
  "cancer_history", "thyroid_problem_history", "gout_history",
  "comorbidity_burden_group", "expanded_comorbidity_burden_group",
  "hospital_last_year", "doctor_visit_last_year", "doctor_visit_any",
  "healthcare_use_any",
  "usual_place_care",
  "mental_health_visit_last_year", "health_insurance_coverage",
  "private_health_insurance", "public_health_insurance", "medicare_coverage",
  "medicaid_coverage", "prescription_coverage", "uninsured_last_year",
  "nhanes_healthcare_instability_any",
  "currently_working", "labor_force_status", "work_limitation_health",
  "work_full_time", "any_functional_limitation",
  "functional_limitation_burden_group", "nhanes_any_disability",
  "nhanes_pfq_walk_equipment", "nhanes_pfq_memory_limitation",
  "nhanes_pfq_any_limitation",
  "nhanes_dlq_cognitive_disability", "nhanes_dlq_mobility_disability",
  "nhanes_dlq_adl_disability", "nhanes_dlq_errands_disability",
  "noise_work", "noise_recreation", "hearing_protection_use"
)

predictor_dictionary <- tribble(
  ~variable, ~label_cn,
  "age", "年龄",
  "sex", "性别",
  "race_ethnicity", "种族/族裔",
  "education_group", "教育水平",
  "marital_status", "婚姻状态",
  "pir", "家庭贫困收入比",
  "smoking", "吸烟状态",
  "alcohol_use", "饮酒状态",
  "phys_active", "体力活动",
  "bp_medication", "降压药使用",
  "hypertension_enhanced", "高血压",
  "diabetes_enhanced", "糖尿病",
  "self_rated_health", "自评健康",
  "depression_score", "抑郁评分",
  "sleep_duration", "睡眠时长",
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
  "nhanes_healthcare_instability_any", "任一医疗保障不稳定",
  "currently_working", "当前工作",
  "labor_force_status", "劳动力状态",
  "work_limitation_health", "健康限制工作",
  "work_hours_last_week", "过去一周工作时长",
  "work_full_time", "通常全职工作",
  "functional_limitation_count", "功能受限总分",
  "any_functional_limitation", "任一功能受限",
  "functional_limitation_burden_group", "功能受限负担分组",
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
  "noise_work", "职业噪声暴露",
  "noise_recreation", "娱乐噪声暴露",
  "hearing_protection_use", "听力保护使用"
)

demographic_predictors <- c(
  "age", "sex", "race_ethnicity", "education_group", "marital_status", "pir"
)

lifestyle_predictors <- c(
  "smoking", "alcohol_use", "phys_active", "sleep_duration"
)

hearing_exposure_predictors <- c(
  "noise_work", "noise_recreation", "hearing_protection_use"
)

cardiometabolic_predictors <- c(
  "bp_medication", "hypertension_enhanced", "diabetes_enhanced",
  "self_rated_health", "depression_score", "sbp",
  "bmi", "waist_cm", "whtr",
  "hba1c", "fpg", "tg", "hdl", "ldl", "tc",
  "creatinine", "uric_acid", "crp",
  "tyg", "aip", "vai", "egfr_ckdepi_2021",
  "ckd_egfr_lt60", "dyslipidemia_any", "metabolic_risk_count"
)

comorbidity_predictors <- c(
  "asthma_history", "arthritis_history", "stroke_history",
  "heart_disease_history", "lung_disease_history", "liver_disease_history",
  "cancer_history", "thyroid_problem_history", "gout_history",
  "comorbidity_count", "expanded_comorbidity_count", "severe_comorbidity_count",
  "comorbidity_burden_group", "expanded_comorbidity_burden_group"
)

healthcare_predictors <- c(
  "hospital_last_year", "hospital_count_last_year", "doctor_visit_last_year",
  "doctor_visit_count_last_year", "doctor_visit_any", "healthcare_use_count",
  "healthcare_use_any", "usual_place_care", "mental_health_visit_last_year",
  "health_insurance_coverage", "private_health_insurance", "public_health_insurance",
  "medicare_coverage", "medicaid_coverage", "prescription_coverage",
  "uninsured_last_year", "nhanes_healthcare_access_count",
  "nhanes_healthcare_instability_count", "nhanes_healthcare_instability_any"
)

work_function_predictors <- c(
  "currently_working", "labor_force_status", "work_limitation_health",
  "work_hours_last_week", "work_full_time", "functional_limitation_count",
  "any_functional_limitation", "functional_limitation_burden_group",
  "nhanes_disability_count", "nhanes_any_disability",
  "nhanes_pfq_walk_equipment", "nhanes_pfq_memory_limitation",
  "nhanes_pfq_any_limitation", "nhanes_pfq_activity_difficulty_count",
  "nhanes_dlq_cognitive_disability", "nhanes_dlq_mobility_disability",
  "nhanes_dlq_adl_disability", "nhanes_dlq_errands_disability"
)

feature_group_dictionary <- bind_rows(
  tibble(variable = demographic_predictors, feature_group = "demographic", feature_group_label_cn = "人口学变量"),
  tibble(variable = lifestyle_predictors, feature_group = "lifestyle", feature_group_label_cn = "生活方式变量"),
  tibble(variable = hearing_exposure_predictors, feature_group = "hearing_exposure", feature_group_label_cn = "噪声/听力暴露"),
  tibble(variable = cardiometabolic_predictors, feature_group = "cardiometabolic", feature_group_label_cn = "心代谢变量"),
  tibble(variable = comorbidity_predictors, feature_group = "comorbidity", feature_group_label_cn = "扩展共病变量"),
  tibble(variable = healthcare_predictors, feature_group = "healthcare", feature_group_label_cn = "医疗可及性变量"),
  tibble(variable = work_function_predictors, feature_group = "work_function", feature_group_label_cn = "工作/功能变量")
) |>
  distinct(variable, feature_group, .keep_all = TRUE)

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

clean_factor_token <- function(x) {
  x <- as.character(x)
  x <- str_to_lower(x)
  x <- str_replace_all(x, "[^a-z0-9]+", "_")
  x <- str_replace_all(x, "^_+|_+$", "")
  x[x == ""] <- NA_character_
  x
}

recode_yes_no <- function(x) {
  case_when(
    is.na(x) ~ NA_character_,
    as.numeric(x) == 1 ~ "yes",
    as.numeric(x) == 0 ~ "no",
    TRUE ~ NA_character_
  )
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
  df |>
    mutate(
      sex = recode(as.character(sex), Female = "female", Male = "male", .default = NA_character_),
      race_ethnicity = recode(
        as.character(race_ethnicity),
        "Mexican American" = "mexican_american",
        "Other Hispanic" = "other_hispanic",
        "Non-Hispanic White" = "non_hispanic_white",
        "Non-Hispanic Black" = "non_hispanic_black",
        "Non-Hispanic Asian" = "non_hispanic_asian",
        "Other / Multi-Racial" = "other_multiracial",
        .default = NA_character_
      ),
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
      self_rated_health = clean_factor_token(self_rated_health),
      labor_force_status = clean_factor_token(labor_force_status),
      hearing_protection_use = clean_factor_token(hearing_protection_use),
      comorbidity_burden_group = recode_burden_group(comorbidity_burden_group),
      expanded_comorbidity_burden_group = recode_burden_group(expanded_comorbidity_burden_group),
      functional_limitation_burden_group = recode_burden_group(functional_limitation_burden_group),
      across(
        any_of(c(
          "phys_active", "bp_medication", "hypertension_enhanced", "diabetes_enhanced",
          "ckd_egfr_lt60", "dyslipidemia_any",
          "asthma_history", "arthritis_history", "stroke_history",
          "heart_disease_history", "lung_disease_history", "liver_disease_history",
          "cancer_history", "thyroid_problem_history", "gout_history",
          "hospital_last_year", "doctor_visit_last_year", "doctor_visit_any",
          "usual_place_care",
          "mental_health_visit_last_year", "health_insurance_coverage",
          "private_health_insurance", "public_health_insurance", "medicare_coverage",
          "medicaid_coverage", "prescription_coverage", "uninsured_last_year",
          "healthcare_use_any", "nhanes_healthcare_instability_any",
          "currently_working", "work_limitation_health", "work_full_time",
          "any_functional_limitation", "nhanes_any_disability",
          "nhanes_pfq_walk_equipment", "nhanes_pfq_memory_limitation",
          "nhanes_pfq_any_limitation",
          "nhanes_dlq_cognitive_disability", "nhanes_dlq_mobility_disability",
          "nhanes_dlq_adl_disability", "nhanes_dlq_errands_disability",
          "noise_work", "noise_recreation"
        )),
        recode_yes_no
      )
    )
}

prepare_nhanes_dataset <- function(df) {
  analysis_df <- df |>
    filter(source_dataset == "NHANES") |>
    filter(!is.na(hearing_loss_self_main), hearing_loss_self_main %in% c(0, 1)) |>
    select(any_of(c("unique_id", "hearing_loss_self_main", raw_predictors))) |>
    recode_factor_values() |>
    mutate(
      hearing_loss = factor(
        if_else(hearing_loss_self_main == 1, "Yes", "No"),
        levels = c("No", "Yes")
      )
    )

  available_predictors <- intersect(raw_predictors, names(analysis_df))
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

make_task <- function(df) {
  task <- TaskClassif$new(
    id = "nhanes_hearing_loss",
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
  switch(
    model_id,
    featureless = lrn("classif.featureless", predict_type = "prob"),
    regularized_logistic = set_params_if_present(
      lrn("classif.cv_glmnet", predict_type = "prob"),
      list(alpha = 1, nfolds = 3, type.measure = "auc", s = "lambda.min", standardize = TRUE)
    ),
    decision_tree = set_params_if_present(
      lrn("classif.rpart", predict_type = "prob"),
      list(cp = 0.005, minsplit = 30, xval = 0)
    ),
    random_forest = set_params_if_present(
      lrn("classif.ranger", predict_type = "prob"),
      list(num.trees = 120, mtry.ratio = 0.35, min.node.size = 10, importance = "permutation", num.threads = 1, seed = config$seed)
    ),
    xgboost = set_params_if_present(
      lrn("classif.xgboost", predict_type = "prob"),
      list(
        nrounds = 60, eta = 0.05, max_depth = 3, min_child_weight = 5,
        subsample = 0.85, colsample_bytree = 0.85, eval_metric = "auc",
        nthread = 1, verbose = 0, verbosity = 0, seed = config$seed
      )
    ),
    lightgbm = set_params_if_present(
      lrn("classif.lightgbm", predict_type = "prob"),
      list(
        objective = "binary", num_iterations = 60, learning_rate = 0.05,
        num_leaves = 15, min_data_in_leaf = 20, feature_fraction = 0.85,
        bagging_fraction = 0.85, bagging_freq = 1, num_threads = 1,
        verbose = -1, seed = config$seed
      )
    ),
    catboost = set_params_if_present(
      lrn("classif.catboost", predict_type = "prob"),
      list(
        iterations = 60, learning_rate = 0.05, depth = 4,
        l2_leaf_reg = 5, random_seed = config$seed, thread_count = 1,
        logging_level = "Silent", allow_writing_files = FALSE
      )
    ),
    stop(sprintf("Unknown model_id: %s", model_id))
  )
}

make_pipeline_learner <- function(model_id) {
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

safe_resample <- function(task, learner, measures) {
  tryCatch(
    {
      rr <- resample(
        task,
        learner$clone(deep = TRUE),
        rsmp("cv", folds = config$cv_folds),
        store_models = FALSE
      )
      list(ok = TRUE, scores = rr$aggregate(measures), error = NA_character_)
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
      list(ok = TRUE, learner = lrn_fit, prediction = pred, scores = pred$score(measures), error = NA_character_)
    },
    error = function(e) list(ok = FALSE, learner = NULL, prediction = NULL, scores = NULL, error = conditionMessage(e))
  )
}

scores_to_tibble <- function(scores) {
  tibble(measure = names(scores), value = as.numeric(scores))
}

extract_prediction_table <- function(pred, model_key) {
  tibble(
    row_id = pred$row_ids,
    truth = as.character(pred$truth),
    response = as.character(pred$response),
    prob_No = pred$prob[, "No"],
    prob_Yes = pred$prob[, "Yes"],
    model_id = model_key,
    model_label_cn = label_model(model_key)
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

      pROC::coords(
        roc_obj,
        x = "all",
        ret = c("specificity", "sensitivity"),
        transpose = FALSE
      ) |>
        as_tibble() |>
        transmute(
          model_id = df$model_id[[1]],
          model_label_cn = df$model_label_cn[[1]],
          fpr = 1 - specificity,
          tpr = sensitivity
        )
    })
}

permutation_importance <- function(task, fitted_learner, test_ids, baseline_auc, predictors, n_repeats = 1L) {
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
      title = "NHANES 听力损失机器学习模型测试集 AUC",
      subtitle = "所有模型均使用 mlr3 pipeline 完成插补、编码与建模"
    ) +
    theme_minimal(base_family = "Microsoft YaHei") +
    theme(plot.title = element_text(face = "bold"))

  ggsave(file.path(PLOT_DIR, "nhanes_ml_test_auc_bar.png"), p, width = 8, height = 5.4, dpi = 320)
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
      title = "NHANES 听力损失模型 ROC 曲线",
      subtitle = "测试集表现"
    ) +
    theme_minimal(base_family = "Microsoft YaHei") +
    theme(plot.title = element_text(face = "bold"), legend.position = "right")

  ggsave(file.path(PLOT_DIR, "nhanes_ml_test_roc_curves.png"), p, width = 8.5, height = 6, dpi = 320)
  invisible(p)
}

plot_permutation_importance <- function(importance_tbl, best_label) {
  plot_df <- importance_tbl |>
    slice_max(importance_auc_drop, n = 20, with_ties = FALSE) |>
    mutate(label_cn = factor(label_cn, levels = rev(label_cn)))

  p <- ggplot(plot_df, aes(x = importance_auc_drop, y = label_cn)) +
    geom_col(width = 0.68, fill = "#D77A30") +
    labs(
      x = "置换后 AUC 下降",
      y = NULL,
      title = "NHANES 最佳模型变量重要性",
      subtitle = paste0(best_label, "；基于测试集置换重要性，重复 ", config$permutation_repeats, " 次")
    ) +
    theme_minimal(base_family = "Microsoft YaHei") +
    theme(plot.title = element_text(face = "bold"))

  ggsave(file.path(PLOT_DIR, "nhanes_ml_permutation_importance.png"), p, width = 8.2, height = 6.2, dpi = 320)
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
      title = "NHANES 最佳模型变量域级贡献",
      subtitle = paste0(best_label, "；由单变量置换重要性按变量域汇总")
    ) +
    theme_minimal(base_family = "Microsoft YaHei") +
    theme(plot.title = element_text(face = "bold"))

  ggsave(file.path(PLOT_DIR, "nhanes_ml_permutation_importance_by_group.png"), p, width = 8.4, height = 5.6, dpi = 320)
  invisible(p)
}

main <- function() {
  source_df <- read_required(config$derived_analysis_path)
  prepared <- prepare_nhanes_dataset(source_df)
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

  measures <- msrs(c(
    "classif.auc", "classif.acc", "classif.bacc",
    "classif.sensitivity", "classif.specificity", "classif.logloss"
  ))

  model_ids <- learner_dictionary$model_id
  learners <- set_names(map(model_ids, make_pipeline_learner), model_ids)

  status_rows <- list()
  cv_rows <- list()
  test_rows <- list()
  prediction_rows <- list()
  fitted_learners <- list()

  for (model_id in model_ids) {
    message("Training mlr3 model: ", model_id)
    learner <- learners[[model_id]]
    model_label <- label_model(model_id)

    cv_res <- if (model_id %in% config$cv_model_ids) {
      safe_resample(task, learner, measures)
    } else {
      list(ok = NA, scores = NULL, error = NA_character_)
    }
    train_res <- safe_train_predict(task, learner, split$train, split$test, measures)

    status_rows[[model_id]] <- tibble(
      model_id = model_id,
      model_label_cn = model_label,
      cv_status = case_when(
        isTRUE(cv_res$ok) ~ "ok",
        isFALSE(cv_res$ok) ~ "failed",
        TRUE ~ "skipped"
      ),
      test_status = if_else(train_res$ok, "ok", "failed"),
      cv_error = cv_res$error,
      test_error = train_res$error
    )

    if (isTRUE(cv_res$ok)) {
      cv_rows[[model_id]] <- scores_to_tibble(cv_res$scores) |>
        mutate(model_id = .env$model_id, model_label_cn = .env$model_label, .before = 1)
    }

    if (isTRUE(train_res$ok)) {
      test_rows[[model_id]] <- scores_to_tibble(train_res$scores) |>
        mutate(model_id = .env$model_id, model_label_cn = .env$model_label, .before = 1)
      prediction_rows[[model_id]] <- extract_prediction_table(train_res$prediction, model_id)
      fitted_learners[[model_id]] <- train_res$learner
    }
  }

  status_tbl <- bind_rows(status_rows)
  cv_perf <- bind_rows(cv_rows)
  test_perf <- bind_rows(test_rows)
  test_predictions <- bind_rows(prediction_rows) |>
    left_join(split_tbl |> select(row_id, unique_id), by = "row_id") |>
    relocate(unique_id, .after = row_id)

  if (nrow(test_perf) == 0) {
    stop("All mlr3 learners failed. See nhanes_ml_training_status.csv for details.")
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

  write_csv(prepared$data, file.path(CLEAN_DIR, "nhanes_ml_analysis_dataset.csv"))
  write_csv(split_tbl, file.path(CLEAN_DIR, "nhanes_ml_train_test_split.csv"))
  write_csv(test_predictions, file.path(CLEAN_DIR, "nhanes_ml_test_predictions.csv"))
  write_csv(roc_tbl, file.path(CLEAN_DIR, "nhanes_ml_test_roc_curve_points.csv"))

  write_csv(status_tbl, file.path(TABLE_DIR, "nhanes_ml_training_status.csv"))
  write_csv(prepared$missing_summary, file.path(TABLE_DIR, "nhanes_ml_predictor_missing_summary.csv"))
  write_csv(learner_dictionary, file.path(TABLE_DIR, "nhanes_ml_learner_dictionary.csv"))
  write_csv(predictor_dictionary, file.path(TABLE_DIR, "nhanes_ml_predictor_dictionary.csv"))
  write_csv(feature_group_dictionary, file.path(TABLE_DIR, "nhanes_ml_feature_group_dictionary.csv"))
  write_csv(
    prepared$predictor_groups |>
      mutate(label_cn = map_chr(variable, label_predictor)) |>
      select(variable, label_cn, base_variable, feature_group, feature_group_label_cn),
    file.path(TABLE_DIR, "nhanes_ml_available_predictor_groups.csv")
  )
  write_csv(cv_perf, file.path(TABLE_DIR, "nhanes_ml_performance_cv.csv"))
  write_csv(test_perf, file.path(TABLE_DIR, "nhanes_ml_performance_test.csv"))
  write_csv(importance_tbl, file.path(TABLE_DIR, "nhanes_ml_permutation_importance.csv"))
  write_csv(group_importance_tbl, file.path(TABLE_DIR, "nhanes_ml_permutation_importance_by_group.csv"))

  saveRDS(fitted_learners[[best_model_id]], file.path(MODEL_DIR, "nhanes_best_mlr3_learner.rds"))

  plot_auc_bar(test_perf)
  plot_roc_curves(roc_tbl, test_perf)
  plot_permutation_importance(importance_tbl, label_model(best_model_id))
  plot_group_importance(group_importance_tbl, label_model(best_model_id))

  message("NHANES mlr3 machine learning completed.")
  message("Rows: ", nrow(prepared$data))
  message("Train rows: ", length(split$train))
  message("Test rows: ", length(split$test))
  message("Best model by test AUC: ", best_model_id, " (", round(best_auc, 4), ")")
  message("Output: ", normalizePath(WORK_DIR, winslash = "/", mustWork = TRUE))
}

main()
