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
  if (basename(cwd) == "12.NHANES纯音测听验证") {
    return(dirname(cwd))
  }
  cwd
}

PROJECT_ROOT <- find_project_root()
source(file.path(PROJECT_ROOT, "00_plot_style.R"))
WORK_DIR <- file.path(PROJECT_ROOT, "12.NHANES纯音测听验证")
CLEAN_DIR <- file.path(WORK_DIR, "clean")
TABLE_DIR <- file.path(WORK_DIR, "table")
PLOT_DIR <- file.path(WORK_DIR, "plot")
MODEL_DIR <- file.path(WORK_DIR, "model")

dir.create(CLEAN_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(TABLE_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(PLOT_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(MODEL_DIR, recursive = TRUE, showWarnings = FALSE)

config <- list(
  audio_derived_path = file.path(PROJECT_ROOT, "05.派生指标构建", "clean", "nhanes_audiometry_derived_validation.csv"),
  nhanes_ml_training_dataset_path = file.path(PROJECT_ROOT, "10.NHANES机器学习建模", "clean", "nhanes_ml_analysis_dataset.csv"),
  nhanes_best_model_path = file.path(PROJECT_ROOT, "10.NHANES机器学习建模", "model", "nhanes_best_mlr3_learner.rds"),
  seed = 20260427L,
  train_ratio = 0.70,
  target = "hearing_loss"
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
  "healthcare_use_any", "usual_place_care", "mental_health_visit_last_year",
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
  "usual_place_care", "mental_health_visit_last_year",
  "health_insurance_coverage", "private_health_insurance",
  "public_health_insurance", "medicare_coverage", "medicaid_coverage",
  "prescription_coverage", "uninsured_last_year",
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

outcome_dictionary <- tribble(
  ~outcome_id, ~source_variable, ~outcome_label_cn,
  "self_main", "hearing_loss_self_main", "自评听力损失主结局",
  "pta20", "hearing_loss_pta20", "纯音测听 PTA4>20 dB",
  "pta35", "hearing_loss_pta35", "纯音测听 PTA4>35 dB"
)

label_model <- function(model_id) {
  hit <- learner_dictionary |>
    filter(.data$model_id == !!model_id) |>
    pull(.data$model_label_cn)
  if (length(hit) == 0 || is.na(hit[[1]])) model_id else hit[[1]]
}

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

read_required <- function(path) {
  if (!file.exists(path)) {
    stop(sprintf("Input not found: %s", path))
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

apply_training_missing_indicators <- function(df, training_columns) {
  missing_cols <- training_columns[str_detect(training_columns, "_missing$")]

  for (col in missing_cols) {
    base <- str_remove(col, "_missing$")
    df[[col]] <- if (base %in% names(df)) as.numeric(is.na(df[[base]])) else 1
  }

  df
}

apply_training_column_types <- function(df, training_reference, feature_columns) {
  for (col in feature_columns) {
    ref <- training_reference[[col]]

    if (is.character(ref)) {
      ref_levels <- sort(unique(stats::na.omit(ref)))
      df[[col]] <- factor(as.character(df[[col]]), levels = ref_levels)
    } else if (is.logical(ref)) {
      df[[col]] <- factor(as.character(df[[col]]), levels = sort(unique(as.character(stats::na.omit(ref)))))
    } else {
      df[[col]] <- suppressWarnings(as.numeric(df[[col]]))
    }
  }

  df |>
    mutate(across(ends_with("_missing"), as.numeric))
}

prepare_audio_dataset <- function(audio_df, training_reference, outcome_var) {
  training_columns <- names(training_reference)
  feature_columns <- setdiff(training_columns, c("unique_id", config$target))

  df <- audio_df |>
    filter(!is.na(.data[[outcome_var]]), .data[[outcome_var]] %in% c(0, 1)) |>
    select(any_of(c("unique_id", outcome_var, raw_predictors, "pta4_better", "hearing_loss_self_main", "hearing_loss_self_strict"))) |>
    recode_factor_values() |>
    apply_training_missing_indicators(training_columns)

  for (col in setdiff(feature_columns, names(df))) {
    df[[col]] <- NA_real_
  }

  df <- df |>
    apply_training_column_types(training_reference, feature_columns) |>
    mutate(
      hearing_loss = factor(if_else(.data[[outcome_var]] == 1, "Yes", "No"), levels = c("No", "Yes"))
    )

  df |>
    select(any_of(c("unique_id", config$target, feature_columns, "pta4_better", "hearing_loss_self_main", "hearing_loss_self_strict")))
}

make_task <- function(df, task_id) {
  task <- TaskClassif$new(
    id = task_id,
    backend = as.data.table(df |> select(-unique_id, -any_of(c("pta4_better", "hearing_loss_self_main", "hearing_loss_self_strict")))),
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
  graph <- po("imputemedian", affect_columns = selector_type("numeric")) %>>%
    po("imputemode", affect_columns = selector_type("factor")) %>>%
    po("removeconstants", id = "removeconstants_pre") %>>%
    po("encode", method = "treatment") %>>%
    po("removeconstants", id = "removeconstants_post") %>>%
    make_base_learner(model_id)

  learner <- as_learner(graph)
  learner$id <- model_id
  learner
}

scores_to_tibble <- function(pred) {
  raw <- pred$score(msrs(c(
    "classif.auc", "classif.acc", "classif.bacc",
    "classif.sensitivity", "classif.specificity", "classif.logloss"
  )))
  tibble(measure = names(raw), value = as.numeric(raw))
}

calibration_metrics <- function(pred) {
  truth <- as.integer(as.character(pred$truth) == "Yes")
  prob <- pred$prob[, "Yes"]
  eps <- 1e-6
  prob_clamped <- pmin(pmax(prob, eps), 1 - eps)
  lp <- qlogis(prob_clamped)
  fit <- tryCatch(glm(truth ~ lp, family = binomial()), error = function(e) NULL)

  tibble(
    observed_event_rate = mean(truth),
    mean_predicted_risk = mean(prob),
    brier = mean((truth - prob)^2),
    calibration_in_the_large = if (!is.null(fit)) stats::coef(fit)[[1]] else NA_real_,
    calibration_slope = if (!is.null(fit)) stats::coef(fit)[[2]] else NA_real_
  )
}

predict_saved_self_model <- function(saved_model, task, outcome_id) {
  pred <- saved_model$predict(task)

  scores_to_tibble(pred) |>
    mutate(
      validation_type = "self_report_model_applied_to_audiometry_sample",
      outcome_id = outcome_id,
      outcome_label_cn = outcome_dictionary$outcome_label_cn[outcome_dictionary$outcome_id == outcome_id][[1]],
      model_id = "nhanes_self_best",
      model_label_cn = "NHANES自评最佳模型",
      .before = 1
    ) |>
    bind_cols(calibration_metrics(pred))
}

extract_prediction_table <- function(pred, outcome_id, model_id, model_label, validation_type) {
  tibble(
    row_id = pred$row_ids,
    truth = as.character(pred$truth),
    response = as.character(pred$response),
    prob_No = pred$prob[, "No"],
    prob_Yes = pred$prob[, "Yes"],
    outcome_id = outcome_id,
    outcome_label_cn = outcome_dictionary$outcome_label_cn[outcome_dictionary$outcome_id == outcome_id][[1]],
    model_id = model_id,
    model_label_cn = model_label,
    validation_type = validation_type
  )
}

binary_marker_metrics <- function(df, outcome_var, marker_var, marker_label) {
  tmp <- df |>
    filter(!is.na(.data[[outcome_var]]), !is.na(.data[[marker_var]])) |>
    transmute(
      truth = as.integer(.data[[outcome_var]] == 1),
      marker = as.integer(.data[[marker_var]] == 1)
    )

  if (nrow(tmp) == 0) {
    return(tibble())
  }

  tp <- sum(tmp$truth == 1 & tmp$marker == 1)
  tn <- sum(tmp$truth == 0 & tmp$marker == 0)
  fp <- sum(tmp$truth == 0 & tmp$marker == 1)
  fn <- sum(tmp$truth == 1 & tmp$marker == 0)

  roc_obj <- if (length(unique(tmp$truth)) == 2 && length(unique(tmp$marker)) > 1) {
    pROC::roc(tmp$truth, tmp$marker, quiet = TRUE, direction = "<")
  } else {
    NULL
  }

  tibble(
    outcome_variable = outcome_var,
    outcome_label_cn = outcome_dictionary$outcome_label_cn[outcome_dictionary$source_variable == outcome_var][[1]],
    marker_variable = marker_var,
    marker_label_cn = marker_label,
    n = nrow(tmp),
    event_rate = mean(tmp$truth == 1),
    marker_positive_rate = mean(tmp$marker == 1),
    sensitivity = if_else(tp + fn > 0, tp / (tp + fn), NA_real_),
    specificity = if_else(tn + fp > 0, tn / (tn + fp), NA_real_),
    ppv = if_else(tp + fp > 0, tp / (tp + fp), NA_real_),
    npv = if_else(tn + fn > 0, tn / (tn + fn), NA_real_),
    accuracy = (tp + tn) / nrow(tmp),
    auc = if (!is.null(roc_obj)) as.numeric(pROC::auc(roc_obj)) else NA_real_
  )
}

safe_train_test_objective_model <- function(dataset, outcome_id, model_id) {
  task <- make_task(dataset, paste0("audio_", outcome_id))
  split <- partition(task, ratio = config$train_ratio)
  learner <- make_pipeline_learner(model_id)

  tryCatch(
    {
      fit <- learner$clone(deep = TRUE)
      fit$train(task, row_ids = split$train)
      pred <- fit$predict(task, row_ids = split$test)
      perf <- scores_to_tibble(pred) |>
        mutate(
          validation_type = "audiometry_internal_test",
          outcome_id = outcome_id,
          outcome_label_cn = outcome_dictionary$outcome_label_cn[outcome_dictionary$outcome_id == outcome_id][[1]],
          model_id = model_id,
          model_label_cn = label_model(model_id),
          train_rows = length(split$train),
          test_rows = length(split$test),
          .before = 1
        ) |>
        bind_cols(calibration_metrics(pred))

      list(
        ok = TRUE,
        learner = fit,
        performance = perf,
        prediction = extract_prediction_table(pred, outcome_id, model_id, label_model(model_id), "audiometry_internal_test"),
        error = NA_character_
      )
    },
    error = function(e) list(ok = FALSE, learner = NULL, performance = NULL, prediction = NULL, error = conditionMessage(e))
  )
}

build_roc_table <- function(prediction_tbl) {
  prediction_tbl |>
    group_split(validation_type, outcome_id, model_id, model_label_cn) |>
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

      pROC::coords(roc_obj, x = "all", ret = c("specificity", "sensitivity"), transpose = FALSE) |>
        as_tibble() |>
        transmute(
          validation_type = df$validation_type[[1]],
          outcome_id = df$outcome_id[[1]],
          outcome_label_cn = df$outcome_label_cn[[1]],
          model_id = df$model_id[[1]],
          model_label_cn = df$model_label_cn[[1]],
          fpr = 1 - specificity,
          tpr = sensitivity
        )
    })
}

build_method_note <- function() {
  tribble(
    ~item, ~note,
    "验证目的", "使用 NHANES 纯音测听子样本，检验自评听力损失模型对客观 PTA 听损结局的可迁移性。",
    "客观结局", "PTA20 定义为 better-ear PTA4 >20 dB；PTA35 定义为 better-ear PTA4 >35 dB。",
    "模型来源", "第一部分直接加载 10.NHANES机器学习建模 中训练的 NHANES 自评听力最佳 mlr3 模型。",
    "补充建模", "第二部分在纯音测听子样本内以 PTA20/PTA35 为结局重新训练 mlr3 模型，用于判断客观结局本身的可预测性。",
    "解释边界", "纯音测听子样本年龄主要为 70+，样本量小于 NHANES 自评主分析；内部测试集结果应作为补充验证，不替代外部验证。"
  )
}

plot_self_model_validation_auc <- function(perf_tbl) {
  plot_df <- perf_tbl |>
    filter(validation_type == "self_report_model_applied_to_audiometry_sample", measure == "classif.auc") |>
    mutate(outcome_label_cn = factor(outcome_label_cn, levels = outcome_label_cn[order(value)]))

  p <- ggplot(plot_df, aes(x = outcome_label_cn, y = value, fill = outcome_label_cn)) +
    geom_col(width = 0.65, show.legend = FALSE, color = "grey25", linewidth = 0.2) +
    geom_text(aes(label = sprintf("%.3f", value)), hjust = -0.12, size = 3.6) +
    coord_flip(ylim = c(0, min(1, max(plot_df$value, na.rm = TRUE) * 1.12))) +
    labs(
      x = NULL,
      y = "AUC",
      title = "NHANES 自评最佳模型在纯音测听子样本中的验证",
      subtitle = "同一模型分别用自评结局、PTA20 和 PTA35 评分"
    ) +
    theme_minimal(base_family = "Microsoft YaHei") +
    theme(plot.title = element_text(face = "bold"))

  ggsave(file.path(PLOT_DIR, "nhanes_self_model_audiometry_validation_auc.png"), p, width = 8, height = 5, dpi = 320)
  invisible(p)
}

plot_objective_model_auc <- function(perf_tbl) {
  plot_df <- perf_tbl |>
    filter(validation_type == "audiometry_internal_test", measure == "classif.auc") |>
    mutate(model_label_cn = factor(model_label_cn, levels = learner_dictionary$model_label_cn))

  p <- ggplot(plot_df, aes(x = model_label_cn, y = value, fill = outcome_label_cn)) +
    geom_col(position = position_dodge(width = 0.72), width = 0.65, color = "grey25", linewidth = 0.2) +
    geom_text(
      aes(label = sprintf("%.3f", value)),
      position = position_dodge(width = 0.72),
      vjust = -0.35,
      size = 3.1
    ) +
    coord_cartesian(ylim = c(0, min(1, max(plot_df$value, na.rm = TRUE) * 1.13))) +
    labs(
      x = NULL,
      y = "测试集 AUC",
      fill = NULL,
      title = "纯音测听客观结局的 mlr3 内部测试表现",
      subtitle = "PTA20 与 PTA35 分别建模"
    ) +
    theme_minimal(base_family = "Microsoft YaHei") +
    theme(
      plot.title = element_text(face = "bold"),
      axis.text.x = element_text(angle = 25, hjust = 1),
      legend.position = "top"
    )

  ggsave(file.path(PLOT_DIR, "nhanes_audiometry_objective_ml_auc.png"), p, width = 9.5, height = 5.8, dpi = 320)
  invisible(p)
}

plot_best_roc <- function(roc_tbl, perf_tbl) {
  best_internal <- perf_tbl |>
    filter(validation_type == "audiometry_internal_test", measure == "classif.auc") |>
    group_by(outcome_id) |>
    slice_max(value, n = 1, with_ties = FALSE) |>
    ungroup() |>
    select(validation_type, outcome_id, model_id, auc = value)

  self_model <- perf_tbl |>
    filter(validation_type == "self_report_model_applied_to_audiometry_sample", measure == "classif.auc", outcome_id %in% c("pta20", "pta35")) |>
    select(validation_type, outcome_id, model_id, auc = value)

  selected <- bind_rows(best_internal, self_model)

  plot_df <- roc_tbl |>
    inner_join(selected, by = c("validation_type", "outcome_id", "model_id")) |>
    mutate(
      curve_label = sprintf("%s：%s AUC=%.3f", outcome_label_cn, model_label_cn, auc)
    )

  p <- ggplot(plot_df, aes(x = fpr, y = tpr, color = curve_label)) +
    geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "grey55") +
    geom_line(linewidth = 0.75) +
    labs(
      x = "1 - Specificity",
      y = "Sensitivity",
      color = NULL,
      title = "纯音测听验证 ROC 曲线",
      subtitle = "包含自评最佳模型外推 PTA 结局，以及 PTA 内部测试最佳模型"
    ) +
    theme_minimal(base_family = "Microsoft YaHei") +
    theme(plot.title = element_text(face = "bold"), legend.position = "bottom")

  ggsave(file.path(PLOT_DIR, "nhanes_audiometry_validation_roc.png"), p, width = 8.8, height = 6.2, dpi = 320)
  invisible(p)
}

plot_self_report_marker <- function(marker_tbl) {
  plot_df <- marker_tbl |>
    select(outcome_label_cn, marker_label_cn, sensitivity, specificity, ppv, npv, auc) |>
    pivot_longer(
      c(sensitivity, specificity, ppv, npv, auc),
      names_to = "metric",
      values_to = "value"
    ) |>
    mutate(
      metric = recode(
        metric,
        sensitivity = "敏感度",
        specificity = "特异度",
        ppv = "阳性预测值",
        npv = "阴性预测值",
        auc = "AUC"
      )
    )

  p <- ggplot(plot_df, aes(x = metric, y = value, fill = marker_label_cn)) +
    geom_col(position = position_dodge(width = 0.72), width = 0.65, color = "grey25", linewidth = 0.2) +
    facet_wrap(~outcome_label_cn) +
    scale_y_continuous(labels = scales::percent_format(accuracy = 1), limits = c(0, 1)) +
    labs(
      x = NULL,
      y = NULL,
      fill = NULL,
      title = "自评听力变量识别纯音测听听损的表现",
      subtitle = "以 PTA20/PTA35 为客观参照"
    ) +
    theme_minimal(base_family = "Microsoft YaHei") +
    theme(plot.title = element_text(face = "bold"), legend.position = "top")

  ggsave(file.path(PLOT_DIR, "self_report_vs_audiometry_marker_performance.png"), p, width = 9, height = 5.8, dpi = 320)
  invisible(p)
}

main <- function() {
  audio_raw <- read_required(config$audio_derived_path)
  training_reference <- read_required(config$nhanes_ml_training_dataset_path)
  saved_self_model <- readRDS(config$nhanes_best_model_path)

  audio_datasets <- outcome_dictionary |>
    mutate(data = map(source_variable, \(var) prepare_audio_dataset(audio_raw, training_reference, var))) |>
    select(outcome_id, source_variable, outcome_label_cn, data)

  sample_flow <- audio_datasets |>
    transmute(
      outcome_id,
      source_variable,
      outcome_label_cn,
      n_available = map_int(data, nrow),
      n_event = map_int(data, \(df) sum(df[[config$target]] == "Yes", na.rm = TRUE)),
      event_pct = round(n_event / n_available * 100, 2),
      mean_pta4_better = map_dbl(data, \(df) mean(df$pta4_better, na.rm = TRUE))
    )

  self_model_perf <- list()
  self_model_predictions <- list()

  for (i in seq_len(nrow(audio_datasets))) {
    outcome_id <- audio_datasets$outcome_id[[i]]
    task <- make_task(audio_datasets$data[[i]], paste0("saved_self_model_", outcome_id))
    pred <- saved_self_model$predict(task)

    self_model_perf[[outcome_id]] <- predict_saved_self_model(saved_self_model, task, outcome_id)
    self_model_predictions[[outcome_id]] <- extract_prediction_table(
      pred,
      outcome_id,
      "nhanes_self_best",
      "NHANES自评最佳模型",
      "self_report_model_applied_to_audiometry_sample"
    )
  }

  marker_tbl <- bind_rows(
    binary_marker_metrics(audio_raw, "hearing_loss_pta20", "hearing_loss_self_main", "自评主结局"),
    binary_marker_metrics(audio_raw, "hearing_loss_pta20", "hearing_loss_self_strict", "自评严格结局"),
    binary_marker_metrics(audio_raw, "hearing_loss_pta35", "hearing_loss_self_main", "自评主结局"),
    binary_marker_metrics(audio_raw, "hearing_loss_pta35", "hearing_loss_self_strict", "自评严格结局")
  )

  objective_status <- list()
  objective_perf <- list()
  objective_predictions <- list()
  objective_models <- list()

  for (outcome_id in c("pta20", "pta35")) {
    dataset <- audio_datasets$data[[which(audio_datasets$outcome_id == outcome_id)]]

    for (model_id in learner_dictionary$model_id) {
      message("Audiometry objective model: ", outcome_id, " | ", model_id)
      res <- safe_train_test_objective_model(dataset, outcome_id, model_id)
      key <- paste(outcome_id, model_id, sep = "_")

      objective_status[[key]] <- tibble(
        outcome_id = outcome_id,
        outcome_label_cn = outcome_dictionary$outcome_label_cn[outcome_dictionary$outcome_id == outcome_id][[1]],
        model_id = model_id,
        model_label_cn = label_model(model_id),
        status = if_else(res$ok, "ok", "failed"),
        error = res$error
      )

      if (isTRUE(res$ok)) {
        objective_perf[[key]] <- res$performance
        objective_predictions[[key]] <- res$prediction
        objective_models[[key]] <- res$learner
      }
    }
  }

  self_model_perf_tbl <- bind_rows(self_model_perf)
  objective_perf_tbl <- bind_rows(objective_perf)
  all_perf <- bind_rows(self_model_perf_tbl, objective_perf_tbl)
  all_predictions <- bind_rows(bind_rows(self_model_predictions), bind_rows(objective_predictions))
  roc_tbl <- build_roc_table(all_predictions)

  best_objective <- objective_perf_tbl |>
    filter(measure == "classif.auc") |>
    group_by(outcome_id) |>
    slice_max(value, n = 1, with_ties = FALSE) |>
    ungroup() |>
    transmute(
      outcome_id,
      outcome_label_cn,
      best_model_id = model_id,
      best_model_label_cn = model_label_cn,
      test_auc = value,
      observed_event_rate,
      mean_predicted_risk,
      brier,
      calibration_in_the_large,
      calibration_slope
    )

  write_csv(audio_datasets |> select(-data), file.path(TABLE_DIR, "audiometry_outcome_dictionary.csv"))
  write_csv(sample_flow, file.path(TABLE_DIR, "audiometry_validation_sample_flow.csv"))
  write_csv(build_method_note(), file.path(TABLE_DIR, "audiometry_validation_method_note.csv"))
  write_csv(marker_tbl, file.path(TABLE_DIR, "self_report_vs_audiometry_marker_performance.csv"))
  write_csv(self_model_perf_tbl, file.path(TABLE_DIR, "nhanes_self_model_on_audiometry_performance.csv"))
  write_csv(bind_rows(objective_status), file.path(TABLE_DIR, "audiometry_objective_ml_status.csv"))
  write_csv(objective_perf_tbl, file.path(TABLE_DIR, "audiometry_objective_ml_performance.csv"))
  write_csv(best_objective, file.path(TABLE_DIR, "audiometry_objective_best_models.csv"))
  write_csv(predictor_dictionary, file.path(TABLE_DIR, "audiometry_model_predictor_dictionary.csv"))
  write_csv(learner_dictionary, file.path(TABLE_DIR, "audiometry_model_learner_dictionary.csv"))

  walk2(
    audio_datasets$outcome_id,
    audio_datasets$data,
    \(outcome_id, df) write_csv(df, file.path(CLEAN_DIR, paste0("audiometry_", outcome_id, "_ml_dataset.csv")))
  )
  write_csv(all_predictions, file.path(CLEAN_DIR, "audiometry_validation_predictions.csv"))
  write_csv(roc_tbl, file.path(CLEAN_DIR, "audiometry_validation_roc_points.csv"))

  for (i in seq_len(nrow(best_objective))) {
    key <- paste(best_objective$outcome_id[[i]], best_objective$best_model_id[[i]], sep = "_")
    if (!is.null(objective_models[[key]])) {
      saveRDS(
        objective_models[[key]],
        file.path(MODEL_DIR, paste0("best_", best_objective$outcome_id[[i]], "_mlr3_learner.rds"))
      )
    }
  }

  plot_self_model_validation_auc(self_model_perf_tbl)
  plot_objective_model_auc(objective_perf_tbl)
  plot_best_roc(roc_tbl, all_perf)
  plot_self_report_marker(marker_tbl)

  message("NHANES audiometry validation completed.")
  message("PTA20 rows: ", sample_flow$n_available[sample_flow$outcome_id == "pta20"])
  message("PTA35 rows: ", sample_flow$n_available[sample_flow$outcome_id == "pta35"])
  message("Output: ", normalizePath(WORK_DIR, winslash = "/", mustWork = TRUE))
}

main()
