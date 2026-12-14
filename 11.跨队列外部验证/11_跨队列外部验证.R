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
  if (basename(cwd) == "11.跨队列外部验证") {
    return(dirname(cwd))
  }
  cwd
}

PROJECT_ROOT <- find_project_root()
source(file.path(PROJECT_ROOT, "00_plot_style.R"))
WORK_DIR <- file.path(PROJECT_ROOT, "11.跨队列外部验证")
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
  recalibration_ratio = 0.50,
  target = "hearing_loss"
)

set.seed(config$seed)
if (requireNamespace("lgr", quietly = TRUE)) {
  lgr::get_logger("mlr3")$set_threshold("warn")
}

shared_predictors <- c(
  "age", "sex", "education_group", "marital_status",
  "smoking", "alcohol_use", "phys_active",
  "hypertension_enhanced", "diabetes_enhanced", "self_rated_health",
  "depression_score", "sbp",
  "bmi", "waist_cm", "whtr",
  "hba1c", "fpg", "tg", "hdl", "ldl", "tc",
  "creatinine", "uric_acid", "crp",
  "tyg", "aip", "vai", "egfr_ckdepi_2021",
  "ckd_egfr_lt60", "dyslipidemia_any", "metabolic_risk_count",
  "comorbidity_count", "expanded_comorbidity_count",
  "severe_comorbidity_count", "comorbidity_burden_group",
  "expanded_comorbidity_burden_group", "hospital_last_year",
  "doctor_visit_any", "healthcare_use_count", "healthcare_use_any",
  "public_health_insurance", "currently_working",
  "work_limitation_health", "functional_limitation_count",
  "any_functional_limitation", "functional_limitation_burden_group"
)

categorical_predictors <- c(
  "sex", "education_group", "marital_status", "smoking", "alcohol_use",
  "phys_active", "hypertension_enhanced", "diabetes_enhanced",
  "self_rated_health", "ckd_egfr_lt60", "dyslipidemia_any",
  "comorbidity_burden_group", "expanded_comorbidity_burden_group",
  "hospital_last_year", "doctor_visit_any", "healthcare_use_any",
  "public_health_insurance", "currently_working",
  "work_limitation_health", "any_functional_limitation",
  "functional_limitation_burden_group"
)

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
  "comorbidity_count", "慢病数量",
  "expanded_comorbidity_count", "扩展慢病数量",
  "severe_comorbidity_count", "重点慢病数量",
  "comorbidity_burden_group", "慢病负担分组",
  "expanded_comorbidity_burden_group", "扩展慢病负担分组",
  "hospital_last_year", "过去一年住院",
  "doctor_visit_any", "任一门诊/就医",
  "healthcare_use_count", "医疗利用数量",
  "healthcare_use_any", "任一医疗利用",
  "public_health_insurance", "公共医保覆盖",
  "currently_working", "当前工作",
  "work_limitation_health", "健康限制工作",
  "functional_limitation_count", "功能受限总分",
  "any_functional_limitation", "任一功能受限",
  "functional_limitation_burden_group", "功能受限负担分组"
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

label_dataset <- function(x) {
  case_when(
    x == "CHARLS" ~ "CHARLS（中国）",
    x == "NHANES" ~ "NHANES（美国）",
    TRUE ~ x
  )
}

label_model <- function(model_id) {
  hit <- learner_dictionary |>
    filter(.data$model_id == !!model_id) |>
    pull(.data$model_label_cn)
  if (length(hit) == 0 || is.na(hit[[1]])) model_id else hit[[1]]
}

label_recalibration_method <- function(x) {
  recode(
    as.character(x),
    uncalibrated = "未校准",
    intercept_only = "截距校准",
    logistic = "Logistic再校准",
    isotonic = "Isotonic再校准",
    not_estimated = "未估计",
    .default = as.character(x)
  )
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
    stop(sprintf("Input not found: %s. Please run step 05 first.", path))
  }
  readr::read_csv(path, show_col_types = FALSE, progress = FALSE)
}

recode_yes_no <- function(x) {
  case_when(
    is.na(x) ~ NA_character_,
    as.numeric(x) == 1 ~ "yes",
    as.numeric(x) == 0 ~ "no",
    TRUE ~ NA_character_
  )
}

clean_factor_token <- function(x) {
  x <- as.character(x)
  x <- str_to_lower(x)
  x <- str_replace_all(x, "[^a-z0-9]+", "_")
  x <- str_replace_all(x, "^_+|_+$", "")
  x[x == ""] <- NA_character_
  x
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
      comorbidity_burden_group = recode_burden_group(comorbidity_burden_group),
      expanded_comorbidity_burden_group = recode_burden_group(expanded_comorbidity_burden_group),
      functional_limitation_burden_group = recode_burden_group(functional_limitation_burden_group),
      across(
        any_of(c(
          "phys_active", "hypertension_enhanced", "diabetes_enhanced",
          "ckd_egfr_lt60", "dyslipidemia_any", "hospital_last_year",
          "doctor_visit_any", "healthcare_use_any", "public_health_insurance",
          "currently_working", "work_limitation_health",
          "any_functional_limitation"
        )),
        recode_yes_no
      )
    )
}

prepare_external_dataset <- function(df) {
  analysis_df <- df |>
    filter(source_dataset %in% c("CHARLS", "NHANES")) |>
    filter(!is.na(hearing_loss_self_main), hearing_loss_self_main %in% c(0, 1)) |>
    select(any_of(c("unique_id", "source_dataset", "hearing_loss_self_main", shared_predictors))) |>
    recode_factor_values() |>
    mutate(
      hearing_loss = factor(
        if_else(hearing_loss_self_main == 1, "Yes", "No"),
        levels = c("No", "Yes")
      )
    )

  missing_rates <- analysis_df |>
    group_by(source_dataset) |>
    summarise(across(all_of(shared_predictors), \(x) mean(is.na(x))), .groups = "drop") |>
    pivot_longer(-source_dataset, names_to = "variable", values_to = "missing_rate")

  missing_indicator_vars <- missing_rates |>
    group_by(variable) |>
    summarise(max_missing_rate = max(missing_rate, na.rm = TRUE), .groups = "drop") |>
    filter(max_missing_rate >= 0.05) |>
    pull(variable)

  for (var in missing_indicator_vars) {
    analysis_df[[paste0(var, "_missing")]] <- as.integer(is.na(analysis_df[[var]]))
  }

  final_predictors <- c(shared_predictors, paste0(missing_indicator_vars, "_missing"))

  factor_levels <- list(
    sex = c("female", "male"),
    education_group = c("low", "middle", "high"),
    marital_status = c("married_partnered", "divorced_separated", "widowed", "never_married"),
    smoking = c("never", "former", "current"),
    alcohol_use = c("never", "former", "current"),
    phys_active = c("no", "yes"),
    hypertension_enhanced = c("no", "yes"),
    diabetes_enhanced = c("no", "yes"),
    self_rated_health = c("excellent", "very_good", "good", "fair", "poor"),
    ckd_egfr_lt60 = c("no", "yes"),
    dyslipidemia_any = c("no", "yes"),
    comorbidity_burden_group = c("zero", "one", "two", "three_plus"),
    expanded_comorbidity_burden_group = c("zero", "one", "two", "three_plus"),
    hospital_last_year = c("no", "yes"),
    doctor_visit_any = c("no", "yes"),
    healthcare_use_any = c("no", "yes"),
    public_health_insurance = c("no", "yes"),
    currently_working = c("no", "yes"),
    work_limitation_health = c("no", "yes"),
    any_functional_limitation = c("no", "yes"),
    functional_limitation_burden_group = c("zero", "one_two", "three_plus")
  )

  for (var in intersect(names(factor_levels), names(analysis_df))) {
    analysis_df[[var]] <- factor(analysis_df[[var]], levels = factor_levels[[var]])
  }

  analysis_df <- analysis_df |>
    mutate(across(ends_with("_missing"), as.numeric))

  list(
    data = analysis_df |> select(any_of(c("unique_id", "source_dataset", config$target, final_predictors))),
    predictors = final_predictors,
    missing_summary = missing_rates |>
      mutate(
        source_dataset_label = label_dataset(source_dataset),
        label_cn = map_chr(variable, label_predictor),
        missing_pct = round(missing_rate * 100, 2),
        missing_indicator_created = variable %in% missing_indicator_vars
      ) |>
      arrange(source_dataset, desc(missing_rate), variable)
  )
}

make_task <- function(df, task_id) {
  task <- TaskClassif$new(
    id = task_id,
    backend = as.data.table(df |> select(-unique_id, -source_dataset)),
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

safe_train_predict <- function(learner, train_task, target_task) {
  tryCatch(
    {
      fit <- learner$clone(deep = TRUE)
      fit$train(train_task)
      pred_source <- fit$predict(train_task)
      pred_target <- fit$predict(target_task)
      list(ok = TRUE, learner = fit, pred_source = pred_source, pred_target = pred_target, error = NA_character_)
    },
    error = function(e) list(ok = FALSE, learner = NULL, pred_source = NULL, pred_target = NULL, error = conditionMessage(e))
  )
}

scores_to_tibble <- function(pred, measures) {
  raw <- pred$score(measures)
  tibble(measure = names(raw), value = as.numeric(raw))
}

calibration_metrics <- function(pred) {
  truth <- as.integer(as.character(pred$truth) == "Yes")
  prob <- pred$prob[, "Yes"]
  eps <- 1e-6
  prob_clamped <- pmin(pmax(prob, eps), 1 - eps)
  lp <- qlogis(prob_clamped)

  fit <- tryCatch(
    glm(truth ~ lp, family = binomial()),
    error = function(e) NULL
  )

  tibble(
    observed_event_rate = mean(truth),
    mean_predicted_risk = mean(prob),
    calibration_in_the_large = if (!is.null(fit)) stats::coef(fit)[[1]] else NA_real_,
    calibration_slope = if (!is.null(fit)) stats::coef(fit)[[2]] else NA_real_,
    brier = mean((truth - prob)^2)
  )
}

clamp_prob <- function(prob, eps = 1e-6) {
  pmin(pmax(prob, eps), 1 - eps)
}

safe_auc <- function(truth, prob) {
  truth01 <- as.integer(truth == "Yes")
  ok <- !is.na(truth01) & !is.na(prob)
  truth01 <- truth01[ok]
  prob <- prob[ok]
  if (length(truth01) == 0L || length(unique(truth01)) < 2L) {
    return(NA_real_)
  }

  roc_obj <- tryCatch(
    pROC::roc(response = truth01, predictor = prob, quiet = TRUE, direction = "<"),
    error = function(e) NULL
  )
  if (is.null(roc_obj)) {
    return(NA_real_)
  }
  as.numeric(pROC::auc(roc_obj))
}

safe_logloss <- function(truth, prob) {
  truth01 <- as.integer(truth == "Yes")
  prob <- clamp_prob(prob, eps = 1e-15)
  -mean(truth01 * log(prob) + (1 - truth01) * log(1 - prob), na.rm = TRUE)
}

probability_metrics <- function(df) {
  truth01 <- as.integer(df$truth == "Yes")
  prob <- df$prob_Yes
  ok <- !is.na(truth01) & !is.na(prob)
  truth01 <- truth01[ok]
  prob <- prob[ok]
  prob_clamped <- clamp_prob(prob)
  lp <- qlogis(prob_clamped)

  fit <- tryCatch(
    glm(truth01 ~ lp, family = binomial()),
    error = function(e) NULL,
    warning = function(w) suppressWarnings(glm(truth01 ~ lp, family = binomial()))
  )

  observed <- mean(truth01 == 1)
  predicted <- mean(prob)

  tibble(
    n_evaluation = length(truth01),
    n_event = sum(truth01 == 1),
    observed_event_rate = observed,
    mean_predicted_risk = predicted,
    absolute_mean_risk_error = abs(predicted - observed),
    auc = safe_auc(df$truth, df$prob_Yes),
    brier = mean((truth01 - prob)^2),
    logloss = safe_logloss(df$truth, df$prob_Yes),
    calibration_intercept = if (!is.null(fit)) stats::coef(fit)[[1]] else NA_real_,
    calibration_slope = if (!is.null(fit)) stats::coef(fit)[[2]] else NA_real_
  )
}

make_recalibration_split <- function(prediction_tbl) {
  prediction_tbl |>
    distinct(target_dataset, row_id, unique_id, truth) |>
    arrange(target_dataset, row_id) |>
    group_by(target_dataset) |>
    group_modify(function(.x, .y) {
      seed_offset <- if_else(.y$target_dataset[[1]] == "NHANES", 101L, 202L)
      set.seed(config$seed + seed_offset)
      n_calibration <- floor(nrow(.x) * config$recalibration_ratio)
      calibration_rows <- sample(seq_len(nrow(.x)), size = n_calibration)

      .x |>
        mutate(
          recalibration_split = if_else(
            row_number() %in% calibration_rows,
            "calibration",
            "evaluation"
          )
        )
    }) |>
    ungroup() |>
    select(target_dataset, row_id, unique_id, recalibration_split)
}

fit_isotonic_recalibrator <- function(calibration_df) {
  truth01 <- as.integer(calibration_df$truth == "Yes")
  prob <- calibration_df$prob_Yes
  ok <- !is.na(truth01) & !is.na(prob)
  truth01 <- truth01[ok]
  prob <- prob[ok]

  if (length(truth01) < 20L || length(unique(truth01)) < 2L || length(unique(prob)) < 2L) {
    return(NULL)
  }

  ord <- order(prob)
  iso <- tryCatch(
    stats::isoreg(prob[ord], truth01[ord]),
    error = function(e) NULL
  )
  if (is.null(iso)) {
    return(NULL)
  }

  calibration_curve <- tibble(
    prob = prob[ord],
    calibrated = clamp_prob(iso$yf)
  ) |>
    group_by(prob) |>
    summarise(calibrated = mean(calibrated), .groups = "drop") |>
    arrange(prob)

  function(new_prob) {
    stats::approx(
      x = calibration_curve$prob,
      y = calibration_curve$calibrated,
      xout = new_prob,
      rule = 2,
      ties = "ordered"
    )$y |>
      clamp_prob()
  }
}

recalibrate_one_external_prediction <- function(df, meta) {
  calibration_df <- df |> filter(recalibration_split == "calibration")
  evaluation_df <- df |> filter(recalibration_split == "evaluation")

  make_status_row <- function(method, status, error = NA_character_, intercept = NA_real_, slope = NA_real_) {
    tibble(
      train_dataset = meta$train_dataset,
      train_dataset_label = meta$train_dataset_label,
      target_dataset = meta$target_dataset,
      target_dataset_label = meta$target_dataset_label,
      model_id = meta$model_id,
      model_label_cn = meta$model_label_cn,
      n_calibration = nrow(calibration_df),
      n_evaluation = nrow(evaluation_df),
      recalibration_method = method,
      status = status,
      error = error,
      intercept = intercept,
      slope = slope
    )
  }

  if (
    nrow(calibration_df) < 40L ||
      nrow(evaluation_df) < 40L ||
      length(unique(calibration_df$truth)) < 2L ||
      length(unique(evaluation_df$truth)) < 2L
  ) {
    status_tbl <- make_status_row(
      method = "not_estimated",
      status = "failed",
      error = "Insufficient calibration/evaluation events"
    )
    return(list(predictions = tibble(), status = status_tbl))
  }

  make_prediction_rows <- function(method, prob, split_note = "target_split_evaluation") {
    evaluation_df |>
      transmute(
        row_id,
        unique_id,
        truth,
        response = if_else(prob >= 0.5, "Yes", "No"),
        prob_No = 1 - prob,
        prob_Yes = prob,
        prob_Yes_uncalibrated = .data$prob_Yes,
        train_dataset = meta$train_dataset,
        train_dataset_label = meta$train_dataset_label,
        target_dataset = meta$target_dataset,
        target_dataset_label = meta$target_dataset_label,
        validation_type = "external_recalibration_evaluation",
        recalibration_method = method,
        recalibration_split = split_note,
        model_id = meta$model_id,
        model_label_cn = meta$model_label_cn
      )
  }

  prediction_rows <- list(
    uncalibrated = make_prediction_rows("uncalibrated", evaluation_df$prob_Yes)
  )
  status_rows <- list(
    uncalibrated = make_status_row(
      method = "uncalibrated",
      status = "ok",
      intercept = 0,
      slope = 1
    )
  )

  truth_cal <- as.integer(calibration_df$truth == "Yes")
  lp_cal <- qlogis(clamp_prob(calibration_df$prob_Yes))
  lp_eval <- qlogis(clamp_prob(evaluation_df$prob_Yes))

  intercept_fit <- tryCatch(
    glm(truth_cal ~ offset(lp_cal), family = binomial()),
    error = function(e) e,
    warning = function(w) suppressWarnings(glm(truth_cal ~ offset(lp_cal), family = binomial()))
  )
  if (inherits(intercept_fit, "error")) {
    status_rows$intercept_only <- make_status_row(
      method = "intercept_only",
      status = "failed",
      error = conditionMessage(intercept_fit)
    )
  } else {
    intercept <- unname(stats::coef(intercept_fit)[[1]])
    prediction_rows$intercept_only <- make_prediction_rows(
      "intercept_only",
      clamp_prob(plogis(intercept + lp_eval))
    )
    status_rows$intercept_only <- make_status_row(
      method = "intercept_only",
      status = "ok",
      intercept = intercept,
      slope = 1
    )
  }

  logistic_fit <- tryCatch(
    glm(truth_cal ~ lp_cal, family = binomial()),
    error = function(e) e,
    warning = function(w) suppressWarnings(glm(truth_cal ~ lp_cal, family = binomial()))
  )
  if (inherits(logistic_fit, "error")) {
    status_rows$logistic <- make_status_row(
      method = "logistic",
      status = "failed",
      error = conditionMessage(logistic_fit)
    )
  } else {
    coefs <- stats::coef(logistic_fit)
    prediction_rows$logistic <- make_prediction_rows(
      "logistic",
      clamp_prob(plogis(unname(coefs[[1]]) + unname(coefs[[2]]) * lp_eval))
    )
    status_rows$logistic <- make_status_row(
      method = "logistic",
      status = "ok",
      intercept = unname(coefs[[1]]),
      slope = unname(coefs[[2]])
    )
  }

  isotonic_predict <- fit_isotonic_recalibrator(calibration_df)
  if (is.null(isotonic_predict)) {
    status_rows$isotonic <- make_status_row(
      method = "isotonic",
      status = "failed",
      error = "Isotonic recalibration could not be estimated"
    )
  } else {
    prediction_rows$isotonic <- make_prediction_rows(
      "isotonic",
      isotonic_predict(evaluation_df$prob_Yes)
    )
    status_rows$isotonic <- make_status_row(
      method = "isotonic",
      status = "ok"
    )
  }

  list(
    predictions = bind_rows(prediction_rows),
    status = bind_rows(status_rows)
  )
}

run_recalibration_analysis <- function(prediction_tbl) {
  split_map <- make_recalibration_split(prediction_tbl)
  split_predictions <- prediction_tbl |>
    left_join(split_map, by = c("target_dataset", "row_id", "unique_id"))

  group_vars <- c(
    "train_dataset", "train_dataset_label", "target_dataset", "target_dataset_label",
    "model_id", "model_label_cn"
  )

  recalibration_results <- split_predictions |>
    group_by(across(all_of(group_vars))) |>
    group_split() |>
    map(function(df) {
      meta <- df |>
        slice(1) |>
        select(all_of(group_vars))
      recalibrate_one_external_prediction(df, meta)
    })

  prediction_recalibrated <- map_dfr(recalibration_results, "predictions")
  status_tbl <- map_dfr(recalibration_results, "status")

  performance_tbl <- prediction_recalibrated |>
    group_by(across(all_of(c(group_vars, "recalibration_method")))) |>
    group_modify(\(.x, .y) probability_metrics(.x)) |>
    ungroup() |>
    group_by(train_dataset, target_dataset, model_id) |>
    mutate(
      brier_delta_vs_uncalibrated = brier - brier[recalibration_method == "uncalibrated"][[1]],
      mean_risk_error_delta_vs_uncalibrated = absolute_mean_risk_error -
        absolute_mean_risk_error[recalibration_method == "uncalibrated"][[1]]
    ) |>
    ungroup()

  best_by_brier <- performance_tbl |>
    group_by(train_dataset, train_dataset_label, target_dataset, target_dataset_label) |>
    slice_min(brier, n = 1, with_ties = FALSE) |>
    ungroup() |>
    transmute(
      train_dataset,
      train_dataset_label,
      target_dataset,
      target_dataset_label,
      best_model_id = model_id,
      best_model_label_cn = model_label_cn,
      best_recalibration_method = recalibration_method,
      evaluation_auc = auc,
      evaluation_brier = brier,
      observed_event_rate,
      mean_predicted_risk,
      absolute_mean_risk_error,
      calibration_intercept,
      calibration_slope
    )

  list(
    split_map = split_map,
    predictions = prediction_recalibrated,
    status = status_tbl,
    performance = performance_tbl,
    best_by_brier = best_by_brier
  )
}

extract_prediction_table <- function(pred, train_dataset, target_dataset, model_key, validation_type) {
  model_label <- label_model(model_key)

  tibble(
    row_id = pred$row_ids,
    truth = as.character(pred$truth),
    response = as.character(pred$response),
    prob_No = pred$prob[, "No"],
    prob_Yes = pred$prob[, "Yes"],
    train_dataset = train_dataset,
    train_dataset_label = label_dataset(train_dataset),
    target_dataset = target_dataset,
    target_dataset_label = label_dataset(target_dataset),
    validation_type = validation_type,
    model_id = model_key,
    model_label_cn = model_label
  )
}

build_roc_table <- function(prediction_tbl) {
  prediction_tbl |>
    group_split(train_dataset, target_dataset, validation_type, model_id, model_label_cn) |>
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
          train_dataset = df$train_dataset[[1]],
          train_dataset_label = df$train_dataset_label[[1]],
          target_dataset = df$target_dataset[[1]],
          target_dataset_label = df$target_dataset_label[[1]],
          validation_type = df$validation_type[[1]],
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
    "验证方向", "使用中美共同变量训练模型：CHARLS 训练后外部验证到 NHANES；NHANES 训练后外部验证到 CHARLS。",
    "变量限制", "不纳入 NHANES 特有变量如种族/族裔、噪声暴露和听力保护，因为这些变量无法在 CHARLS 中对应验证。",
    "结局限制", "两库均使用自评听力损失主结局，但问卷选项和语义不同，外部验证结果反映可迁移性和结局口径差异的共同影响。",
    "缺失处理", "所有模型使用 mlr3 pipeline：数值变量中位数插补、因子变量众数插补、类别变量 treatment 编码，并为任一队列缺失率 >=5% 的共同变量创建缺失指示变量。",
    "性能解释", "外部验证重点看 AUC、Brier 分数、平均预测风险与实际事件率。若 AUC 尚可但平均预测风险偏移，说明排序能力存在但校准不可直接迁移。",
    "再校准目的", "目标队列再校准用于修正跨调查基线风险和预测风险尺度偏移，不应期待明显提高 AUC。",
    "再校准设计", "每个目标队列固定随机拆分为校准集和评估集。校准集估计截距校准、Logistic 再校准和 Isotonic 再校准；评估集报告再校准后的 AUC、Brier、Logloss 和平均风险误差。",
    "再校准边界", "再校准使用了目标队列标签，因此属于部署到新队列后的本地校准分析，不能视为完全不接触目标标签的外部验证。"
  )
}

plot_external_auc <- function(perf_tbl) {
  plot_df <- perf_tbl |>
    filter(validation_type == "external", measure == "classif.auc") |>
    mutate(
      direction = paste0(train_dataset_label, " → ", target_dataset_label),
      model_label_cn = factor(model_label_cn, levels = learner_dictionary$model_label_cn)
    )

  p <- ggplot(plot_df, aes(x = model_label_cn, y = value, fill = direction)) +
    geom_col(position = position_dodge(width = 0.72), width = 0.65, color = "grey25", linewidth = 0.2) +
    geom_text(
      aes(label = sprintf("%.3f", value)),
      position = position_dodge(width = 0.72),
      vjust = -0.35,
      size = 3.2
    ) +
    coord_cartesian(ylim = c(0, min(1, max(plot_df$value, na.rm = TRUE) * 1.14))) +
    scale_fill_manual(values = c("CHARLS（中国） → NHANES（美国）" = "#4169A8", "NHANES（美国） → CHARLS（中国）" = "#D77A30")) +
    labs(
      x = NULL,
      y = "外部验证 AUC",
      fill = NULL,
      title = "中美跨队列外部验证 AUC",
      subtitle = "仅使用中美共同变量，所有模型均使用 mlr3 pipeline"
    ) +
    theme_minimal(base_family = "Microsoft YaHei") +
    theme(
      plot.title = element_text(face = "bold"),
      axis.text.x = element_text(angle = 25, hjust = 1),
      legend.position = "top"
    )

  ggsave(file.path(PLOT_DIR, "cross_cohort_external_auc_bar.png"), p, width = 9.5, height = 5.8, dpi = 320)
  invisible(p)
}

plot_external_roc <- function(roc_tbl, perf_tbl) {
  best_ids <- perf_tbl |>
    filter(validation_type == "external", measure == "classif.auc") |>
    group_by(train_dataset, target_dataset) |>
    slice_max(value, n = 1, with_ties = FALSE) |>
    ungroup() |>
    select(train_dataset, target_dataset, model_id, auc = value)

  plot_df <- roc_tbl |>
    filter(validation_type == "external") |>
    inner_join(best_ids, by = c("train_dataset", "target_dataset", "model_id")) |>
    mutate(
      curve_label = sprintf("%s → %s：%s AUC=%.3f", train_dataset_label, target_dataset_label, model_label_cn, auc)
    )

  p <- ggplot(plot_df, aes(x = fpr, y = tpr, color = curve_label)) +
    geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "grey55") +
    geom_line(linewidth = 0.8) +
    labs(
      x = "1 - Specificity",
      y = "Sensitivity",
      color = NULL,
      title = "最佳外部验证模型 ROC 曲线",
      subtitle = "每个验证方向选择外部 AUC 最高的模型"
    ) +
    theme_minimal(base_family = "Microsoft YaHei") +
    theme(plot.title = element_text(face = "bold"), legend.position = "bottom")

  ggsave(file.path(PLOT_DIR, "cross_cohort_best_external_roc.png"), p, width = 8.5, height = 6, dpi = 320)
  invisible(p)
}

plot_calibration_shift <- function(perf_tbl) {
  plot_df <- perf_tbl |>
    filter(validation_type == "external") |>
    distinct(
      train_dataset_label, target_dataset_label, model_label_cn,
      observed_event_rate, mean_predicted_risk
    ) |>
    mutate(
      direction = paste0(train_dataset_label, " → ", target_dataset_label),
      model_label_cn = factor(model_label_cn, levels = learner_dictionary$model_label_cn)
    )

  p <- ggplot(plot_df, aes(x = observed_event_rate * 100, y = mean_predicted_risk * 100, color = direction)) +
    geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "grey55") +
    geom_point(size = 2.4) +
    geom_text(aes(label = model_label_cn), vjust = -0.7, size = 3) +
    scale_color_manual(values = c("CHARLS（中国） → NHANES（美国）" = "#4169A8", "NHANES（美国） → CHARLS（中国）" = "#D77A30")) +
    labs(
      x = "外部验证队列实际事件率（%）",
      y = "模型平均预测风险（%）",
      color = NULL,
      title = "跨队列外部验证的校准偏移",
      subtitle = "点越接近虚线，平均预测风险越接近实际事件率"
    ) +
    theme_minimal(base_family = "Microsoft YaHei") +
    theme(plot.title = element_text(face = "bold"), legend.position = "top")

  ggsave(file.path(PLOT_DIR, "cross_cohort_external_calibration_shift.png"), p, width = 8.5, height = 5.8, dpi = 320)
  invisible(p)
}

plot_recalibration_risk_alignment <- function(recalibration_perf, best_external) {
  best_models <- best_external |>
    transmute(train_dataset, target_dataset, model_id = best_model_id)

  plot_df <- recalibration_perf |>
    inner_join(best_models, by = c("train_dataset", "target_dataset", "model_id")) |>
    mutate(
      direction = paste0(train_dataset_label, " → ", target_dataset_label),
      recalibration_method_label = label_recalibration_method(recalibration_method)
    )

  p <- ggplot(
    plot_df,
    aes(x = observed_event_rate * 100, y = mean_predicted_risk * 100, color = recalibration_method_label)
  ) +
    geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "grey55") +
    geom_point(size = 2.8) +
    geom_text(aes(label = recalibration_method_label), vjust = -0.7, size = 3.0, show.legend = FALSE) +
    facet_wrap(~direction) +
    labs(
      x = "评估集实际事件率（%）",
      y = "平均预测风险（%）",
      color = NULL,
      title = "跨队列外部验证的目标队列再校准",
      subtitle = "每个方向展示原外部 AUC 最佳模型；点越接近虚线，平均风险校准越好"
    ) +
    theme_minimal(base_family = "Microsoft YaHei") +
    theme(plot.title = element_text(face = "bold"), legend.position = "top")

  ggsave(file.path(PLOT_DIR, "cross_cohort_recalibration_risk_alignment.png"), p, width = 9.5, height = 5.8, dpi = 320)
  invisible(p)
}

plot_recalibration_brier_compare <- function(recalibration_perf, best_external) {
  best_models <- best_external |>
    transmute(train_dataset, target_dataset, model_id = best_model_id)

  plot_df <- recalibration_perf |>
    inner_join(best_models, by = c("train_dataset", "target_dataset", "model_id")) |>
    mutate(
      direction = paste0(train_dataset_label, " → ", target_dataset_label),
      recalibration_method_label = factor(
        label_recalibration_method(recalibration_method),
        levels = c("未校准", "截距校准", "Logistic再校准", "Isotonic再校准")
      ),
      brier_label = sprintf("%.3f", brier)
    )

  p <- ggplot(plot_df, aes(x = recalibration_method_label, y = brier, fill = recalibration_method_label)) +
    geom_col(width = 0.68, show.legend = FALSE, color = "grey25", linewidth = 0.2) +
    geom_text(aes(label = brier_label), vjust = -0.35, size = 3.2) +
    facet_wrap(~direction) +
    coord_cartesian(ylim = c(0, max(plot_df$brier, na.rm = TRUE) * 1.15)) +
    labs(
      x = NULL,
      y = "Brier 分数（越低越好）",
      title = "目标队列再校准前后的 Brier 分数",
      subtitle = "每个方向展示原外部 AUC 最佳模型；再校准主要改善校准而非排序"
    ) +
    theme_minimal(base_family = "Microsoft YaHei") +
    theme(
      plot.title = element_text(face = "bold"),
      axis.text.x = element_text(angle = 20, hjust = 1)
    )

  ggsave(file.path(PLOT_DIR, "cross_cohort_recalibration_brier_compare.png"), p, width = 9.5, height = 5.6, dpi = 320)
  invisible(p)
}

main <- function() {
  source_df <- read_required(config$derived_analysis_path)
  prepared <- prepare_external_dataset(source_df)

  write_csv(prepared$data, file.path(CLEAN_DIR, "cross_cohort_shared_ml_dataset.csv"))
  write_csv(prepared$missing_summary, file.path(TABLE_DIR, "cross_cohort_shared_predictor_missing_summary.csv"))
  write_csv(predictor_dictionary, file.path(TABLE_DIR, "cross_cohort_shared_predictor_dictionary.csv"))
  write_csv(learner_dictionary, file.path(TABLE_DIR, "cross_cohort_learner_dictionary.csv"))
  write_csv(build_method_note(), file.path(TABLE_DIR, "cross_cohort_external_validation_method_note.csv"))

  dataset_parts <- list(
    CHARLS = prepared$data |> filter(source_dataset == "CHARLS"),
    NHANES = prepared$data |> filter(source_dataset == "NHANES")
  )

  tasks <- imap(dataset_parts, \(df, nm) make_task(df, paste0(tolower(nm), "_shared_hearing")))
  measures <- msrs(c(
    "classif.auc", "classif.acc", "classif.bacc",
    "classif.sensitivity", "classif.specificity", "classif.logloss"
  ))

  status_rows <- list()
  perf_rows <- list()
  prediction_rows <- list()
  fitted_learners <- list()

  directions <- tribble(
    ~train_dataset, ~target_dataset,
    "CHARLS", "NHANES",
    "NHANES", "CHARLS"
  )

  for (i in seq_len(nrow(directions))) {
    train_dataset <- directions$train_dataset[[i]]
    target_dataset <- directions$target_dataset[[i]]

    for (model_id in learner_dictionary$model_id) {
      message("External validation: ", train_dataset, " -> ", target_dataset, " | ", model_id)
      learner <- make_pipeline_learner(model_id)
      model_label <- label_model(model_id)
      res <- safe_train_predict(learner, tasks[[train_dataset]], tasks[[target_dataset]])

      status_rows[[paste(train_dataset, target_dataset, model_id, sep = "_")]] <- tibble(
        train_dataset = train_dataset,
        train_dataset_label = label_dataset(train_dataset),
        target_dataset = target_dataset,
        target_dataset_label = label_dataset(target_dataset),
        model_id = model_id,
        model_label_cn = model_label,
        status = if_else(res$ok, "ok", "failed"),
        error = res$error
      )

      if (!isTRUE(res$ok)) {
        next
      }

      fitted_learners[[paste(train_dataset, target_dataset, model_id, sep = "_")]] <- res$learner

      source_scores <- scores_to_tibble(res$pred_source, measures) |>
        mutate(
          train_dataset = train_dataset,
          train_dataset_label = label_dataset(train_dataset),
          target_dataset = train_dataset,
          target_dataset_label = label_dataset(train_dataset),
          validation_type = "development_apparent",
          model_id = .env$model_id,
          model_label_cn = .env$model_label,
          .before = 1
        ) |>
        bind_cols(calibration_metrics(res$pred_source))

      target_scores <- scores_to_tibble(res$pred_target, measures) |>
        mutate(
          train_dataset = train_dataset,
          train_dataset_label = label_dataset(train_dataset),
          target_dataset = target_dataset,
          target_dataset_label = label_dataset(target_dataset),
          validation_type = "external",
          model_id = .env$model_id,
          model_label_cn = .env$model_label,
          .before = 1
        ) |>
        bind_cols(calibration_metrics(res$pred_target))

      perf_rows[[paste(train_dataset, target_dataset, model_id, "source", sep = "_")]] <- source_scores
      perf_rows[[paste(train_dataset, target_dataset, model_id, "target", sep = "_")]] <- target_scores

      prediction_rows[[paste(train_dataset, target_dataset, model_id, "source", sep = "_")]] <-
        extract_prediction_table(res$pred_source, train_dataset, train_dataset, model_id, "development_apparent")
      prediction_rows[[paste(train_dataset, target_dataset, model_id, "target", sep = "_")]] <-
        extract_prediction_table(res$pred_target, train_dataset, target_dataset, model_id, "external")
    }
  }

  status_tbl <- bind_rows(status_rows)
  perf_tbl_all <- bind_rows(perf_rows)
  prediction_tbl_all <- bind_rows(prediction_rows)

  apparent_perf_tbl <- perf_tbl_all |>
    filter(validation_type == "development_apparent")

  perf_tbl <- perf_tbl_all |>
    filter(validation_type == "external")

  prediction_tbl <- prediction_tbl_all |>
    filter(validation_type == "external")

  roc_tbl <- build_roc_table(prediction_tbl)

  prediction_tbl <- prediction_tbl |>
    left_join(
      prepared$data |> select(source_dataset, unique_id) |>
        group_by(source_dataset) |>
        mutate(row_id = row_number()) |>
        ungroup() |>
        select(source_dataset, row_id, unique_id),
      by = c("target_dataset" = "source_dataset", "row_id" = "row_id")
    ) |>
    relocate(unique_id, .after = row_id)

  best_external <- perf_tbl |>
    filter(validation_type == "external", measure == "classif.auc") |>
    group_by(train_dataset, target_dataset) |>
    slice_max(value, n = 1, with_ties = FALSE) |>
    ungroup() |>
    transmute(
      train_dataset,
      train_dataset_label,
      target_dataset,
      target_dataset_label,
      best_model_id = model_id,
      best_model_label_cn = model_label_cn,
      external_auc = value,
      observed_event_rate,
      mean_predicted_risk,
      brier,
      calibration_in_the_large,
      calibration_slope
    )

  recalibration_res <- run_recalibration_analysis(prediction_tbl)

  write_csv(status_tbl, file.path(TABLE_DIR, "cross_cohort_external_validation_status.csv"))
  write_csv(perf_tbl, file.path(TABLE_DIR, "cross_cohort_external_validation_performance.csv"))
  write_csv(apparent_perf_tbl, file.path(TABLE_DIR, "cross_cohort_development_apparent_performance.csv"))
  write_csv(best_external, file.path(TABLE_DIR, "cross_cohort_best_external_models.csv"))
  write_csv(recalibration_res$status, file.path(TABLE_DIR, "cross_cohort_recalibration_status.csv"))
  write_csv(recalibration_res$performance, file.path(TABLE_DIR, "cross_cohort_recalibration_performance.csv"))
  write_csv(recalibration_res$best_by_brier, file.path(TABLE_DIR, "cross_cohort_recalibration_best_by_brier.csv"))
  write_csv(recalibration_res$split_map, file.path(TABLE_DIR, "cross_cohort_recalibration_split_map.csv"))
  write_csv(prediction_tbl, file.path(CLEAN_DIR, "cross_cohort_external_validation_predictions.csv"))
  write_csv(roc_tbl, file.path(CLEAN_DIR, "cross_cohort_external_validation_roc_points.csv"))
  write_csv(recalibration_res$predictions, file.path(CLEAN_DIR, "cross_cohort_recalibrated_predictions.csv"))

  for (j in seq_len(nrow(best_external))) {
    row <- best_external[j, ]
    key <- paste(row$train_dataset, row$target_dataset, row$best_model_id, sep = "_")
    if (!is.null(fitted_learners[[key]])) {
      saveRDS(
        fitted_learners[[key]],
        file.path(MODEL_DIR, paste0("best_", tolower(row$train_dataset), "_to_", tolower(row$target_dataset), "_mlr3_learner.rds"))
      )
    }
  }

  plot_external_auc(perf_tbl)
  plot_external_roc(roc_tbl, perf_tbl)
  plot_calibration_shift(perf_tbl)
  plot_recalibration_risk_alignment(recalibration_res$performance, best_external)
  plot_recalibration_brier_compare(recalibration_res$performance, best_external)

  message("Cross-cohort external validation completed.")
  message("CHARLS rows: ", nrow(dataset_parts$CHARLS))
  message("NHANES rows: ", nrow(dataset_parts$NHANES))
  message("Output: ", normalizePath(WORK_DIR, winslash = "/", mustWork = TRUE))
}

main()
