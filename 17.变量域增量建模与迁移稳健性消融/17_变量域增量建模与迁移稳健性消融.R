suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(tidyr)
  library(stringr)
  library(purrr)
  library(tibble)
  library(ggplot2)
  library(forcats)
  library(data.table)
  library(mlr3)
  library(mlr3learners)
  library(mlr3pipelines)
  library(mlr3extralearners)
  library(pROC)
})

find_project_root <- function() {
  cwd <- normalizePath(getwd(), winslash = "/", mustWork = FALSE)
  if (basename(cwd) == "17.变量域增量建模与迁移稳健性消融") {
    return(dirname(cwd))
  }
  cwd
}

PROJECT_ROOT <- find_project_root()
source(file.path(PROJECT_ROOT, "00_plot_style.R"))
WORK_DIR <- file.path(PROJECT_ROOT, "17.变量域增量建模与迁移稳健性消融")
CLEAN_DIR <- file.path(WORK_DIR, "clean")
TABLE_DIR <- file.path(WORK_DIR, "table")
PLOT_DIR <- file.path(WORK_DIR, "plot")

dir.create(CLEAN_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(TABLE_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(PLOT_DIR, recursive = TRUE, showWarnings = FALSE)

config <- list(
  derived_analysis_path = file.path(PROJECT_ROOT, "05.派生指标构建", "clean", "hearing_derived_analysis.csv"),
  high_transferability_risk_path = file.path(PROJECT_ROOT, "16.跨队列可迁移性与人群差异分析", "table", "transferability_risk_variables.csv"),
  seed = 20260427L,
  train_ratio = 0.70,
  target = "hearing_loss",
  model_ids = c("regularized_logistic")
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
  "regularized_logistic", "正则化 Logistic",
  "random_forest", "随机森林"
)

feature_domains <- list(
  demographic = c("age", "sex", "education_group", "marital_status"),
  lifestyle = c("smoking", "alcohol_use", "phys_active"),
  self_health = c("self_rated_health", "depression_score"),
  cardiometabolic = c(
    "hypertension_enhanced", "diabetes_enhanced", "sbp",
    "bmi", "waist_cm", "whtr", "hba1c", "fpg", "tg", "hdl", "ldl", "tc",
    "creatinine", "uric_acid", "crp", "tyg", "aip", "vai", "egfr_ckdepi_2021",
    "ckd_egfr_lt60", "dyslipidemia_any", "metabolic_risk_count"
  ),
  comorbidity = c(
    "comorbidity_count", "expanded_comorbidity_count", "severe_comorbidity_count",
    "comorbidity_burden_group", "expanded_comorbidity_burden_group"
  ),
  healthcare_social = c(
    "hospital_last_year", "doctor_visit_any", "healthcare_use_count",
    "healthcare_use_any", "public_health_insurance", "currently_working",
    "work_limitation_health"
  ),
  functional = c(
    "functional_limitation_count", "any_functional_limitation",
    "functional_limitation_burden_group"
  )
)

feature_set_specs <- tribble(
  ~feature_set_id, ~feature_set_label_cn, ~domains,
  "demographic", "人口学", list(c("demographic")),
  "demographic_lifestyle", "人口学+生活方式", list(c("demographic", "lifestyle")),
  "plus_self_health", "人口学+生活方式+自评/心理", list(c("demographic", "lifestyle", "self_health")),
  "plus_cardiometabolic", "加心代谢", list(c("demographic", "lifestyle", "self_health", "cardiometabolic")),
  "plus_comorbidity", "加共病负担", list(c("demographic", "lifestyle", "self_health", "cardiometabolic", "comorbidity")),
  "plus_healthcare_social", "加医疗/社会经济", list(c("demographic", "lifestyle", "self_health", "cardiometabolic", "comorbidity", "healthcare_social")),
  "full_shared", "全共享变量", list(c("demographic", "lifestyle", "self_health", "cardiometabolic", "comorbidity", "healthcare_social", "functional"))
) |>
  mutate(feature_set_order = row_number())

read_required <- function(path) {
  if (!file.exists(path)) {
    stop(sprintf("Input not found: %s", path))
  }
  readr::read_csv(path, show_col_types = FALSE, progress = FALSE)
}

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

prepare_shared_dataset <- function(df) {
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
    data = analysis_df,
    missing_indicator_vars = missing_indicator_vars,
    missing_summary = missing_rates
  )
}

get_feature_set_predictors <- function(feature_set_row, missing_indicator_vars, removed_vars = character()) {
  domains <- unlist(feature_set_row$domains[[1]], use.names = FALSE)
  domains <- setdiff(na.omit(as.character(domains)), "")
  missing_indicator_vars <- setdiff(na.omit(as.character(missing_indicator_vars)), "")
  removed_vars <- setdiff(na.omit(as.character(removed_vars)), "")
  base_predictors <- unique(unlist(feature_domains[domains], use.names = FALSE))
  base_predictors <- setdiff(na.omit(as.character(base_predictors)), "")
  base_predictors <- intersect(base_predictors, shared_predictors)
  base_predictors <- setdiff(base_predictors, removed_vars)
  missing_predictors <- paste0(intersect(base_predictors, missing_indicator_vars), "_missing")
  missing_predictors <- setdiff(na.omit(as.character(missing_predictors)), "")
  missing_predictors <- missing_predictors[missing_predictors != "_missing"]
  unique(c(base_predictors, missing_predictors))
}

make_task <- function(df, task_id, predictors) {
  task_df <- df |>
    select(any_of(c(config$target, predictors)))

  task <- TaskClassif$new(
    id = task_id,
    backend = as.data.table(task_df),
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
    regularized_logistic = set_params_if_present(
      lrn("classif.cv_glmnet", predict_type = "prob"),
      list(alpha = 1, nfolds = 3, type.measure = "auc", s = "lambda.min", standardize = TRUE)
    ),
    random_forest = set_params_if_present(
      lrn("classif.ranger", predict_type = "prob"),
      list(num.trees = 80, mtry.ratio = 0.35, min.node.size = 10, importance = "none", num.threads = 1, seed = config$seed)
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

make_split_map <- function(df) {
  df |>
    select(unique_id, source_dataset, hearing_loss) |>
    group_by(source_dataset, hearing_loss) |>
    group_modify(\(.x, .y) {
      set.seed(config$seed + if_else(.y$source_dataset[[1]] == "NHANES", 101L, 202L) + as.integer(.y$hearing_loss[[1]] == "Yes"))
      n_train <- floor(nrow(.x) * config$train_ratio)
      train_rows <- sample(seq_len(nrow(.x)), size = n_train)
      .x |>
        mutate(split = if_else(row_number() %in% train_rows, "train", "test"))
    }) |>
    ungroup() |>
    select(unique_id, split)
}

safe_train_predict <- function(learner, train_task, evaluation_task) {
  tryCatch(
    {
      fit <- learner$clone(deep = TRUE)
      fit$train(train_task)
      pred <- fit$predict(evaluation_task)
      list(ok = TRUE, pred = pred, error = NA_character_)
    },
    error = function(e) list(ok = FALSE, pred = NULL, error = conditionMessage(e))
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

probability_metrics <- function(truth, prob) {
  truth <- as.character(truth)
  truth01 <- as.integer(truth == "Yes")
  ok <- !is.na(truth01) & !is.na(prob)
  truth <- truth[ok]
  truth01 <- truth01[ok]
  prob <- prob[ok]
  prob_clamped <- clamp_prob(prob)
  lp <- qlogis(prob_clamped)

  fit <- tryCatch(
    glm(truth01 ~ lp, family = binomial()),
    error = function(e) NULL,
    warning = function(w) suppressWarnings(glm(truth01 ~ lp, family = binomial()))
  )

  tibble(
    n_evaluation = length(truth01),
    n_event = sum(truth01 == 1),
    observed_event_rate = mean(truth01 == 1),
    mean_predicted_risk = mean(prob),
    absolute_mean_risk_error = abs(mean(prob) - mean(truth01 == 1)),
    auc = safe_auc(truth, prob),
    brier = mean((truth01 - prob)^2),
    logloss = safe_logloss(truth, prob),
    calibration_intercept = if (!is.null(fit)) stats::coef(fit)[[1]] else NA_real_,
    calibration_slope = if (!is.null(fit)) stats::coef(fit)[[2]] else NA_real_
  )
}

prediction_to_table <- function(pred, meta) {
  tibble(
    row_id = seq_along(pred$truth),
    truth = as.character(pred$truth),
    prob_yes = pred$prob[, "Yes"]
  ) |>
    bind_cols(probability_metrics(as.character(pred$truth), pred$prob[, "Yes"])) |>
    mutate(
      analysis_id = meta$analysis_id,
      analysis_label_cn = meta$analysis_label_cn,
      feature_set_id = meta$feature_set_id,
      feature_set_label_cn = meta$feature_set_label_cn,
      feature_set_order = meta$feature_set_order,
      variant_id = meta$variant_id,
      variant_label_cn = meta$variant_label_cn,
      model_id = meta$model_id,
      model_label_cn = label_model(meta$model_id),
      train_dataset = meta$train_dataset,
      train_dataset_label = label_dataset(meta$train_dataset),
      target_dataset = meta$target_dataset,
      target_dataset_label = label_dataset(meta$target_dataset),
      validation_type = meta$validation_type,
      validation_type_label_cn = meta$validation_type_label_cn,
      n_predictors = meta$n_predictors,
      predictors = paste(meta$predictors, collapse = ";"),
      removed_high_risk_variables = paste(meta$removed_high_risk_variables, collapse = ";"),
      .before = 1
    )
}

run_one_spec <- function(train_df, eval_df, predictors, meta) {
  learner <- make_pipeline_learner(meta$model_id)
  train_task <- make_task(train_df, paste0("train_", meta$analysis_id), predictors)
  eval_task <- make_task(eval_df, paste0("eval_", meta$analysis_id), predictors)
  res <- safe_train_predict(learner, train_task, eval_task)

  status <- tibble(
    analysis_id = meta$analysis_id,
    feature_set_id = meta$feature_set_id,
    variant_id = meta$variant_id,
    model_id = meta$model_id,
    train_dataset = meta$train_dataset,
    target_dataset = meta$target_dataset,
    validation_type = meta$validation_type,
    n_train = nrow(train_df),
    n_evaluation = nrow(eval_df),
    n_predictors = length(predictors),
    status = if_else(res$ok, "ok", "failed"),
    error = res$error
  )

  if (!res$ok) {
    return(list(status = status, prediction = tibble()))
  }

  list(
    status = status,
    prediction = prediction_to_table(res$pred, meta)
  )
}

run_one_training_with_evaluations <- function(train_df, eval_scenarios, predictors, base_meta) {
  learner <- make_pipeline_learner(base_meta$model_id)
  train_task <- make_task(train_df, paste0("train_", base_meta$analysis_id_base), predictors)

  fit_res <- tryCatch(
    {
      fit <- learner$clone(deep = TRUE)
      fit$train(train_task)
      list(ok = TRUE, learner = fit, error = NA_character_)
    },
    error = function(e) list(ok = FALSE, learner = NULL, error = conditionMessage(e))
  )

  if (!fit_res$ok) {
    status <- tibble(
      analysis_id = paste0(base_meta$analysis_id_base, "__training_failed"),
      feature_set_id = base_meta$feature_set_id,
      variant_id = base_meta$variant_id,
      model_id = base_meta$model_id,
      train_dataset = base_meta$train_dataset,
      target_dataset = NA_character_,
      validation_type = NA_character_,
      n_train = nrow(train_df),
      n_evaluation = NA_integer_,
      n_predictors = length(predictors),
      status = "failed",
      error = fit_res$error
    )
    return(list(status = status, prediction = tibble()))
  }

  status_rows <- list()
  prediction_rows <- list()

  for (validation_type in names(eval_scenarios)) {
    scenario <- eval_scenarios[[validation_type]]
    eval_task <- make_task(scenario$eval_df, paste0("eval_", base_meta$analysis_id_base, "_", validation_type), predictors)
    pred_res <- tryCatch(
      {
        pred <- fit_res$learner$predict(eval_task)
        list(ok = TRUE, pred = pred, error = NA_character_)
      },
      error = function(e) list(ok = FALSE, pred = NULL, error = conditionMessage(e))
    )

    analysis_id <- paste(
      base_meta$feature_set_id, base_meta$variant_id, base_meta$model_id,
      base_meta$train_dataset, scenario$target_dataset, validation_type,
      sep = "__"
    )

    status_rows[[length(status_rows) + 1L]] <- tibble(
      analysis_id = analysis_id,
      feature_set_id = base_meta$feature_set_id,
      variant_id = base_meta$variant_id,
      model_id = base_meta$model_id,
      train_dataset = base_meta$train_dataset,
      target_dataset = scenario$target_dataset,
      validation_type = validation_type,
      n_train = nrow(train_df),
      n_evaluation = nrow(scenario$eval_df),
      n_predictors = length(predictors),
      status = if_else(pred_res$ok, "ok", "failed"),
      error = pred_res$error
    )

    if (pred_res$ok) {
      meta <- modifyList(
        base_meta,
        list(
          analysis_id = analysis_id,
          analysis_label_cn = paste0(
            base_meta$feature_set_label_cn, " | ", base_meta$variant_label_cn,
            " | ", label_model(base_meta$model_id), " | ",
            label_dataset(base_meta$train_dataset), " → ", label_dataset(scenario$target_dataset)
          ),
          target_dataset = scenario$target_dataset,
          validation_type = validation_type,
          validation_type_label_cn = scenario$validation_type_label_cn
        )
      )
      prediction_rows[[length(prediction_rows) + 1L]] <- prediction_to_table(pred_res$pred, meta)
    }
  }

  list(status = bind_rows(status_rows), prediction = bind_rows(prediction_rows))
}

build_specs <- function(missing_indicator_vars, high_risk_vars) {
  variants <- tibble(
    variant_id = c("original", "remove_high_transfer_risk"),
    variant_label_cn = c("原始变量集", "移除高迁移风险变量")
  )

  rows <- list()
  for (i in seq_len(nrow(feature_set_specs))) {
    fs <- feature_set_specs[i, ]
    for (j in seq_len(nrow(variants))) {
      variant <- variants[j, ]
      feature_set_id <- fs$feature_set_id[[1]]
      feature_set_label_cn <- fs$feature_set_label_cn[[1]]
      feature_set_order <- fs$feature_set_order[[1]]
      domains <- unlist(fs$domains[[1]], use.names = FALSE)
      variant_id <- variant$variant_id[[1]]
      variant_label_cn <- variant$variant_label_cn[[1]]
      removed_vars <- if (variant_id == "remove_high_transfer_risk") high_risk_vars else character()
      predictors <- get_feature_set_predictors(fs, missing_indicator_vars, removed_vars)
      predictor_count <- length(predictors)
      for (model_id in config$model_ids) {
        rows[[length(rows) + 1L]] <- tibble(
          feature_set_id = feature_set_id,
          feature_set_label_cn = feature_set_label_cn,
          domains = list(domains),
          feature_set_order = feature_set_order,
          variant_id = variant_id,
          variant_label_cn = variant_label_cn,
          model_id = model_id,
          n_predictors = predictor_count,
          removed_high_risk_variables = list(removed_vars),
          predictors = list(predictors)
        )
      }
    }
  }

  bind_rows(rows) |>
    filter(n_predictors >= 2)
}

build_method_note <- function(high_risk_vars) {
  tibble(
    item = c(
      "分析目的",
      "变量域增量",
      "迁移稳健性消融",
      "模型设置",
      "高迁移风险变量"
    ),
    content = c(
      "本步骤比较共享变量在逐步加入变量域时的内部测试表现与跨队列外部验证表现，用于判断哪些变量域提升内部预测，哪些变量域可能降低跨队列迁移性。",
      "变量域顺序为：人口学、生活方式、自评/心理、心代谢、共病负担、医疗/社会经济、功能状态。每一步输出 AUC、Brier、logloss、校准截距和校准斜率。",
      "消融版本移除第 16 步识别的高迁移风险变量，再重复相同建模流程。若内部 AUC 下降但外部 AUC 更稳，说明这些变量存在内部预测收益与跨队列迁移风险之间的权衡。",
      "为控制运行时间，本步骤默认使用 mlr3 体系中的正则化 Logistic 作为变量域消融模型，不做调参，不替代第 09-11 步的主模型训练。脚本中保留随机森林 learner 定义，如需非线性消融可在 config$model_ids 中追加 random_forest 后重跑。",
      paste(high_risk_vars, collapse = "；")
    )
  )
}

summarise_performance <- function(prediction_tbl) {
  prediction_tbl |>
    distinct(
      analysis_id, analysis_label_cn, feature_set_id, feature_set_label_cn,
      feature_set_order, variant_id, variant_label_cn, model_id, model_label_cn,
      train_dataset, train_dataset_label, target_dataset, target_dataset_label,
      validation_type, validation_type_label_cn, n_predictors, predictors,
      removed_high_risk_variables, n_evaluation, n_event, observed_event_rate,
      mean_predicted_risk, absolute_mean_risk_error, auc, brier, logloss,
      calibration_intercept, calibration_slope
    ) |>
    arrange(validation_type, train_dataset, target_dataset, variant_id, model_id, feature_set_order)
}

make_delta_table <- function(performance_tbl) {
  performance_tbl |>
    select(
      feature_set_id, feature_set_label_cn, feature_set_order, model_id, model_label_cn,
      train_dataset, target_dataset, validation_type, variant_id, auc, brier, logloss
    ) |>
    pivot_wider(
      names_from = variant_id,
      values_from = c(auc, brier, logloss),
      names_sep = "__"
    ) |>
    mutate(
      auc_delta_remove_vs_original = auc__remove_high_transfer_risk - auc__original,
      brier_delta_remove_vs_original = brier__remove_high_transfer_risk - brier__original,
      logloss_delta_remove_vs_original = logloss__remove_high_transfer_risk - logloss__original
    ) |>
    arrange(validation_type, train_dataset, target_dataset, model_id, feature_set_order)
}

make_best_summary <- function(performance_tbl) {
  performance_tbl |>
    group_by(validation_type, train_dataset, target_dataset, variant_id) |>
    slice_max(auc, n = 1, with_ties = FALSE) |>
    ungroup() |>
    arrange(validation_type, train_dataset, target_dataset, variant_id)
}

plot_incremental_auc <- function(performance_tbl) {
  plot_df <- performance_tbl |>
    filter(model_id == "regularized_logistic") |>
    mutate(
      direction = if_else(
        train_dataset == target_dataset,
        paste0(train_dataset_label, " 内部测试"),
        paste0(train_dataset_label, " → ", target_dataset_label)
      ),
      feature_set_label_cn = fct_reorder(feature_set_label_cn, feature_set_order)
    )

  p <- ggplot(plot_df, aes(x = feature_set_label_cn, y = auc, group = variant_label_cn, color = variant_label_cn)) +
    geom_line(linewidth = 0.8) +
    geom_point(size = 2.4) +
    facet_wrap(~direction, ncol = 2) +
    coord_cartesian(ylim = c(0.45, 0.78)) +
    labs(
      title = "变量域增量建模的 AUC 变化",
      subtitle = "正则化 Logistic；比较原始变量集与移除高迁移风险变量版本",
      x = NULL,
      y = "AUC",
      color = "变量集版本"
    ) +
    theme_minimal(base_size = 13) +
    theme(
      plot.title = element_text(face = "bold", size = 16),
      axis.text.x = element_text(angle = 35, hjust = 1),
      legend.position = "bottom",
      panel.grid.minor = element_blank()
    )

  ggsave(file.path(PLOT_DIR, "incremental_feature_domain_auc.png"), p, width = 12, height = 7.2, dpi = 320)
  invisible(p)
}

plot_removal_delta <- function(delta_tbl) {
  plot_df <- delta_tbl |>
    filter(model_id == "regularized_logistic") |>
    mutate(
      direction = if_else(
        train_dataset == target_dataset,
        paste0(label_dataset(train_dataset), " 内部测试"),
        paste0(label_dataset(train_dataset), " → ", label_dataset(target_dataset))
      ),
      feature_set_label_cn = fct_reorder(feature_set_label_cn, feature_set_order)
    )

  p <- ggplot(plot_df, aes(x = feature_set_label_cn, y = auc_delta_remove_vs_original, fill = validation_type)) +
    geom_hline(yintercept = 0, color = "grey45", linewidth = 0.4) +
    geom_col(width = 0.68, color = "grey25", linewidth = 0.2) +
    facet_wrap(~direction, ncol = 2) +
    scale_fill_manual(values = c(internal_test = "#3a7ca5", external = "#b23a2e"), guide = "none") +
    labs(
      title = "移除高迁移风险变量后的 AUC 变化",
      subtitle = "正值表示移除后 AUC 更高；负值表示这些变量对该场景有预测收益",
      x = NULL,
      y = "AUC 变化（移除版 - 原始版）"
    ) +
    theme_minimal(base_size = 13) +
    theme(
      plot.title = element_text(face = "bold", size = 16),
      axis.text.x = element_text(angle = 35, hjust = 1),
      panel.grid.minor = element_blank()
    )

  ggsave(file.path(PLOT_DIR, "remove_high_risk_auc_delta.png"), p, width = 12, height = 7.2, dpi = 320)
  invisible(p)
}

plot_internal_external_tradeoff <- function(performance_tbl) {
  plot_df <- performance_tbl |>
    filter(variant_id == "original") |>
    select(feature_set_id, feature_set_label_cn, feature_set_order, model_id, model_label_cn, train_dataset, target_dataset, validation_type, auc) |>
    mutate(direction_key = paste(train_dataset, target_dataset, sep = "_to_")) |>
    pivot_wider(
      id_cols = c(feature_set_id, feature_set_label_cn, feature_set_order, model_id, model_label_cn, train_dataset),
      names_from = validation_type,
      values_from = auc
    ) |>
    filter(!is.na(internal_test), !is.na(external)) |>
    mutate(
      direction = if_else(train_dataset == "CHARLS", "CHARLS 内部收益 vs 迁移到 NHANES", "NHANES 内部收益 vs 迁移到 CHARLS"),
      feature_set_label_cn = fct_reorder(feature_set_label_cn, feature_set_order)
    )

  p <- ggplot(plot_df, aes(x = internal_test, y = external, color = model_label_cn, label = feature_set_label_cn)) +
    geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "grey60") +
    geom_path(aes(group = model_label_cn), linewidth = 0.7, alpha = 0.75) +
    geom_point(size = 2.7) +
    geom_text(size = 3.2, check_overlap = TRUE, vjust = -0.7, show.legend = FALSE) +
    facet_wrap(~direction) +
    labs(
      title = "内部预测收益与跨队列迁移表现的权衡",
      subtitle = "点越靠右表示内部表现越好；点越靠上表示跨队列迁移越好",
      x = "内部测试 AUC",
      y = "跨队列外部验证 AUC",
      color = "模型"
    ) +
    theme_minimal(base_size = 13) +
    theme(
      plot.title = element_text(face = "bold", size = 16),
      legend.position = "bottom",
      panel.grid.minor = element_blank()
    )

  ggsave(file.path(PLOT_DIR, "internal_external_auc_tradeoff.png"), p, width = 11, height = 6.4, dpi = 320)
  invisible(p)
}

main <- function() {
  source_df <- read_required(config$derived_analysis_path)
  prepared <- prepare_shared_dataset(source_df)
  split_map <- make_split_map(prepared$data)
  analysis_df <- prepared$data |>
    left_join(split_map, by = "unique_id")

  high_risk_vars <- if (file.exists(config$high_transferability_risk_path)) {
    read_required(config$high_transferability_risk_path) |>
      filter(risk_level == "高迁移风险") |>
      pull(variable) |>
      unique()
  } else {
    character()
  }

  specs <- build_specs(prepared$missing_indicator_vars, high_risk_vars)
  write_csv(
    specs |>
      transmute(
        feature_set_id, feature_set_label_cn, feature_set_order, variant_id,
        variant_label_cn, model_id, model_label_cn = map_chr(model_id, label_model),
        n_predictors, predictors = map_chr(predictors, \(x) paste(x, collapse = ";")),
        removed_high_risk_variables = map_chr(removed_high_risk_variables, \(x) paste(x, collapse = ";"))
      ),
    file.path(TABLE_DIR, "feature_domain_ablation_specs.csv")
  )
  write_csv(build_method_note(high_risk_vars), file.path(TABLE_DIR, "feature_domain_transferability_method_note.csv"))

  dataset_parts <- list(
    CHARLS = analysis_df |> filter(source_dataset == "CHARLS"),
    NHANES = analysis_df |> filter(source_dataset == "NHANES")
  )

  results <- list()
  status_rows <- list()
  prediction_rows <- list()

  spec_index <- 0L
  for (i in seq_len(nrow(specs))) {
    spec <- specs[i, ]
    predictors <- spec$predictors[[1]]
    removed_vars <- spec$removed_high_risk_variables[[1]]

    for (train_dataset in names(dataset_parts)) {
      spec_index <- spec_index + 1L
      train_all <- dataset_parts[[train_dataset]]
      train_df <- train_all |> filter(split == "train")
      internal_eval_df <- train_all |> filter(split == "test")
      target_dataset <- setdiff(names(dataset_parts), train_dataset)[[1]]
      external_eval_df <- dataset_parts[[target_dataset]]

      eval_scenarios <- list(
        internal_test = list(
          eval_df = internal_eval_df,
          target_dataset = train_dataset,
          validation_type_label_cn = "内部测试集"
        ),
        external = list(
          eval_df = external_eval_df,
          target_dataset = target_dataset,
          validation_type_label_cn = "跨队列外部验证"
        )
      )

      base_meta <- list(
        analysis_id_base = paste(
          spec$feature_set_id, spec$variant_id, spec$model_id,
          train_dataset,
          sep = "__"
        ),
        feature_set_id = spec$feature_set_id,
        feature_set_label_cn = spec$feature_set_label_cn,
        feature_set_order = spec$feature_set_order,
        variant_id = spec$variant_id,
        variant_label_cn = spec$variant_label_cn,
        model_id = spec$model_id,
        train_dataset = train_dataset,
        n_predictors = length(predictors),
        predictors = predictors,
        removed_high_risk_variables = removed_vars
      )

      message(sprintf(
        "[%03d/%03d] %s | %s | %s | train=%s",
        spec_index, nrow(specs) * 2L,
        spec$feature_set_id, spec$variant_id, spec$model_id,
        train_dataset
      ))

      res <- run_one_training_with_evaluations(train_df, eval_scenarios, predictors, base_meta)
      status_rows[[length(status_rows) + 1L]] <- res$status
      prediction_rows[[length(prediction_rows) + 1L]] <- res$prediction
    }
  }

  status_tbl <- bind_rows(status_rows)
  prediction_tbl <- bind_rows(prediction_rows)
  write_csv(status_tbl, file.path(TABLE_DIR, "feature_domain_transferability_status.csv"))
  if (nrow(prediction_tbl) == 0L) {
    stop("All model runs failed. See table/feature_domain_transferability_status.csv for errors.")
  }
  performance_tbl <- summarise_performance(prediction_tbl)
  delta_tbl <- make_delta_table(performance_tbl)
  best_tbl <- make_best_summary(performance_tbl)

  write_csv(
    analysis_df |> select(any_of(c("unique_id", "source_dataset", "split", config$target, shared_predictors))),
    file.path(CLEAN_DIR, "feature_domain_transferability_dataset.csv")
  )
  write_csv(performance_tbl, file.path(TABLE_DIR, "feature_domain_transferability_performance.csv"))
  write_csv(delta_tbl, file.path(TABLE_DIR, "remove_high_risk_ablation_delta.csv"))
  write_csv(best_tbl, file.path(TABLE_DIR, "feature_domain_transferability_best_models.csv"))

  plot_incremental_auc(performance_tbl)
  plot_removal_delta(delta_tbl)
  plot_internal_external_tradeoff(performance_tbl)

  message("Feature-domain transferability ablation completed.")
  message("Successful model runs: ", sum(status_tbl$status == "ok", na.rm = TRUE), "/", nrow(status_tbl))
  message("Output: ", normalizePath(WORK_DIR, winslash = "/", mustWork = TRUE))
}

main()
