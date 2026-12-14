suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(tidyr)
  library(stringr)
  library(purrr)
  library(tibble)
  library(ggplot2)
  library(survey)
  library(data.table)
  library(mlr3)
  library(mlr3learners)
  library(mlr3pipelines)
  library(pROC)
})

options(survey.lonely.psu = "adjust")

find_project_root <- function() {
  cwd <- normalizePath(getwd(), winslash = "/", mustWork = FALSE)
  if (basename(cwd) == "13.敏感性分析") {
    return(dirname(cwd))
  }
  cwd
}

PROJECT_ROOT <- find_project_root()
source(file.path(PROJECT_ROOT, "00_plot_style.R"))
WORK_DIR <- file.path(PROJECT_ROOT, "13.敏感性分析")
CLEAN_DIR <- file.path(WORK_DIR, "clean")
TABLE_DIR <- file.path(WORK_DIR, "table")
PLOT_DIR <- file.path(WORK_DIR, "plot")

dir.create(CLEAN_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(TABLE_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(PLOT_DIR, recursive = TRUE, showWarnings = FALSE)

config <- list(
  derived_analysis_path = file.path(PROJECT_ROOT, "05.派生指标构建", "clean", "hearing_derived_analysis.csv"),
  charls_main_perf_path = file.path(PROJECT_ROOT, "09.CHARLS机器学习建模", "table", "charls_ml_performance_test.csv"),
  nhanes_main_perf_path = file.path(PROJECT_ROOT, "10.NHANES机器学习建模", "table", "nhanes_ml_performance_test.csv"),
  seed = 20260427L,
  train_ratio = 0.70,
  target = "hearing_loss"
)

set.seed(config$seed)
if (requireNamespace("lgr", quietly = TRUE)) {
  lgr::get_logger("mlr3")$set_threshold("warn")
}

outcome_dictionary <- tribble(
  ~outcome_id, ~source_variable, ~outcome_label_cn,
  "main", "hearing_loss_self_main", "自评听力损失主结局",
  "strict", "hearing_loss_self_strict", "自评听力损失严格结局"
)

raw_predictors <- c(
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
  "xgboost", "XGBoost"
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

fmt_p <- function(p) {
  case_when(
    is.na(p) ~ NA_character_,
    p < 0.001 ~ "<0.001",
    TRUE ~ sprintf("%.3f", p)
  )
}

read_required <- function(path) {
  if (!file.exists(path)) {
    stop(sprintf("Input not found: %s", path))
  }
  readr::read_csv(path, show_col_types = FALSE, progress = FALSE)
}

nhanes_weight_year_fraction <- function(source_wave) {
  case_when(
    source_wave == "2015-2016" ~ 2 / 5.2,
    source_wave == "2017-March 2020 pre-pandemic" ~ 3.2 / 5.2,
    TRUE ~ NA_real_
  )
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
      )
    )
}

make_nhanes_design <- function(df) {
  nhanes_df <- df |>
    filter(
      source_dataset == "NHANES",
      !is.na(nhanes_weight_mec_5_2yr),
      nhanes_weight_mec_5_2yr > 0,
      !is.na(strata),
      !is.na(psu)
    ) |>
    mutate(strata = as.factor(strata), psu = as.factor(psu))

  survey::svydesign(
    ids = ~psu,
    strata = ~strata,
    weights = ~nhanes_weight_mec_5_2yr,
    nest = TRUE,
    data = nhanes_df
  )
}

weighted_prevalence <- function(design, outcome_var) {
  res <- survey::svymean(stats::as.formula(paste0("~", outcome_var)), design, na.rm = TRUE)
  estimate <- as.numeric(stats::coef(res)[[1]])
  se <- as.numeric(survey::SE(res)[[1]])
  tibble(
    n_unweighted = nrow(design$variables),
    n_event_unweighted = sum(design$variables[[outcome_var]] == 1, na.rm = TRUE),
    prevalence = estimate,
    se = se,
    ci_lower = pmax(0, estimate - 1.96 * se),
    ci_upper = pmin(1, estimate + 1.96 * se),
    estimate_method = "survey_weighted_mec_5_2yr"
  )
}

unweighted_prevalence <- function(df, outcome_var) {
  tmp <- df |> filter(!is.na(.data[[outcome_var]]))
  p <- mean(tmp[[outcome_var]] == 1)
  se <- sqrt(p * (1 - p) / nrow(tmp))
  tibble(
    n_unweighted = nrow(tmp),
    n_event_unweighted = sum(tmp[[outcome_var]] == 1),
    prevalence = p,
    se = se,
    ci_lower = pmax(0, p - 1.96 * se),
    ci_upper = pmin(1, p + 1.96 * se),
    estimate_method = "unweighted"
  )
}

build_prevalence_sensitivity <- function(df) {
  nhanes_design <- make_nhanes_design(df)

  map_dfr(seq_len(nrow(outcome_dictionary)), function(i) {
    outcome_id <- outcome_dictionary$outcome_id[[i]]
    outcome_var <- outcome_dictionary$source_variable[[i]]
    outcome_label <- outcome_dictionary$outcome_label_cn[[i]]

    bind_rows(
      unweighted_prevalence(df |> filter(source_dataset == "CHARLS"), outcome_var) |>
        mutate(source_dataset = "CHARLS", source_dataset_label = label_dataset("CHARLS")),
      weighted_prevalence(nhanes_design, outcome_var) |>
        mutate(source_dataset = "NHANES", source_dataset_label = label_dataset("NHANES"))
    ) |>
      mutate(
        outcome_id = outcome_id,
        outcome_variable = outcome_var,
        outcome_label_cn = outcome_label,
        prevalence_pct = round(prevalence * 100, 2),
        ci_lower_pct = round(ci_lower * 100, 2),
        ci_upper_pct = round(ci_upper * 100, 2),
        .before = 1
      )
  })
}

prepare_regression_data <- function(df, dataset_name, outcome_var) {
  df |>
    filter(source_dataset == dataset_name) |>
    mutate(
      outcome = .data[[outcome_var]],
      whtr_0_1 = whtr * 10,
      sex = factor(as.character(sex), levels = c("Female", "Male")),
      education_group = factor(as.character(education_group), levels = c("低", "中", "高")),
      smoking = factor(as.character(smoking), levels = c("从不吸烟", "既往吸烟", "当前吸烟")),
      self_rated_health = factor(as.character(self_rated_health), levels = c("Excellent", "Very good", "Good", "Fair", "Poor")),
      strata = as.factor(strata),
      psu = as.factor(psu)
    ) |>
    filter(
      !is.na(outcome),
      outcome %in% c(0, 1),
      !is.na(age),
      !is.na(whtr_0_1),
      !is.na(sex),
      !is.na(education_group),
      !is.na(smoking),
      !is.na(self_rated_health),
      !is.na(hypertension_enhanced),
      !is.na(diabetes_enhanced),
      !is.na(comorbidity_count),
      !is.na(healthcare_use_count)
    ) |>
    filter(
      dataset_name == "CHARLS" |
        (
          !is.na(nhanes_weight_mec_5_2yr) &
            nhanes_weight_mec_5_2yr > 0 &
            !is.na(strata) &
            !is.na(psu)
        )
    )
}

fit_whtr_sensitivity <- function(df, dataset_name, outcome_id, outcome_var) {
  model_df <- prepare_regression_data(df, dataset_name, outcome_var)
  formula <- outcome ~ whtr_0_1 + age + sex + education_group + smoking +
    self_rated_health + hypertension_enhanced + diabetes_enhanced +
    comorbidity_count + healthcare_use_count

  model <- if (dataset_name == "CHARLS") {
    glm(formula, data = model_df, family = binomial())
  } else {
    design <- survey::svydesign(
      ids = ~psu,
      strata = ~strata,
      weights = ~nhanes_weight_mec_5_2yr,
      nest = TRUE,
      data = model_df
    )
    survey::svyglm(formula, design = design, family = quasibinomial())
  }

  beta <- stats::coef(model)[["whtr_0_1"]]
  se <- sqrt(stats::vcov(model)["whtr_0_1", "whtr_0_1"])
  p <- summary(model)$coefficients["whtr_0_1", ncol(summary(model)$coefficients)]

  tibble(
    source_dataset = dataset_name,
    source_dataset_label = label_dataset(dataset_name),
    outcome_id = outcome_id,
    outcome_variable = outcome_var,
    outcome_label_cn = outcome_dictionary$outcome_label_cn[outcome_dictionary$outcome_id == outcome_id][[1]],
    estimate_method = if_else(dataset_name == "CHARLS", "unweighted_logistic", "survey_weighted_logistic_mec_5_2yr"),
    n_model = nrow(model_df),
    n_event = sum(model_df$outcome == 1, na.rm = TRUE),
    whtr_or_per_0_1 = exp(beta),
    ci_lower = exp(beta - 1.96 * se),
    ci_upper = exp(beta + 1.96 * se),
    p_value = p,
    p_value_fmt = fmt_p(p)
  )
}

build_whtr_sensitivity <- function(df) {
  crossing(
    dataset_name = c("CHARLS", "NHANES"),
    outcome_id = outcome_dictionary$outcome_id
  ) |>
    mutate(outcome_var = outcome_dictionary$source_variable[match(outcome_id, outcome_dictionary$outcome_id)]) |>
    pmap_dfr(\(dataset_name, outcome_id, outcome_var) {
      fit_whtr_sensitivity(df, dataset_name, outcome_id, outcome_var)
    })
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

prepare_ml_dataset <- function(df, dataset_name, outcome_var) {
  analysis_df <- df |>
    filter(source_dataset == dataset_name) |>
    filter(!is.na(.data[[outcome_var]]), .data[[outcome_var]] %in% c(0, 1)) |>
    select(any_of(c("unique_id", outcome_var, raw_predictors))) |>
    recode_factor_values() |>
    mutate(
      hearing_loss = factor(if_else(.data[[outcome_var]] == 1, "Yes", "No"), levels = c("No", "Yes"))
    )

  missing_rates <- analysis_df |>
    summarise(across(all_of(intersect(raw_predictors, names(analysis_df))), \(x) mean(is.na(x)))) |>
    pivot_longer(everything(), names_to = "variable", values_to = "missing_rate")

  missing_indicator_vars <- missing_rates |>
    filter(missing_rate >= 0.05) |>
    pull(variable)

  for (var in missing_indicator_vars) {
    analysis_df[[paste0(var, "_missing")]] <- as.numeric(is.na(analysis_df[[var]]))
  }

  present_categorical <- intersect(categorical_predictors, names(analysis_df))

  analysis_df <- analysis_df |>
    mutate(across(all_of(present_categorical), \(x) factor(x))) |>
    mutate(across(ends_with("_missing"), as.numeric))

  predictors <- c(intersect(raw_predictors, names(analysis_df)), paste0(missing_indicator_vars, "_missing"))

  list(
    data = analysis_df |> select(any_of(c("unique_id", config$target, predictors))),
    predictors = predictors,
    missing_summary = missing_rates |>
      mutate(
        source_dataset = dataset_name,
        source_dataset_label = label_dataset(dataset_name),
        outcome_variable = outcome_var,
        label_cn = map_chr(variable, label_predictor),
        missing_pct = round(missing_rate * 100, 2),
        missing_indicator_created = variable %in% missing_indicator_vars
      )
  )
}

make_task <- function(df, task_id) {
  task <- TaskClassif$new(
    id = task_id,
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
    xgboost = set_params_if_present(
      lrn("classif.xgboost", predict_type = "prob"),
      list(
        nrounds = 60, eta = 0.05, max_depth = 3, min_child_weight = 5,
        subsample = 0.85, colsample_bytree = 0.85, eval_metric = "auc",
        nthread = 1, verbose = 0, verbosity = 0, seed = config$seed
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
  tibble(
    observed_event_rate = mean(truth),
    mean_predicted_risk = mean(prob),
    brier = mean((truth - prob)^2)
  )
}

safe_train_test <- function(task, model_id) {
  split <- partition(task, ratio = config$train_ratio)
  learner <- make_pipeline_learner(model_id)

  tryCatch(
    {
      fit <- learner$clone(deep = TRUE)
      fit$train(task, row_ids = split$train)
      pred <- fit$predict(task, row_ids = split$test)
      list(ok = TRUE, pred = pred, train_rows = length(split$train), test_rows = length(split$test), error = NA_character_)
    },
    error = function(e) list(ok = FALSE, pred = NULL, train_rows = length(split$train), test_rows = length(split$test), error = conditionMessage(e))
  )
}

run_strict_ml_sensitivity <- function(df) {
  datasets <- c("CHARLS", "NHANES")
  model_ids <- learner_dictionary$model_id
  perf_rows <- list()
  status_rows <- list()
  prediction_rows <- list()
  missing_rows <- list()

  for (dataset_name in datasets) {
    prepared <- prepare_ml_dataset(df, dataset_name, "hearing_loss_self_strict")
    task <- make_task(prepared$data, paste0(tolower(dataset_name), "_strict"))
    missing_rows[[dataset_name]] <- prepared$missing_summary
    write_csv(prepared$data, file.path(CLEAN_DIR, paste0(tolower(dataset_name), "_strict_ml_dataset.csv")))

    for (model_id in model_ids) {
      message("Sensitivity ML strict outcome: ", dataset_name, " | ", model_id)
      model_label <- label_model(model_id)
      res <- safe_train_test(task, model_id)

      status_rows[[paste(dataset_name, model_id, sep = "_")]] <- tibble(
        source_dataset = dataset_name,
        source_dataset_label = label_dataset(dataset_name),
        outcome_id = "strict",
        outcome_label_cn = "自评听力损失严格结局",
        model_id = model_id,
        model_label_cn = model_label,
        status = if_else(res$ok, "ok", "failed"),
        error = res$error,
        train_rows = res$train_rows,
        test_rows = res$test_rows
      )

      if (isTRUE(res$ok)) {
        perf_rows[[paste(dataset_name, model_id, sep = "_")]] <- scores_to_tibble(res$pred) |>
          mutate(
            source_dataset = dataset_name,
            source_dataset_label = label_dataset(dataset_name),
            outcome_id = "strict",
            outcome_label_cn = "自评听力损失严格结局",
            model_id = .env$model_id,
            model_label_cn = .env$model_label,
            train_rows = res$train_rows,
            test_rows = res$test_rows,
            .before = 1
          ) |>
          bind_cols(calibration_metrics(res$pred))

        prediction_rows[[paste(dataset_name, model_id, sep = "_")]] <- tibble(
          source_dataset = dataset_name,
          source_dataset_label = label_dataset(dataset_name),
          outcome_id = "strict",
          model_id = .env$model_id,
          model_label_cn = .env$model_label,
          row_id = res$pred$row_ids,
          truth = as.character(res$pred$truth),
          response = as.character(res$pred$response),
          prob_No = res$pred$prob[, "No"],
          prob_Yes = res$pred$prob[, "Yes"]
        )
      }
    }
  }

  list(
    performance = bind_rows(perf_rows),
    status = bind_rows(status_rows),
    predictions = bind_rows(prediction_rows),
    missing = bind_rows(missing_rows)
  )
}

read_main_ml_auc <- function() {
  bind_rows(
    read_required(config$charls_main_perf_path) |>
      mutate(source_dataset = "CHARLS", source_dataset_label = label_dataset("CHARLS")),
    read_required(config$nhanes_main_perf_path) |>
      mutate(source_dataset = "NHANES", source_dataset_label = label_dataset("NHANES"))
  ) |>
    filter(measure == "classif.auc", model_id %in% learner_dictionary$model_id) |>
    transmute(
      source_dataset,
      source_dataset_label,
      outcome_id = "main",
      outcome_label_cn = "自评听力损失主结局",
      model_id,
      model_label_cn,
      measure,
      value
    )
}

build_method_note <- function() {
  tribble(
    ~item, ~note,
    "结局敏感性", "将主自评听力损失结局替换为严格自评结局，比较患病率、WHtR 关联和机器学习 AUC 是否一致。",
    "患病率估计", "CHARLS 使用未加权估计；NHANES 使用 strata、psu 和 5.2 年 MEC 权重。",
    "WHtR 模型", "Logistic 模型调整年龄、性别、教育、吸烟、高血压和糖尿病；NHANES 使用复杂抽样加权 logistic。",
    "机器学习", "严格结局下使用 mlr3 pipeline：中位数/众数插补、类别编码、去除常量变量；模型为基线、正则化 Logistic 和 XGBoost。",
    "解释边界", "严格结局事件率明显低于主结局，尤其 CHARLS。因此严格结局模型更强调中重度听力问题，不能与主结局直接等同。"
  )
}

plot_prevalence_sensitivity <- function(tbl) {
  p <- ggplot(
    tbl,
    aes(x = outcome_label_cn, y = prevalence_pct, fill = source_dataset_label)
  ) +
    geom_col(position = position_dodge(width = 0.72), width = 0.64, color = "grey25", linewidth = 0.2) +
    geom_errorbar(
      aes(ymin = ci_lower_pct, ymax = ci_upper_pct),
      position = position_dodge(width = 0.72),
      width = 0.15
    ) +
    geom_text(
      aes(label = sprintf("%.1f%%", prevalence_pct)),
      position = position_dodge(width = 0.72),
      vjust = -0.45,
      size = 3.4
    ) +
    scale_fill_manual(values = c("CHARLS（中国）" = "#4169A8", "NHANES（美国）" = "#D77A30")) +
    labs(
      x = NULL,
      y = "患病率（%）",
      fill = NULL,
      title = "自评听力损失结局定义敏感性",
      subtitle = "主结局 vs 严格结局"
    ) +
    theme_minimal(base_family = "Microsoft YaHei") +
    theme(plot.title = element_text(face = "bold"), legend.position = "top")

  ggsave(file.path(PLOT_DIR, "sensitivity_outcome_prevalence.png"), p, width = 8.6, height = 5.2, dpi = 320)
  invisible(p)
}

plot_whtr_sensitivity <- function(tbl) {
  p <- ggplot(
    tbl,
    aes(x = outcome_label_cn, y = whtr_or_per_0_1, color = source_dataset_label, group = source_dataset_label)
  ) +
    geom_hline(yintercept = 1, linetype = "dashed", color = "grey45") +
    geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper), width = 0.12, position = position_dodge(width = 0.4)) +
    geom_point(size = 2.5, position = position_dodge(width = 0.4)) +
    scale_color_manual(values = c("CHARLS（中国）" = "#4169A8", "NHANES（美国）" = "#D77A30")) +
    labs(
      x = NULL,
      y = "WHtR 每增加 0.10 的 OR",
      color = NULL,
      title = "WHtR 关联的结局定义敏感性",
      subtitle = "调整年龄、性别、教育、吸烟、高血压和糖尿病"
    ) +
    theme_minimal(base_family = "Microsoft YaHei") +
    theme(plot.title = element_text(face = "bold"), legend.position = "top")

  ggsave(file.path(PLOT_DIR, "sensitivity_whtr_or_compare.png"), p, width = 8.8, height = 5.2, dpi = 320)
  invisible(p)
}

plot_ml_auc_strict <- function(tbl) {
  plot_df <- tbl |>
    filter(measure == "classif.auc") |>
    mutate(model_label_cn = factor(model_label_cn, levels = learner_dictionary$model_label_cn))

  p <- ggplot(plot_df, aes(x = model_label_cn, y = value, fill = source_dataset_label)) +
    geom_col(position = position_dodge(width = 0.72), width = 0.64, color = "grey25", linewidth = 0.2) +
    geom_text(
      aes(label = sprintf("%.3f", value)),
      position = position_dodge(width = 0.72),
      vjust = -0.35,
      size = 3.2
    ) +
    coord_cartesian(ylim = c(0, min(1, max(plot_df$value, na.rm = TRUE) * 1.13))) +
    scale_fill_manual(values = c("CHARLS（中国）" = "#4169A8", "NHANES（美国）" = "#D77A30")) +
    labs(
      x = NULL,
      y = "测试集 AUC",
      fill = NULL,
      title = "严格自评结局下的 mlr3 机器学习敏感性",
      subtitle = "轻量模型：基线、正则化 Logistic、XGBoost"
    ) +
    theme_minimal(base_family = "Microsoft YaHei") +
    theme(
      plot.title = element_text(face = "bold"),
      axis.text.x = element_text(angle = 20, hjust = 1),
      legend.position = "top"
    )

  ggsave(file.path(PLOT_DIR, "sensitivity_strict_ml_auc.png"), p, width = 8.8, height = 5.5, dpi = 320)
  invisible(p)
}

plot_main_vs_strict_auc <- function(tbl) {
  plot_df <- tbl |>
    filter(measure == "classif.auc") |>
    mutate(
      model_label_cn = factor(model_label_cn, levels = learner_dictionary$model_label_cn),
      outcome_label_cn = factor(outcome_label_cn, levels = c("自评听力损失主结局", "自评听力损失严格结局"))
    )

  p <- ggplot(plot_df, aes(x = model_label_cn, y = value, fill = outcome_label_cn)) +
    geom_col(position = position_dodge(width = 0.72), width = 0.64, color = "grey25", linewidth = 0.2) +
    facet_wrap(~source_dataset_label) +
    coord_cartesian(ylim = c(0, min(1, max(plot_df$value, na.rm = TRUE) * 1.12))) +
    labs(
      x = NULL,
      y = "测试集 AUC",
      fill = NULL,
      title = "主结局与严格结局的模型 AUC 对照",
      subtitle = "仅展示两类结局均运行的轻量 mlr3 模型"
    ) +
    theme_minimal(base_family = "Microsoft YaHei") +
    theme(
      plot.title = element_text(face = "bold"),
      axis.text.x = element_text(angle = 20, hjust = 1),
      legend.position = "top"
    )

  ggsave(file.path(PLOT_DIR, "sensitivity_main_vs_strict_ml_auc.png"), p, width = 9.5, height = 5.8, dpi = 320)
  invisible(p)
}

main <- function() {
  analysis_df <- read_required(config$derived_analysis_path) |>
    add_analysis_weights()

  prevalence_tbl <- build_prevalence_sensitivity(analysis_df)
  whtr_tbl <- build_whtr_sensitivity(analysis_df)
  ml_res <- run_strict_ml_sensitivity(analysis_df)
  main_auc <- read_main_ml_auc()

  strict_auc <- ml_res$performance |>
    filter(measure == "classif.auc") |>
    select(source_dataset, source_dataset_label, outcome_id, outcome_label_cn, model_id, model_label_cn, measure, value)

  main_vs_strict_auc <- bind_rows(main_auc, strict_auc) |>
    arrange(source_dataset, model_id, outcome_id)

  strict_best <- ml_res$performance |>
    filter(measure == "classif.auc") |>
    group_by(source_dataset, source_dataset_label) |>
    slice_max(value, n = 1, with_ties = FALSE) |>
    ungroup() |>
    transmute(
      source_dataset,
      source_dataset_label,
      best_model_id = model_id,
      best_model_label_cn = model_label_cn,
      strict_auc = value,
      observed_event_rate,
      mean_predicted_risk,
      brier,
      train_rows,
      test_rows
    )

  write_csv(build_method_note(), file.path(TABLE_DIR, "sensitivity_method_note.csv"))
  write_csv(prevalence_tbl, file.path(TABLE_DIR, "sensitivity_outcome_prevalence.csv"))
  write_csv(whtr_tbl, file.path(TABLE_DIR, "sensitivity_whtr_logistic.csv"))
  write_csv(ml_res$status, file.path(TABLE_DIR, "sensitivity_strict_ml_status.csv"))
  write_csv(ml_res$performance, file.path(TABLE_DIR, "sensitivity_strict_ml_performance.csv"))
  write_csv(ml_res$missing, file.path(TABLE_DIR, "sensitivity_strict_ml_missing_summary.csv"))
  write_csv(main_vs_strict_auc, file.path(TABLE_DIR, "sensitivity_main_vs_strict_ml_auc.csv"))
  write_csv(strict_best, file.path(TABLE_DIR, "sensitivity_strict_ml_best_models.csv"))
  write_csv(predictor_dictionary, file.path(TABLE_DIR, "sensitivity_predictor_dictionary.csv"))
  write_csv(learner_dictionary, file.path(TABLE_DIR, "sensitivity_learner_dictionary.csv"))

  write_csv(ml_res$predictions, file.path(CLEAN_DIR, "sensitivity_strict_ml_predictions.csv"))

  plot_prevalence_sensitivity(prevalence_tbl)
  plot_whtr_sensitivity(whtr_tbl)
  plot_ml_auc_strict(ml_res$performance)
  plot_main_vs_strict_auc(main_vs_strict_auc)

  message("Sensitivity analysis completed.")
  message("Strict outcome best CHARLS AUC: ", round(strict_best$strict_auc[strict_best$source_dataset == "CHARLS"], 4))
  message("Strict outcome best NHANES AUC: ", round(strict_best$strict_auc[strict_best$source_dataset == "NHANES"], 4))
  message("Output: ", normalizePath(WORK_DIR, winslash = "/", mustWork = TRUE))
}

main()
