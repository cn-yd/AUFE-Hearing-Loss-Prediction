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
  library(pROC)
})

find_project_root <- function() {
  cwd <- normalizePath(getwd(), winslash = "/", mustWork = FALSE)
  if (basename(cwd) == "19.缺失值敏感性分析") {
    return(dirname(cwd))
  }
  cwd
}

PROJECT_ROOT <- find_project_root()
source(file.path(PROJECT_ROOT, "00_plot_style.R"))
WORK_DIR <- file.path(PROJECT_ROOT, "19.缺失值敏感性分析")
CLEAN_DIR <- file.path(WORK_DIR, "clean")
TABLE_DIR <- file.path(WORK_DIR, "table")
PLOT_DIR <- file.path(WORK_DIR, "plot")

dir.create(CLEAN_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(TABLE_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(PLOT_DIR, recursive = TRUE, showWarnings = FALSE)

config <- list(
  derived_analysis_path = file.path(PROJECT_ROOT, "05.派生指标构建", "clean", "hearing_derived_analysis.csv"),
  shared_predictor_dictionary_path = file.path(PROJECT_ROOT, "11.跨队列外部验证", "table", "cross_cohort_shared_predictor_dictionary.csv"),
  seed = 20260427L,
  train_ratio = 0.70,
  target = "hearing_loss",
  high_missing_threshold = 0.20,
  missing_indicator_threshold = 0.05
)

set.seed(config$seed)
if (requireNamespace("lgr", quietly = TRUE)) {
  lgr::get_logger("mlr3")$set_threshold("warn")
}

learner_dictionary <- tribble(
  ~model_id, ~model_label_cn,
  "regularized_logistic", "正则化 Logistic"
)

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
    TRUE ~ as.character(x)
  )
}

label_model <- function(model_id) {
  hit <- learner_dictionary |>
    filter(.data$model_id == !!model_id) |>
    pull(.data$model_label_cn)
  if (length(hit) == 0 || is.na(hit[[1]])) model_id else hit[[1]]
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

apply_factor_levels <- function(df) {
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

  for (var in intersect(names(factor_levels), names(df))) {
    df[[var]] <- factor(df[[var]], levels = factor_levels[[var]])
  }
  df
}

prepare_base_dataset <- function(source_df, shared_predictors) {
  source_df |>
    filter(source_dataset %in% c("CHARLS", "NHANES")) |>
    filter(!is.na(hearing_loss_self_main), hearing_loss_self_main %in% c(0, 1)) |>
    select(any_of(c("unique_id", "source_dataset", "hearing_loss_self_main", shared_predictors))) |>
    recode_factor_values() |>
    mutate(
      hearing_loss = factor(
        if_else(hearing_loss_self_main == 1, "Yes", "No"),
        levels = c("No", "Yes")
      )
    ) |>
    apply_factor_levels()
}

build_missing_summary <- function(df, shared_predictors, predictor_dictionary) {
  df |>
    group_by(source_dataset) |>
    summarise(across(all_of(shared_predictors), \(x) mean(is.na(x))), .groups = "drop") |>
    pivot_longer(-source_dataset, names_to = "variable", values_to = "missing_rate") |>
    left_join(predictor_dictionary, by = "variable") |>
    mutate(
      source_dataset_label = label_dataset(source_dataset),
      missing_pct = missing_rate * 100
    ) |>
    group_by(variable) |>
    mutate(max_missing_rate = max(missing_rate, na.rm = TRUE)) |>
    ungroup() |>
    arrange(desc(max_missing_rate), source_dataset, variable)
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
        mutate(analysis_split = if_else(row_number() %in% train_rows, "train", "test"))
    }) |>
    ungroup() |>
    select(unique_id, analysis_split)
}

make_strategy_specs <- function(missing_summary, shared_predictors) {
  max_missing_tbl <- missing_summary |>
    group_by(variable) |>
    summarise(max_missing_rate = max(missing_rate, na.rm = TRUE), .groups = "drop")

  high_missing_vars <- max_missing_tbl |>
    filter(max_missing_rate >= config$high_missing_threshold) |>
    pull(variable)

  low_missing_vars <- max_missing_tbl |>
    filter(max_missing_rate < config$high_missing_threshold) |>
    pull(variable)

  missing_indicator_vars <- max_missing_tbl |>
    filter(max_missing_rate >= config$missing_indicator_threshold) |>
    pull(variable)

  specs <- tribble(
    ~strategy_id, ~strategy_label_cn, ~base_predictors, ~add_missing_indicators, ~complete_case,
    "impute_with_indicators", "插补+缺失指示变量", shared_predictors, TRUE, FALSE,
    "impute_only", "仅插补", shared_predictors, FALSE, FALSE,
    "drop_high_missing_impute", "删除高缺失变量后插补", low_missing_vars, FALSE, FALSE,
    "low_missing_complete_case", "低缺失变量完全病例", low_missing_vars, FALSE, TRUE
  )

  specs$missing_indicator_vars <- map2(
    specs$add_missing_indicators,
    specs$base_predictors,
    \(add_indicators, predictors) {
      if (isTRUE(add_indicators)) {
        intersect(predictors, missing_indicator_vars)
      } else {
        character()
      }
    }
  )

  list(
    specs = specs,
    high_missing_vars = high_missing_vars,
    low_missing_vars = low_missing_vars,
    missing_indicator_vars = missing_indicator_vars
  )
}

build_strategy_dataset <- function(base_df, spec) {
  predictors <- spec$base_predictors[[1]]
  indicator_vars <- if (isTRUE(spec$add_missing_indicators[[1]])) {
    intersect(predictors, spec$missing_indicator_vars[[1]])
  } else {
    character()
  }

  df <- base_df |>
    select(any_of(c("unique_id", "source_dataset", "analysis_split", config$target, predictors)))

  if (length(indicator_vars) > 0) {
    for (var in indicator_vars) {
      df[[paste0(var, "_missing")]] <- as.numeric(is.na(df[[var]]))
    }
  }

  indicator_predictors <- paste0(indicator_vars, "_missing")
  indicator_predictors <- indicator_predictors[indicator_predictors != "_missing"]
  final_predictors <- c(predictors, indicator_predictors)

  if (isTRUE(spec$complete_case[[1]])) {
    df <- df |>
      filter(if_all(all_of(predictors), \(x) !is.na(x)))
  }

  df <- df |>
    mutate(across(ends_with("_missing"), as.numeric))

  list(data = df, predictors = final_predictors, raw_predictors = predictors, indicator_vars = indicator_predictors)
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

make_pipeline_learner <- function() {
  graph <- po("imputemedian", affect_columns = selector_type("numeric")) %>>%
    po("imputemode", affect_columns = selector_type("factor")) %>>%
    po("removeconstants", id = "removeconstants_pre") %>>%
    po("encode", method = "treatment") %>>%
    po("removeconstants", id = "removeconstants_post") %>>%
    set_params_if_present(
      lrn("classif.cv_glmnet", predict_type = "prob"),
      list(alpha = 1, nfolds = 3, type.measure = "auc", s = "lambda.min", standardize = TRUE)
    )

  learner <- as_learner(graph)
  learner$id <- "regularized_logistic"
  learner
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
      strategy_id = meta$strategy_id,
      strategy_label_cn = meta$strategy_label_cn,
      model_id = "regularized_logistic",
      model_label_cn = "正则化 Logistic",
      train_dataset = meta$train_dataset,
      train_dataset_label = label_dataset(meta$train_dataset),
      target_dataset = meta$target_dataset,
      target_dataset_label = label_dataset(meta$target_dataset),
      validation_type = meta$validation_type,
      validation_type_label_cn = meta$validation_type_label_cn,
      n_predictors = meta$n_predictors,
      n_raw_predictors = meta$n_raw_predictors,
      n_missing_indicators = meta$n_missing_indicators,
      predictors = paste(meta$predictors, collapse = ";"),
      .before = 1
    )
}

train_once_predict_scenarios <- function(train_df, eval_scenarios, predictors, meta_base) {
  learner <- make_pipeline_learner()
  train_task <- make_task(train_df, paste0("train_", meta_base$strategy_id, "_", meta_base$train_dataset), predictors)

  fit_res <- tryCatch(
    {
      fit <- learner$clone(deep = TRUE)
      fit$train(train_task)
      list(ok = TRUE, learner = fit, error = NA_character_)
    },
    error = function(e) list(ok = FALSE, learner = NULL, error = conditionMessage(e))
  )

  if (!fit_res$ok) {
    return(list(
      status = tibble(
        analysis_id = paste(meta_base$strategy_id, meta_base$train_dataset, "training_failed", sep = "__"),
        strategy_id = meta_base$strategy_id,
        train_dataset = meta_base$train_dataset,
        target_dataset = NA_character_,
        validation_type = NA_character_,
        n_train = nrow(train_df),
        n_evaluation = NA_integer_,
        n_predictors = length(predictors),
        status = "failed",
        error = fit_res$error
      ),
      prediction = tibble()
    ))
  }

  status_rows <- list()
  prediction_rows <- list()
  for (validation_type in names(eval_scenarios)) {
    scenario <- eval_scenarios[[validation_type]]
    eval_task <- make_task(scenario$eval_df, paste0("eval_", meta_base$strategy_id, "_", meta_base$train_dataset, "_", validation_type), predictors)
    pred_res <- tryCatch(
      {
        pred <- fit_res$learner$predict(eval_task)
        list(ok = TRUE, pred = pred, error = NA_character_)
      },
      error = function(e) list(ok = FALSE, pred = NULL, error = conditionMessage(e))
    )

    analysis_id <- paste(meta_base$strategy_id, meta_base$train_dataset, scenario$target_dataset, validation_type, sep = "__")
    status_rows[[length(status_rows) + 1L]] <- tibble(
      analysis_id = analysis_id,
      strategy_id = meta_base$strategy_id,
      train_dataset = meta_base$train_dataset,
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
        meta_base,
        list(
          analysis_id = analysis_id,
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

summarise_performance <- function(prediction_tbl) {
  prediction_tbl |>
    distinct(
      analysis_id, strategy_id, strategy_label_cn, model_id, model_label_cn,
      train_dataset, train_dataset_label, target_dataset, target_dataset_label,
      validation_type, validation_type_label_cn, n_predictors, n_raw_predictors,
      n_missing_indicators, predictors, n_evaluation, n_event, observed_event_rate,
      mean_predicted_risk, absolute_mean_risk_error, auc, brier, logloss,
      calibration_intercept, calibration_slope
    ) |>
    arrange(validation_type, train_dataset, target_dataset, strategy_id)
}

make_delta_table <- function(performance_tbl) {
  reference <- performance_tbl |>
    filter(strategy_id == "impute_with_indicators") |>
    select(train_dataset, target_dataset, validation_type, ref_auc = auc, ref_brier = brier, ref_logloss = logloss)

  performance_tbl |>
    left_join(reference, by = c("train_dataset", "target_dataset", "validation_type")) |>
    mutate(
      auc_delta_vs_impute_with_indicators = auc - ref_auc,
      brier_delta_vs_impute_with_indicators = brier - ref_brier,
      logloss_delta_vs_impute_with_indicators = logloss - ref_logloss
    ) |>
    arrange(validation_type, train_dataset, target_dataset, strategy_id)
}

build_strategy_summary <- function(strategy_objects, missing_info) {
  map_dfr(names(strategy_objects), \(sid) {
    obj <- strategy_objects[[sid]]
    tibble(
      strategy_id = sid,
      n_rows = nrow(obj$data),
      n_predictors = length(obj$predictors),
      n_raw_predictors = length(obj$raw_predictors),
      n_missing_indicators = length(obj$indicator_vars),
      raw_predictors = paste(obj$raw_predictors, collapse = ";"),
      missing_indicators = paste(obj$indicator_vars, collapse = ";")
    )
  }) |>
    left_join(
      missing_info$specs |>
        transmute(strategy_id, strategy_label_cn, complete_case, add_missing_indicators),
      by = "strategy_id"
    ) |>
    select(strategy_id, strategy_label_cn, everything())
}

build_method_note <- function(missing_info) {
  tibble(
    item = c(
      "分析目的",
      "参考策略",
      "删除高缺失变量策略",
      "完全病例策略",
      "解释边界"
    ),
    content = c(
      "本步骤比较不同缺失值处理策略下正则化 Logistic 模型的内部测试和跨队列外部验证表现，用于判断主模型是否依赖缺失模式。",
      sprintf("参考策略为插补 + 缺失指示变量。缺失指示变量阈值为任一队列最大缺失率 >= %.0f%%。", config$missing_indicator_threshold * 100),
      sprintf("删除高缺失变量策略会移除任一队列最大缺失率 >= %.0f%% 的共享变量。", config$high_missing_threshold * 100),
      "完全病例策略只在低缺失变量集上执行，避免所有共享变量完全病例导致 NHANES 样本量过小。",
      "该分析用于稳健性判断，不用于选择最终临床模型；若性能变化明显，应结合缺失变量的临床意义和跨队列可迁移性结果解释。"
    )
  )
}

plot_auc_by_strategy <- function(performance_tbl) {
  plot_df <- performance_tbl |>
    mutate(
      direction = if_else(
        train_dataset == target_dataset,
        paste0(train_dataset_label, " 内部测试"),
        paste0(train_dataset_label, " → ", target_dataset_label)
      ),
      strategy_label_cn = factor(
        strategy_label_cn,
        levels = c("插补+缺失指示变量", "仅插补", "删除高缺失变量后插补", "低缺失变量完全病例")
      )
    )

  p <- ggplot(plot_df, aes(x = strategy_label_cn, y = auc, fill = validation_type)) +
    geom_col(width = 0.68, color = "grey25", linewidth = 0.2) +
    facet_wrap(~direction, ncol = 2) +
    coord_cartesian(ylim = c(0.45, 0.75)) +
    scale_fill_manual(values = c(internal_test = "#3A7CA5", external = "#B23A2E"), guide = "none") +
    labs(
      title = "不同缺失值处理策略下的 AUC",
      subtitle = "正则化 Logistic；比较内部测试与跨队列外部验证",
      x = NULL,
      y = "AUC"
    ) +
    theme_minimal(base_size = 13) +
    theme(
      plot.title = element_text(face = "bold", size = 16),
      axis.text.x = element_text(angle = 28, hjust = 1),
      panel.grid.minor = element_blank()
    )

  ggsave(file.path(PLOT_DIR, "missing_strategy_auc_compare.png"), p, width = 11.5, height = 7, dpi = 320)
  invisible(p)
}

plot_brier_by_strategy <- function(performance_tbl) {
  plot_df <- performance_tbl |>
    mutate(
      direction = if_else(
        train_dataset == target_dataset,
        paste0(train_dataset_label, " 内部测试"),
        paste0(train_dataset_label, " → ", target_dataset_label)
      ),
      strategy_label_cn = factor(
        strategy_label_cn,
        levels = c("插补+缺失指示变量", "仅插补", "删除高缺失变量后插补", "低缺失变量完全病例")
      )
    )

  p <- ggplot(plot_df, aes(x = strategy_label_cn, y = brier, fill = validation_type)) +
    geom_col(width = 0.68, color = "grey25", linewidth = 0.2) +
    facet_wrap(~direction, ncol = 2, scales = "free_y") +
    scale_fill_manual(values = c(internal_test = "#3A7CA5", external = "#B23A2E"), guide = "none") +
    labs(
      title = "不同缺失值处理策略下的 Brier Score",
      subtitle = "数值越低表示概率预测误差越小",
      x = NULL,
      y = "Brier Score"
    ) +
    theme_minimal(base_size = 13) +
    theme(
      plot.title = element_text(face = "bold", size = 16),
      axis.text.x = element_text(angle = 28, hjust = 1),
      panel.grid.minor = element_blank()
    )

  ggsave(file.path(PLOT_DIR, "missing_strategy_brier_compare.png"), p, width = 11.5, height = 7, dpi = 320)
  invisible(p)
}

plot_external_delta <- function(delta_tbl) {
  plot_df <- delta_tbl |>
    filter(validation_type == "external", strategy_id != "impute_with_indicators") |>
    mutate(
      direction = paste0(label_dataset(train_dataset), " → ", label_dataset(target_dataset)),
      strategy_label_cn = factor(
        strategy_label_cn,
        levels = c("仅插补", "删除高缺失变量后插补", "低缺失变量完全病例")
      )
    )

  p <- ggplot(plot_df, aes(x = strategy_label_cn, y = auc_delta_vs_impute_with_indicators, fill = direction)) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "grey45") +
    geom_col(position = position_dodge(width = 0.72), width = 0.62, color = "grey25", linewidth = 0.2) +
    scale_fill_manual(values = c("CHARLS（中国） → NHANES（美国）" = "#4169A8", "NHANES（美国） → CHARLS（中国）" = "#D77A30")) +
    labs(
      title = "外部验证 AUC 相对参考缺失策略的变化",
      subtitle = "参考策略：插补 + 缺失指示变量",
      x = NULL,
      y = "AUC 变化",
      fill = "外部验证方向"
    ) +
    theme_minimal(base_size = 13) +
    theme(
      plot.title = element_text(face = "bold", size = 16),
      axis.text.x = element_text(angle = 25, hjust = 1),
      legend.position = "bottom",
      panel.grid.minor = element_blank()
    )

  ggsave(file.path(PLOT_DIR, "external_auc_delta_by_missing_strategy.png"), p, width = 10, height = 6, dpi = 320)
  invisible(p)
}

main <- function() {
  source_df <- read_required(config$derived_analysis_path)
  predictor_dictionary <- read_required(config$shared_predictor_dictionary_path)
  shared_predictors <- predictor_dictionary$variable

  base_df <- prepare_base_dataset(source_df, shared_predictors)
  missing_summary <- build_missing_summary(base_df, shared_predictors, predictor_dictionary)
  split_map <- make_split_map(base_df)
  base_df <- base_df |>
    left_join(split_map, by = "unique_id")

  missing_info <- make_strategy_specs(missing_summary, shared_predictors)
  strategy_objects <- map(
    seq_len(nrow(missing_info$specs)),
    \(i) build_strategy_dataset(base_df, missing_info$specs[i, ])
  )
  names(strategy_objects) <- missing_info$specs$strategy_id

  status_rows <- list()
  prediction_rows <- list()
  total_train_runs <- length(strategy_objects) * 2L
  run_index <- 0L

  for (strategy_id in names(strategy_objects)) {
    obj <- strategy_objects[[strategy_id]]
    spec <- missing_info$specs |>
      filter(.data$strategy_id == !!strategy_id)

    dataset_parts <- list(
      CHARLS = obj$data |> filter(source_dataset == "CHARLS"),
      NHANES = obj$data |> filter(source_dataset == "NHANES")
    )

    for (train_dataset in names(dataset_parts)) {
      run_index <- run_index + 1L
      train_all <- dataset_parts[[train_dataset]]
      train_df <- train_all |> filter(.data$analysis_split == "train")
      internal_eval_df <- train_all |> filter(.data$analysis_split == "test")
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

      meta_base <- list(
        strategy_id = strategy_id,
        strategy_label_cn = spec$strategy_label_cn[[1]],
        train_dataset = train_dataset,
        predictors = obj$predictors,
        n_predictors = length(obj$predictors),
        n_raw_predictors = length(obj$raw_predictors),
        n_missing_indicators = length(obj$indicator_vars)
      )

      message(sprintf(
        "[%02d/%02d] %s | train=%s | n_train=%s | predictors=%s",
        run_index, total_train_runs, strategy_id, train_dataset,
        nrow(train_df), length(obj$predictors)
      ))

      res <- train_once_predict_scenarios(train_df, eval_scenarios, obj$predictors, meta_base)
      status_rows[[length(status_rows) + 1L]] <- res$status
      prediction_rows[[length(prediction_rows) + 1L]] <- res$prediction
    }
  }

  status_tbl <- bind_rows(status_rows)
  prediction_tbl <- bind_rows(prediction_rows)
  if (nrow(prediction_tbl) == 0L) {
    write_csv(status_tbl, file.path(TABLE_DIR, "missing_strategy_model_status.csv"))
    stop("All model runs failed. See missing_strategy_model_status.csv.")
  }

  performance_tbl <- summarise_performance(prediction_tbl)
  delta_tbl <- make_delta_table(performance_tbl)
  strategy_summary <- build_strategy_summary(strategy_objects, missing_info)

  write_csv(base_df, file.path(CLEAN_DIR, "missing_sensitivity_base_dataset.csv"))
  write_csv(missing_summary, file.path(TABLE_DIR, "missing_sensitivity_predictor_missing_summary.csv"))
  write_csv(strategy_summary, file.path(TABLE_DIR, "missing_strategy_specs.csv"))
  write_csv(status_tbl, file.path(TABLE_DIR, "missing_strategy_model_status.csv"))
  write_csv(performance_tbl, file.path(TABLE_DIR, "missing_strategy_performance.csv"))
  write_csv(delta_tbl, file.path(TABLE_DIR, "missing_strategy_delta_vs_reference.csv"))
  write_csv(build_method_note(missing_info), file.path(TABLE_DIR, "missing_strategy_method_note.csv"))
  write_csv(
    tibble(variable = missing_info$high_missing_vars),
    file.path(TABLE_DIR, "missing_strategy_high_missing_variables.csv")
  )

  plot_auc_by_strategy(performance_tbl)
  plot_brier_by_strategy(performance_tbl)
  plot_external_delta(delta_tbl)

  message("Missing-value sensitivity analysis completed.")
  message("Successful evaluations: ", sum(status_tbl$status == "ok", na.rm = TRUE), "/", nrow(status_tbl))
  message("Output: ", normalizePath(WORK_DIR, winslash = "/", mustWork = TRUE))
}

main()
