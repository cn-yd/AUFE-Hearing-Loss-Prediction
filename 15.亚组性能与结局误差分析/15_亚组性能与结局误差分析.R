suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(tidyr)
  library(stringr)
  library(purrr)
  library(tibble)
  library(ggplot2)
  library(pROC)
  library(broom)
})

find_project_root <- function() {
  cwd <- normalizePath(getwd(), winslash = "/", mustWork = FALSE)
  if (basename(cwd) == "15.亚组性能与结局误差分析") {
    return(dirname(cwd))
  }
  cwd
}

PROJECT_ROOT <- find_project_root()
source(file.path(PROJECT_ROOT, "00_plot_style.R"))
WORK_DIR <- file.path(PROJECT_ROOT, "15.亚组性能与结局误差分析")
CLEAN_DIR <- file.path(WORK_DIR, "clean")
TABLE_DIR <- file.path(WORK_DIR, "table")
PLOT_DIR <- file.path(WORK_DIR, "plot")

dir.create(CLEAN_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(TABLE_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(PLOT_DIR, recursive = TRUE, showWarnings = FALSE)

config <- list(
  derived_analysis_path = file.path(PROJECT_ROOT, "05.派生指标构建", "clean", "hearing_derived_analysis.csv"),
  audio_derived_path = file.path(PROJECT_ROOT, "05.派生指标构建", "clean", "nhanes_audiometry_derived_validation.csv"),
  charls_predictions_path = file.path(PROJECT_ROOT, "09.CHARLS机器学习建模", "clean", "charls_ml_test_predictions.csv"),
  nhanes_predictions_path = file.path(PROJECT_ROOT, "10.NHANES机器学习建模", "clean", "nhanes_ml_test_predictions.csv"),
  charls_perf_path = file.path(PROJECT_ROOT, "09.CHARLS机器学习建模", "table", "charls_ml_performance_test.csv"),
  nhanes_perf_path = file.path(PROJECT_ROOT, "10.NHANES机器学习建模", "table", "nhanes_ml_performance_test.csv"),
  min_subgroup_n = 80L,
  min_subgroup_events = 10L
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

label_binary <- function(x) {
  case_when(
    is.na(x) ~ NA_character_,
    as.character(x) %in% c("1", "yes", "Yes", "TRUE", "true") ~ "是",
    as.character(x) %in% c("0", "no", "No", "FALSE", "false") ~ "否",
    TRUE ~ as.character(x)
  )
}

label_level <- function(x) {
  x <- as.character(x)
  case_when(
    is.na(x) | x == "" ~ NA_character_,
    x == "Male" ~ "男性",
    x == "Female" ~ "女性",
    x == "60-69" ~ "60-69岁",
    x == "70-79" ~ "70-79岁",
    x == "80+" ~ "80岁及以上",
    x == "Normal" ~ "正常",
    x == "Overweight" ~ "超重",
    x == "Obesity" ~ "肥胖",
    x == "Underweight" ~ "低体重",
    x == "Non-Hispanic White" ~ "非西班牙裔白人",
    x == "Non-Hispanic Black" ~ "非西班牙裔黑人",
    x == "Non-Hispanic Asian" ~ "非西班牙裔亚裔",
    x == "Mexican American" ~ "墨西哥裔美国人",
    x == "Other Hispanic" ~ "其他西班牙裔",
    x == "Other / Multi-Racial" ~ "其他/多种族",
    TRUE ~ label_binary(x)
  )
}

subgroup_dictionary <- tribble(
  ~variable, ~label_cn, ~dataset_scope,
  "age_group", "年龄组", "both",
  "sex", "性别", "both",
  "education_group", "教育水平", "both",
  "hypertension_enhanced", "高血压", "both",
  "diabetes_enhanced", "糖尿病", "both",
  "comorbidity_burden_group", "慢病负担", "both",
  "any_functional_limitation", "任一功能受限", "both",
  "race_ethnicity", "种族/族裔", "NHANES",
  "noise_work", "职业噪声暴露", "NHANES",
  "noise_recreation", "娱乐噪声暴露", "NHANES"
)

misclassification_predictor_dictionary <- tribble(
  ~variable, ~label_cn,
  "age", "年龄",
  "sex", "性别",
  "race_ethnicity", "种族/族裔",
  "education_group", "教育水平",
  "hearing_loss_self_main", "自评听力损失",
  "hearing_aid_use", "助听器使用",
  "noise_work", "职业噪声暴露",
  "noise_recreation", "娱乐噪声暴露",
  "hearing_protection_use", "听力保护使用",
  "diabetes_enhanced", "糖尿病",
  "hypertension_enhanced", "高血压",
  "depression_score", "抑郁评分",
  "self_rated_health", "自评健康"
)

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

safe_brier <- function(truth, prob) {
  truth01 <- as.integer(truth == "Yes")
  mean((truth01 - prob)^2, na.rm = TRUE)
}

safe_calibration_slope <- function(truth, prob) {
  truth01 <- as.integer(truth == "Yes")
  ok <- !is.na(truth01) & !is.na(prob) & prob > 0 & prob < 1
  if (sum(ok) < 30L || length(unique(truth01[ok])) < 2L) {
    return(tibble(calibration_intercept = NA_real_, calibration_slope = NA_real_))
  }
  fit <- tryCatch(
    glm(truth01[ok] ~ qlogis(prob[ok]), family = binomial()),
    error = function(e) NULL,
    warning = function(w) suppressWarnings(glm(truth01[ok] ~ qlogis(prob[ok]), family = binomial()))
  )
  if (is.null(fit)) {
    return(tibble(calibration_intercept = NA_real_, calibration_slope = NA_real_))
  }
  coefs <- coef(fit)
  tibble(
    calibration_intercept = unname(coefs[[1]]),
    calibration_slope = unname(coefs[[2]])
  )
}

best_model_id_from_perf <- function(perf_path) {
  read_required(perf_path) |>
    filter(measure == "classif.auc", model_id != "featureless") |>
    arrange(desc(value)) |>
    slice(1) |>
    pull(model_id)
}

prepare_prediction_dataset <- function(dataset) {
  derived <- read_required(config$derived_analysis_path) |>
    filter(source_dataset == dataset) |>
    select(any_of(c(
      "unique_id", "source_dataset", "hearing_loss_self_main",
      subgroup_dictionary$variable
    )))

  pred_path <- if (dataset == "CHARLS") config$charls_predictions_path else config$nhanes_predictions_path
  perf_path <- if (dataset == "CHARLS") config$charls_perf_path else config$nhanes_perf_path
  best_model <- best_model_id_from_perf(perf_path)

  read_required(pred_path) |>
    filter(model_id == best_model) |>
    select(unique_id, truth, prob_Yes, model_id, model_label_cn) |>
    left_join(derived, by = "unique_id") |>
    mutate(
      source_dataset = dataset,
      source_dataset_label = label_dataset(dataset),
      truth = factor(truth, levels = c("No", "Yes")),
      prob_Yes = as.numeric(prob_Yes)
    )
}

calc_subgroup_metrics <- function(df) {
  n <- nrow(df)
  events <- sum(df$truth == "Yes", na.rm = TRUE)
  if (n < config$min_subgroup_n || events < config$min_subgroup_events || (n - events) < config$min_subgroup_events) {
    return(tibble(
      n = n,
      events = events,
      event_rate = events / n,
      mean_predicted_risk = mean(df$prob_Yes, na.rm = TRUE),
      auroc = NA_real_,
      brier = NA_real_,
      calibration_intercept = NA_real_,
      calibration_slope = NA_real_,
      note = "样本量或事件数不足"
    ))
  }
  tibble(
    n = n,
    events = events,
    event_rate = events / n,
    mean_predicted_risk = mean(df$prob_Yes, na.rm = TRUE),
    auroc = safe_auc(df$truth, df$prob_Yes),
    brier = safe_brier(df$truth, df$prob_Yes),
    note = NA_character_
  ) |>
    bind_cols(safe_calibration_slope(df$truth, df$prob_Yes))
}

build_subgroup_performance <- function(pred_df) {
  available_subgroups <- subgroup_dictionary |>
    filter(dataset_scope %in% c("both", unique(pred_df$source_dataset))) |>
    filter(variable %in% names(pred_df))

  map_dfr(seq_len(nrow(available_subgroups)), function(i) {
    var <- available_subgroups$variable[[i]]
    label <- available_subgroups$label_cn[[i]]

    pred_df |>
      mutate(
        subgroup_variable = var,
        subgroup_label_cn = label,
        subgroup_level = label_level(.data[[var]])
      ) |>
      filter(!is.na(subgroup_level)) |>
      group_by(
        source_dataset, source_dataset_label, model_id, model_label_cn,
        subgroup_variable, subgroup_label_cn, subgroup_level
      ) |>
      group_modify(~ calc_subgroup_metrics(.x)) |>
      ungroup()
  }) |>
    arrange(source_dataset, subgroup_variable, desc(auroc))
}

plot_subgroup_auc <- function(subgroup_perf) {
  plot_df <- subgroup_perf |>
    filter(!is.na(auroc)) |>
    mutate(
      subgroup_display = paste0(subgroup_label_cn, "：", subgroup_level),
      subgroup_display = reorder(subgroup_display, auroc)
    )

  p <- ggplot(plot_df, aes(x = auroc, y = subgroup_display, color = source_dataset_label)) +
    geom_vline(xintercept = 0.5, linetype = "dashed", color = "grey65") +
    geom_point(size = 2.2) +
    facet_wrap(~ source_dataset_label, scales = "free_y", ncol = 2) +
    coord_cartesian(xlim = c(0.45, min(1, max(plot_df$auroc, na.rm = TRUE) + 0.06))) +
    scale_color_manual(values = c("CHARLS（中国）" = "#5B7F95", "NHANES（美国）" = "#D77A30")) +
    labs(
      title = "最佳模型亚组 AUROC",
      subtitle = paste0("仅展示 n>=", config$min_subgroup_n, " 且事件/非事件数充足的亚组"),
      x = "AUROC",
      y = NULL,
      color = NULL
    ) +
    theme_minimal(base_family = "Microsoft YaHei", base_size = 12) +
    theme(
      panel.grid.minor = element_blank(),
      plot.title = element_text(face = "bold"),
      legend.position = "none"
    )

  ggsave(file.path(PLOT_DIR, "subgroup_best_model_auc.png"), p, width = 11, height = 8.2, dpi = 320)
  invisible(p)
}

plot_subgroup_calibration <- function(subgroup_perf) {
  plot_df <- subgroup_perf |>
    filter(!is.na(brier)) |>
    mutate(
      subgroup_display = paste0(subgroup_label_cn, "：", subgroup_level),
      risk_gap = mean_predicted_risk - event_rate
    )

  p <- ggplot(plot_df, aes(x = event_rate, y = mean_predicted_risk, size = n, color = source_dataset_label)) +
    geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "grey60") +
    geom_point(alpha = 0.82) +
    facet_wrap(~ source_dataset_label, ncol = 2) +
    scale_x_continuous(labels = scales::percent_format(accuracy = 1)) +
    scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
    scale_color_manual(values = c("CHARLS（中国）" = "#5B7F95", "NHANES（美国）" = "#D77A30")) +
    labs(
      title = "最佳模型亚组平均预测风险与观察风险",
      subtitle = "点越接近虚线，亚组平均风险校准越接近理想状态",
      x = "观察事件率",
      y = "平均预测风险",
      size = "样本量",
      color = NULL
    ) +
    theme_minimal(base_family = "Microsoft YaHei", base_size = 12) +
    theme(panel.grid.minor = element_blank(), plot.title = element_text(face = "bold"))

  ggsave(file.path(PLOT_DIR, "subgroup_risk_calibration_scatter.png"), p, width = 9.5, height = 5.8, dpi = 320)
  invisible(p)
}

classify_self_report_error <- function(df, objective_var) {
  df |>
    filter(!is.na(.data[[objective_var]]), !is.na(hearing_loss_self_main)) |>
    mutate(
      objective_loss = as.integer(.data[[objective_var]] == 1),
      self_report_loss = as.integer(hearing_loss_self_main == 1),
      error_type = case_when(
        objective_loss == 1 & self_report_loss == 1 ~ "true_positive",
        objective_loss == 0 & self_report_loss == 0 ~ "true_negative",
        objective_loss == 1 & self_report_loss == 0 ~ "false_negative",
        objective_loss == 0 & self_report_loss == 1 ~ "false_positive",
        TRUE ~ NA_character_
      ),
      error_type_label_cn = recode(
        error_type,
        true_positive = "真阳性",
        true_negative = "真阴性",
        false_negative = "假阴性：测听阳性但自评阴性",
        false_positive = "假阳性：测听阴性但自评阳性"
      )
    )
}

build_error_distribution <- function(audio_df) {
  bind_rows(
    classify_self_report_error(audio_df, "hearing_loss_pta20") |>
      mutate(objective_outcome = "pta20", objective_outcome_label_cn = "PTA4>20 dB"),
    classify_self_report_error(audio_df, "hearing_loss_pta35") |>
      mutate(objective_outcome = "pta35", objective_outcome_label_cn = "PTA4>35 dB")
  ) |>
    count(objective_outcome, objective_outcome_label_cn, error_type, error_type_label_cn, name = "n") |>
    group_by(objective_outcome, objective_outcome_label_cn) |>
    mutate(pct = n / sum(n) * 100) |>
    ungroup()
}

plot_error_distribution <- function(error_dist) {
  plot_df <- error_dist |>
    mutate(error_type_label_cn = factor(
      error_type_label_cn,
      levels = c("真阳性", "真阴性", "假阴性：测听阳性但自评阴性", "假阳性：测听阴性但自评阳性")
    ))

  p <- ggplot(plot_df, aes(x = objective_outcome_label_cn, y = pct, fill = error_type_label_cn)) +
    geom_col(width = 0.66, color = "white", linewidth = 0.2) +
    geom_text(
      aes(label = sprintf("%.1f%%", pct)),
      position = position_stack(vjust = 0.5),
      size = 3.4,
      color = "white"
    ) +
    scale_y_continuous(labels = scales::percent_format(scale = 1, accuracy = 1)) +
    scale_fill_manual(values = c(
      "真阳性" = "#5B7F95",
      "真阴性" = "#8FA7B5",
      "假阴性：测听阳性但自评阴性" = "#D77A30",
      "假阳性：测听阴性但自评阳性" = "#A23E48"
    )) +
    labs(
      title = "NHANES 自评听力损失相对纯音测听的分类误差",
      subtitle = "主自评结局与 PTA4 阈值结局交叉分类",
      x = NULL,
      y = "比例",
      fill = NULL
    ) +
    theme_minimal(base_family = "Microsoft YaHei", base_size = 12) +
    theme(panel.grid.minor = element_blank(), plot.title = element_text(face = "bold"), legend.position = "bottom")

  ggsave(file.path(PLOT_DIR, "self_report_audiometry_error_distribution.png"), p, width = 9.2, height = 5.8, dpi = 320)
  invisible(p)
}

fit_error_model <- function(df, objective_var, error_target) {
  dat <- classify_self_report_error(df, objective_var) |>
    mutate(
      error_target = as.integer(error_type == error_target),
      sex = factor(sex),
      race_ethnicity = factor(race_ethnicity),
      education_group = factor(education_group),
      noise_work = factor(label_binary(noise_work)),
      noise_recreation = factor(label_binary(noise_recreation)),
      hearing_aid_use = factor(label_binary(hearing_aid_use)),
      diabetes_enhanced = factor(label_binary(diabetes_enhanced)),
      hypertension_enhanced = factor(label_binary(hypertension_enhanced)),
      self_rated_health = factor(self_rated_health),
      hearing_protection_use = factor(hearing_protection_use)
    ) |>
    select(
      error_target, age, sex, race_ethnicity, education_group,
      hearing_aid_use, noise_work, noise_recreation, hearing_protection_use,
      diabetes_enhanced, hypertension_enhanced, depression_score, self_rated_health
    ) |>
    drop_na(error_target, age, sex)

  if (nrow(dat) < 100L || sum(dat$error_target == 1) < 10L || sum(dat$error_target == 0) < 10L) {
    return(tibble())
  }

  fit <- tryCatch(
    glm(
      error_target ~ age + sex + race_ethnicity + education_group +
        hearing_aid_use + noise_work + noise_recreation + hearing_protection_use +
        diabetes_enhanced + hypertension_enhanced + depression_score + self_rated_health,
      data = dat,
      family = binomial()
    ),
    error = function(e) NULL
  )
  if (is.null(fit)) {
    return(tibble())
  }

  broom::tidy(fit, conf.int = TRUE, exponentiate = TRUE) |>
    filter(term != "(Intercept)") |>
    mutate(
      objective_outcome = objective_var,
      error_target = error_target,
      n_model = nrow(dat),
      n_error = sum(dat$error_target == 1),
      term_label_cn = recode_model_term(term),
      .before = 1
    )
}

recode_model_term <- function(term) {
  out <- term
  for (i in seq_len(nrow(misclassification_predictor_dictionary))) {
    var <- misclassification_predictor_dictionary$variable[[i]]
    lab <- misclassification_predictor_dictionary$label_cn[[i]]
    out <- str_replace(out, paste0("^", fixed(var)), lab)
  }
  out <- str_replace_all(out, "Male", "男性")
  out <- str_replace_all(out, "Female", "女性")
  out <- str_replace_all(out, "是", "：是")
  out <- str_replace_all(out, "否", "：否")
  out
}

build_error_factor_models <- function(audio_df) {
  bind_rows(
    fit_error_model(audio_df, "hearing_loss_pta20", "false_negative") |>
      mutate(objective_outcome_label_cn = "PTA4>20 dB", error_target_label_cn = "假阴性"),
    fit_error_model(audio_df, "hearing_loss_pta20", "false_positive") |>
      mutate(objective_outcome_label_cn = "PTA4>20 dB", error_target_label_cn = "假阳性"),
    fit_error_model(audio_df, "hearing_loss_pta35", "false_negative") |>
      mutate(objective_outcome_label_cn = "PTA4>35 dB", error_target_label_cn = "假阴性"),
    fit_error_model(audio_df, "hearing_loss_pta35", "false_positive") |>
      mutate(objective_outcome_label_cn = "PTA4>35 dB", error_target_label_cn = "假阳性")
  ) |>
    rename(or = estimate, or_ci_low = conf.low, or_ci_high = conf.high) |>
    mutate(p_value = p.value) |>
    select(
      objective_outcome, objective_outcome_label_cn,
      error_target_label_cn, term, term_label_cn,
      n_model, n_error, or, or_ci_low, or_ci_high, p_value
    )
}

plot_error_factor_forest <- function(error_models) {
  plot_df <- error_models |>
    filter(!is.na(or), !is.na(or_ci_low), !is.na(or_ci_high), p_value < 0.10) |>
    group_by(objective_outcome_label_cn, error_target_label_cn) |>
    slice_min(order_by = p_value, n = 8, with_ties = FALSE) |>
    ungroup() |>
    mutate(
      panel = paste0(objective_outcome_label_cn, "：", error_target_label_cn),
      term_label_cn = reorder(term_label_cn, or)
    )

  if (nrow(plot_df) == 0L) {
    return(invisible(NULL))
  }

  p <- ggplot(plot_df, aes(x = or, y = term_label_cn)) +
    geom_vline(xintercept = 1, linetype = "dashed", color = "grey60") +
    geom_errorbar(aes(xmin = or_ci_low, xmax = or_ci_high), width = 0.18, color = "#5B7F95") +
    geom_point(size = 2.2, color = "#D77A30") +
    facet_wrap(~ panel, scales = "free_y", ncol = 2) +
    scale_x_log10() +
    labs(
      title = "NHANES 自评-测听分类误差相关因素",
      subtitle = "多变量 Logistic 回归；仅展示 p<0.10 的主要结果",
      x = "OR（对数坐标）",
      y = NULL
    ) +
    theme_minimal(base_family = "Microsoft YaHei", base_size = 12) +
    theme(panel.grid.minor = element_blank(), plot.title = element_text(face = "bold"))

  ggsave(file.path(PLOT_DIR, "self_report_audiometry_error_factor_forest.png"), p, width = 11, height = 7.2, dpi = 320)
  invisible(p)
}

write_method_note <- function() {
  method_note <- tribble(
    ~item, ~description,
    "模型亚组性能分析", "读取 09 和 10 步骤内部测试集预测结果，选择各队列测试集 AUROC 最佳非基线模型，在年龄、性别、教育、高血压、糖尿病、慢病负担、功能受限等亚组内计算 AUROC、Brier、平均预测风险和观察事件率。NHANES 额外纳入种族/族裔和噪声暴露亚组。",
    "亚组纳入规则", paste0("亚组样本量至少 ", config$min_subgroup_n, "，且事件和非事件数均至少 ", config$min_subgroup_events, "，否则 AUROC 和 Brier 标记为不足。"),
    "结局误差分析", "在 NHANES 纯音测听验证样本中，以 PTA4>20 dB 和 PTA4>35 dB 作为客观结局，将自评主结局划分为真阳性、真阴性、假阴性和假阳性，并进一步用多变量 Logistic 回归探索假阴性/假阳性的相关因素。",
    "解释边界", "本步骤不重新训练机器学习模型；新增的是模型亚组性能和自评结局错分机制分析，用于回应模型泛化和自评结局噪声问题。"
  )
  write_csv(method_note, file.path(TABLE_DIR, "subgroup_error_analysis_method_note.csv"))
}

main <- function() {
  charls_pred <- prepare_prediction_dataset("CHARLS")
  nhanes_pred <- prepare_prediction_dataset("NHANES")
  pred_all <- bind_rows(charls_pred, nhanes_pred)
  subgroup_perf <- build_subgroup_performance(pred_all)

  audio_df <- read_required(config$audio_derived_path)
  error_dist <- build_error_distribution(audio_df)
  error_models <- build_error_factor_models(audio_df)

  write_csv(pred_all, file.path(CLEAN_DIR, "best_model_internal_test_predictions_with_subgroups.csv"))
  write_csv(subgroup_perf, file.path(TABLE_DIR, "best_model_subgroup_performance.csv"))
  write_csv(error_dist, file.path(TABLE_DIR, "self_report_audiometry_error_distribution.csv"))
  write_csv(error_models, file.path(TABLE_DIR, "self_report_audiometry_error_factor_models.csv"))

  plot_subgroup_auc(subgroup_perf)
  plot_subgroup_calibration(subgroup_perf)
  plot_error_distribution(error_dist)
  plot_error_factor_forest(error_models)
  write_method_note()

  message("Step 15 subgroup performance and outcome error analysis completed.")
  message(sprintf("Tables: %s", normalizePath(TABLE_DIR, winslash = "/", mustWork = TRUE)))
  message(sprintf("Plots: %s", normalizePath(PLOT_DIR, winslash = "/", mustWork = TRUE)))
}

main()
