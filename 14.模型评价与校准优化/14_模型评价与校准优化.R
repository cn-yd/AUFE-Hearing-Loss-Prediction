suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(tidyr)
  library(stringr)
  library(purrr)
  library(tibble)
  library(ggplot2)
  library(pROC)
})

find_project_root <- function() {
  cwd <- normalizePath(getwd(), winslash = "/", mustWork = FALSE)
  if (basename(cwd) == "14.模型评价与校准优化") {
    return(dirname(cwd))
  }
  cwd
}

PROJECT_ROOT <- find_project_root()
source(file.path(PROJECT_ROOT, "00_plot_style.R"))
WORK_DIR <- file.path(PROJECT_ROOT, "14.模型评价与校准优化")
CLEAN_DIR <- file.path(WORK_DIR, "clean")
TABLE_DIR <- file.path(WORK_DIR, "table")
PLOT_DIR <- file.path(WORK_DIR, "plot")

dir.create(CLEAN_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(TABLE_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(PLOT_DIR, recursive = TRUE, showWarnings = FALSE)

config <- list(
  seed = 20260428L,
  bootstrap_repeats = 500L,
  dca_thresholds = seq(0.05, 0.80, by = 0.01),
  calibration_bins = 10L,
  charls_pred_path = file.path(PROJECT_ROOT, "09.CHARLS机器学习建模", "clean", "charls_ml_test_predictions.csv"),
  nhanes_pred_path = file.path(PROJECT_ROOT, "10.NHANES机器学习建模", "clean", "nhanes_ml_test_predictions.csv"),
  cross_pred_path = file.path(PROJECT_ROOT, "11.跨队列外部验证", "clean", "cross_cohort_external_validation_predictions.csv"),
  cross_recalibrated_pred_path = file.path(PROJECT_ROOT, "11.跨队列外部验证", "clean", "cross_cohort_recalibrated_predictions.csv"),
  audio_pred_path = file.path(PROJECT_ROOT, "12.NHANES纯音测听验证", "clean", "audiometry_validation_predictions.csv"),
  strict_pred_path = file.path(PROJECT_ROOT, "13.敏感性分析", "clean", "sensitivity_strict_ml_predictions.csv")
)

set.seed(config$seed)

label_dataset <- function(x) {
  case_when(
    x == "CHARLS" ~ "CHARLS（中国）",
    x == "NHANES" ~ "NHANES（美国）",
    TRUE ~ as.character(x)
  )
}

label_validation <- function(x) {
  case_when(
    x == "internal_test" ~ "内部测试集",
    x == "external" ~ "跨队列外部验证",
    x == "external_recalibration_evaluation" ~ "跨队列再校准评价集",
    x == "development_apparent" ~ "开发队列表观验证",
    x == "self_report_model_applied_to_audiometry_sample" ~ "自评模型用于测听样本",
    x == "audiometry_internal_test" ~ "测听结局内部测试集",
    TRUE ~ as.character(x)
  )
}

label_outcome <- function(x) {
  case_when(
    x == "main" ~ "自评听力损失主结局",
    x == "strict" ~ "自评听力损失严格结局",
    x == "self_main" ~ "自评听力损失主结局",
    x == "pta20" ~ "纯音测听 PTA4>20 dB",
    x == "pta35" ~ "纯音测听 PTA4>35 dB",
    TRUE ~ as.character(x)
  )
}

label_recalibration_method <- function(x) {
  recode(
    as.character(x),
    not_applicable = "不适用",
    uncalibrated = "未再校准",
    intercept_only = "截距校准",
    logistic = "Logistic再校准",
    isotonic = "Isotonic再校准",
    .default = as.character(x)
  )
}

read_required <- function(path) {
  if (!file.exists(path)) {
    stop(sprintf("Input not found: %s", path))
  }
  readr::read_csv(path, show_col_types = FALSE, progress = FALSE)
}

safe_auc <- function(truth, prob) {
  truth01 <- as.integer(truth == "Yes")
  if (length(unique(truth01[!is.na(truth01)])) < 2L) {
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

safe_prauc <- function(truth, prob) {
  truth01 <- as.integer(truth == "Yes")
  ok <- !is.na(truth01) & !is.na(prob)
  truth01 <- truth01[ok]
  prob <- prob[ok]
  if (length(truth01) == 0L || sum(truth01 == 1L) == 0L || sum(truth01 == 0L) == 0L) {
    return(NA_real_)
  }
  ord <- order(prob, decreasing = TRUE)
  y <- truth01[ord]
  tp <- cumsum(y == 1L)
  fp <- cumsum(y == 0L)
  recall <- tp / sum(y == 1L)
  precision <- tp / pmax(tp + fp, 1)
  recall <- c(0, recall)
  precision <- c(precision[1], precision)
  sum(diff(recall) * (head(precision, -1) + tail(precision, -1)) / 2)
}

safe_brier <- function(truth, prob) {
  truth01 <- as.integer(truth == "Yes")
  mean((truth01 - prob)^2, na.rm = TRUE)
}

safe_logloss <- function(truth, prob) {
  truth01 <- as.integer(truth == "Yes")
  prob <- pmin(pmax(prob, 1e-15), 1 - 1e-15)
  -mean(truth01 * log(prob) + (1 - truth01) * log(1 - prob), na.rm = TRUE)
}

safe_calibration <- function(truth, prob) {
  truth01 <- as.integer(truth == "Yes")
  ok <- !is.na(truth01) & !is.na(prob) & prob > 0 & prob < 1
  if (sum(ok) < 20L || length(unique(truth01[ok])) < 2L) {
    return(tibble(calibration_intercept = NA_real_, calibration_slope = NA_real_))
  }
  logit_prob <- qlogis(prob[ok])
  fit <- tryCatch(
    glm(truth01[ok] ~ logit_prob, family = binomial()),
    error = function(e) NULL,
    warning = function(w) suppressWarnings(glm(truth01[ok] ~ logit_prob, family = binomial()))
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

calc_metrics <- function(dat) {
  n <- nrow(dat)
  events <- sum(dat$truth == "Yes", na.rm = TRUE)
  tibble(
    n = n,
    events = events,
    event_rate = events / n,
    mean_predicted_risk = mean(dat$prob_Yes, na.rm = TRUE),
    auroc = safe_auc(dat$truth, dat$prob_Yes),
    pr_auc = safe_prauc(dat$truth, dat$prob_Yes),
    brier = safe_brier(dat$truth, dat$prob_Yes),
    logloss = safe_logloss(dat$truth, dat$prob_Yes)
  ) |>
    bind_cols(safe_calibration(dat$truth, dat$prob_Yes))
}

bootstrap_auc_ci <- function(dat, repeats = 500L) {
  n <- nrow(dat)
  if (n < 20L || length(unique(dat$truth)) < 2L) {
    return(tibble(auc_boot_mean = NA_real_, auc_ci_low = NA_real_, auc_ci_high = NA_real_, bootstrap_repeats = repeats))
  }
  aucs <- replicate(repeats, {
    idx <- sample.int(n, size = n, replace = TRUE)
    d <- dat[idx, , drop = FALSE]
    if (length(unique(d$truth)) < 2L) {
      return(NA_real_)
    }
    safe_auc(d$truth, d$prob_Yes)
  })
  tibble(
    auc_boot_mean = mean(aucs, na.rm = TRUE),
    auc_ci_low = unname(quantile(aucs, 0.025, na.rm = TRUE)),
    auc_ci_high = unname(quantile(aucs, 0.975, na.rm = TRUE)),
    bootstrap_repeats = repeats
  )
}

standardize_internal <- function(dat, source_dataset) {
  dat |>
    mutate(
      analysis_source = paste0(tolower(source_dataset), "_internal_main"),
      scenario_id = paste0(tolower(source_dataset), "_internal_main"),
      scenario_label_cn = paste0(label_dataset(source_dataset), "自评主结局内部测试"),
      source_dataset = source_dataset,
      source_dataset_label = label_dataset(source_dataset),
      train_dataset = source_dataset,
      train_dataset_label = label_dataset(source_dataset),
      target_dataset = source_dataset,
      target_dataset_label = label_dataset(source_dataset),
      validation_type = "internal_test",
      validation_type_label_cn = label_validation("internal_test"),
      outcome_id = "main",
      outcome_label_cn = label_outcome("main")
    )
}

standardize_cross <- function(dat) {
  dat |>
    mutate(
      analysis_source = "cross_cohort_validation",
      scenario_id = paste0(tolower(train_dataset), "_to_", tolower(target_dataset), "_", validation_type),
      scenario_label_cn = paste0(
        label_dataset(train_dataset), " -> ", label_dataset(target_dataset),
        if_else(validation_type == "external", "外部验证", "表观验证")
      ),
      source_dataset = target_dataset,
      source_dataset_label = label_dataset(target_dataset),
      train_dataset_label = label_dataset(train_dataset),
      target_dataset_label = label_dataset(target_dataset),
      validation_type_label_cn = label_validation(validation_type),
      outcome_id = "main",
      outcome_label_cn = label_outcome("main")
    )
}

standardize_cross_recalibrated <- function(dat) {
  dat |>
    mutate(
      recalibration_method = as.character(recalibration_method),
      recalibration_method_label_cn = label_recalibration_method(recalibration_method),
      analysis_source = "cross_cohort_recalibration",
      scenario_id = paste0(
        tolower(train_dataset), "_to_", tolower(target_dataset),
        "_external_recalibration_", recalibration_method
      ),
      scenario_label_cn = paste0(
        label_dataset(train_dataset), " -> ", label_dataset(target_dataset),
        "再校准评价：", recalibration_method_label_cn
      ),
      source_dataset = target_dataset,
      source_dataset_label = label_dataset(target_dataset),
      train_dataset_label = label_dataset(train_dataset),
      target_dataset_label = label_dataset(target_dataset),
      validation_type_label_cn = label_validation(validation_type),
      outcome_id = "main",
      outcome_label_cn = label_outcome("main")
    )
}

standardize_audio <- function(dat) {
  dat |>
    mutate(
      analysis_source = "nhanes_audiometry_validation",
      scenario_id = paste0("nhanes_audio_", outcome_id, "_", validation_type),
      scenario_label_cn = paste0(label_outcome(outcome_id), "：", label_validation(validation_type)),
      source_dataset = "NHANES",
      source_dataset_label = label_dataset("NHANES"),
      train_dataset = "NHANES",
      train_dataset_label = label_dataset("NHANES"),
      target_dataset = "NHANES",
      target_dataset_label = label_dataset("NHANES"),
      validation_type_label_cn = label_validation(validation_type),
      outcome_label_cn = label_outcome(outcome_id)
    )
}

standardize_strict <- function(dat) {
  dat |>
    mutate(
      analysis_source = paste0(tolower(source_dataset), "_strict_sensitivity"),
      scenario_id = paste0(tolower(source_dataset), "_strict_internal"),
      scenario_label_cn = paste0(label_dataset(source_dataset), "严格自评结局内部测试"),
      source_dataset_label = label_dataset(source_dataset),
      train_dataset = source_dataset,
      train_dataset_label = label_dataset(source_dataset),
      target_dataset = source_dataset,
      target_dataset_label = label_dataset(source_dataset),
      validation_type = "internal_test",
      validation_type_label_cn = label_validation("internal_test"),
      outcome_label_cn = label_outcome(outcome_id)
    )
}

required_cols <- c(
  "analysis_source", "scenario_id", "scenario_label_cn",
  "source_dataset", "source_dataset_label",
  "train_dataset", "train_dataset_label",
  "target_dataset", "target_dataset_label",
  "validation_type", "validation_type_label_cn",
  "recalibration_method", "recalibration_method_label_cn",
  "outcome_id", "outcome_label_cn",
  "model_id", "model_label_cn", "truth", "prob_Yes"
)

bind_prediction_sources <- function() {
  charls <- read_required(config$charls_pred_path) |>
    standardize_internal("CHARLS")
  nhanes <- read_required(config$nhanes_pred_path) |>
    standardize_internal("NHANES")
  cross <- read_required(config$cross_pred_path) |>
    standardize_cross()
  cross_recalibrated <- read_required(config$cross_recalibrated_pred_path) |>
    standardize_cross_recalibrated()
  audio <- read_required(config$audio_pred_path) |>
    standardize_audio()
  strict <- read_required(config$strict_pred_path) |>
    standardize_strict()

  bind_rows(charls, nhanes, cross, cross_recalibrated, audio, strict) |>
    mutate(
      truth = factor(truth, levels = c("No", "Yes")),
      prob_Yes = as.numeric(prob_Yes),
      model_label_cn = coalesce(model_label_cn, model_id),
      recalibration_method = coalesce(as.character(recalibration_method), "not_applicable"),
      recalibration_method_label_cn = coalesce(
        recalibration_method_label_cn,
        label_recalibration_method(recalibration_method)
      )
    ) |>
    select(any_of(required_cols), everything())
}

all_predictions <- bind_prediction_sources()

if (nrow(all_predictions) == 0L) {
  stop("No predictions were loaded.")
}

readr::write_csv(all_predictions, file.path(CLEAN_DIR, "model_evaluation_all_predictions.csv"))

performance_all <- all_predictions |>
  group_by(
    analysis_source, scenario_id, scenario_label_cn,
    source_dataset, source_dataset_label,
    train_dataset, train_dataset_label,
    target_dataset, target_dataset_label,
    validation_type, validation_type_label_cn,
    recalibration_method, recalibration_method_label_cn,
    outcome_id, outcome_label_cn,
    model_id, model_label_cn
  ) |>
  group_modify(~ calc_metrics(.x)) |>
  ungroup() |>
  arrange(scenario_id, desc(auroc), brier)

readr::write_csv(performance_all, file.path(TABLE_DIR, "model_performance_unified.csv"))

best_models <- performance_all |>
  filter(!is.na(auroc), model_id != "featureless") |>
  group_by(scenario_id) |>
  slice_max(order_by = auroc, n = 1, with_ties = FALSE) |>
  ungroup() |>
  arrange(desc(auroc))

readr::write_csv(best_models, file.path(TABLE_DIR, "model_best_by_scenario.csv"))

recalibrated_best_by_brier <- performance_all |>
  filter(
    analysis_source == "cross_cohort_recalibration",
    recalibration_method != "uncalibrated",
    model_id != "featureless",
    !is.na(brier)
  ) |>
  group_by(train_dataset, target_dataset) |>
  slice_min(order_by = brier, n = 1, with_ties = FALSE) |>
  ungroup()

summary_model_keys <- bind_rows(best_models, recalibrated_best_by_brier) |>
  distinct(scenario_id, model_id, .keep_all = TRUE)

readr::write_csv(recalibrated_best_by_brier, file.path(TABLE_DIR, "cross_cohort_recalibrated_best_by_brier_in_unified_eval.csv"))
readr::write_csv(summary_model_keys, file.path(TABLE_DIR, "model_summary_display_keys.csv"))

bootstrap_auc <- summary_model_keys |>
  select(scenario_id, model_id) |>
  left_join(all_predictions, by = c("scenario_id", "model_id")) |>
  group_by(
    analysis_source, scenario_id, scenario_label_cn,
    source_dataset, source_dataset_label,
    train_dataset, train_dataset_label,
    target_dataset, target_dataset_label,
    validation_type, validation_type_label_cn,
    recalibration_method, recalibration_method_label_cn,
    outcome_id, outcome_label_cn,
    model_id, model_label_cn
  ) |>
  group_modify(~ bootstrap_auc_ci(.x, config$bootstrap_repeats)) |>
  ungroup() |>
  left_join(
    performance_all |>
      select(scenario_id, model_id, auroc, pr_auc, brier, logloss, calibration_intercept, calibration_slope),
    by = c("scenario_id", "model_id")
  ) |>
  arrange(desc(auroc))

readr::write_csv(bootstrap_auc, file.path(TABLE_DIR, "bootstrap_auc_ci.csv"))

calibration_points <- summary_model_keys |>
  select(scenario_id, model_id) |>
  left_join(all_predictions, by = c("scenario_id", "model_id")) |>
  group_by(scenario_id, scenario_label_cn, model_id, model_label_cn) |>
  mutate(
    pred_bin = ntile(prob_Yes, config$calibration_bins)
  ) |>
  group_by(scenario_id, scenario_label_cn, model_id, model_label_cn, pred_bin) |>
  summarise(
    n = n(),
    mean_predicted_risk = mean(prob_Yes, na.rm = TRUE),
    observed_event_rate = mean(truth == "Yes", na.rm = TRUE),
    .groups = "drop"
  )

readr::write_csv(calibration_points, file.path(TABLE_DIR, "calibration_curve_points.csv"))

calc_dca_one <- function(dat, thresholds) {
  y <- as.integer(dat$truth == "Yes")
  p <- dat$prob_Yes
  n <- length(y)
  prevalence <- mean(y == 1L, na.rm = TRUE)
  map_dfr(thresholds, function(pt) {
    pred_pos <- p >= pt
    tp <- sum(pred_pos & y == 1L, na.rm = TRUE)
    fp <- sum(pred_pos & y == 0L, na.rm = TRUE)
    tibble(
      threshold = pt,
      net_benefit = tp / n - fp / n * (pt / (1 - pt)),
      treat_all = prevalence - (1 - prevalence) * (pt / (1 - pt)),
      treat_none = 0
    )
  })
}

dca_points <- summary_model_keys |>
  select(scenario_id, model_id) |>
  left_join(all_predictions, by = c("scenario_id", "model_id")) |>
  group_by(scenario_id, scenario_label_cn, model_id, model_label_cn) |>
  group_modify(~ calc_dca_one(.x, config$dca_thresholds)) |>
  ungroup()

readr::write_csv(dca_points, file.path(TABLE_DIR, "dca_curve_points.csv"))

plot_scenarios <- best_models |>
  mutate(
    keep_for_summary_plot = case_when(
      scenario_id %in% c("charls_internal_main", "nhanes_internal_main", "charls_strict_internal", "nhanes_strict_internal") ~ TRUE,
      scenario_id %in% c(
        "charls_to_nhanes_external",
        "nhanes_to_charls_external",
        "nhanes_audio_pta20_audiometry_internal_test",
        "nhanes_audio_pta35_audiometry_internal_test",
        "nhanes_audio_pta20_self_report_model_applied_to_audiometry_sample",
        "nhanes_audio_pta35_self_report_model_applied_to_audiometry_sample"
      ) ~ TRUE,
      TRUE ~ FALSE
    )
  ) |>
  filter(keep_for_summary_plot) |>
  bind_rows(
    recalibrated_best_by_brier |>
      mutate(keep_for_summary_plot = TRUE)
  ) |>
  distinct(scenario_id, model_id, .keep_all = TRUE)

bootstrap_plot_data <- bootstrap_auc |>
  semi_join(plot_scenarios |> select(scenario_id, model_id), by = c("scenario_id", "model_id")) |>
  mutate(
    scenario_label_cn = reorder(scenario_label_cn, auroc),
    auc_label = sprintf("%.3f (%.3f-%.3f)", auroc, auc_ci_low, auc_ci_high)
  )

auc_forest <- ggplot(bootstrap_plot_data, aes(x = auroc, y = scenario_label_cn)) +
  geom_vline(xintercept = 0.5, linetype = "dashed", color = "grey60") +
  geom_errorbar(aes(xmin = auc_ci_low, xmax = auc_ci_high), width = 0.18, orientation = "y", color = "#355C7D") +
  geom_point(size = 2.8, color = "#C06C54") +
  geom_text(aes(label = auc_label), hjust = -0.05, size = 3.5) +
  coord_cartesian(xlim = c(0.45, min(1, max(bootstrap_plot_data$auc_ci_high, na.rm = TRUE) + 0.12))) +
  labs(
    title = "主要场景最佳模型 AUROC 及 Bootstrap 95% CI",
    x = "AUROC",
    y = NULL
  ) +
  theme_minimal(base_size = 13) +
  theme(
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold")
  )

ggsave(file.path(PLOT_DIR, "model_auc_ci_forest.png"), auc_forest, width = 10.5, height = 6.5, dpi = 320)

calibration_plot_data <- calibration_points |>
  semi_join(plot_scenarios |> select(scenario_id, model_id), by = c("scenario_id", "model_id"))

calibration_plot <- ggplot(calibration_plot_data, aes(x = mean_predicted_risk, y = observed_event_rate)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "grey55") +
  geom_line(color = "#355C7D", linewidth = 0.7) +
  geom_point(aes(size = n), color = "#C06C54", alpha = 0.85) +
  facet_wrap(~ scenario_label_cn, scales = "free", ncol = 1) +
  scale_x_continuous(labels = scales::percent_format(accuracy = 1)) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  labs(
    title = "主要场景最佳模型校准曲线",
    x = "平均预测风险",
    y = "观察事件率",
    size = "样本数"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold"),
    strip.text = element_text(face = "bold")
  )

ggsave(file.path(PLOT_DIR, "calibration_curves.png"), calibration_plot, width = 11, height = 14, dpi = 320)

dca_plot_data <- dca_points |>
  semi_join(plot_scenarios |> select(scenario_id, model_id), by = c("scenario_id", "model_id"))

dca_model_plot <- ggplot(dca_plot_data, aes(x = threshold, y = net_benefit)) +
  geom_hline(yintercept = 0, linetype = "dotted", color = "grey55") +
  geom_line(color = "#355C7D", linewidth = 0.8) +
  geom_line(aes(y = treat_all), color = "#C06C54", linetype = "dashed", linewidth = 0.6) +
  facet_wrap(~ scenario_label_cn, scales = "free_y", ncol = 1) +
  scale_x_continuous(labels = scales::percent_format(accuracy = 1)) +
  labs(
    title = "主要场景最佳模型 DCA 决策曲线",
    subtitle = "蓝线为模型，红色虚线为 treat-all，灰色虚线为 treat-none",
    x = "阈值概率",
    y = "Net benefit"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold"),
    strip.text = element_text(face = "bold")
  )

ggsave(file.path(PLOT_DIR, "dca_curves.png"), dca_model_plot, width = 11, height = 14, dpi = 320)

method_note <- tribble(
  ~item, ~description,
  "输入文件", "读取 09-13 步骤已经生成的测试集、外部验证、纯音测听验证和严格结局敏感性分析预测概率。",
  "跨队列再校准", "额外读取 11 步骤 cross_cohort_recalibrated_predictions.csv，将未再校准、截距校准、Logistic 再校准和 Isotonic 再校准纳入统一评价；该结果基于目标队列拆分出的再校准评价集。",
  "统一指标", "按场景、模型和再校准方法计算 AUROC、PR-AUC、Brier score、logloss、校准截距、校准斜率、平均预测风险和事件率。",
  "Bootstrap CI", paste0("为每个场景 AUROC 最佳的非基线模型计算 ", config$bootstrap_repeats, " 次 Bootstrap 95% CI。"),
  "校准曲线", paste0("每个最佳模型按预测概率分为 ", config$calibration_bins, " 组，比较组内平均预测风险与观察事件率。"),
  "DCA", "按 0.05-0.80 的阈值概率计算 net benefit，并同时给出 treat-all 与 treat-none 参考线。",
  "解释边界", "本步骤评价的是既有模型的区分度、校准和临床决策价值，不重新训练模型，也不改变 09-13 的建模结果。"
)

readr::write_csv(method_note, file.path(TABLE_DIR, "model_evaluation_method_note.csv"))

message("Step 14 completed.")
message(sprintf("Unified performance table: %s", file.path(TABLE_DIR, "model_performance_unified.csv")))
message(sprintf("Bootstrap AUC CI: %s", file.path(TABLE_DIR, "bootstrap_auc_ci.csv")))
message(sprintf("Plots: %s", PLOT_DIR))
