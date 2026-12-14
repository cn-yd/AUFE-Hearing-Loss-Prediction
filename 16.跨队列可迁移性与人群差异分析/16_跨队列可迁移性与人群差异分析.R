suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(tidyr)
  library(stringr)
  library(purrr)
  library(tibble)
  library(ggplot2)
  library(forcats)
  library(scales)
})

find_project_root <- function() {
  cwd <- normalizePath(getwd(), winslash = "/", mustWork = FALSE)
  if (basename(cwd) == "16.跨队列可迁移性与人群差异分析") {
    return(dirname(cwd))
  }
  cwd
}

PROJECT_ROOT <- find_project_root()
source(file.path(PROJECT_ROOT, "00_plot_style.R"))
WORK_DIR <- file.path(PROJECT_ROOT, "16.跨队列可迁移性与人群差异分析")
CLEAN_DIR <- file.path(WORK_DIR, "clean")
TABLE_DIR <- file.path(WORK_DIR, "table")
PLOT_DIR <- file.path(WORK_DIR, "plot")

dir.create(CLEAN_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(TABLE_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(PLOT_DIR, recursive = TRUE, showWarnings = FALSE)

config <- list(
  derived_analysis_path = file.path(PROJECT_ROOT, "05.派生指标构建", "clean", "hearing_derived_analysis.csv"),
  shared_predictor_dictionary_path = file.path(PROJECT_ROOT, "11.跨队列外部验证", "table", "cross_cohort_shared_predictor_dictionary.csv"),
  charls_importance_path = file.path(PROJECT_ROOT, "09.CHARLS机器学习建模", "table", "charls_ml_permutation_importance.csv"),
  nhanes_importance_path = file.path(PROJECT_ROOT, "10.NHANES机器学习建模", "table", "nhanes_ml_permutation_importance.csv"),
  charls_group_dictionary_path = file.path(PROJECT_ROOT, "09.CHARLS机器学习建模", "table", "charls_ml_feature_group_dictionary.csv"),
  nhanes_group_dictionary_path = file.path(PROJECT_ROOT, "10.NHANES机器学习建模", "table", "nhanes_ml_feature_group_dictionary.csv"),
  cross_cohort_best_path = file.path(PROJECT_ROOT, "11.跨队列外部验证", "table", "cross_cohort_best_external_models.csv"),
  recalibration_best_path = file.path(PROJECT_ROOT, "11.跨队列外部验证", "table", "cross_cohort_recalibration_best_by_brier.csv")
)

read_required <- function(path) {
  if (!file.exists(path)) {
    stop(sprintf("Input not found: %s", path))
  }
  readr::read_csv(path, show_col_types = FALSE, progress = FALSE)
}

label_dataset <- function(x) {
  dplyr::case_when(
    x == "CHARLS" ~ "CHARLS（中国）",
    x == "NHANES" ~ "NHANES（美国）",
    TRUE ~ as.character(x)
  )
}

format_num <- function(x, digits = 2) {
  ifelse(is.na(x), NA_character_, formatC(x, digits = digits, format = "f"))
}

coerce_yes_no <- function(x) {
  dplyr::case_when(
    is.na(x) ~ NA_character_,
    as.character(x) %in% c("1", "yes", "Yes", "TRUE", "true", "是", "有") ~ "yes",
    as.character(x) %in% c("0", "no", "No", "FALSE", "false", "否", "无") ~ "no",
    TRUE ~ as.character(x)
  )
}

as_analysis_value <- function(x) {
  if (is.numeric(x)) {
    return(x)
  }
  x <- as.character(x)
  x[x == ""] <- NA_character_
  x
}

is_binary_like <- function(x) {
  vals <- sort(unique(na.omit(as.character(x))))
  length(vals) <= 2
}

smd_continuous <- function(x, group) {
  x <- suppressWarnings(as.numeric(x))
  g <- as.character(group)
  x1 <- x[g == "CHARLS"]
  x2 <- x[g == "NHANES"]
  mean1 <- mean(x1, na.rm = TRUE)
  mean2 <- mean(x2, na.rm = TRUE)
  sd1 <- stats::sd(x1, na.rm = TRUE)
  sd2 <- stats::sd(x2, na.rm = TRUE)
  pooled_sd <- sqrt((sd1^2 + sd2^2) / 2)
  if (!is.finite(pooled_sd) || pooled_sd == 0) {
    return(NA_real_)
  }
  (mean1 - mean2) / pooled_sd
}

smd_binary <- function(x, group) {
  g <- as.character(group)
  vals <- sort(unique(na.omit(as.character(x))))
  if (length(vals) == 0) {
    return(NA_real_)
  }
  event_value <- vals[length(vals)]
  p1 <- mean(as.character(x[g == "CHARLS"]) == event_value, na.rm = TRUE)
  p2 <- mean(as.character(x[g == "NHANES"]) == event_value, na.rm = TRUE)
  pooled_p <- (p1 + p2) / 2
  denom <- sqrt(pooled_p * (1 - pooled_p))
  if (!is.finite(denom) || denom == 0) {
    return(NA_real_)
  }
  (p1 - p2) / denom
}

max_category_prop_diff <- function(x, group) {
  g <- as.character(group)
  vals <- sort(unique(na.omit(as.character(x))))
  if (length(vals) == 0) {
    return(NA_real_)
  }
  diffs <- map_dbl(vals, \(v) {
    p1 <- mean(as.character(x[g == "CHARLS"]) == v, na.rm = TRUE)
    p2 <- mean(as.character(x[g == "NHANES"]) == v, na.rm = TRUE)
    abs(p1 - p2)
  })
  max(diffs, na.rm = TRUE)
}

summarise_continuous_by_dataset <- function(df, variable) {
  df |>
    group_by(source_dataset) |>
    summarise(
      n_non_missing = sum(!is.na(.data[[variable]])),
      missing_rate = mean(is.na(.data[[variable]])),
      mean = mean(as.numeric(.data[[variable]]), na.rm = TRUE),
      sd = stats::sd(as.numeric(.data[[variable]]), na.rm = TRUE),
      median = stats::median(as.numeric(.data[[variable]]), na.rm = TRUE),
      q25 = stats::quantile(as.numeric(.data[[variable]]), 0.25, na.rm = TRUE, names = FALSE),
      q75 = stats::quantile(as.numeric(.data[[variable]]), 0.75, na.rm = TRUE, names = FALSE),
      .groups = "drop"
    ) |>
    mutate(
      summary = sprintf(
        "%s±%s; %s [%s, %s]",
        format_num(mean), format_num(sd), format_num(median),
        format_num(q25), format_num(q75)
      )
    ) |>
    select(source_dataset, n_non_missing, missing_rate, summary)
}

summarise_categorical_by_dataset <- function(df, variable) {
  df |>
    group_by(source_dataset) |>
    summarise(
      n_non_missing = sum(!is.na(.data[[variable]])),
      missing_rate = mean(is.na(.data[[variable]])),
      top_category = {
        vals <- na.omit(as.character(.data[[variable]]))
        if (length(vals) == 0) {
          NA_character_
        } else {
          names(sort(table(vals), decreasing = TRUE))[1]
        }
      },
      top_category_prop = {
        vals <- na.omit(as.character(.data[[variable]]))
        if (length(vals) == 0) {
          NA_real_
        } else {
          max(prop.table(table(vals)))
        }
      },
      .groups = "drop"
    ) |>
    mutate(summary = sprintf("%s (%s%%)", top_category, format_num(top_category_prop * 100, 1))) |>
    select(source_dataset, n_non_missing, missing_rate, summary)
}

classify_variable_type <- function(x) {
  if (is_binary_like(x)) {
    return("binary")
  }
  if (is.numeric(x)) {
    return("continuous")
  }
  "categorical"
}

make_covariate_shift_summary <- function(df, predictor_dictionary) {
  available_predictors <- intersect(predictor_dictionary$variable, names(df))
  map_dfr(available_predictors, \(var) {
    x <- as_analysis_value(df[[var]])
    variable_type <- classify_variable_type(x)
    by_dataset <- if (variable_type == "continuous") {
      summarise_continuous_by_dataset(df, var)
    } else {
      summarise_categorical_by_dataset(df, var)
    }

    wide <- by_dataset |>
      mutate(
        source_dataset_label = label_dataset(source_dataset),
        missing_pct = missing_rate * 100
      ) |>
      select(source_dataset, n_non_missing, missing_rate, missing_pct, summary) |>
      pivot_wider(
        names_from = source_dataset,
        values_from = c(n_non_missing, missing_rate, missing_pct, summary),
        names_glue = "{source_dataset}_{.value}"
      )

    smd <- dplyr::case_when(
      variable_type == "continuous" ~ smd_continuous(x, df$source_dataset),
      variable_type == "binary" ~ smd_binary(x, df$source_dataset),
      TRUE ~ NA_real_
    )
    max_prop_diff <- if (variable_type == "categorical") {
      max_category_prop_diff(x, df$source_dataset)
    } else {
      NA_real_
    }
    missing_rate_gap <- abs(wide$CHARLS_missing_rate - wide$NHANES_missing_rate)
    distribution_shift_index <- if_else(
      variable_type %in% c("continuous", "binary"),
      abs(smd),
      max_prop_diff
    )

    tibble(variable = var) |>
      left_join(predictor_dictionary, by = "variable") |>
      bind_cols(wide) |>
      mutate(
        variable_type = variable_type,
        smd = smd,
        abs_smd = abs(smd),
        max_category_prop_diff = max_prop_diff,
        missing_rate_gap = missing_rate_gap,
        distribution_shift_index = distribution_shift_index,
        distribution_shift_level = case_when(
          is.na(distribution_shift_index) ~ "无法计算",
          distribution_shift_index >= 0.50 ~ "高差异",
          distribution_shift_index >= 0.20 ~ "中等差异",
          distribution_shift_index >= 0.10 ~ "轻度差异",
          TRUE ~ "低差异"
        )
      )
  }) |>
    arrange(desc(distribution_shift_index), desc(missing_rate_gap), variable)
}

read_importance <- function(path, dataset) {
  if (!file.exists(path)) {
    return(tibble())
  }
  readr::read_csv(path, show_col_types = FALSE, progress = FALSE) |>
    transmute(
      source_dataset = dataset,
      source_dataset_label = label_dataset(dataset),
      best_model_id,
      best_model_label_cn,
      variable,
      label_cn,
      importance_auc_drop = as.numeric(importance_auc_drop),
      positive_importance_auc_drop = pmax(importance_auc_drop, 0, na.rm = TRUE)
    )
}

build_group_dictionary <- function(charls_group_dictionary, nhanes_group_dictionary) {
  bind_rows(
    charls_group_dictionary |> mutate(dictionary_source = "CHARLS"),
    nhanes_group_dictionary |> mutate(dictionary_source = "NHANES")
  ) |>
    mutate(
      feature_group = case_when(
        feature_group %in% c("base_raw", "base_engineered", "demographic", "lifestyle") ~ "基础/生活方式",
        feature_group %in% c("cardiometabolic") ~ "心代谢变量",
        feature_group %in% c("functional", "extended_engineered") ~ "功能/交互变量",
        feature_group %in% c("cognition") ~ "认知功能变量",
        feature_group %in% c("comorbidity") ~ "共病变量",
        feature_group %in% c("healthcare_social_wealth", "healthcare_social_work") ~ "医疗/社会经济变量",
        feature_group %in% c("hearing_exposure") ~ "噪声/听力暴露",
        TRUE ~ feature_group_label_cn
      ),
      feature_group_label_cn = feature_group
    ) |>
    arrange(variable, dictionary_source) |>
    group_by(variable) |>
    summarise(
      feature_group = first(na.omit(feature_group)),
      feature_group_label_cn = first(na.omit(feature_group_label_cn)),
      .groups = "drop"
    )
}

make_transferability_risk <- function(shift_summary, importance_tbl, group_dictionary) {
  importance_wide <- importance_tbl |>
    group_by(variable) |>
    summarise(
      charls_best_model = first(best_model_label_cn[source_dataset == "CHARLS"]),
      nhanes_best_model = first(best_model_label_cn[source_dataset == "NHANES"]),
      charls_importance_auc_drop = sum(positive_importance_auc_drop[source_dataset == "CHARLS"], na.rm = TRUE),
      nhanes_importance_auc_drop = sum(positive_importance_auc_drop[source_dataset == "NHANES"], na.rm = TRUE),
      max_importance_auc_drop = max(positive_importance_auc_drop, na.rm = TRUE),
      mean_importance_auc_drop = mean(positive_importance_auc_drop, na.rm = TRUE),
      .groups = "drop"
    ) |>
    mutate(
      max_importance_auc_drop = if_else(is.infinite(max_importance_auc_drop), NA_real_, max_importance_auc_drop),
      mean_importance_auc_drop = if_else(is.nan(mean_importance_auc_drop), NA_real_, mean_importance_auc_drop)
    )

  shift_summary |>
    left_join(importance_wide, by = "variable") |>
    left_join(group_dictionary, by = "variable") |>
    mutate(
      feature_group_label_cn = coalesce(feature_group_label_cn, "未分组共享变量"),
      charls_importance_auc_drop = coalesce(charls_importance_auc_drop, 0),
      nhanes_importance_auc_drop = coalesce(nhanes_importance_auc_drop, 0),
      max_importance_auc_drop = coalesce(max_importance_auc_drop, 0),
      mean_importance_auc_drop = coalesce(mean_importance_auc_drop, 0),
      transferability_risk_score = distribution_shift_index * max_importance_auc_drop,
      risk_level = case_when(
        is.na(transferability_risk_score) ~ "无法评估",
        transferability_risk_score >= stats::quantile(transferability_risk_score, 0.80, na.rm = TRUE) &
          distribution_shift_index >= 0.20 & max_importance_auc_drop > 0 ~ "高迁移风险",
        distribution_shift_index >= 0.20 & max_importance_auc_drop > 0 ~ "中等迁移风险",
        distribution_shift_index >= 0.20 ~ "分布差异明显但当前重要度低",
        max_importance_auc_drop > 0 ~ "模型重要但分布差异低",
        TRUE ~ "低迁移风险"
      )
    ) |>
    arrange(desc(transferability_risk_score), desc(distribution_shift_index), desc(max_importance_auc_drop))
}

make_group_shift_summary <- function(transfer_tbl) {
  transfer_tbl |>
    group_by(feature_group_label_cn) |>
    summarise(
      n_variables = n(),
      mean_distribution_shift_index = mean(distribution_shift_index, na.rm = TRUE),
      median_distribution_shift_index = median(distribution_shift_index, na.rm = TRUE),
      max_distribution_shift_index = max(distribution_shift_index, na.rm = TRUE),
      mean_importance_auc_drop = mean(max_importance_auc_drop, na.rm = TRUE),
      max_importance_auc_drop = max(max_importance_auc_drop, na.rm = TRUE),
      total_transferability_risk_score = sum(transferability_risk_score, na.rm = TRUE),
      top_risk_variables = paste(head(label_cn[order(transferability_risk_score, decreasing = TRUE)], 5), collapse = "；"),
      .groups = "drop"
    ) |>
    arrange(desc(total_transferability_risk_score))
}

make_performance_note <- function(cross_best, recal_best) {
  if (nrow(cross_best) == 0 && nrow(recal_best) == 0) {
    return(tibble(
      item = "外部验证解释",
      content = "未找到第 11 步外部验证结果。当前分析仍可用于描述协变量分布差异，但不能直接连接 AUC 与再校准结果。"
    ))
  }

  cross_note <- if (nrow(cross_best) > 0) {
    cross_best |>
      transmute(
        item = paste0(train_dataset_label, " → ", target_dataset_label, " 外部验证最佳模型"),
        content = sprintf(
          "%s，AUC=%.3f，Brier=%.3f，观察事件率=%.1f%%，平均预测风险=%.1f%%。",
          best_model_label_cn, external_auc, brier,
          observed_event_rate * 100, mean_predicted_risk * 100
        )
      )
  } else {
    tibble()
  }

  recal_note <- if (nrow(recal_best) > 0) {
    recal_best |>
      transmute(
        item = paste0(train_dataset_label, " → ", target_dataset_label, " 最佳再校准"),
        content = sprintf(
          "%s 模型经 %s 再校准后，评估集 AUC=%.3f，Brier=%.3f，观察事件率=%.1f%%，平均预测风险=%.1f%%。AUC 主要反映排序能力，因此再校准通常改善 Brier 和风险水平，但难以显著提高 AUC。",
          best_model_label_cn, best_recalibration_method, evaluation_auc, evaluation_brier,
          observed_event_rate * 100, mean_predicted_risk * 100
        )
      )
  } else {
    tibble()
  }

  bind_rows(cross_note, recal_note)
}

build_method_note <- function() {
  tibble(
    item = c(
      "分析目的",
      "分布差异指标",
      "迁移风险评分",
      "解释边界"
    ),
    content = c(
      "本步骤不重新训练模型，而是解释跨队列外部验证 AUC 偏低的潜在来源：CHARLS 与 NHANES 的共享协变量分布差异，以及这些变量在各自模型中的预测重要度。",
      "连续变量使用标准化均数差（SMD）；二分类变量使用二分类 SMD；多分类变量使用最大类别比例差。数值越大，表示两个队列在人群结构或测量分布上越不相似。",
      "迁移风险评分 = 分布差异指数 × 两队列模型中的最大正向置换重要度（AUC drop）。高分变量表示该变量既存在明显跨队列差异，又对模型排序有贡献，可能限制模型迁移。",
      "该分析用于解释可迁移性问题，不能证明因果关系。若变量定义或测量方式在两队列间不完全一致，分布差异也可能反映测量差异，而不只是人群真实差异。"
    )
  )
}

plot_covariate_shift <- function(shift_summary) {
  plot_df <- shift_summary |>
    filter(!is.na(distribution_shift_index)) |>
    slice_max(distribution_shift_index, n = 25, with_ties = FALSE) |>
    mutate(
      label_cn = fct_reorder(label_cn, distribution_shift_index),
      shift_metric_label = if_else(variable_type == "categorical", "最大类别比例差", "|SMD|")
    )

  p <- ggplot(plot_df, aes(x = distribution_shift_index, y = label_cn, color = distribution_shift_level)) +
    geom_segment(aes(x = 0, xend = distribution_shift_index, yend = label_cn), color = "grey72", linewidth = 0.55) +
    geom_point(size = 3) +
    facet_wrap(~shift_metric_label, scales = "free_x") +
    scale_color_manual(
      values = c("高差异" = "#b23a2e", "中等差异" = "#d98b2b", "轻度差异" = "#3a7ca5", "低差异" = "#777777", "无法计算" = "#aaaaaa")
    ) +
    labs(
      title = "CHARLS 与 NHANES 共享变量分布差异",
      subtitle = "连续/二分类变量显示 |SMD|，多分类变量显示最大类别比例差",
      x = "分布差异指数",
      y = NULL,
      color = "差异等级"
    ) +
    theme_minimal(base_size = 13) +
    theme(
      plot.title = element_text(face = "bold", size = 16),
      legend.position = "bottom",
      panel.grid.major.y = element_blank()
    )

  ggsave(file.path(PLOT_DIR, "covariate_shift_smd_lollipop.png"), p, width = 10, height = 7.2, dpi = 320)
  invisible(p)
}

plot_shift_importance_quadrant <- function(transfer_tbl) {
  label_df <- transfer_tbl |>
    filter(!is.na(transferability_risk_score)) |>
    slice_max(transferability_risk_score, n = 12, with_ties = FALSE)

  x_cut <- 0.20
  y_cut <- transfer_tbl |>
    filter(max_importance_auc_drop > 0) |>
    summarise(cut = median(max_importance_auc_drop, na.rm = TRUE)) |>
    pull(cut)
  if (!is.finite(y_cut) || is.na(y_cut)) {
    y_cut <- 0
  }

  p <- ggplot(
    transfer_tbl |> filter(!is.na(distribution_shift_index)),
    aes(x = distribution_shift_index, y = max_importance_auc_drop, size = transferability_risk_score, color = feature_group_label_cn)
  ) +
    geom_vline(xintercept = x_cut, linetype = "dashed", color = "grey55") +
    geom_hline(yintercept = y_cut, linetype = "dashed", color = "grey55") +
    geom_point(alpha = 0.78) +
    geom_text(
      data = label_df,
      aes(label = label_cn),
      size = 3.6,
      check_overlap = TRUE,
      vjust = -0.7,
      show.legend = FALSE
    ) +
    scale_size_continuous(range = c(1.8, 8), labels = label_number(accuracy = 0.001)) +
    labs(
      title = "变量分布差异与模型重要度的交叉识别",
      subtitle = "右上象限变量更可能限制跨队列迁移：分布差异大，且对模型排序贡献较高",
      x = "跨队列分布差异指数",
      y = "最大正向置换重要度（AUC drop）",
      color = "变量域",
      size = "迁移风险评分"
    ) +
    theme_minimal(base_size = 13) +
    theme(
      plot.title = element_text(face = "bold", size = 16),
      legend.position = "right",
      panel.grid.minor = element_blank()
    )

  ggsave(file.path(PLOT_DIR, "shift_importance_quadrant.png"), p, width = 10.5, height = 7.2, dpi = 320)
  invisible(p)
}

plot_group_shift_importance <- function(group_summary) {
  plot_df <- group_summary |>
    mutate(feature_group_label_cn = fct_reorder(feature_group_label_cn, total_transferability_risk_score))

  p <- ggplot(plot_df, aes(x = total_transferability_risk_score, y = feature_group_label_cn, fill = mean_distribution_shift_index)) +
    geom_col(width = 0.68, color = "grey25", linewidth = 0.2) +
    scale_fill_gradient(low = "#e6f0f0", high = "#b23a2e", labels = label_number(accuracy = 0.01)) +
    labs(
      title = "变量域层面的跨队列迁移风险",
      subtitle = "柱长为变量域迁移风险评分总和，颜色为平均分布差异指数",
      x = "迁移风险评分总和",
      y = NULL,
      fill = "平均分布差异"
    ) +
    theme_minimal(base_size = 13) +
    theme(
      plot.title = element_text(face = "bold", size = 16),
      panel.grid.major.y = element_blank(),
      legend.position = "right"
    )

  ggsave(file.path(PLOT_DIR, "group_shift_importance_heatmap.png"), p, width = 9.5, height = 5.6, dpi = 320)
  invisible(p)
}

main <- function() {
  source_df <- read_required(config$derived_analysis_path)
  predictor_dictionary <- read_required(config$shared_predictor_dictionary_path)
  charls_importance <- read_importance(config$charls_importance_path, "CHARLS")
  nhanes_importance <- read_importance(config$nhanes_importance_path, "NHANES")
  charls_group_dictionary <- read_required(config$charls_group_dictionary_path)
  nhanes_group_dictionary <- read_required(config$nhanes_group_dictionary_path)
  cross_best <- if (file.exists(config$cross_cohort_best_path)) read_required(config$cross_cohort_best_path) else tibble()
  recal_best <- if (file.exists(config$recalibration_best_path)) read_required(config$recalibration_best_path) else tibble()

  analysis_df <- source_df |>
    filter(source_dataset %in% c("CHARLS", "NHANES")) |>
    mutate(across(where(is.character), \(x) na_if(x, ""))) |>
    select(any_of(c("source_dataset", predictor_dictionary$variable))) |>
    mutate(across(where(is.character), coerce_yes_no))

  shift_summary <- make_covariate_shift_summary(analysis_df, predictor_dictionary)
  importance_tbl <- bind_rows(charls_importance, nhanes_importance)
  group_dictionary <- build_group_dictionary(charls_group_dictionary, nhanes_group_dictionary)
  transfer_tbl <- make_transferability_risk(shift_summary, importance_tbl, group_dictionary)
  group_summary <- make_group_shift_summary(transfer_tbl)
  performance_note <- make_performance_note(cross_best, recal_best)
  method_note <- bind_rows(build_method_note(), performance_note)

  write_csv(analysis_df, file.path(CLEAN_DIR, "cross_cohort_transferability_analysis_dataset.csv"))
  write_csv(shift_summary, file.path(TABLE_DIR, "covariate_shift_summary.csv"))
  write_csv(transfer_tbl, file.path(TABLE_DIR, "transferability_risk_variables.csv"))
  write_csv(group_summary, file.path(TABLE_DIR, "transferability_risk_by_feature_group.csv"))
  write_csv(method_note, file.path(TABLE_DIR, "cross_cohort_transferability_method_note.csv"))

  plot_covariate_shift(shift_summary)
  plot_shift_importance_quadrant(transfer_tbl)
  plot_group_shift_importance(group_summary)

  message("Cross-cohort transferability analysis completed.")
  message("Variables analysed: ", nrow(shift_summary))
  message("High transferability-risk variables: ", sum(transfer_tbl$risk_level == "高迁移风险", na.rm = TRUE))
  message("Output: ", normalizePath(WORK_DIR, winslash = "/", mustWork = TRUE))
}

main()
