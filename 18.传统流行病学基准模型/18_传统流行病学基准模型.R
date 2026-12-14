suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(tidyr)
  library(stringr)
  library(purrr)
  library(tibble)
  library(ggplot2)
  library(forcats)
  library(survey)
  library(broom)
})

options(survey.lonely.psu = "adjust")

find_project_root <- function() {
  cwd <- normalizePath(getwd(), winslash = "/", mustWork = FALSE)
  if (basename(cwd) == "18.传统流行病学基准模型") {
    return(dirname(cwd))
  }
  cwd
}

PROJECT_ROOT <- find_project_root()
source(file.path(PROJECT_ROOT, "00_plot_style.R"))
WORK_DIR <- file.path(PROJECT_ROOT, "18.传统流行病学基准模型")
CLEAN_DIR <- file.path(WORK_DIR, "clean")
TABLE_DIR <- file.path(WORK_DIR, "table")
PLOT_DIR <- file.path(WORK_DIR, "plot")

dir.create(CLEAN_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(TABLE_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(PLOT_DIR, recursive = TRUE, showWarnings = FALSE)

config <- list(
  derived_analysis_path = file.path(PROJECT_ROOT, "05.派生指标构建", "clean", "hearing_derived_analysis.csv"),
  charls_importance_path = file.path(PROJECT_ROOT, "09.CHARLS机器学习建模", "table", "charls_ml_permutation_importance.csv"),
  nhanes_importance_path = file.path(PROJECT_ROOT, "10.NHANES机器学习建模", "table", "nhanes_ml_permutation_importance.csv"),
  transferability_risk_path = file.path(PROJECT_ROOT, "16.跨队列可迁移性与人群差异分析", "table", "transferability_risk_variables.csv"),
  outcome = "hearing_loss_self_main"
)

core_model_vars <- c(
  "age_10y", "whtr_0_1", "sex", "education_group", "smoking",
  "self_rated_health", "hypertension_enhanced", "diabetes_enhanced",
  "comorbidity_count", "healthcare_use_count"
)

nhanes_specific_vars <- c(
  core_model_vars,
  "race_ethnicity", "pir", "noise_work", "noise_recreation"
)

term_dictionary <- tribble(
  ~term, ~variable, ~variable_label_cn, ~term_label_cn, ~sort_order,
  "age_10y", "age", "年龄", "年龄每增加 10 岁", 1,
  "whtr_0_1", "whtr", "腰围身高比", "WHtR 每增加 0.10", 2,
  "sexMale", "sex", "性别", "男性 vs 女性", 3,
  "education_group中", "education_group", "教育水平", "教育：中 vs 低", 4,
  "education_group高", "education_group", "教育水平", "教育：高 vs 低", 5,
  "smoking既往吸烟", "smoking", "吸烟状态", "既往吸烟 vs 从不吸烟", 6,
  "smoking当前吸烟", "smoking", "吸烟状态", "当前吸烟 vs 从不吸烟", 7,
  "self_rated_healthVery good", "self_rated_health", "自评健康", "自评健康：很好 vs 优秀", 8,
  "self_rated_healthGood", "self_rated_health", "自评健康", "自评健康：好 vs 优秀", 9,
  "self_rated_healthFair", "self_rated_health", "自评健康", "自评健康：一般 vs 优秀", 10,
  "self_rated_healthPoor", "self_rated_health", "自评健康", "自评健康：差 vs 优秀", 11,
  "hypertension_enhanced", "hypertension_enhanced", "高血压", "高血压 vs 否", 12,
  "diabetes_enhanced", "diabetes_enhanced", "糖尿病", "糖尿病 vs 否", 13,
  "comorbidity_count", "comorbidity_count", "慢病数量", "慢病数量每增加 1 项", 14,
  "healthcare_use_count", "healthcare_use_count", "医疗利用数量", "医疗利用数量每增加 1 项", 15,
  "race_ethnicityOther Hispanic", "race_ethnicity", "种族/族裔", "其他西班牙裔 vs 墨西哥裔美国人", 16,
  "race_ethnicityNon-Hispanic White", "race_ethnicity", "种族/族裔", "非西班牙裔白人 vs 墨西哥裔美国人", 17,
  "race_ethnicityNon-Hispanic Black", "race_ethnicity", "种族/族裔", "非西班牙裔黑人 vs 墨西哥裔美国人", 18,
  "race_ethnicityNon-Hispanic Asian", "race_ethnicity", "种族/族裔", "非西班牙裔亚裔 vs 墨西哥裔美国人", 19,
  "race_ethnicityOther / Multi-Racial", "race_ethnicity", "种族/族裔", "其他/多种族 vs 墨西哥裔美国人", 20,
  "pir", "pir", "家庭贫困收入比", "家庭贫困收入比每增加 1", 21,
  "noise_work", "noise_work", "职业噪声暴露", "职业噪声暴露 vs 否", 22,
  "noise_recreation", "noise_recreation", "娱乐噪声暴露", "娱乐噪声暴露 vs 否", 23
)

variable_dictionary <- tribble(
  ~variable, ~variable_label_cn,
  "age", "年龄",
  "whtr", "腰围身高比",
  "sex", "性别",
  "education_group", "教育水平",
  "smoking", "吸烟状态",
  "self_rated_health", "自评健康",
  "hypertension_enhanced", "高血压",
  "diabetes_enhanced", "糖尿病",
  "comorbidity_count", "慢病数量",
  "healthcare_use_count", "医疗利用数量",
  "race_ethnicity", "种族/族裔",
  "pir", "家庭贫困收入比",
  "noise_work", "职业噪声暴露",
  "noise_recreation", "娱乐噪声暴露"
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

fmt_p <- function(p) {
  case_when(
    is.na(p) ~ NA_character_,
    p < 0.001 ~ "<0.001",
    TRUE ~ sprintf("%.3f", p)
  )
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

prepare_base_dataset <- function(df) {
  df |>
    mutate(
      age_10y = age / 10,
      whtr_0_1 = whtr * 10,
      source_dataset = factor(source_dataset, levels = c("CHARLS", "NHANES")),
      sex = factor(as.character(sex), levels = c("Female", "Male")),
      education_group = factor(as.character(education_group), levels = c("低", "中", "高")),
      smoking = factor(as.character(smoking), levels = c("从不吸烟", "既往吸烟", "当前吸烟")),
      self_rated_health = factor(
        as.character(self_rated_health),
        levels = c("Excellent", "Very good", "Good", "Fair", "Poor")
      ),
      hypertension_enhanced = as.numeric(hypertension_enhanced),
      diabetes_enhanced = as.numeric(diabetes_enhanced),
      comorbidity_count = as.numeric(comorbidity_count),
      healthcare_use_count = as.numeric(healthcare_use_count),
      race_ethnicity = factor(
        as.character(race_ethnicity),
        levels = c(
          "Mexican American", "Other Hispanic", "Non-Hispanic White",
          "Non-Hispanic Black", "Non-Hispanic Asian", "Other / Multi-Racial"
        )
      ),
      pir = as.numeric(pir),
      noise_work = as.numeric(noise_work),
      noise_recreation = as.numeric(noise_recreation),
      strata = as.factor(strata),
      psu = as.factor(psu)
    )
}

complete_for_vars <- function(df, vars) {
  df |>
    filter(
      !is.na(.data[[config$outcome]]),
      .data[[config$outcome]] %in% c(0, 1),
      if_all(all_of(vars), \(x) !is.na(x))
    )
}

prepare_core_model_dataset <- function(df) {
  df |>
    select(any_of(c(
      "unique_id", "source_dataset", "source_wave", "strata", "psu", "nhanes_weight_mec_5_2yr",
      config$outcome, core_model_vars
    ))) |>
    complete_for_vars(core_model_vars) |>
    filter(
      source_dataset == "CHARLS" |
        (
          source_dataset == "NHANES" &
            !is.na(nhanes_weight_mec_5_2yr) &
            nhanes_weight_mec_5_2yr > 0 &
            !is.na(strata) &
            !is.na(psu)
        )
    ) |>
    droplevels()
}

prepare_nhanes_specific_dataset <- function(df) {
  df |>
    filter(source_dataset == "NHANES") |>
    select(any_of(c(
      "unique_id", "source_dataset", "source_wave", "strata", "psu", "nhanes_weight_mec_5_2yr",
      config$outcome, nhanes_specific_vars
    ))) |>
    complete_for_vars(nhanes_specific_vars) |>
    filter(
      !is.na(nhanes_weight_mec_5_2yr),
      nhanes_weight_mec_5_2yr > 0,
      !is.na(strata),
      !is.na(psu)
    ) |>
    droplevels()
}

build_formula <- function(vars) {
  stats::as.formula(paste(config$outcome, "~", paste(vars, collapse = " + ")))
}

make_nhanes_design <- function(df) {
  survey::svydesign(
    ids = ~psu,
    strata = ~strata,
    weights = ~nhanes_weight_mec_5_2yr,
    nest = TRUE,
    data = df
  )
}

build_sample_flow <- function(raw_df, core_df, nhanes_specific_df) {
  core_complete <- raw_df |>
    complete_for_vars(core_model_vars)

  raw_summary <- raw_df |>
    group_by(source_dataset) |>
    summarise(
      raw_rows = n(),
      outcome_nonmissing = sum(!is.na(.data[[config$outcome]])),
      core_complete_rows = sum(
        !is.na(.data[[config$outcome]]) &
          .data[[config$outcome]] %in% c(0, 1) &
          if_all(all_of(core_model_vars), \(x) !is.na(x))
      ),
      survey_weight_eligible = if_else(
        first(source_dataset) == "NHANES",
        sum(
          !is.na(.data[[config$outcome]]) &
            .data[[config$outcome]] %in% c(0, 1) &
            if_all(all_of(core_model_vars), \(x) !is.na(x)) &
            !is.na(nhanes_weight_mec_5_2yr) &
            nhanes_weight_mec_5_2yr > 0 &
            !is.na(strata) &
            !is.na(psu)
        ),
        NA_integer_
      ),
      .groups = "drop"
    )

  core_summary <- core_df |>
    group_by(source_dataset) |>
    summarise(
      final_core_model_rows = n(),
      final_core_model_events = sum(.data[[config$outcome]] == 1, na.rm = TRUE),
      final_core_model_event_pct = final_core_model_events / final_core_model_rows * 100,
      .groups = "drop"
    )

  raw_summary |>
    left_join(core_summary, by = "source_dataset") |>
    mutate(
      nhanes_specific_model_rows = if_else(source_dataset == "NHANES", nrow(nhanes_specific_df), NA_integer_),
      nhanes_specific_model_events = if_else(
        source_dataset == "NHANES",
        sum(nhanes_specific_df[[config$outcome]] == 1, na.rm = TRUE),
        NA_integer_
      ),
      source_dataset_label = label_dataset(as.character(source_dataset))
    )
}

fit_core_models <- function(core_df) {
  charls_df <- core_df |>
    filter(source_dataset == "CHARLS") |>
    droplevels()

  nhanes_df <- core_df |>
    filter(source_dataset == "NHANES") |>
    droplevels()

  list(
    CHARLS = glm(build_formula(core_model_vars), data = charls_df, family = binomial()),
    NHANES = survey::svyglm(build_formula(core_model_vars), design = make_nhanes_design(nhanes_df), family = quasibinomial())
  )
}

fit_nhanes_specific_model <- function(nhanes_specific_df) {
  survey::svyglm(
    build_formula(nhanes_specific_vars),
    design = make_nhanes_design(nhanes_specific_df),
    family = quasibinomial()
  )
}

tidy_or_table <- function(model, dataset_name, model_id, model_label_cn, estimate_method) {
  broom::tidy(model) |>
    filter(term != "(Intercept)") |>
    mutate(
      source_dataset = dataset_name,
      source_dataset_label = label_dataset(dataset_name),
      model_id = model_id,
      model_label_cn = model_label_cn,
      estimate_method = estimate_method,
      or = exp(estimate),
      ci_lower = exp(estimate - 1.96 * std.error),
      ci_upper = exp(estimate + 1.96 * std.error),
      p_value_fmt = fmt_p(p.value),
      or_ci = sprintf("%.2f (%.2f, %.2f)", or, ci_lower, ci_upper)
    ) |>
    left_join(term_dictionary, by = "term") |>
    mutate(
      variable = coalesce(variable, term),
      variable_label_cn = coalesce(variable_label_cn, term),
      term_label_cn = coalesce(term_label_cn, term),
      sort_order = coalesce(sort_order, 999),
      significant_p05 = !is.na(p.value) & p.value < 0.05,
      direction = case_when(
        is.na(or) ~ NA_character_,
        or > 1 ~ "风险增加",
        or < 1 ~ "风险降低",
        TRUE ~ "无方向"
      )
    ) |>
    select(
      source_dataset, source_dataset_label, model_id, model_label_cn, estimate_method,
      term, variable, variable_label_cn, term_label_cn, sort_order,
      estimate, std.error, statistic, p.value, p_value_fmt,
      or, ci_lower, ci_upper, or_ci, significant_p05, direction
    ) |>
    arrange(source_dataset, model_id, sort_order)
}

read_importance <- function(path, dataset_name) {
  if (!file.exists(path)) {
    return(tibble())
  }

  readr::read_csv(path, show_col_types = FALSE, progress = FALSE) |>
    transmute(
      source_dataset = dataset_name,
      variable = str_remove(variable, "_missing$"),
      ml_best_model_id = best_model_id,
      ml_best_model_label_cn = best_model_label_cn,
      ml_importance_auc_drop = pmax(as.numeric(importance_auc_drop), 0, na.rm = TRUE)
    ) |>
    group_by(source_dataset, variable) |>
    summarise(
      ml_best_model_label_cn = first(ml_best_model_label_cn),
      ml_importance_auc_drop = max(ml_importance_auc_drop, na.rm = TRUE),
      .groups = "drop"
    ) |>
    mutate(ml_importance_auc_drop = if_else(is.infinite(ml_importance_auc_drop), NA_real_, ml_importance_auc_drop))
}

read_transferability_risk <- function(path) {
  if (!file.exists(path)) {
    return(tibble(variable = character(), transferability_risk_level = character()))
  }

  readr::read_csv(path, show_col_types = FALSE, progress = FALSE) |>
    transmute(
      variable,
      transferability_risk_level = risk_level,
      distribution_shift_index,
      transferability_risk_score
    )
}

build_ml_consistency_table <- function(or_tbl, importance_tbl, transfer_tbl) {
  or_tbl |>
    filter(model_id %in% c("core", "nhanes_specific")) |>
    left_join(importance_tbl, by = c("source_dataset", "variable")) |>
    left_join(transfer_tbl, by = "variable") |>
    mutate(
      ml_importance_auc_drop = coalesce(ml_importance_auc_drop, 0),
      ml_importance_level = case_when(
        ml_importance_auc_drop >= 0.01 ~ "高预测重要度",
        ml_importance_auc_drop > 0 ~ "低预测重要度",
        TRUE ~ "未见正向预测重要度"
      ),
      evidence_pattern = case_when(
        significant_p05 & ml_importance_auc_drop >= 0.01 ~ "统计显著且预测重要",
        significant_p05 & ml_importance_auc_drop > 0 ~ "统计显著且低预测重要度",
        significant_p05 ~ "仅统计显著",
        ml_importance_auc_drop >= 0.01 ~ "仅预测重要",
        TRUE ~ "证据较弱"
      )
    ) |>
    select(
      source_dataset, source_dataset_label, model_id, model_label_cn,
      term, variable, variable_label_cn, term_label_cn,
      or, ci_lower, ci_upper, or_ci, p.value, p_value_fmt, significant_p05,
      ml_best_model_label_cn, ml_importance_auc_drop, ml_importance_level,
      transferability_risk_level, distribution_shift_index, transferability_risk_score,
      evidence_pattern
    ) |>
    arrange(source_dataset, model_id, desc(ml_importance_auc_drop), p.value)
}

build_core_comparison_table <- function(core_or_tbl) {
  core_or_tbl |>
    mutate(or_ci = sprintf("%.2f (%.2f, %.2f)", or, ci_lower, ci_upper)) |>
    select(term, variable, variable_label_cn, term_label_cn, sort_order, source_dataset, or_ci, p_value_fmt, or, p.value) |>
    pivot_wider(
      names_from = source_dataset,
      values_from = c(or_ci, p_value_fmt, or, p.value),
      names_sep = "_"
    ) |>
    mutate(
      direction_consistency = case_when(
        is.na(or_CHARLS) | is.na(or_NHANES) ~ "无法判断",
        (or_CHARLS > 1 & or_NHANES > 1) | (or_CHARLS < 1 & or_NHANES < 1) ~ "方向一致",
        TRUE ~ "方向不一致"
      ),
      both_significant = !is.na(p.value_CHARLS) & !is.na(p.value_NHANES) & p.value_CHARLS < 0.05 & p.value_NHANES < 0.05
    ) |>
    arrange(sort_order)
}

build_method_note <- function() {
  tibble(
    item = c(
      "分析目的",
      "CHARLS 核心模型",
      "NHANES 核心模型",
      "NHANES 特异模型",
      "机器学习一致性",
      "解释边界"
    ),
    content = c(
      "本步骤提供传统流行病学基准模型，用 OR、95%CI 和 P 值解释危险因素与自评听力损失之间的关联，并与机器学习变量重要度对照。",
      "CHARLS 使用普通多因素 Logistic 回归，核心协变量包括年龄、WHtR、性别、教育、吸烟、自评健康、高血压、糖尿病、慢病数量和医疗利用数量。",
      "NHANES 核心模型使用复杂抽样加权 Logistic 回归，纳入 strata、PSU 和 5.2 年 MEC 权重。核心协变量与 CHARLS 保持一致。",
      "NHANES 特异模型在核心协变量基础上加入种族/族裔、家庭贫困收入比、职业噪声暴露和娱乐噪声暴露。该模型用于补充美国队列特异解释，不能与 CHARLS 完全一一比较。",
      "一致性表将 OR 结果与第 09/10 步置换重要度及第 16 步迁移风险变量合并，用于标记“统计显著且预测重要”的核心变量。",
      "所有 OR 为观察性关联，不代表因果效应；自评听力损失存在结局误差，需结合第 12 和第 15 步解释。"
    )
  )
}

plot_core_or_forest <- function(core_or_tbl) {
  plot_df <- core_or_tbl |>
    mutate(
      term_label_cn = fct_reorder(term_label_cn, sort_order, .desc = TRUE),
      source_dataset_label = factor(source_dataset_label, levels = c("CHARLS（中国）", "NHANES（美国）"))
    )

  p <- ggplot(plot_df, aes(x = or, y = term_label_cn, color = source_dataset_label)) +
    geom_vline(xintercept = 1, linetype = "dashed", color = "grey45") +
    geom_errorbar(
      aes(xmin = ci_lower, xmax = ci_upper),
      orientation = "y",
      width = 0.18,
      position = position_dodge(width = 0.55),
      linewidth = 0.55
    ) +
    geom_point(position = position_dodge(width = 0.55), size = 2.4) +
    scale_x_log10() +
    scale_color_manual(values = c("CHARLS（中国）" = "#4169A8", "NHANES（美国）" = "#D77A30")) +
    labs(
      title = "传统 Logistic 模型：中美核心风险因素 OR",
      subtitle = "CHARLS 为普通 Logistic；NHANES 为复杂抽样加权 Logistic",
      x = "OR（对数刻度）",
      y = NULL,
      color = NULL
    ) +
    theme_minimal(base_size = 13) +
    theme(
      plot.title = element_text(face = "bold", size = 16),
      legend.position = "top",
      panel.grid.minor = element_blank()
    )

  ggsave(file.path(PLOT_DIR, "core_logistic_or_forest.png"), p, width = 9.8, height = 6.8, dpi = 320)
  invisible(p)
}

plot_nhanes_specific_or_forest <- function(nhanes_or_tbl) {
  plot_df <- nhanes_or_tbl |>
    mutate(term_label_cn = fct_reorder(term_label_cn, sort_order, .desc = TRUE))

  p <- ggplot(plot_df, aes(x = or, y = term_label_cn)) +
    geom_vline(xintercept = 1, linetype = "dashed", color = "grey45") +
    geom_errorbar(
      aes(xmin = ci_lower, xmax = ci_upper),
      orientation = "y",
      width = 0.18,
      color = "#3A7CA5",
      linewidth = 0.55
    ) +
    geom_point(size = 2.3, color = "#B23A2E") +
    scale_x_log10() +
    labs(
      title = "NHANES 特异加权 Logistic 模型 OR",
      subtitle = "在核心协变量基础上加入种族/族裔、PIR 和噪声暴露",
      x = "OR（对数刻度）",
      y = NULL
    ) +
    theme_minimal(base_size = 13) +
    theme(
      plot.title = element_text(face = "bold", size = 16),
      panel.grid.minor = element_blank()
    )

  ggsave(file.path(PLOT_DIR, "nhanes_specific_logistic_or_forest.png"), p, width = 9.8, height = 7.2, dpi = 320)
  invisible(p)
}

plot_or_ml_consistency <- function(consistency_tbl) {
  plot_df <- consistency_tbl |>
    filter(model_id == "core") |>
    group_by(source_dataset, variable, variable_label_cn) |>
    summarise(
      min_p_value = min(p.value, na.rm = TRUE),
      max_abs_log_or = max(abs(log(or)), na.rm = TRUE),
      max_ml_importance = max(ml_importance_auc_drop, na.rm = TRUE),
      evidence_pattern = first(evidence_pattern[order(p.value)]),
      .groups = "drop"
    ) |>
    mutate(
      neg_log10_p = -log10(pmax(min_p_value, 1e-300)),
      source_dataset_label = label_dataset(source_dataset)
    )

  p <- ggplot(plot_df, aes(x = neg_log10_p, y = max_ml_importance, color = source_dataset_label, label = variable_label_cn)) +
    geom_vline(xintercept = -log10(0.05), linetype = "dashed", color = "grey60") +
    geom_hline(yintercept = 0.01, linetype = "dashed", color = "grey60") +
    geom_point(size = 2.8, alpha = 0.82) +
    geom_text(size = 3.3, vjust = -0.75, check_overlap = TRUE, show.legend = FALSE) +
    scale_color_manual(values = c("CHARLS（中国）" = "#4169A8", "NHANES（美国）" = "#D77A30")) +
    labs(
      title = "传统 OR 显著性与机器学习重要度对照",
      subtitle = "右上区域表示统计关联更强且预测贡献更高",
      x = "-log10(P值)",
      y = "置换重要度（AUC drop）",
      color = NULL
    ) +
    theme_minimal(base_size = 13) +
    theme(
      plot.title = element_text(face = "bold", size = 16),
      legend.position = "top",
      panel.grid.minor = element_blank()
    )

  ggsave(file.path(PLOT_DIR, "or_ml_importance_consistency.png"), p, width = 9.5, height = 6.4, dpi = 320)
  invisible(p)
}

main <- function() {
  raw_df <- read_required(config$derived_analysis_path) |>
    add_analysis_weights() |>
    prepare_base_dataset()

  core_df <- prepare_core_model_dataset(raw_df)
  nhanes_specific_df <- prepare_nhanes_specific_dataset(raw_df)

  sample_flow <- build_sample_flow(raw_df, core_df, nhanes_specific_df)
  core_models <- fit_core_models(core_df)
  nhanes_specific_model <- fit_nhanes_specific_model(nhanes_specific_df)

  core_or_tbl <- bind_rows(
    tidy_or_table(core_models$CHARLS, "CHARLS", "core", "核心传统 Logistic", "unweighted_logistic"),
    tidy_or_table(core_models$NHANES, "NHANES", "core", "核心传统 Logistic", "survey_weighted_logistic_mec_5_2yr")
  )
  nhanes_specific_or_tbl <- tidy_or_table(
    nhanes_specific_model,
    "NHANES",
    "nhanes_specific",
    "NHANES 特异传统 Logistic",
    "survey_weighted_logistic_mec_5_2yr"
  )
  all_or_tbl <- bind_rows(core_or_tbl, nhanes_specific_or_tbl)

  importance_tbl <- bind_rows(
    read_importance(config$charls_importance_path, "CHARLS"),
    read_importance(config$nhanes_importance_path, "NHANES")
  )
  transfer_tbl <- read_transferability_risk(config$transferability_risk_path)

  consistency_tbl <- build_ml_consistency_table(all_or_tbl, importance_tbl, transfer_tbl)
  core_comparison_tbl <- build_core_comparison_table(core_or_tbl)

  write_csv(core_df, file.path(CLEAN_DIR, "traditional_core_model_dataset.csv"))
  write_csv(nhanes_specific_df, file.path(CLEAN_DIR, "traditional_nhanes_specific_model_dataset.csv"))
  write_csv(sample_flow, file.path(TABLE_DIR, "traditional_model_sample_flow.csv"))
  write_csv(core_or_tbl, file.path(TABLE_DIR, "traditional_core_logistic_or.csv"))
  write_csv(nhanes_specific_or_tbl, file.path(TABLE_DIR, "traditional_nhanes_specific_logistic_or.csv"))
  write_csv(all_or_tbl, file.path(TABLE_DIR, "traditional_all_logistic_or.csv"))
  write_csv(core_comparison_tbl, file.path(TABLE_DIR, "traditional_core_or_china_us_comparison.csv"))
  write_csv(consistency_tbl, file.path(TABLE_DIR, "traditional_or_ml_consistency.csv"))
  write_csv(build_method_note(), file.path(TABLE_DIR, "traditional_logistic_method_note.csv"))
  write_csv(variable_dictionary, file.path(TABLE_DIR, "traditional_model_variable_dictionary.csv"))

  plot_core_or_forest(core_or_tbl)
  plot_nhanes_specific_or_forest(nhanes_specific_or_tbl)
  plot_or_ml_consistency(consistency_tbl)

  message("Traditional epidemiologic benchmark models completed.")
  message("Core model rows: ", nrow(core_df))
  message("NHANES-specific model rows: ", nrow(nhanes_specific_df))
  message("Output: ", normalizePath(WORK_DIR, winslash = "/", mustWork = TRUE))
}

main()
