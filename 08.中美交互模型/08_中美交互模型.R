suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(tidyr)
  library(stringr)
  library(purrr)
  library(tibble)
  library(ggplot2)
  library(survey)
  library(broom)
})

options(survey.lonely.psu = "adjust")

find_project_root <- function() {
  cwd <- normalizePath(getwd(), winslash = "/", mustWork = FALSE)
  if (basename(cwd) == "08.中美交互模型") {
    return(dirname(cwd))
  }
  cwd
}

PROJECT_ROOT <- find_project_root()
source(file.path(PROJECT_ROOT, "00_plot_style.R"))
WORK_DIR <- file.path(PROJECT_ROOT, "08.中美交互模型")
CLEAN_DIR <- file.path(WORK_DIR, "clean")
TABLE_DIR <- file.path(WORK_DIR, "table")
PLOT_DIR <- file.path(WORK_DIR, "plot")

dir.create(CLEAN_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(TABLE_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(PLOT_DIR, recursive = TRUE, showWarnings = FALSE)

config <- list(
  derived_analysis_path = file.path(PROJECT_ROOT, "05.派生指标构建", "clean", "hearing_derived_analysis.csv"),
  outcome = "hearing_loss_self_main"
)

core_vars <- c(
  "age_10y", "whtr_0_1", "sex", "education_group", "smoking",
  "self_rated_health", "hypertension_enhanced", "diabetes_enhanced",
  "comorbidity_count", "healthcare_use_count"
)

continuous_terms <- c("age_10y", "whtr_0_1", "comorbidity_count", "healthcare_use_count")
binary_terms <- c("hypertension_enhanced", "diabetes_enhanced")
categorical_terms <- c("sex", "education_group", "smoking", "self_rated_health")

interaction_vars <- core_vars

term_dictionary <- tribble(
  ~term, ~variable, ~variable_label_cn, ~term_label_cn, ~sort_order,
  "age_10y", "age_10y", "年龄", "年龄每增加 10 岁", 1,
  "whtr_0_1", "whtr_0_1", "腰围身高比", "WHtR 每增加 0.10", 2,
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
  "healthcare_use_count", "healthcare_use_count", "医疗利用数量", "医疗利用数量每增加 1 项", 15
)

interaction_dictionary <- tribble(
  ~interaction_term, ~variable, ~variable_label_cn, ~sort_order,
  "source_dataset:age_10y", "age_10y", "年龄", 1,
  "source_dataset:whtr_0_1", "whtr_0_1", "腰围身高比", 2,
  "source_dataset:sex", "sex", "性别", 3,
  "source_dataset:education_group", "education_group", "教育水平", 4,
  "source_dataset:smoking", "smoking", "吸烟状态", 5,
  "source_dataset:self_rated_health", "self_rated_health", "自评健康", 6,
  "source_dataset:hypertension_enhanced", "hypertension_enhanced", "高血压", 7,
  "source_dataset:diabetes_enhanced", "diabetes_enhanced", "糖尿病", 8,
  "source_dataset:comorbidity_count", "comorbidity_count", "慢病数量", 9,
  "source_dataset:healthcare_use_count", "healthcare_use_count", "医疗利用数量", 10
)

label_dataset <- function(x) {
  case_when(
    x == "CHARLS" ~ "CHARLS（中国）",
    x == "NHANES" ~ "NHANES（美国）",
    TRUE ~ x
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

read_required <- function(path) {
  if (!file.exists(path)) {
    stop(sprintf("Input not found: %s. Please run step 05 first.", path))
  }
  readr::read_csv(path, show_col_types = FALSE, progress = FALSE)
}

build_model_formula <- function(include_interactions = FALSE) {
  rhs <- paste(core_vars, collapse = " + ")
  if (include_interactions) {
    rhs <- paste0("source_dataset * (", rhs, ")")
  }
  stats::as.formula(paste(config$outcome, "~", rhs))
}

prepare_model_dataset <- function(df) {
  model_vars <- c(
    "source_dataset", "source_wave", "strata", "psu", "nhanes_weight_mec_5_2yr",
    config$outcome, "age_10y", "whtr", "sex", "education_group", "smoking",
    "self_rated_health", "hypertension_enhanced", "diabetes_enhanced",
    "comorbidity_count", "healthcare_use_count"
  )

  df |>
    select(any_of(model_vars)) |>
    mutate(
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
      strata = as.factor(strata),
      psu = as.factor(psu)
    ) |>
    filter(
      !is.na(source_dataset),
      !is.na(.data[[config$outcome]]),
      .data[[config$outcome]] %in% c(0, 1),
      if_all(all_of(core_vars), \(x) !is.na(x))
    ) |>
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
    group_by(source_dataset) |>
    mutate(
      analysis_weight = case_when(
        source_dataset == "CHARLS" ~ 1,
        source_dataset == "NHANES" ~ nhanes_weight_mec_5_2yr / sum(nhanes_weight_mec_5_2yr, na.rm = TRUE) * n(),
        TRUE ~ NA_real_
      )
    ) |>
    ungroup()
}

build_sample_flow <- function(raw_df, model_df) {
  raw_df |>
    add_analysis_weights() |>
    group_by(source_dataset) |>
    summarise(
      raw_analysis_rows = n(),
      outcome_nonmissing = sum(!is.na(.data[[config$outcome]])),
      core_model_complete = sum(
        !is.na(.data[[config$outcome]]) &
          !is.na(age_10y) &
          !is.na(whtr) &
          !is.na(sex) &
          !is.na(education_group) &
          !is.na(smoking) &
          !is.na(self_rated_health) &
          !is.na(hypertension_enhanced) &
          !is.na(diabetes_enhanced) &
          !is.na(comorbidity_count) &
          !is.na(healthcare_use_count)
      ),
      survey_weight_eligible = if_else(
        first(source_dataset) == "NHANES",
        sum(
          !is.na(.data[[config$outcome]]) &
            !is.na(age_10y) &
            !is.na(whtr) &
            !is.na(sex) &
            !is.na(education_group) &
            !is.na(smoking) &
            !is.na(self_rated_health) &
            !is.na(hypertension_enhanced) &
            !is.na(diabetes_enhanced) &
            !is.na(comorbidity_count) &
            !is.na(healthcare_use_count) &
            !is.na(nhanes_weight_mec_5_2yr) &
            nhanes_weight_mec_5_2yr > 0 &
            !is.na(strata) &
            !is.na(psu)
        ),
        NA_integer_
      ),
      .groups = "drop"
    ) |>
    left_join(
      model_df |>
        group_by(source_dataset) |>
        summarise(
          final_model_rows = n(),
          final_events = sum(.data[[config$outcome]] == 1, na.rm = TRUE),
          final_event_pct_unweighted = round(final_events / final_model_rows * 100, 2),
          .groups = "drop"
        ),
      by = "source_dataset"
    ) |>
    mutate(source_dataset_label = label_dataset(as.character(source_dataset)))
}

make_nhanes_design <- function(model_df) {
  model_df |>
    filter(source_dataset == "NHANES") |>
    survey::svydesign(
      ids = ~psu,
      strata = ~strata,
      weights = ~nhanes_weight_mec_5_2yr,
      nest = TRUE,
      data = _
    )
}

fit_dataset_models <- function(model_df) {
  formula <- build_model_formula(FALSE)

  charls_df <- model_df |>
    filter(source_dataset == "CHARLS") |>
    droplevels()

  nhanes_design <- make_nhanes_design(model_df)

  list(
    CHARLS = glm(formula, data = charls_df, family = binomial()),
    NHANES = survey::svyglm(formula, design = nhanes_design, family = quasibinomial())
  )
}

fit_pooled_interaction_model <- function(model_df) {
  glm(
    build_model_formula(TRUE),
    data = model_df |> droplevels(),
    weights = analysis_weight,
    family = quasibinomial()
  )
}

term_metadata <- function(term) {
  exact <- term_dictionary |>
    filter(.data$term == !!term)

  if (nrow(exact) > 0) {
    return(exact)
  }

  tibble(
    term = term,
    variable = term,
    variable_label_cn = term,
    term_label_cn = term,
    sort_order = 999
  )
}

tidy_or_table <- function(model, dataset_name, method) {
  broom::tidy(model) |>
    filter(term != "(Intercept)") |>
    mutate(
      source_dataset = dataset_name,
      source_dataset_label = label_dataset(dataset_name),
      estimate_method = method,
      or = exp(estimate),
      ci_lower = exp(estimate - 1.96 * std.error),
      ci_upper = exp(estimate + 1.96 * std.error),
      p_value_fmt = fmt_p(p.value)
    ) |>
    left_join(term_dictionary, by = "term") |>
    mutate(
      variable = coalesce(variable, term),
      variable_label_cn = coalesce(variable_label_cn, term),
      term_label_cn = coalesce(term_label_cn, term),
      sort_order = coalesce(sort_order, 999)
    ) |>
    select(
      source_dataset, source_dataset_label, estimate_method,
      term, variable, variable_label_cn, term_label_cn, sort_order,
      estimate, std.error, statistic, p.value, p_value_fmt,
      or, ci_lower, ci_upper
    ) |>
    arrange(sort_order, source_dataset)
}

interaction_pvalues <- function(pooled_model) {
  map_dfr(seq_len(nrow(interaction_dictionary)), function(i) {
    term <- interaction_dictionary$interaction_term[[i]]
    drop_res <- tryCatch(
      stats::drop1(pooled_model, scope = stats::as.formula(paste("~", term)), test = "F"),
      error = function(e) NULL
    )

    if (is.null(drop_res) || !term %in% rownames(drop_res)) {
      return(tibble(
        interaction_term = term,
        p_interaction = NA_real_
      ))
    }

    p_col <- intersect(c("Pr(>F)", "Pr(>Chi)"), names(drop_res))
    p_value <- if (length(p_col) > 0) as.numeric(drop_res[term, p_col[[1]]]) else NA_real_

    tibble(
      interaction_term = term,
      p_interaction = p_value
    )
  }) |>
    left_join(interaction_dictionary, by = "interaction_term") |>
    mutate(
      p_interaction_fmt = fmt_p(p_interaction),
      interaction_interpretation = case_when(
        is.na(p_interaction) ~ "无法估计",
        p_interaction < 0.05 ~ "提示中美关联差异",
        TRUE ~ "未见明确中美关联差异"
      )
    ) |>
    arrange(sort_order)
}

build_interaction_summary <- function(or_tbl, p_tbl) {
  or_wide <- or_tbl |>
    mutate(
      or_ci = sprintf("%.2f (%.2f, %.2f)", or, ci_lower, ci_upper)
    ) |>
    select(source_dataset, term, variable, variable_label_cn, term_label_cn, sort_order, or_ci, p_value_fmt) |>
    pivot_wider(
      names_from = source_dataset,
      values_from = c(or_ci, p_value_fmt),
      names_sep = "_"
    )

  or_wide |>
    left_join(
      p_tbl |>
        select(variable, p_interaction, p_interaction_fmt, interaction_interpretation),
      by = "variable"
    ) |>
    arrange(sort_order)
}

build_method_note <- function() {
  tribble(
    ~item, ~note,
    "分数据库模型", "CHARLS 使用普通 logistic 回归；NHANES 使用 strata、psu 与 5.2 年 MEC 权重的复杂抽样 logistic 回归。",
    "合并交互模型", "用于探索中美关联差异。CHARLS 权重设为 1；NHANES MEC 权重按模型样本内总和缩放至 NHANES 模型样本量，再拟合准二项 logistic 交互模型。",
    "解释边界", "合并交互 P 值为近似异质性检验，不能替代严格的跨调查设计合并推断；结果应与分数据库 OR 一起解释。",
    "核心协变量", "年龄、性别、教育、吸烟、自评健康、WHtR、高血压、糖尿病、慢病数量和医疗利用数量。饮酒、体力活动和功能受限分组因跨库缺失较多，不纳入主交互完整病例模型，留作机器学习和敏感性分析。"
  )
}

plot_forest <- function(or_tbl) {
  plot_df <- or_tbl |>
    mutate(
      term_label_cn = factor(term_label_cn, levels = rev(term_dictionary$term_label_cn)),
      source_dataset_label = factor(source_dataset_label, levels = c("CHARLS（中国）", "NHANES（美国）"))
    )

  p <- ggplot(plot_df, aes(y = term_label_cn, x = or, color = source_dataset_label)) +
    geom_vline(xintercept = 1, linetype = "dashed", color = "grey35") +
    geom_errorbar(
      aes(xmin = ci_lower, xmax = ci_upper),
      orientation = "y",
      width = 0.18,
      position = position_dodge(width = 0.55),
      linewidth = 0.55
    ) +
    geom_point(position = position_dodge(width = 0.55), size = 2.2) +
    scale_x_log10() +
    scale_color_manual(values = c("CHARLS（中国）" = "#4169A8", "NHANES（美国）" = "#D77A30")) +
    labs(
      x = "OR（对数刻度）",
      y = NULL,
      color = NULL,
      title = "中美老年听力损失风险因素关联比较",
      subtitle = "CHARLS 为普通 logistic；NHANES 为复杂抽样加权 logistic"
    ) +
    theme_minimal(base_family = "Microsoft YaHei") +
    theme(
      plot.title = element_text(face = "bold"),
      legend.position = "top",
      panel.grid.minor = element_blank()
    )

  ggsave(file.path(PLOT_DIR, "china_us_dataset_specific_or_forest.png"), p, width = 9.5, height = 6.2, dpi = 320)
  invisible(p)
}

plot_interaction_pvalues <- function(p_tbl) {
  plot_df <- p_tbl |>
    mutate(
      variable_label_cn = factor(variable_label_cn, levels = rev(interaction_dictionary$variable_label_cn)),
      neg_log10_p = -log10(p_interaction),
      significant = case_when(
        is.na(p_interaction) ~ "无法估计",
        p_interaction < 0.05 ~ "P<0.05",
        TRUE ~ "P>=0.05"
      )
    )

  p <- ggplot(plot_df, aes(x = neg_log10_p, y = variable_label_cn, fill = significant)) +
    geom_col(width = 0.65) +
    geom_vline(xintercept = -log10(0.05), linetype = "dashed", color = "grey30") +
    geom_text(aes(label = p_interaction_fmt), hjust = -0.12, size = 3.4) +
    scale_fill_manual(values = c("P<0.05" = "#C44E52", "P>=0.05" = "#6A8CAF", "无法估计" = "grey70")) +
    coord_cartesian(xlim = c(0, max(plot_df$neg_log10_p, na.rm = TRUE) * 1.22)) +
    labs(
      x = "-log10(交互 P 值)",
      y = NULL,
      fill = NULL,
      title = "中美风险因素关联差异的交互检验",
      subtitle = "虚线对应 P=0.05；交互模型使用缩放权重，属于探索性异质性检验"
    ) +
    theme_minimal(base_family = "Microsoft YaHei") +
    theme(
      plot.title = element_text(face = "bold"),
      legend.position = "top",
      panel.grid.minor = element_blank()
    )

  ggsave(file.path(PLOT_DIR, "china_us_interaction_pvalues.png"), p, width = 8.5, height = 5.5, dpi = 320)
  invisible(p)
}

main <- function() {
  raw_df <- read_required(config$derived_analysis_path) |>
    add_analysis_weights()

  model_df <- prepare_model_dataset(raw_df)
  sample_flow <- build_sample_flow(raw_df, model_df)

  models <- fit_dataset_models(model_df)
  pooled_model <- fit_pooled_interaction_model(model_df)

  or_tbl <- bind_rows(
    tidy_or_table(models$CHARLS, "CHARLS", "unweighted_logistic"),
    tidy_or_table(models$NHANES, "NHANES", "survey_weighted_logistic_mec_5_2yr")
  )

  p_tbl <- interaction_pvalues(pooled_model)
  summary_tbl <- build_interaction_summary(or_tbl, p_tbl)

  write_csv(model_df, file.path(CLEAN_DIR, "china_us_core_interaction_model_dataset.csv"))
  write_csv(sample_flow, file.path(TABLE_DIR, "china_us_core_model_sample_flow.csv"))
  write_csv(or_tbl, file.path(TABLE_DIR, "china_us_dataset_specific_or.csv"))
  write_csv(p_tbl, file.path(TABLE_DIR, "china_us_interaction_pvalues.csv"))
  write_csv(summary_tbl, file.path(TABLE_DIR, "china_us_interaction_summary.csv"))
  write_csv(term_dictionary, file.path(TABLE_DIR, "china_us_model_term_dictionary.csv"))
  write_csv(build_method_note(), file.path(TABLE_DIR, "china_us_interaction_method_note.csv"))

  plot_forest(or_tbl)
  plot_interaction_pvalues(p_tbl)

  message("China-US interaction model completed.")
  message("Model rows: ", nrow(model_df))
  message("CHARLS rows: ", sum(model_df$source_dataset == "CHARLS"))
  message("NHANES rows: ", sum(model_df$source_dataset == "NHANES"))
  message("Output: ", normalizePath(WORK_DIR, winslash = "/", mustWork = TRUE))
}

main()
