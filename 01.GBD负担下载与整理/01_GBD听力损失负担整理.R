suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(tidyr)
  library(stringr)
  library(purrr)
  library(ggplot2)
})

find_project_root <- function() {
  cwd <- normalizePath(getwd(), winslash = "/", mustWork = FALSE)
  if (basename(cwd) == "01.GBD负担下载与整理") {
    return(dirname(cwd))
  }
  cwd
}

PROJECT_ROOT <- find_project_root()
source(file.path(PROJECT_ROOT, "00_plot_style.R"))
WORK_DIR <- file.path(PROJECT_ROOT, "01.GBD负担下载与整理")
RAW_DIR <- file.path(WORK_DIR, "raw")
CLEAN_DIR <- file.path(WORK_DIR, "clean")
TABLE_DIR <- file.path(WORK_DIR, "table")
PLOT_DIR <- file.path(WORK_DIR, "plot")

dir.create(RAW_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(CLEAN_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(TABLE_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(PLOT_DIR, recursive = TRUE, showWarnings = FALSE)

config <- list(
  target_entity = "Age-related and other hearing loss",
  fallback_entity = "Hearing loss",
  target_locations = c("Global", "China", "United States"),
  location_alias = c("United States of America" = "United States"),
  target_measures = c("Prevalence", "YLDs (Years Lived with Disability)"),
  target_sexes = c("Both", "Male", "Female"),
  year_start = 1990L,
  year_end = 2021L,
  reference_year = 2021L
)

clean_names_simple <- function(x) {
  x <- iconv(x, to = "ASCII//TRANSLIT")
  x <- tolower(x)
  x <- gsub("[^a-z0-9]+", "_", x)
  x <- gsub("^_+|_+$", "", x)
  gsub("_+", "_", x)
}

rename_first_match <- function(df, candidates, new_name) {
  hits <- intersect(candidates, names(df))
  if (length(hits) == 0) return(df)
  if (new_name %in% names(df)) return(df)
  names(df)[match(hits[1], names(df))] <- new_name
  df
}

standardize_gbd_columns <- function(df) {
  names(df) <- clean_names_simple(names(df))

  df <- rename_first_match(df, c("location_name", "location"), "location_name")
  df <- rename_first_match(df, c("sex_name", "sex"), "sex_name")
  df <- rename_first_match(df, c("age_name", "age"), "age_name")
  df <- rename_first_match(df, c("measure_name", "measure"), "measure_name")
  df <- rename_first_match(df, c("metric_name", "metric"), "metric_name")
  df <- rename_first_match(df, c("val", "value", "mean"), "value")
  df <- rename_first_match(df, c("upper", "upper_ui"), "upper")
  df <- rename_first_match(df, c("lower", "lower_ui"), "lower")
  df <- rename_first_match(df, c("year", "year_id", "year_name"), "year")

  if (!"entity_name" %in% names(df)) {
    if ("cause_name" %in% names(df)) {
      df$entity_name <- df$cause_name
    } else if ("impairment_name" %in% names(df)) {
      df$entity_name <- df$impairment_name
    } else if ("rei_name" %in% names(df)) {
      df$entity_name <- df$rei_name
    }
  }

  if ("year" %in% names(df)) {
    df$year <- suppressWarnings(as.integer(str_extract(as.character(df$year), "\\d{4}")))
  }

  if ("value" %in% names(df)) df$value <- suppressWarnings(as.numeric(df$value))
  if ("upper" %in% names(df)) df$upper <- suppressWarnings(as.numeric(df$upper))
  if ("lower" %in% names(df)) df$lower <- suppressWarnings(as.numeric(df$lower))

  df
}

read_one_csv <- function(path) {
  readr::read_csv(path, show_col_types = FALSE, progress = FALSE) |>
    mutate(source_file = basename(path))
}

read_from_zip <- function(path) {
  tmp_dir <- tempfile("gbd_zip_")
  dir.create(tmp_dir)
  unzip(path, exdir = tmp_dir)
  csv_files <- list.files(tmp_dir, pattern = "\\.csv$", recursive = TRUE, full.names = TRUE)
  if (length(csv_files) == 0) {
    stop(sprintf("ZIP 文件中未找到 CSV：%s", path))
  }
  map_dfr(csv_files, read_one_csv)
}

read_gbd_exports <- function(raw_dir) {
  files <- list.files(raw_dir, pattern = "\\.(csv|zip)$", full.names = TRUE, ignore.case = TRUE)
  if (length(files) == 0) {
    stop("raw/ 目录中没有找到 GBD CSV 或 ZIP。请先从 GBD Results Tool 下载并放入 raw/。")
  }

  map_dfr(files, function(path) {
    ext <- tolower(tools::file_ext(path))
    if (ext == "csv") {
      read_one_csv(path)
    } else {
      read_from_zip(path)
    }
  }) |>
    standardize_gbd_columns()
}

filter_hearing_burden <- function(df, cfg) {
  entity_patterns <- c(cfg$target_entity, cfg$fallback_entity)

  if ("entity_name" %in% names(df)) {
    df <- df |>
      filter(entity_name %in% entity_patterns)
  }

  required_cols <- c("location_name", "sex_name", "measure_name", "metric_name", "age_name", "year", "value")
  missing_cols <- setdiff(required_cols, names(df))
  if (length(missing_cols) > 0) {
    stop(sprintf("GBD 导出缺少关键列：%s", paste(missing_cols, collapse = ", ")))
  }

  if (!is.null(cfg$location_alias) && "location_name" %in% names(df)) {
    df <- df |>
      mutate(
        location_name = dplyr::recode(location_name, !!!cfg$location_alias, .default = location_name)
      )
  }

  df |>
    filter(
      location_name %in% cfg$target_locations,
      sex_name %in% cfg$target_sexes,
      year >= cfg$year_start,
      year <= cfg$year_end,
      measure_name %in% cfg$target_measures
    )
}

is_age_standardized <- function(x) {
  str_detect(str_to_lower(x), "age standard") |
    str_detect(str_to_lower(x), "age_standard") |
    str_detect(str_to_lower(x), "age-standard")
}

build_asr_dataset <- function(df) {
  df |>
    filter(metric_name == "Rate", is_age_standardized(age_name)) |>
    arrange(measure_name, sex_name, location_name, year)
}

build_age_2021_dataset <- function(df, ref_year) {
  df |>
    filter(
      year == ref_year,
      measure_name == "Prevalence",
      metric_name == "Rate",
      !is_age_standardized(age_name),
      !str_detect(str_to_lower(age_name), "all ages")
    ) |>
    mutate(
      age_order = suppressWarnings(as.integer(str_extract(age_name, "\\d+")))
    ) |>
    arrange(location_name, sex_name, age_order, age_name)
}

build_change_table <- function(asr_df, cfg) {
  year_start_col <- paste0("value_y", cfg$year_start)
  year_end_col <- paste0("value_y", cfg$year_end)

  asr_df |>
    filter(sex_name == "Both", year %in% c(cfg$year_start, cfg$year_end)) |>
    select(location_name, measure_name, year, value, lower, upper) |>
    mutate(year = paste0("y", year)) |>
    pivot_wider(
      names_from = year,
      values_from = c(value, lower, upper)
    ) |>
    mutate(
      abs_change = .data[[year_end_col]] - .data[[year_start_col]],
      pct_change = ifelse(
        .data[[year_start_col]] == 0,
        NA_real_,
        (.data[[year_end_col]] - .data[[year_start_col]]) / .data[[year_start_col]] * 100
      )
    ) |>
    arrange(measure_name, location_name)
}

build_eapc_table <- function(asr_df) {
  asr_df |>
    filter(sex_name == "Both", value > 0) |>
    group_by(location_name, measure_name) |>
    group_modify(function(.x, .y) {
      fit <- lm(log(value) ~ year, data = .x)
      slope <- unname(coef(fit)[["year"]])
      slope_ci <- suppressWarnings(confint(fit, "year"))

      tibble(
        n_years = nrow(.x),
        year_start = min(.x$year, na.rm = TRUE),
        year_end = max(.x$year, na.rm = TRUE),
        rate_start = .x$value[match(year_start, .x$year)],
        rate_end = .x$value[match(year_end, .x$year)],
        eapc = 100 * (exp(slope) - 1),
        eapc_lower = 100 * (exp(slope_ci[1]) - 1),
        eapc_upper = 100 * (exp(slope_ci[2]) - 1)
      )
    }) |>
    ungroup() |>
    arrange(measure_name, location_name)
}

build_asr_reference_table <- function(asr_df, ref_year) {
  asr_df |>
    filter(sex_name == "Both", year == ref_year) |>
    select(location_name, measure_name, year, value, lower, upper) |>
    arrange(measure_name, location_name)
}

build_age_reference_table <- function(age_df) {
  age_df |>
    filter(sex_name == "Both") |>
    arrange(location_name, age_order, age_name) |>
    select(location_name, age_name, value, lower, upper)
}

plot_asr_trend <- function(asr_df, measure_label, out_stem) {
  plot_df <- asr_df |>
    filter(measure_name == measure_label, sex_name == "Both")

  if (nrow(plot_df) == 0) return(invisible(NULL))

  p <- ggplot(plot_df, aes(x = year, y = value, color = location_name)) +
    geom_line(linewidth = 1.1) +
    geom_point(size = 1.8) +
    scale_x_continuous(breaks = seq(min(plot_df$year, na.rm = TRUE), max(plot_df$year, na.rm = TRUE), by = 5)) +
    labs(
      title = measure_label,
      subtitle = "Age-standardized rate, both sexes",
      x = "Year",
      y = "Rate",
      color = "Location"
    ) +
    theme_minimal(base_size = 13) +
    theme(
      plot.title = element_text(face = "bold"),
      legend.position = "bottom"
    )

  ggsave(file.path(PLOT_DIR, paste0(out_stem, ".png")), p, width = 10, height = 6, dpi = 300)
  ggsave(file.path(PLOT_DIR, paste0(out_stem, ".pdf")), p, width = 10, height = 6, device = grDevices::cairo_pdf)
}

plot_age_pattern_2021 <- function(age_df) {
  plot_df <- age_df |>
    filter(sex_name == "Both")

  if (nrow(plot_df) == 0) return(invisible(NULL))

  p <- ggplot(plot_df, aes(x = reorder(age_name, age_order), y = value, color = location_name, group = location_name)) +
    geom_line(linewidth = 1.0) +
    geom_point(size = 1.8) +
    labs(
      title = "Prevalence by age group in 2021",
      subtitle = "Rate, both sexes",
      x = "Age group",
      y = "Rate",
      color = "Location"
    ) +
    theme_minimal(base_size = 13) +
    theme(
      axis.text.x = element_text(angle = 45, hjust = 1),
      plot.title = element_text(face = "bold"),
      legend.position = "bottom"
    )

  ggsave(file.path(PLOT_DIR, "gbd_prevalence_age_pattern_2021.png"), p, width = 11, height = 6.5, dpi = 300)
  ggsave(file.path(PLOT_DIR, "gbd_prevalence_age_pattern_2021.pdf"), p, width = 11, height = 6.5, device = grDevices::cairo_pdf)
}

plot_change_bar <- function(change_tbl) {
  plot_df <- change_tbl |>
    mutate(
      measure_name = factor(
        measure_name,
        levels = c("Prevalence", "YLDs (Years Lived with Disability)")
      )
    )

  p <- ggplot(plot_df, aes(x = location_name, y = pct_change, fill = location_name)) +
    geom_col(width = 0.7, alpha = 0.9) +
    facet_wrap(~ measure_name, scales = "free_y") +
    labs(
      title = "Percent change in age-standardized rate, 1990-2021",
      x = NULL,
      y = "Percent change (%)",
      fill = "Location"
    ) +
    theme_minimal(base_size = 13) +
    theme(
      plot.title = element_text(face = "bold"),
      legend.position = "none"
    )

  ggsave(file.path(PLOT_DIR, "gbd_asr_pct_change_1990_2021.png"), p, width = 10, height = 6, dpi = 300)
  ggsave(file.path(PLOT_DIR, "gbd_asr_pct_change_1990_2021.pdf"), p, width = 10, height = 6, device = grDevices::cairo_pdf)
}

plot_eapc_bar <- function(eapc_tbl) {
  plot_df <- eapc_tbl |>
    mutate(
      measure_name = factor(
        measure_name,
        levels = c("Prevalence", "YLDs (Years Lived with Disability)")
      )
    )

  p <- ggplot(plot_df, aes(x = location_name, y = eapc, fill = location_name)) +
    geom_col(width = 0.7, alpha = 0.9) +
    geom_errorbar(aes(ymin = eapc_lower, ymax = eapc_upper), width = 0.15) +
    facet_wrap(~ measure_name, scales = "free_y") +
    labs(
      title = "Estimated annual percentage change in age-standardized rate",
      subtitle = "Log-linear model, 1990-2021",
      x = NULL,
      y = "EAPC (%)",
      fill = "Location"
    ) +
    theme_minimal(base_size = 13) +
    theme(
      plot.title = element_text(face = "bold"),
      legend.position = "none"
    )

  ggsave(file.path(PLOT_DIR, "gbd_asr_eapc_1990_2021.png"), p, width = 10, height = 6, dpi = 300)
  ggsave(file.path(PLOT_DIR, "gbd_asr_eapc_1990_2021.pdf"), p, width = 10, height = 6, device = grDevices::cairo_pdf)
}

raw_gbd_df <- read_gbd_exports(RAW_DIR)
gbd_hearing_df <- filter_hearing_burden(raw_gbd_df, config)

if (nrow(gbd_hearing_df) == 0) {
  stop("筛选后没有剩余 GBD 听力损失数据。请检查下载的病因、地区、年份和 measure 是否正确。")
}

gbd_asr_df <- build_asr_dataset(gbd_hearing_df)
gbd_age_2021_df <- build_age_2021_dataset(gbd_hearing_df, config$reference_year)
gbd_change_tbl <- build_change_table(gbd_asr_df, config)
gbd_eapc_tbl <- build_eapc_table(gbd_asr_df)
gbd_asr_ref_tbl <- build_asr_reference_table(gbd_asr_df, config$reference_year)
gbd_age_ref_tbl <- build_age_reference_table(gbd_age_2021_df)

write_csv(gbd_hearing_df, file.path(CLEAN_DIR, "gbd_hearing_master.csv"))
write_csv(gbd_asr_df, file.path(CLEAN_DIR, "gbd_hearing_asr.csv"))
write_csv(gbd_age_2021_df, file.path(CLEAN_DIR, "gbd_hearing_age_2021.csv"))
write_csv(gbd_change_tbl, file.path(TABLE_DIR, "gbd_hearing_asr_change_1990_2021.csv"))
write_csv(gbd_eapc_tbl, file.path(TABLE_DIR, "gbd_hearing_asr_eapc_1990_2021.csv"))
write_csv(gbd_asr_ref_tbl, file.path(TABLE_DIR, "gbd_hearing_asr_2021_compare.csv"))
write_csv(gbd_age_ref_tbl, file.path(TABLE_DIR, "gbd_hearing_age_2021_compare.csv"))

plot_asr_trend(gbd_asr_df, "Prevalence", "gbd_prevalence_asr_trend")
plot_asr_trend(gbd_asr_df, "YLDs (Years Lived with Disability)", "gbd_ylds_asr_trend")
plot_age_pattern_2021(gbd_age_2021_df)
plot_change_bar(gbd_change_tbl)
plot_eapc_bar(gbd_eapc_tbl)

message("GBD hearing burden processing completed.")
message("Clean data: ", normalizePath(CLEAN_DIR, winslash = "/", mustWork = FALSE))
message("Tables: ", normalizePath(TABLE_DIR, winslash = "/", mustWork = FALSE))
message("Plots: ", normalizePath(PLOT_DIR, winslash = "/", mustWork = FALSE))
