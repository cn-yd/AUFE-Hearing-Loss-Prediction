suppressPackageStartupMessages({
  library(haven)
  library(readr)
  library(dplyr)
  library(tidyr)
  library(stringr)
  library(purrr)
  library(tibble)
})

find_project_root <- function() {
  cwd <- normalizePath(getwd(), winslash = "/", mustWork = FALSE)
  if (grepl("^03\\.", basename(cwd))) {
    return(dirname(cwd))
  }
  cwd
}

PROJECT_ROOT <- find_project_root()
WORK_DIR <- file.path(PROJECT_ROOT, "03.NHANES听力数据整理")
RAW_DIR <- file.path(WORK_DIR, "raw")
CLEAN_DIR <- file.path(WORK_DIR, "clean")
TABLE_DIR <- file.path(WORK_DIR, "table")
PLOT_DIR <- file.path(WORK_DIR, "plot")

dir.create(RAW_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(CLEAN_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(TABLE_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(PLOT_DIR, recursive = TRUE, showWarnings = FALSE)

config <- list(
  age_min_self = 60L,
  age_min_audiometry = 70L,
  auto_download_if_raw_missing = TRUE,
  download_retries = 3L,
  download_sleep_seconds = 1,
  required_modules_self = c("DEMO", "AUQ", "BMX"),
  optional_modules_self = c(
    "BPX", "BPQ", "DIQ", "SMQ", "ALQ", "PAQ", "SLQ", "DPQ", "HSQ",
    "HUQ", "HIQ", "MCQ", "OCQ", "PFQ", "DLQ",
    "GHB", "GLU", "TRIGLY", "HDL", "TCHOL", "BIOPRO", "HSCRP"
  ),
  audiometry_module = "AUX"
)

`%||%` <- function(x, y) {
  if (is.null(x)) y else x
}

clean_names_simple <- function(x) {
  x <- iconv(x, to = "ASCII//TRANSLIT")
  x <- tolower(x)
  x <- gsub("[^a-z0-9]+", "_", x)
  x <- gsub("^_+|_+$", "", x)
  gsub("_+", "_", x)
}

first_non_missing <- function(x) {
  if (is.character(x)) {
    idx <- which(!is.na(x) & str_trim(x) != "")
  } else {
    idx <- which(!is.na(x))
  }
  if (length(idx) == 0) {
    return(x[1])
  }
  x[idx[1]]
}

deduplicate_by_id <- function(df, id_col = "seqn") {
  if (!id_col %in% names(df) || !anyDuplicated(df[[id_col]])) {
    return(df)
  }

  df |>
    group_by(.data[[id_col]]) |>
    summarise(across(everything(), first_non_missing), .groups = "drop")
}

as_basic_character <- function(x) {
  x <- haven::zap_missing(x)
  if (inherits(x, "haven_labelled")) {
    return(as.character(haven::as_factor(x, levels = "labels")))
  }
  as.character(x)
}

as_basic_numeric <- function(x) {
  x <- haven::zap_missing(x)
  suppressWarnings(as.numeric(x))
}

clean_text <- function(x) {
  x <- as.character(x)
  x <- str_trim(str_to_lower(x))
  x[x %in% c("", "na", "n/a", "refused", "don't know", "dont know", "unknown")] <- NA_character_
  x
}

clean_question_numeric <- function(x) {
  x <- as_basic_numeric(x)
  x[x %in% c(7, 9, 77, 99, 777, 999, 7777, 9999)] <- NA_real_
  x
}

clean_continuous_numeric <- function(x, invalid_codes = c(666, 777, 888, 999, 6666, 7777, 8888, 9999)) {
  x <- as_basic_numeric(x)
  x[x %in% invalid_codes] <- NA_real_
  x
}

clamp_range <- function(x, lower = -Inf, upper = Inf) {
  x <- clean_continuous_numeric(x)
  x[x < lower | x > upper] <- NA_real_
  x
}

cycle_label_from_code <- function(code) {
  dplyr::case_match(
    code,
    "I" ~ "2015-2016",
    "J" ~ "2017-2018",
    "P" ~ "2017-March 2020 pre-pandemic",
    "H" ~ "2013-2014",
    .default = NA_character_
  )
}

parse_source_file <- function(path) {
  file_name <- basename(path)
  stub <- toupper(tools::file_path_sans_ext(file_name))

  if (grepl("^P_[A-Z0-9_]+$", stub)) {
    module <- sub("^P_", "", stub)
    cycle_code <- "P"
  } else if (grepl("^[A-Z0-9_]+_[A-Z]$", stub)) {
    cycle_code <- sub("^.*_([A-Z])$", "\\1", stub)
    module <- sub("_[A-Z]$", "", stub)
  } else {
    module <- NA_character_
    cycle_code <- NA_character_
  }

  tibble(
    path = normalizePath(path, winslash = "/", mustWork = TRUE),
    file_name = file_name,
    stub = stub,
    module = module,
    cycle_code = cycle_code,
    cycle_label = cycle_label_from_code(cycle_code)
  )
}

list_source_files <- function(raw_dir) {
  list.files(
    raw_dir,
    pattern = "\\.xpt$",
    recursive = TRUE,
    full.names = TRUE,
    ignore.case = TRUE
  )
}

resolve_source_files <- function(raw_dir) {
  files <- list_source_files(raw_dir)

  if (length(files) == 0) {
    stop(
      paste0(
        "03/raw/ 中未找到 NHANES 的 .XPT 原始文件。请先放入至少 DEMO、AUQ、BMX 模块文件，",
        "例如 DEMO_I.XPT、AUQ_I.XPT、BMX_I.XPT。"
      )
    )
  }

  meta <- map_dfr(files, parse_source_file) |>
    filter(!is.na(module), !is.na(cycle_label)) |>
    arrange(cycle_code, module, file_name)

  if (nrow(meta) == 0) {
    stop("03/raw/ 中存在文件，但未识别到标准 NHANES 命名的 .XPT 数据文件。")
  }

  meta
}

build_nhanes_table_name <- function(module, cycle_code) {
  if (identical(cycle_code, "P") && identical(module, "BPX")) {
    return("P_BPXO")
  }

  if (identical(cycle_code, "P") && identical(module, "HSQ")) {
    return("P_HUQ")
  }

  if (identical(cycle_code, "P")) {
    return(paste0("P_", module))
  }
  paste0(module, "_", cycle_code)
}

download_nhanes_table <- function(table_name, cfg) {
  message(sprintf("nhanesA 下载中：%s", table_name))

  for (attempt in seq_len(cfg$download_retries)) {
    out <- NULL

    for (translated in c(TRUE, FALSE)) {
      out <- tryCatch(
        nhanesA::nhanes(
          table_name,
          translated = translated,
          adjust_timeout = TRUE
        ),
        error = function(e) NULL
      )

      if (!is.null(out)) {
        break
      }
    }

    if (!is.null(out)) {
      names(out) <- clean_names_simple(names(out))
      return(out)
    }

    Sys.sleep(cfg$download_sleep_seconds + attempt - 1)
  }

  NULL
}

upsert_downloaded_table <- function(cache, meta_list, cycle_code, module, table_df) {
  cache[[cycle_code]][[module]] <- table_df
  meta_list[[length(meta_list) + 1L]] <- tibble(
    path = NA_character_,
    file_name = build_nhanes_table_name(module, cycle_code),
    stub = build_nhanes_table_name(module, cycle_code),
    module = module,
    cycle_code = cycle_code,
    cycle_label = cycle_label_from_code(cycle_code),
    source_type = "nhanesA",
    table_name = build_nhanes_table_name(module, cycle_code)
  )

  list(cache = cache, meta_list = meta_list)
}

download_nhanes_source_context <- function(cfg) {
  if (!requireNamespace("nhanesA", quietly = TRUE)) {
    stop("未安装 nhanesA，无法在没有本地 XPT 时自动下载 NHANES 数据。")
  }

  cycle_codes <- c("I", "J", "P")
  meta_list <- list()
  cache <- list()
  failed_tables <- character()

  for (cycle_code in cycle_codes) {
    cache[[cycle_code]] <- list()
  }

  stage1_modules <- unique(c(cfg$required_modules_self, cfg$audiometry_module))

  for (cycle_code in cycle_codes) {
    for (module in stage1_modules) {
      table_name <- build_nhanes_table_name(module, cycle_code)
      table_df <- download_nhanes_table(table_name, cfg)

      if (is.null(table_df)) {
        failed_tables <- c(failed_tables, table_name)
        next
      }

      res <- upsert_downloaded_table(cache, meta_list, cycle_code, module, table_df)
      cache <- res$cache
      meta_list <- res$meta_list
    }
  }

  stage1_meta <- bind_rows(meta_list)
  if (nrow(stage1_meta) == 0) {
    stop("未能通过 nhanesA 下载任何 NHANES 模块，请检查网络或 CDC 连接。")
  }

  self_cycles <- choose_self_cycles(stage1_meta, cfg)
  audiometry_cycle <- choose_audiometry_cycle(stage1_meta, cfg)
  optional_cycles <- unique(c(self_cycles, audiometry_cycle))

  for (cycle_code in optional_cycles) {
    if (is.na(cycle_code)) {
      next
    }

    for (module in cfg$optional_modules_self) {
      if (!is.null(cache[[cycle_code]][[module]])) {
        next
      }

      table_name <- build_nhanes_table_name(module, cycle_code)
      table_df <- download_nhanes_table(table_name, cfg)

      if (is.null(table_df)) {
        failed_tables <- c(failed_tables, table_name)
        next
      }

      res <- upsert_downloaded_table(cache, meta_list, cycle_code, module, table_df)
      cache <- res$cache
      meta_list <- res$meta_list
    }
  }

  meta <- bind_rows(meta_list)
  if (nrow(meta) == 0) {
    stop("未能通过 nhanesA 下载任何 NHANES 模块，请检查网络或 CDC 连接。")
  }

  if (length(failed_tables) > 0) {
    warning(
      sprintf(
        "nhanesA 未能下载部分表：%s",
        paste(unique(failed_tables), collapse = ", ")
      )
    )
  }

  message(sprintf("未检测到可用的本地 XPT，已切换为 nhanesA 在线下载模式。成功获取 %s 个模块。", nrow(meta)))

  list(
    mode = "nhanesA",
    meta = meta,
    cache = cache
  )
}

resolve_source_context <- function(raw_dir, cfg) {
  files <- list_source_files(raw_dir)

  if (length(files) > 0) {
    xpt_meta <- tryCatch(
      resolve_source_files(raw_dir),
      error = function(e) NULL
    )

    if (!is.null(xpt_meta)) {
      xpt_meta <- xpt_meta |>
        mutate(
          source_type = "xpt",
          table_name = NA_character_
        )

      xpt_usable <- tryCatch(
        {
          choose_self_cycles(xpt_meta, cfg)
          TRUE
        },
        error = function(e) FALSE
      )

      if (xpt_usable) {
        return(list(
          mode = "xpt",
          meta = xpt_meta,
          cache = NULL
        ))
      }

      if (!isTRUE(cfg$auto_download_if_raw_missing)) {
        return(list(
          mode = "xpt",
          meta = xpt_meta,
          cache = NULL
        ))
      }

      message("检测到本地 XPT，但不足以支持主分析，改为尝试 nhanesA 在线下载。")
    }
  }

  if (!isTRUE(cfg$auto_download_if_raw_missing)) {
    stop("未检测到可用的本地 XPT，且已关闭 nhanesA 自动下载。")
  }

  download_nhanes_source_context(cfg)
}

has_modules <- function(meta, cycle_code, modules) {
  cycle_modules <- meta |>
    filter(cycle_code == !!cycle_code) |>
    pull(module) |>
    unique()

  all(modules %in% cycle_modules)
}

choose_self_cycles <- function(meta, cfg) {
  selected <- character()

  if (has_modules(meta, "I", cfg$required_modules_self)) {
    selected <- c(selected, "I")
  }

  if (has_modules(meta, "P", cfg$required_modules_self)) {
    selected <- c(selected, "P")
  } else if (has_modules(meta, "J", cfg$required_modules_self)) {
    selected <- c(selected, "J")
  }

  if (length(selected) == 0) {
    stop(
      paste0(
        "未检测到可用于主分析的 NHANES 周期。主分析至少需要同一周期下的 ",
        paste(cfg$required_modules_self, collapse = ", "),
        " 三个模块。"
      )
    )
  }

  selected
}

choose_audiometry_cycle <- function(meta, cfg) {
  candidates <- c("P", "J", "I")

  for (cycle_code in candidates) {
    if (has_modules(meta, cycle_code, c("DEMO", cfg$audiometry_module))) {
      return(cycle_code)
    }
  }

  NA_character_
}

read_xpt_table <- function(path, n_max = Inf) {
  out <- haven::read_xpt(path, n_max = n_max)
  names(out) <- clean_names_simple(names(out))
  out
}

merge_module_tables <- function(module_tables) {
  merged <- NULL
  provenance <- tibble(column = character(), module = character())

  for (module_name in names(module_tables)) {
    df <- module_tables[[module_name]]
    if (!"seqn" %in% names(df)) {
      stop(sprintf("模块 %s 缺少 SEQN，无法合并。", module_name))
    }

    df <- deduplicate_by_id(df, "seqn")

    if (is.null(merged)) {
      merged <- df
      new_cols <- setdiff(names(df), "seqn")
    } else {
      keep_cols <- c("seqn", setdiff(names(df), names(merged)))
      df_add <- df[, keep_cols, drop = FALSE]
      merged <- left_join(merged, df_add, by = "seqn")
      new_cols <- setdiff(names(df_add), "seqn")
    }

    if (length(new_cols) > 0) {
      provenance <- bind_rows(
        provenance,
        tibble(column = new_cols, module = module_name)
      )
    }
  }

  list(data = merged, provenance = provenance)
}

read_cycle_bundle <- function(source_context, cycle_code, include_audiometry = FALSE, cfg = config) {
  meta <- source_context$meta
  requested_modules <- unique(c(
    cfg$required_modules_self,
    cfg$optional_modules_self,
    if (include_audiometry) cfg$audiometry_module
  ))

  rows <- meta |>
    filter(cycle_code == !!cycle_code, module %in% requested_modules) |>
    group_by(module) |>
    slice(1L) |>
    ungroup() |>
    arrange(match(module, requested_modules), module)

  missing_required <- setdiff(cfg$required_modules_self, rows$module)
  if (length(missing_required) > 0) {
    stop(
      sprintf(
        "周期 %s 缺少主分析必需模块：%s",
        cycle_label_from_code(cycle_code),
        paste(missing_required, collapse = ", ")
      )
    )
  }

  if (identical(source_context$mode, "xpt")) {
    module_tables <- rows$path |>
      set_names(rows$module) |>
      map(read_xpt_table)
  } else if (identical(source_context$mode, "nhanesA")) {
    cycle_cache <- source_context$cache[[cycle_code]] %||% list()
    module_tables <- rows$module |>
      set_names(rows$module) |>
      map(\(module_name) cycle_cache[[module_name]])
  } else {
    stop(sprintf("不支持的数据来源模式：%s", source_context$mode))
  }

  merged_res <- merge_module_tables(module_tables)

  list(
    merged = merged_res$data,
    provenance = merged_res$provenance,
    source_rows = rows
  )
}

pick_existing_name <- function(df, candidates) {
  hits <- intersect(candidates, names(df))
  if (length(hits) == 0) {
    return(NULL)
  }
  hits[[1]]
}

pick_existing_names <- function(df, candidates) {
  intersect(candidates, names(df))
}

pull_field <- function(df, candidates, type = c("text", "numeric"), required = FALSE, label = NULL) {
  type <- match.arg(type)
  source_name <- pick_existing_name(df, candidates)

  if (is.null(source_name)) {
    if (required) {
      stop(
        sprintf(
          "缺少必要变量：%s。候选变量名：%s",
          label %||% "unknown",
          paste(candidates, collapse = ", ")
        )
      )
    }

    value <- if (type == "numeric") rep(NA_real_, nrow(df)) else rep(NA_character_, nrow(df))
    return(list(value = value, source = NA_character_))
  }

  value <- if (type == "numeric") {
    as_basic_numeric(df[[source_name]])
  } else {
    as_basic_character(df[[source_name]])
  }

  list(value = value, source = source_name)
}

collapse_sources <- function(x) {
  x <- unique(na.omit(x))
  if (length(x) == 0) {
    return(NA_character_)
  }
  paste(x, collapse = ", ")
}

lookup_modules <- function(source_names, provenance) {
  if (all(is.na(source_names))) {
    return(NA_character_)
  }

  modules <- provenance |>
    filter(column %in% source_names) |>
    pull(module) |>
    unique()

  if (length(modules) == 0) {
    return(NA_character_)
  }
  paste(modules, collapse = ", ")
}

mapping_row <- function(cycle_label, standard_name, source_names, provenance) {
  source_names <- unique(na.omit(source_names))
  tibble(
    cycle = cycle_label,
    standard_name = standard_name,
    source_name = if (length(source_names) == 0) NA_character_ else paste(source_names, collapse = ", "),
    source_module = lookup_modules(source_names, provenance)
  )
}

standardize_binary_yesno <- function(x) {
  txt <- clean_text(as_basic_character(x))
  num <- clean_question_numeric(x)
  out <- rep(NA_integer_, length(txt))

  out[str_detect(txt, "^yes$|yes \\(")] <- 1L
  out[str_detect(txt, "^no$|no \\(")] <- 0L

  out[is.na(out) & !is.na(num) & num == 1] <- 1L
  out[is.na(out) & !is.na(num) & num == 2] <- 0L
  out
}

standardize_diabetes_binary <- function(x) {
  txt <- clean_text(as_basic_character(x))
  num <- clean_question_numeric(x)
  out <- rep(NA_integer_, length(txt))

  out[str_detect(txt, "^yes$|borderline")] <- 1L
  out[str_detect(txt, "^no$")] <- 0L

  out[is.na(out) & !is.na(num) & num %in% c(1, 3)] <- 1L
  out[is.na(out) & !is.na(num) & num == 2] <- 0L
  out
}

standardize_sex <- function(x) {
  txt <- clean_text(as_basic_character(x))
  num <- clean_question_numeric(x)
  out <- rep(NA_character_, length(txt))

  out[str_detect(txt, "male")] <- "Male"
  out[str_detect(txt, "female")] <- "Female"

  out[is.na(out) & !is.na(num) & num == 1] <- "Male"
  out[is.na(out) & !is.na(num) & num == 2] <- "Female"
  out
}

standardize_race_ethnicity <- function(x) {
  txt <- clean_text(as_basic_character(x))
  num <- clean_question_numeric(x)
  out <- rep(NA_character_, length(txt))

  out[str_detect(txt, "mexican american")] <- "Mexican American"
  out[str_detect(txt, "other hispanic")] <- "Other Hispanic"
  out[str_detect(txt, "non-hispanic white")] <- "Non-Hispanic White"
  out[str_detect(txt, "non-hispanic black")] <- "Non-Hispanic Black"
  out[str_detect(txt, "non-hispanic asian")] <- "Non-Hispanic Asian"
  out[str_detect(txt, "other race|multi-racial|multiracial")] <- "Other / Multi-Racial"

  out[is.na(out) & !is.na(num) & num == 1] <- "Mexican American"
  out[is.na(out) & !is.na(num) & num == 2] <- "Other Hispanic"
  out[is.na(out) & !is.na(num) & num == 3] <- "Non-Hispanic White"
  out[is.na(out) & !is.na(num) & num == 4] <- "Non-Hispanic Black"
  out[is.na(out) & !is.na(num) & num == 6] <- "Non-Hispanic Asian"
  out[is.na(out) & !is.na(num) & num %in% c(5, 7)] <- "Other / Multi-Racial"
  out
}

standardize_education_group <- function(x) {
  txt <- clean_text(as_basic_character(x))
  num <- clean_question_numeric(x)
  out <- rep(NA_character_, length(txt))

  out[str_detect(txt, "less than 9th|9th grade|11th grade|less than high school")] <- "<High school"
  out[str_detect(txt, "high school graduate|ged")] <- "High school/GED"
  out[str_detect(txt, "some college|aa degree|college graduate|above")] <- "College+"

  out[is.na(out) & !is.na(num) & num %in% c(1, 2)] <- "<High school"
  out[is.na(out) & !is.na(num) & num == 3] <- "High school/GED"
  out[is.na(out) & !is.na(num) & num %in% c(4, 5)] <- "College+"
  out
}

standardize_marital <- function(x) {
  txt <- clean_text(as_basic_character(x))
  num <- clean_question_numeric(x)
  out <- rep(NA_character_, length(txt))

  out[str_detect(txt, "married|living with partner")] <- "Married/Partnered"
  out[str_detect(txt, "widowed")] <- "Widowed"
  out[str_detect(txt, "divorced|separated")] <- "Divorced/Separated"
  out[str_detect(txt, "never married")] <- "Never married"

  out[is.na(out) & !is.na(num) & num %in% c(1, 6)] <- "Married/Partnered"
  out[is.na(out) & !is.na(num) & num == 2] <- "Widowed"
  out[is.na(out) & !is.na(num) & num %in% c(3, 4)] <- "Divorced/Separated"
  out[is.na(out) & !is.na(num) & num == 5] <- "Never married"
  out
}

standardize_self_rated_health <- function(x) {
  txt <- clean_text(as_basic_character(x))
  num <- clean_question_numeric(x)
  out <- rep(NA_character_, length(txt))

  out[str_detect(txt, "excellent")] <- "Excellent"
  out[str_detect(txt, "very good")] <- "Very good"
  out[str_detect(txt, "^good")] <- "Good"
  out[str_detect(txt, "fair")] <- "Fair"
  out[str_detect(txt, "poor")] <- "Poor"

  out[is.na(out) & !is.na(num) & num == 1] <- "Excellent"
  out[is.na(out) & !is.na(num) & num == 2] <- "Very good"
  out[is.na(out) & !is.na(num) & num == 3] <- "Good"
  out[is.na(out) & !is.na(num) & num == 4] <- "Fair"
  out[is.na(out) & !is.na(num) & num == 5] <- "Poor"
  out
}

standardize_hearing_status_nhanes <- function(x) {
  txt <- clean_text(as_basic_character(x))
  num <- clean_question_numeric(x)

  main <- rep(NA_integer_, length(txt))
  strict <- rep(NA_integer_, length(txt))

  main[str_detect(txt, "excellent|good")] <- 0L
  main[str_detect(txt, "a little trouble|moderate hearing trouble|moderate trouble|a lot of trouble|deaf")] <- 1L

  strict[str_detect(txt, "excellent|good|a little trouble")] <- 0L
  strict[str_detect(txt, "moderate hearing trouble|moderate trouble|a lot of trouble|deaf")] <- 1L

  valid_num <- !is.na(num) & num %in% 1:6
  main[is.na(main) & valid_num & num %in% c(1, 2)] <- 0L
  main[is.na(main) & valid_num & num %in% c(3, 4, 5, 6)] <- 1L

  strict[is.na(strict) & valid_num & num %in% c(1, 2, 3)] <- 0L
  strict[is.na(strict) & valid_num & num %in% c(4, 5, 6)] <- 1L

  tibble(
    hearing_loss_self_main = main,
    hearing_loss_self_strict = strict
  )
}

standardize_any_yesno <- function(...) {
  vals <- list(...)
  if (length(vals) == 0) {
    return(integer())
  }

  mat <- do.call(cbind, map(vals, standardize_binary_yesno))
  any_yes <- apply(mat, 1, function(z) any(z == 1L, na.rm = TRUE))
  any_observed <- apply(mat, 1, function(z) any(!is.na(z)))
  all_no <- apply(mat, 1, function(z) any(!is.na(z)) && all(z[!is.na(z)] == 0L))

  case_when(
    any_yes ~ 1L,
    all_no ~ 0L,
    !any_observed ~ NA_integer_,
    TRUE ~ NA_integer_
  )
}

standardize_checkbox_selected <- function(x) {
  num <- clean_question_numeric(x)
  out <- rep(NA_integer_, length(num))
  out[!is.na(num)] <- 1L
  out
}

derive_checkbox_coverage <- function(main_coverage, ...) {
  main <- standardize_binary_yesno(main_coverage)
  vals <- list(...)
  if (length(vals) == 0) {
    return(if_else(main == 0L, 0L, NA_integer_))
  }

  mat <- do.call(cbind, map(vals, standardize_checkbox_selected))
  any_selected <- apply(mat, 1, function(z) any(z == 1L, na.rm = TRUE))

  case_when(
    any_selected ~ 1L,
    main == 1L & !any_selected ~ 0L,
    main == 0L ~ 0L,
    TRUE ~ NA_integer_
  )
}

standardize_huq_visit_count <- function(x) {
  num <- clean_question_numeric(x)
  num[!num %in% 0:8] <- NA_real_
  num
}

standardize_huq_visit_any <- function(x) {
  num <- standardize_huq_visit_count(x)
  case_when(
    is.na(num) ~ NA_integer_,
    num > 0 ~ 1L,
    TRUE ~ 0L
  )
}

standardize_usual_place_care <- function(x) {
  txt <- clean_text(as_basic_character(x))
  num <- clean_question_numeric(x)

  out <- rep(NA_integer_, length(txt))
  out[str_detect(txt, "^yes$|more than one place")] <- 1L
  out[str_detect(txt, "no place|there is no place")] <- 0L
  out[is.na(out) & !is.na(num) & num %in% c(1, 3)] <- 1L
  out[is.na(out) & !is.na(num) & num == 2] <- 0L
  out
}

standardize_ocq_currently_working <- function(x) {
  num <- clean_question_numeric(x)
  case_when(
    num %in% c(1, 2) ~ 1L,
    num %in% c(3, 4) ~ 0L,
    TRUE ~ NA_integer_
  )
}

standardize_ocq_labor_status <- function(x) {
  num <- clean_question_numeric(x)
  case_when(
    num == 1 ~ "working",
    num == 2 ~ "has_job_not_at_work",
    num == 3 ~ "looking_for_work",
    num == 4 ~ "not_working",
    TRUE ~ NA_character_
  )
}

standardize_pfq_difficulty <- function(x) {
  txt <- clean_text(as_basic_character(x))
  num <- clean_question_numeric(x)

  out <- case_when(
    str_detect(txt, "no difficulty") ~ 0L,
    str_detect(txt, "some difficulty|much difficulty|unable to do") ~ 1L,
    str_detect(txt, "do not do") ~ NA_integer_,
    num == 1 ~ 0L,
    num %in% c(2, 3, 4) ~ 1L,
    TRUE ~ NA_integer_
  )
  out
}

count_pfq_difficulties <- function(...) {
  vals <- list(...)
  if (length(vals) == 0) {
    return(numeric())
  }

  mat <- do.call(cbind, map(vals, standardize_pfq_difficulty))
  all_missing <- apply(mat, 1, function(z) all(is.na(z)))
  out <- rowSums(mat, na.rm = TRUE)
  out[all_missing] <- NA_real_
  as.numeric(out)
}

count_yesno_positive <- function(...) {
  vals <- list(...)
  if (length(vals) == 0) {
    return(numeric())
  }

  mat <- do.call(cbind, map(vals, standardize_binary_yesno))
  all_missing <- apply(mat, 1, function(z) all(is.na(z)))
  out <- rowSums(mat == 1L, na.rm = TRUE)
  out[all_missing] <- NA_real_
  as.numeric(out)
}

derive_hearing_aid_use <- function(current_device, current_aid, current_amplifier, current_implant, ever_device) {
  current_device_bin <- standardize_binary_yesno(current_device)
  current_aid_bin <- standardize_binary_yesno(current_aid)
  current_amplifier_bin <- standardize_binary_yesno(current_amplifier)
  current_implant_bin <- standardize_binary_yesno(current_implant)
  ever_device_bin <- standardize_binary_yesno(ever_device)

  current_any_yes <- (current_device_bin == 1L) |
    (current_aid_bin == 1L) |
    (current_amplifier_bin == 1L) |
    (current_implant_bin == 1L)

  current_any_no <- (current_device_bin == 0L)
  ever_any_yes <- ever_device_bin == 1L
  ever_any_no <- ever_device_bin == 0L

  case_when(
    current_any_yes ~ 1L,
    !current_any_yes & current_any_no ~ 0L,
    ever_any_yes ~ 1L,
    !ever_any_yes & ever_any_no ~ 0L,
    TRUE ~ NA_integer_
  )
}

standardize_noise_binary <- function(x) {
  txt <- clean_text(as_basic_character(x))
  num <- clean_question_numeric(x)
  out <- rep(NA_integer_, length(txt))

  out[str_detect(txt, "^yes")] <- 1L
  out[str_detect(txt, "^no$")] <- 0L
  out[str_detect(txt, "never worked")] <- NA_integer_

  out[is.na(out) & !is.na(num) & num == 1] <- 1L
  out[is.na(out) & !is.na(num) & num == 2] <- 0L
  out[is.na(out) & !is.na(num) & num == 3] <- NA_integer_
  out
}

standardize_hearing_protection <- function(x) {
  txt <- clean_text(as_basic_character(x))
  num <- clean_question_numeric(x)
  out <- rep(NA_character_, length(txt))

  out[str_detect(txt, "always|usually")] <- "Usually/Always"
  out[str_detect(txt, "about half|seldom")] <- "Sometimes"
  out[str_detect(txt, "^never$")] <- "Never"
  out[str_detect(txt, "no noise exposure")] <- "No noise exposure"

  out[is.na(out) & !is.na(num) & num %in% c(1, 2)] <- "Usually/Always"
  out[is.na(out) & !is.na(num) & num %in% c(3, 4)] <- "Sometimes"
  out[is.na(out) & !is.na(num) & num == 5] <- "Never"
  out[is.na(out) & !is.na(num) & num == 6] <- "No noise exposure"
  out
}

derive_smoking <- function(ever, current) {
  ever_bin <- standardize_binary_yesno(ever)
  current_txt <- clean_text(as_basic_character(current))
  current_num <- clean_question_numeric(current)

  current_bin <- rep(NA_integer_, length(current_txt))
  current_bin[str_detect(current_txt, "every day|some days")] <- 1L
  current_bin[str_detect(current_txt, "not at all")] <- 0L
  current_bin[is.na(current_bin) & !is.na(current_num) & current_num %in% c(1, 2)] <- 1L
  current_bin[is.na(current_bin) & !is.na(current_num) & current_num == 3] <- 0L

  case_when(
    current_bin == 1L ~ "Current",
    current_bin == 0L & ever_bin == 1L ~ "Former",
    ever_bin == 0L ~ "Never",
    TRUE ~ NA_character_
  )
}

derive_alcohol <- function(ever_year, ever_life, freq_num, freq_cat) {
  ever_year_bin <- standardize_binary_yesno(ever_year)
  ever_life_bin <- standardize_binary_yesno(ever_life)
  ever_bin <- dplyr::coalesce(ever_life_bin, ever_year_bin)

  freq_num_clean <- clean_question_numeric(freq_num)
  freq_cat_txt <- clean_text(as_basic_character(freq_cat))
  freq_cat_num <- clean_question_numeric(freq_cat)

  current_bin <- rep(NA_integer_, length(ever_bin))

  current_bin[!is.na(freq_num_clean) & freq_num_clean > 0] <- 1L
  current_bin[!is.na(freq_num_clean) & freq_num_clean == 0] <- 0L

  current_bin[str_detect(freq_cat_txt, "never in the last year")] <- 0L
  current_bin[str_detect(freq_cat_txt, "times in the past year|every day|per week|per month|per year")] <- 1L
  current_bin[is.na(current_bin) & !is.na(freq_cat_num) & freq_cat_num > 0] <- 1L

  case_when(
    current_bin == 1L ~ "Current",
    current_bin == 0L & ever_bin == 1L ~ "Former",
    ever_bin == 0L ~ "Never",
    TRUE ~ NA_character_
  )
}

derive_phys_active <- function(...) {
  vars <- list(...)
  if (length(vars) == 0) {
    return(integer())
  }

  mat <- map_dfc(vars, standardize_binary_yesno)
  if (ncol(mat) == 0) {
    return(rep(NA_integer_, 0))
  }

  any_yes <- apply(mat, 1, function(z) any(z == 1L, na.rm = TRUE))
  all_zero <- apply(mat, 1, function(z) {
    z <- z[!is.na(z)]
    length(z) > 0 && all(z == 0L)
  })

  case_when(
    any_yes ~ 1L,
    all_zero ~ 0L,
    TRUE ~ NA_integer_
  )
}

derive_depression_score <- function(df, candidates = sprintf("dpq%03d", seq(10, 90, 10))) {
  item_names <- pick_existing_names(df, candidates)
  if (length(item_names) == 0) {
    return(list(score = rep(NA_real_, nrow(df)), sources = character()))
  }

  item_df <- map_dfc(item_names, \(nm) clean_question_numeric(df[[nm]]))
  complete_rows <- rowSums(is.na(item_df)) == 0

  score <- rep(NA_real_, nrow(item_df))
  if (any(complete_rows)) {
    score[complete_rows] <- rowSums(item_df[complete_rows, , drop = FALSE])
  }

  list(score = score, sources = item_names)
}

derive_sbp <- function(df) {
  sbp_names <- pick_existing_names(
    df,
    c("bpxsy1", "bpxsy2", "bpxsy3", "bpxsy4", "bpxosy1", "bpxosy2", "bpxosy3", "bpxsy")
  )

  if (length(sbp_names) == 0) {
    return(list(value = rep(NA_real_, nrow(df)), sources = character()))
  }

  sbp_df <- map_dfc(sbp_names, \(nm) clamp_range(df[[nm]], 70, 260))
  observed_rows <- rowSums(!is.na(sbp_df)) > 0

  sbp <- rep(NA_real_, nrow(sbp_df))
  if (any(observed_rows)) {
    sbp[observed_rows] <- rowMeans(sbp_df[observed_rows, , drop = FALSE], na.rm = TRUE)
  }

  list(value = sbp, sources = sbp_names)
}

standardize_height_cm <- function(x) {
  x <- clamp_range(x, 100, 250)
  x
}

standardize_weight_kg <- function(x) {
  clamp_range(x, 25, 250)
}

standardize_waist_cm <- function(x) {
  clamp_range(x, 40, 200)
}

make_age_group <- function(age) {
  case_when(
    is.na(age) ~ NA_character_,
    age < 60 ~ "<60",
    age < 70 ~ "60-69",
    age < 80 ~ "70-79",
    TRUE ~ "80+"
  )
}

clean_audiometry_threshold <- function(x) {
  x <- clean_continuous_numeric(x, invalid_codes = c(666, 888, 6666, 8888))
  x[x < -10 | x > 120] <- NA_real_
  x
}

derive_audiometry_fields <- function(df) {
  right_sources <- c("auxu500r", "auxu1k1r", "auxu2kr", "auxu4kr")
  left_sources <- c("auxu500l", "auxu1k1l", "auxu2kl", "auxu4kl")

  right_present <- pick_existing_names(df, right_sources)
  left_present <- pick_existing_names(df, left_sources)

  pta_right <- rep(NA_real_, nrow(df))
  pta_left <- rep(NA_real_, nrow(df))

  if (length(right_present) == length(right_sources)) {
    right_df <- map_dfc(right_sources, \(nm) clean_audiometry_threshold(df[[nm]]))
    complete_right <- rowSums(!is.na(right_df)) == length(right_sources)
    if (any(complete_right)) {
      pta_right[complete_right] <- rowMeans(right_df[complete_right, , drop = FALSE])
    }
  }

  if (length(left_present) == length(left_sources)) {
    left_df <- map_dfc(left_sources, \(nm) clean_audiometry_threshold(df[[nm]]))
    complete_left <- rowSums(!is.na(left_df)) == length(left_sources)
    if (any(complete_left)) {
      pta_left[complete_left] <- rowMeans(left_df[complete_left, , drop = FALSE])
    }
  }

  pta_better <- case_when(
    !is.na(pta_right) & !is.na(pta_left) ~ pmin(pta_right, pta_left),
    TRUE ~ NA_real_
  )

  tibble(
    pta4_right = pta_right,
    pta4_left = pta_left,
    pta4_better = pta_better,
    hearing_loss_pta20 = case_when(
      !is.na(pta_better) & pta_better > 20 ~ 1L,
      !is.na(pta_better) ~ 0L,
      TRUE ~ NA_integer_
    ),
    hearing_loss_pta35 = case_when(
      !is.na(pta_better) & pta_better > 35 ~ 1L,
      !is.na(pta_better) ~ 0L,
      TRUE ~ NA_integer_
    )
  )
}

build_standardized_cycle_dataset <- function(df, provenance, cycle_label) {
  id <- pull_field(df, "seqn", "numeric", TRUE, "SEQN")
  age <- pull_field(df, c("ridageyr"), "numeric")
  sex <- pull_field(df, c("riagendr"), "text")
  race <- pull_field(df, c("ridreth3", "ridreth1"), "text")
  education <- pull_field(df, c("dmdeduc2"), "text")
  marital <- pull_field(df, c("dmdmartl", "dmdmartz"), "text")
  pir <- pull_field(df, c("indfmpir"), "numeric")
  household_size <- pull_field(df, c("dmdhhsiz"), "numeric")
  family_size <- pull_field(df, c("dmdfmsiz"), "numeric")
  strata <- pull_field(df, c("sdmvstra"), "numeric")
  psu <- pull_field(df, c("sdmvpsu"), "numeric")
  weight_int <- pull_field(df, c("wtint2yr", "wtintprp"), "numeric")
  weight_mec <- pull_field(df, c("wtmec2yr", "wtmecprp"), "numeric")
  weight_fasting <- pull_field(df, c("wtsaf2yr", "wtsafprp"), "numeric")

  hearing_raw <- pull_field(df, c("auq054"), "text", TRUE, "AUQ054")
  hearing_current_device <- pull_field(df, c("auq147"), "text")
  hearing_current_aid <- pull_field(df, c("auq149a"), "text")
  hearing_current_amplifier <- pull_field(df, c("auq149b"), "text")
  hearing_current_implant <- pull_field(df, c("auq149c"), "text")
  hearing_ever_device <- pull_field(df, c("auq146", "auq630"), "text")
  noise_work <- pull_field(df, c("auq331", "auq330"), "text")
  noise_recreation <- pull_field(df, c("auq370"), "text")
  hearing_protection <- pull_field(df, c("auq381", "auq380"), "text")

  height <- pull_field(df, c("bmxht"), "numeric")
  weight <- pull_field(df, c("bmxwt"), "numeric")
  bmi_raw <- pull_field(df, c("bmxbmi"), "numeric")
  waist <- pull_field(df, c("bmxwaist"), "numeric")

  htn_history <- pull_field(df, c("bpq020"), "text")
  bp_medication <- pull_field(df, c("bpq040a"), "text")
  diabetes <- pull_field(df, c("diq010"), "text")
  asthma <- pull_field(df, c("mcq010"), "text")
  arthritis <- pull_field(df, c("mcq160a"), "text")
  heart_failure <- pull_field(df, c("mcq160b"), "text")
  coronary_heart <- pull_field(df, c("mcq160c"), "text")
  angina <- pull_field(df, c("mcq160d"), "text")
  heart_attack <- pull_field(df, c("mcq160e"), "text")
  stroke <- pull_field(df, c("mcq160f"), "text")
  emphysema <- pull_field(df, c("mcq160g"), "text")
  chronic_bronchitis <- pull_field(df, c("mcq160k"), "text")
  liver_disease <- pull_field(df, c("mcq160l"), "text")
  thyroid_problem <- pull_field(df, c("mcq160m"), "text")
  gout <- pull_field(df, c("mcq160n"), "text")
  copd <- pull_field(df, c("mcq160p"), "text")
  cancer <- pull_field(df, c("mcq220"), "text")
  smoke_ever <- pull_field(df, c("smq020"), "text")
  smoke_now <- pull_field(df, c("smq040"), "text")
  alcohol_ever_year <- pull_field(df, c("alq101"), "text")
  alcohol_ever_life <- pull_field(df, c("alq110", "alq111"), "text")
  alcohol_freq_num <- pull_field(df, c("alq120q"), "numeric")
  alcohol_freq_cat <- pull_field(df, c("alq121"), "text")
  sleep <- pull_field(df, c("sld012"), "numeric")
  self_health <- pull_field(df, c("hsd010", "huq010"), "text")
  usual_place_care <- pull_field(df, c("huq030"), "text")
  doctor_visits_year <- pull_field(df, c("huq051"), "numeric")
  hospital_last_year <- pull_field(df, c("huq071"), "text")
  hospital_count_year <- pull_field(df, c("hud080"), "numeric")
  mental_health_visit <- pull_field(df, c("huq090"), "text")
  health_insurance <- pull_field(df, c("hiq011"), "text")
  private_insurance <- pull_field(df, c("hiq031a", "hiq032a"), "numeric")
  medicare_checkbox <- pull_field(df, c("hiq031b", "hiq032b"), "numeric")
  medigap_checkbox <- pull_field(df, c("hiq031c", "hiq032c"), "numeric")
  medicaid_checkbox <- pull_field(df, c("hiq031d", "hiq032d"), "numeric")
  schip_chip_checkbox <- pull_field(df, c("hiq031e", "hiq032e"), "numeric")
  military_insurance <- pull_field(df, c("hiq031f"), "numeric")
  state_insurance <- pull_field(df, c("hiq031h", "hiq032h"), "numeric")
  other_gov_insurance <- pull_field(df, c("hiq031i", "hiq032i"), "numeric")
  medicare_followup <- pull_field(df, c("hiq260"), "text")
  prescription_coverage <- pull_field(df, c("hiq270"), "text")
  uninsured_last_year <- pull_field(df, c("hiq210"), "text")
  work_type <- pull_field(df, c("ocd150"), "numeric")
  work_hours <- pull_field(df, c("ocq180"), "numeric")
  work_full_time <- pull_field(df, c("ocq210"), "text")
  work_schedule <- pull_field(df, c("ocq670"), "text")
  pfq_work_prevent <- pull_field(df, c("pfq049"), "text")
  pfq_work_limited <- pull_field(df, c("pfq051"), "text")
  pfq_walk_equipment <- pull_field(df, c("pfq054"), "text")
  pfq_memory_limited <- pull_field(df, c("pfq057"), "text")
  pfq_any_limited <- pull_field(df, c("pfq059"), "text")
  pfq_money <- pull_field(df, c("pfq061a"), "text")
  pfq_walk_quarter <- pull_field(df, c("pfq061b"), "text")
  pfq_steps <- pull_field(df, c("pfq061c"), "text")
  pfq_stoop <- pull_field(df, c("pfq061d"), "text")
  pfq_lift <- pull_field(df, c("pfq061e"), "text")
  pfq_chores <- pull_field(df, c("pfq061f"), "text")
  pfq_meals <- pull_field(df, c("pfq061g"), "text")
  pfq_rooms <- pull_field(df, c("pfq061h"), "text")
  pfq_chair <- pull_field(df, c("pfq061i"), "text")
  pfq_bed <- pull_field(df, c("pfq061j"), "text")
  pfq_utensils <- pull_field(df, c("pfq061k"), "text")
  pfq_dressing <- pull_field(df, c("pfq061l"), "text")
  pfq_standing <- pull_field(df, c("pfq061m"), "text")
  pfq_sitting <- pull_field(df, c("pfq061n"), "text")
  pfq_reaching <- pull_field(df, c("pfq061o"), "text")
  pfq_grasping <- pull_field(df, c("pfq061p"), "text")
  pfq_social_event <- pull_field(df, c("pfq061r"), "text")
  pfq_leisure_home <- pull_field(df, c("pfq061s"), "text")
  pfq_push_pull <- pull_field(df, c("pfq061t"), "text")
  dlq_hearing <- pull_field(df, c("dlq010"), "text")
  dlq_vision <- pull_field(df, c("dlq020"), "text")
  dlq_cognition <- pull_field(df, c("dlq040"), "text")
  dlq_walking <- pull_field(df, c("dlq050"), "text")
  dlq_dressing_bathing <- pull_field(df, c("dlq060"), "text")
  dlq_errands <- pull_field(df, c("dlq080"), "text")

  hba1c <- pull_field(df, c("lbxgh"), "numeric")
  fpg <- pull_field(df, c("lbxglu"), "numeric")
  tg <- pull_field(df, c("lbxtr", "lbxstr"), "numeric")
  hdl <- pull_field(df, c("lbdhdd", "lbxhdd"), "numeric")
  ldl <- pull_field(df, c("lbdldl", "lbdldlm", "lbdldln", "lbxldl"), "numeric")
  tc <- pull_field(df, c("lbxtc", "lbxsch"), "numeric")
  creatinine <- pull_field(df, c("lbxscr"), "numeric")
  uric_acid <- pull_field(df, c("lbxsua"), "numeric")
  cystatin_c <- pull_field(df, c("lbxcys", "lbdcyssi"), "numeric")
  crp <- pull_field(df, c("lbxhscrp"), "numeric")

  paq_sources <- pick_existing_names(df, c("paq605", "paq620", "paq635", "paq650", "paq665"))
  depression_res <- derive_depression_score(df)
  sbp_res <- derive_sbp(df)
  audiometry_res <- derive_audiometry_fields(df)
  hearing_status <- standardize_hearing_status_nhanes(hearing_raw$value)

  pir_num <- clean_continuous_numeric(pir$value)
  pir_num[pir_num < 0 | pir_num > 5] <- NA_real_

  height_cm <- standardize_height_cm(height$value)
  weight_kg <- standardize_weight_kg(weight$value)
  waist_cm <- standardize_waist_cm(waist$value)
  bmi_num <- clamp_range(bmi_raw$value, 10, 80)

  data <- tibble(
    study = "NHANES",
    country = "United States",
    cycle = cycle_label,
    id = as.integer(id$value),
    hearing_loss_self_main = hearing_status$hearing_loss_self_main,
    hearing_loss_self_strict = hearing_status$hearing_loss_self_strict,
    hearing_aid_use = derive_hearing_aid_use(
      hearing_current_device$value,
      hearing_current_aid$value,
      hearing_current_amplifier$value,
      hearing_current_implant$value,
      hearing_ever_device$value
    ),
    noise_work = standardize_noise_binary(noise_work$value),
    noise_recreation = standardize_noise_binary(noise_recreation$value),
    hearing_protection_use = standardize_hearing_protection(hearing_protection$value),
    age = clamp_range(age$value, 0, 120),
    sex = standardize_sex(sex$value),
    race_ethnicity = standardize_race_ethnicity(race$value),
    education_group = standardize_education_group(education$value),
    marital_status = standardize_marital(marital$value),
    pir = pir_num,
    household_size = clamp_range(household_size$value, 1, 20),
    family_size = clamp_range(family_size$value, 1, 20),
    strata = as.integer(strata$value),
    psu = as.integer(psu$value),
    weight_int = as_basic_numeric(weight_int$value),
    weight_mec = as_basic_numeric(weight_mec$value),
    weight_fasting = as_basic_numeric(weight_fasting$value),
    smoking = derive_smoking(smoke_ever$value, smoke_now$value),
    alcohol_use = derive_alcohol(
      alcohol_ever_year$value,
      alcohol_ever_life$value,
      alcohol_freq_num$value,
      alcohol_freq_cat$value
    ),
    phys_active = if (length(paq_sources) > 0) {
      do.call(derive_phys_active, unname(map(paq_sources, \(nm) df[[nm]])))
    } else {
      rep(NA_integer_, nrow(df))
    },
    hypertension_history = standardize_binary_yesno(htn_history$value),
    bp_medication = standardize_binary_yesno(bp_medication$value),
    diabetes_history = standardize_diabetes_binary(diabetes$value),
    asthma_history = standardize_binary_yesno(asthma$value),
    arthritis_history = standardize_binary_yesno(arthritis$value),
    stroke_history = standardize_binary_yesno(stroke$value),
    heart_disease_history = standardize_any_yesno(
      heart_failure$value, coronary_heart$value, angina$value, heart_attack$value
    ),
    lung_disease_history = standardize_any_yesno(
      emphysema$value, chronic_bronchitis$value, copd$value
    ),
    liver_disease_history = standardize_binary_yesno(liver_disease$value),
    cancer_history = standardize_binary_yesno(cancer$value),
    thyroid_problem_history = standardize_binary_yesno(thyroid_problem$value),
    gout_history = standardize_binary_yesno(gout$value),
    self_rated_health = standardize_self_rated_health(self_health$value),
    depression_score = depression_res$score,
    sleep_duration = clamp_range(sleep$value, 2, 18),
    sbp = sbp_res$value,
    height_cm = height_cm,
    weight_kg = weight_kg,
    waist_cm = waist_cm,
    bmi = case_when(
      !is.na(bmi_num) ~ bmi_num,
      !is.na(height_cm) & !is.na(weight_kg) ~ weight_kg / (height_cm / 100)^2,
      TRUE ~ NA_real_
    ),
    whtr = case_when(
      !is.na(waist_cm) & !is.na(height_cm) ~ waist_cm / height_cm,
      TRUE ~ NA_real_
    ),
    hba1c = clamp_range(hba1c$value, 3, 25),
    fpg = clamp_range(fpg$value, 30, 600),
    tg = clamp_range(tg$value, 10, 3000),
    hdl = clamp_range(hdl$value, 5, 200),
    ldl = clamp_range(ldl$value, 1, 500),
    tc = clamp_range(tc$value, 50, 500),
    creatinine = clamp_range(creatinine$value, 0.1, 20),
    uric_acid = clamp_range(uric_acid$value, 0.5, 20),
    cystatin_c = clamp_range(cystatin_c$value, 0.2, 10),
    crp = clamp_range(crp$value, 0, 200),
    hospital_last_year = standardize_binary_yesno(hospital_last_year$value),
    hospital_count_last_year = clamp_range(hospital_count_year$value, 0, 365),
    doctor_visit_last_year = standardize_huq_visit_any(doctor_visits_year$value),
    doctor_visit_count_last_year = standardize_huq_visit_count(doctor_visits_year$value),
    usual_place_care = standardize_usual_place_care(usual_place_care$value),
    mental_health_visit_last_year = standardize_binary_yesno(mental_health_visit$value),
    health_insurance_coverage = standardize_binary_yesno(health_insurance$value),
    private_health_insurance = derive_checkbox_coverage(
      health_insurance$value, private_insurance$value
    ),
    public_health_insurance = derive_checkbox_coverage(
      health_insurance$value,
      medicare_checkbox$value, medicaid_checkbox$value, schip_chip_checkbox$value,
      state_insurance$value, other_gov_insurance$value, medicare_followup$value
    ),
    medicare_coverage = derive_checkbox_coverage(
      health_insurance$value, medicare_checkbox$value, medicare_followup$value
    ),
    medicaid_coverage = derive_checkbox_coverage(
      health_insurance$value, medicaid_checkbox$value
    ),
    prescription_coverage = standardize_binary_yesno(prescription_coverage$value),
    uninsured_last_year = standardize_binary_yesno(uninsured_last_year$value),
    currently_working = standardize_ocq_currently_working(work_type$value),
    labor_force_status = standardize_ocq_labor_status(work_type$value),
    work_hours_last_week = clamp_range(work_hours$value, 0, 120),
    work_full_time = standardize_binary_yesno(work_full_time$value),
    work_limitation_health = standardize_any_yesno(pfq_work_prevent$value, pfq_work_limited$value),
    nhanes_pfq_walk_equipment = standardize_binary_yesno(pfq_walk_equipment$value),
    nhanes_pfq_memory_limitation = standardize_binary_yesno(pfq_memory_limited$value),
    nhanes_pfq_any_limitation = standardize_any_yesno(
      pfq_work_prevent$value, pfq_work_limited$value, pfq_walk_equipment$value,
      pfq_memory_limited$value, pfq_any_limited$value
    ),
    nhanes_pfq_activity_difficulty_count = count_pfq_difficulties(
      pfq_money$value, pfq_walk_quarter$value, pfq_steps$value, pfq_stoop$value,
      pfq_lift$value, pfq_chores$value, pfq_meals$value, pfq_rooms$value,
      pfq_chair$value, pfq_bed$value, pfq_utensils$value, pfq_dressing$value,
      pfq_standing$value, pfq_sitting$value, pfq_reaching$value, pfq_grasping$value,
      pfq_social_event$value, pfq_leisure_home$value, pfq_push_pull$value
    ),
    nhanes_dlq_hearing_disability = standardize_binary_yesno(dlq_hearing$value),
    nhanes_dlq_cognitive_disability = standardize_binary_yesno(dlq_cognition$value),
    nhanes_dlq_mobility_disability = standardize_binary_yesno(dlq_walking$value),
    nhanes_dlq_adl_disability = standardize_binary_yesno(dlq_dressing_bathing$value),
    nhanes_dlq_errands_disability = standardize_binary_yesno(dlq_errands$value),
    nhanes_dlq_disability_count = count_yesno_positive(
      dlq_hearing$value, dlq_vision$value, dlq_cognition$value,
      dlq_walking$value, dlq_dressing_bathing$value, dlq_errands$value
    )
  ) |>
    bind_cols(audiometry_res) |>
    mutate(
      age_group = make_age_group(age)
    ) |>
    select(
      study, country, cycle, id,
      hearing_loss_self_main, hearing_loss_self_strict, hearing_aid_use,
      hearing_loss_pta20, hearing_loss_pta35, pta4_right, pta4_left, pta4_better,
      noise_work, noise_recreation, hearing_protection_use,
      age, age_group, sex, race_ethnicity, education_group, marital_status, pir,
      household_size, family_size,
      strata, psu, weight_int, weight_mec, weight_fasting,
      smoking, alcohol_use, phys_active, hypertension_history, bp_medication,
      diabetes_history, asthma_history, arthritis_history, stroke_history,
      heart_disease_history, lung_disease_history, liver_disease_history,
      cancer_history, thyroid_problem_history, gout_history,
      self_rated_health, depression_score, sleep_duration, sbp,
      height_cm, weight_kg, waist_cm, bmi, whtr,
      hba1c, fpg, tg, hdl, ldl, tc, creatinine, uric_acid, cystatin_c, crp
      , hospital_last_year, hospital_count_last_year,
      doctor_visit_last_year, doctor_visit_count_last_year, usual_place_care,
      mental_health_visit_last_year, health_insurance_coverage,
      private_health_insurance, public_health_insurance, medicare_coverage,
      medicaid_coverage, prescription_coverage, uninsured_last_year,
      currently_working, labor_force_status, work_hours_last_week, work_full_time,
      work_limitation_health, nhanes_pfq_walk_equipment,
      nhanes_pfq_memory_limitation, nhanes_pfq_any_limitation,
      nhanes_pfq_activity_difficulty_count, nhanes_dlq_hearing_disability,
      nhanes_dlq_cognitive_disability, nhanes_dlq_mobility_disability,
      nhanes_dlq_adl_disability, nhanes_dlq_errands_disability,
      nhanes_dlq_disability_count
    )

  mapping <- bind_rows(
    mapping_row(cycle_label, "id", id$source, provenance),
    mapping_row(cycle_label, "hearing_loss_self_main", hearing_raw$source, provenance),
    mapping_row(cycle_label, "hearing_loss_self_strict", hearing_raw$source, provenance),
    mapping_row(
      cycle_label,
      "hearing_aid_use",
      c(
        hearing_current_device$source,
        hearing_current_aid$source,
        hearing_current_amplifier$source,
        hearing_current_implant$source,
        hearing_ever_device$source
      ),
      provenance
    ),
    mapping_row(cycle_label, "noise_work", noise_work$source, provenance),
    mapping_row(cycle_label, "noise_recreation", noise_recreation$source, provenance),
    mapping_row(cycle_label, "hearing_protection_use", hearing_protection$source, provenance),
    mapping_row(cycle_label, "age", age$source, provenance),
    mapping_row(cycle_label, "sex", sex$source, provenance),
    mapping_row(cycle_label, "race_ethnicity", race$source, provenance),
    mapping_row(cycle_label, "education_group", education$source, provenance),
    mapping_row(cycle_label, "marital_status", marital$source, provenance),
    mapping_row(cycle_label, "pir", pir$source, provenance),
    mapping_row(cycle_label, "household_size", household_size$source, provenance),
    mapping_row(cycle_label, "family_size", family_size$source, provenance),
    mapping_row(cycle_label, "strata", strata$source, provenance),
    mapping_row(cycle_label, "psu", psu$source, provenance),
    mapping_row(cycle_label, "weight_int", weight_int$source, provenance),
    mapping_row(cycle_label, "weight_mec", weight_mec$source, provenance),
    mapping_row(cycle_label, "weight_fasting", weight_fasting$source, provenance),
    mapping_row(cycle_label, "smoking", c(smoke_ever$source, smoke_now$source), provenance),
    mapping_row(
      cycle_label,
      "alcohol_use",
      c(alcohol_ever_year$source, alcohol_ever_life$source, alcohol_freq_num$source, alcohol_freq_cat$source),
      provenance
    ),
    mapping_row(cycle_label, "phys_active", paq_sources, provenance),
    mapping_row(cycle_label, "hypertension_history", htn_history$source, provenance),
    mapping_row(cycle_label, "bp_medication", bp_medication$source, provenance),
    mapping_row(cycle_label, "diabetes_history", diabetes$source, provenance),
    mapping_row(cycle_label, "asthma_history", asthma$source, provenance),
    mapping_row(cycle_label, "arthritis_history", arthritis$source, provenance),
    mapping_row(cycle_label, "stroke_history", stroke$source, provenance),
    mapping_row(
      cycle_label,
      "heart_disease_history",
      c(heart_failure$source, coronary_heart$source, angina$source, heart_attack$source),
      provenance
    ),
    mapping_row(
      cycle_label,
      "lung_disease_history",
      c(emphysema$source, chronic_bronchitis$source, copd$source),
      provenance
    ),
    mapping_row(cycle_label, "liver_disease_history", liver_disease$source, provenance),
    mapping_row(cycle_label, "cancer_history", cancer$source, provenance),
    mapping_row(cycle_label, "thyroid_problem_history", thyroid_problem$source, provenance),
    mapping_row(cycle_label, "gout_history", gout$source, provenance),
    mapping_row(cycle_label, "self_rated_health", self_health$source, provenance),
    mapping_row(cycle_label, "depression_score", depression_res$sources, provenance),
    mapping_row(cycle_label, "sleep_duration", sleep$source, provenance),
    mapping_row(cycle_label, "sbp", sbp_res$sources, provenance),
    mapping_row(cycle_label, "height_cm", height$source, provenance),
    mapping_row(cycle_label, "weight_kg", weight$source, provenance),
    mapping_row(cycle_label, "waist_cm", waist$source, provenance),
    mapping_row(cycle_label, "bmi", c(bmi_raw$source, height$source, weight$source), provenance),
    mapping_row(cycle_label, "whtr", c(waist$source, height$source), provenance),
    mapping_row(cycle_label, "hba1c", hba1c$source, provenance),
    mapping_row(cycle_label, "fpg", fpg$source, provenance),
    mapping_row(cycle_label, "tg", tg$source, provenance),
    mapping_row(cycle_label, "hdl", hdl$source, provenance),
    mapping_row(cycle_label, "ldl", ldl$source, provenance),
    mapping_row(cycle_label, "tc", tc$source, provenance),
    mapping_row(cycle_label, "creatinine", creatinine$source, provenance),
    mapping_row(cycle_label, "uric_acid", uric_acid$source, provenance),
    mapping_row(cycle_label, "cystatin_c", cystatin_c$source, provenance),
    mapping_row(cycle_label, "crp", crp$source, provenance),
    mapping_row(cycle_label, "hospital_last_year", hospital_last_year$source, provenance),
    mapping_row(cycle_label, "hospital_count_last_year", hospital_count_year$source, provenance),
    mapping_row(cycle_label, "doctor_visit_last_year", doctor_visits_year$source, provenance),
    mapping_row(cycle_label, "doctor_visit_count_last_year", doctor_visits_year$source, provenance),
    mapping_row(cycle_label, "usual_place_care", usual_place_care$source, provenance),
    mapping_row(cycle_label, "mental_health_visit_last_year", mental_health_visit$source, provenance),
    mapping_row(cycle_label, "health_insurance_coverage", health_insurance$source, provenance),
    mapping_row(cycle_label, "private_health_insurance", private_insurance$source, provenance),
    mapping_row(
      cycle_label,
      "public_health_insurance",
      c(
        medicare_checkbox$source, medicaid_checkbox$source, schip_chip_checkbox$source,
        state_insurance$source, other_gov_insurance$source, medicare_followup$source
      ),
      provenance
    ),
    mapping_row(cycle_label, "medicare_coverage", c(medicare_checkbox$source, medicare_followup$source), provenance),
    mapping_row(cycle_label, "medicaid_coverage", medicaid_checkbox$source, provenance),
    mapping_row(cycle_label, "prescription_coverage", prescription_coverage$source, provenance),
    mapping_row(cycle_label, "uninsured_last_year", uninsured_last_year$source, provenance),
    mapping_row(cycle_label, "currently_working", work_type$source, provenance),
    mapping_row(cycle_label, "labor_force_status", work_type$source, provenance),
    mapping_row(cycle_label, "work_hours_last_week", work_hours$source, provenance),
    mapping_row(cycle_label, "work_full_time", work_full_time$source, provenance),
    mapping_row(cycle_label, "work_limitation_health", c(pfq_work_prevent$source, pfq_work_limited$source), provenance),
    mapping_row(cycle_label, "nhanes_pfq_walk_equipment", pfq_walk_equipment$source, provenance),
    mapping_row(cycle_label, "nhanes_pfq_memory_limitation", pfq_memory_limited$source, provenance),
    mapping_row(
      cycle_label,
      "nhanes_pfq_any_limitation",
      c(pfq_work_prevent$source, pfq_work_limited$source, pfq_walk_equipment$source, pfq_memory_limited$source, pfq_any_limited$source),
      provenance
    ),
    mapping_row(
      cycle_label,
      "nhanes_pfq_activity_difficulty_count",
      c(
        pfq_money$source, pfq_walk_quarter$source, pfq_steps$source, pfq_stoop$source,
        pfq_lift$source, pfq_chores$source, pfq_meals$source, pfq_rooms$source,
        pfq_chair$source, pfq_bed$source, pfq_utensils$source, pfq_dressing$source,
        pfq_standing$source, pfq_sitting$source, pfq_reaching$source, pfq_grasping$source,
        pfq_social_event$source, pfq_leisure_home$source, pfq_push_pull$source
      ),
      provenance
    ),
    mapping_row(cycle_label, "nhanes_dlq_hearing_disability", dlq_hearing$source, provenance),
    mapping_row(cycle_label, "nhanes_dlq_cognitive_disability", dlq_cognition$source, provenance),
    mapping_row(cycle_label, "nhanes_dlq_mobility_disability", dlq_walking$source, provenance),
    mapping_row(cycle_label, "nhanes_dlq_adl_disability", dlq_dressing_bathing$source, provenance),
    mapping_row(cycle_label, "nhanes_dlq_errands_disability", dlq_errands$source, provenance),
    mapping_row(
      cycle_label,
      "nhanes_dlq_disability_count",
      c(dlq_hearing$source, dlq_vision$source, dlq_cognition$source, dlq_walking$source, dlq_dressing_bathing$source, dlq_errands$source),
      provenance
    ),
    mapping_row(
      cycle_label,
      "hearing_loss_pta20",
      c("auxu500r", "auxu1k1r", "auxu2kr", "auxu4kr", "auxu500l", "auxu1k1l", "auxu2kl", "auxu4kl"),
      provenance
    ),
    mapping_row(
      cycle_label,
      "hearing_loss_pta35",
      c("auxu500r", "auxu1k1r", "auxu2kr", "auxu4kr", "auxu500l", "auxu1k1l", "auxu2kl", "auxu4kl"),
      provenance
    )
  )

  list(data = data, mapping = mapping)
}

build_self_sample_flow <- function(df_all, df_analysis, age_min) {
  tibble(
    step = c(
      "Combined standardized sample",
      "Non-missing age",
      sprintf("Age >= %s", age_min),
      sprintf("Age >= %s and self-reported main outcome observed", age_min),
      sprintf("Age >= %s and self-reported strict outcome observed", age_min)
    ),
    n = c(
      nrow(df_all),
      sum(!is.na(df_all$age)),
      nrow(df_analysis),
      sum(!is.na(df_analysis$hearing_loss_self_main)),
      sum(!is.na(df_analysis$hearing_loss_self_strict))
    )
  )
}

build_audiometry_sample_flow <- function(df_all, df_analysis, age_min) {
  tibble(
    step = c(
      "Audiometry cycle standardized sample",
      "Non-missing age",
      sprintf("Age >= %s", age_min),
      sprintf("Age >= %s and PTA better-ear observed", age_min),
      sprintf("Age >= %s and PTA20 outcome observed", age_min)
    ),
    n = c(
      nrow(df_all),
      sum(!is.na(df_all$age)),
      nrow(df_analysis),
      sum(!is.na(df_analysis$pta4_better)),
      sum(!is.na(df_analysis$hearing_loss_pta20))
    )
  )
}

build_missing_summary <- function(df, variables) {
  if (nrow(df) == 0) {
    return(
      tibble(
        variable = variables,
        n_missing = 0L,
        n_total = 0L,
        pct_missing = NA_real_
      )
    )
  }

  df |>
    summarise(across(all_of(variables), ~ sum(is.na(.x)))) |>
    pivot_longer(everything(), names_to = "variable", values_to = "n_missing") |>
    mutate(
      n_total = nrow(df),
      pct_missing = round(n_missing / n_total * 100, 2)
    ) |>
    arrange(desc(pct_missing), variable)
}

main <- function() {
  source_context <- resolve_source_context(RAW_DIR, config)
  source_meta <- source_context$meta
  self_cycles <- choose_self_cycles(source_meta, config)
  audiometry_cycle <- choose_audiometry_cycle(source_meta, config)
  all_cycles <- unique(c(self_cycles, audiometry_cycle))

  if ("P" %in% self_cycles && "J" %in% source_meta$cycle_code) {
    message("检测到 P_ 周期文件，主分析将优先使用 2017-March 2020 pre-pandemic，而不再重复纳入 2017-2018。")
  }

  cycle_cache <- list()
  variable_maps <- list()
  used_sources <- list()

  for (cycle_code in all_cycles) {
    if (is.na(cycle_code)) {
      next
    }

    include_audiometry <- identical(cycle_code, audiometry_cycle)
    bundle <- read_cycle_bundle(source_context, cycle_code, include_audiometry = include_audiometry, cfg = config)
    standardized <- build_standardized_cycle_dataset(bundle$merged, bundle$provenance, cycle_label_from_code(cycle_code))

    cycle_cache[[cycle_code]] <- standardized$data
    variable_maps[[cycle_code]] <- standardized$mapping
    used_sources[[cycle_code]] <- bundle$source_rows
  }

  self_raw <- bind_rows(cycle_cache[self_cycles])
  self_analysis <- self_raw |>
    filter(!is.na(age), age >= config$age_min_self)

  if (!is.na(audiometry_cycle)) {
    audio_raw <- cycle_cache[[audiometry_cycle]]
    audio_analysis <- audio_raw |>
      filter(!is.na(age), age >= config$age_min_audiometry)
  } else {
    audio_raw <- self_raw[0, ]
    audio_analysis <- self_raw[0, ]
  }

  used_self_paths <- used_sources[self_cycles] |>
    map("path") |>
    unlist() |>
    unname() |>
    unique()

  used_audio_paths <- if (!is.na(audiometry_cycle)) {
    used_sources[audiometry_cycle] |>
      map("path") |>
      unlist() |>
      unname() |>
      unique()
  } else {
    character()
  }

  source_table <- source_meta |>
    mutate(
      selected_for_self = cycle_code %in% self_cycles &
        map_lgl(path, \(p) p %in% used_self_paths),
      selected_for_audiometry = !is.na(audiometry_cycle) &
        cycle_code == audiometry_cycle &
        path %in% used_audio_paths,
      status = case_when(
        selected_for_self & selected_for_audiometry ~ "self + audiometry",
        selected_for_self ~ "self",
        selected_for_audiometry ~ "audiometry",
        TRUE ~ "unused"
      )
    )

  variable_map <- bind_rows(variable_maps)

  self_sample_flow <- build_self_sample_flow(self_raw, self_analysis, config$age_min_self)
  self_missing <- build_missing_summary(
    self_analysis,
    c(
      "hearing_loss_self_main", "hearing_loss_self_strict", "hearing_aid_use",
      "noise_work", "noise_recreation", "hearing_protection_use",
      "age", "sex", "race_ethnicity", "education_group", "marital_status", "pir",
      "household_size", "family_size",
      "smoking", "alcohol_use", "phys_active", "hypertension_history",
      "bp_medication", "diabetes_history", "self_rated_health",
      "asthma_history", "arthritis_history", "stroke_history",
      "heart_disease_history", "lung_disease_history", "liver_disease_history",
      "cancer_history", "thyroid_problem_history", "gout_history",
      "depression_score", "sleep_duration", "sbp",
      "height_cm", "weight_kg", "waist_cm", "bmi", "whtr",
      "hba1c", "fpg", "tg", "hdl", "ldl", "tc",
      "creatinine", "uric_acid", "cystatin_c", "crp",
      "hospital_last_year", "hospital_count_last_year",
      "doctor_visit_last_year", "doctor_visit_count_last_year",
      "usual_place_care", "mental_health_visit_last_year",
      "health_insurance_coverage", "private_health_insurance",
      "public_health_insurance", "medicare_coverage", "medicaid_coverage",
      "prescription_coverage", "uninsured_last_year",
      "currently_working", "labor_force_status", "work_hours_last_week",
      "work_full_time", "work_limitation_health",
      "nhanes_pfq_walk_equipment", "nhanes_pfq_memory_limitation",
      "nhanes_pfq_any_limitation", "nhanes_pfq_activity_difficulty_count",
      "nhanes_dlq_hearing_disability", "nhanes_dlq_cognitive_disability",
      "nhanes_dlq_mobility_disability", "nhanes_dlq_adl_disability",
      "nhanes_dlq_errands_disability", "nhanes_dlq_disability_count",
      "weight_int", "weight_mec", "weight_fasting"
    )
  )

  audio_sample_flow <- build_audiometry_sample_flow(audio_raw, audio_analysis, config$age_min_audiometry)
  audio_missing <- build_missing_summary(
    audio_analysis,
    c(
      "hearing_loss_self_main", "hearing_loss_pta20", "hearing_loss_pta35",
      "pta4_right", "pta4_left", "pta4_better",
      "age", "sex", "race_ethnicity", "education_group",
      "smoking", "alcohol_use", "phys_active",
      "asthma_history", "arthritis_history", "stroke_history",
      "heart_disease_history", "lung_disease_history", "liver_disease_history",
      "cancer_history", "hospital_last_year", "doctor_visit_last_year",
      "public_health_insurance", "currently_working", "work_limitation_health",
      "height_cm", "weight_kg", "waist_cm", "bmi", "whtr",
      "hba1c", "fpg", "tg", "hdl", "weight_mec"
    )
  )

  write_csv(source_table, file.path(TABLE_DIR, "nhanes_source_files.csv"))
  write_csv(variable_map, file.path(TABLE_DIR, "nhanes_variable_map.csv"))

  write_csv(self_raw, file.path(CLEAN_DIR, "nhanes_hearing_self_merged_raw.csv"))
  write_csv(self_analysis, file.path(CLEAN_DIR, "nhanes_hearing_self_analysis.csv"))
  write_csv(self_sample_flow, file.path(TABLE_DIR, "nhanes_self_sample_flow.csv"))
  write_csv(self_missing, file.path(TABLE_DIR, "nhanes_self_missing_summary.csv"))

  write_csv(audio_analysis, file.path(CLEAN_DIR, "nhanes_audiometry_validation.csv"))
  write_csv(audio_sample_flow, file.path(TABLE_DIR, "nhanes_audiometry_sample_flow.csv"))
  write_csv(audio_missing, file.path(TABLE_DIR, "nhanes_audiometry_missing_summary.csv"))

  message("NHANES 听力数据整理完成。")
  message(sprintf("主分析纳入周期：%s", paste(cycle_label_from_code(self_cycles), collapse = "; ")))
  if (!is.na(audiometry_cycle)) {
    message(sprintf("纯音测听验证周期：%s", cycle_label_from_code(audiometry_cycle)))
  } else {
    message("未检测到 AUX 模块，本次未生成纯音测听验证样本。")
  }
  message(sprintf("自评听力分析样本量（年龄 >= %s）：%s", config$age_min_self, nrow(self_analysis)))
  message(sprintf("纯音测听验证样本量（年龄 >= %s）：%s", config$age_min_audiometry, nrow(audio_analysis)))
}

main()
