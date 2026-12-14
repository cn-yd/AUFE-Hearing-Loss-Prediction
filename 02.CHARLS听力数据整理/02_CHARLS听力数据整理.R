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
  if (basename(cwd) == "02.CHARLS听力数据整理") {
    return(dirname(cwd))
  }
  cwd
}

PROJECT_ROOT <- find_project_root()
WORK_DIR <- file.path(PROJECT_ROOT, "02.CHARLS听力数据整理")
RAW_DIR <- file.path(WORK_DIR, "raw")
CLEAN_DIR <- file.path(WORK_DIR, "clean")
TABLE_DIR <- file.path(WORK_DIR, "table")
PLOT_DIR <- file.path(WORK_DIR, "plot")

dir.create(RAW_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(CLEAN_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(TABLE_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(PLOT_DIR, recursive = TRUE, showWarnings = FALSE)

config <- list(
  age_min = 60L,
  source_overrides = list(
    harmonized = NULL,
    hearing_2015 = NULL,
    blood_2015 = NULL
  ),
  filename_patterns = list(
    harmonized = c("harmonized.*charls", "charls.*harmonized", "^harmonized", "harmonized"),
    hearing_2015 = c("2015", "wave4", "wave_4", "wave 4", "wave3", "wave_3", "wave 3", "questionnaire", "health"),
    blood_2015 = c("blood.*2015", "2015.*blood", "^blood", "blood")
  ),
  role_signatures = list(
    harmonized = c("ragender", "r3agey", "raeducl", "r3mstat", "r3diabe", "r3hibpe"),
    hearing_2015 = c("da038", "da039"),
    blood_2015 = c("bl_glu", "bl_tg", "bl_hdl", "bl_hba1c", "bl_hbalc")
  )
)

clean_names_simple <- function(x) {
  x <- iconv(x, to = "ASCII//TRANSLIT")
  x <- tolower(x)
  x <- gsub("[^a-z0-9]+", "_", x)
  x <- gsub("^_+|_+$", "", x)
  gsub("_+", "_", x)
}

`%||%` <- function(x, y) {
  if (is.null(x)) y else x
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
  special_missing <- str_detect(
    x,
    "^\\[?na\\]?|^\\.m|^\\.d|^\\.r|^\\.p|^\\.x|^\\.w|^\\.n|missing|refus|don't know|dk|proxy|joined panel|too old"
  )
  x[x %in% c("", "na", "n/a", "unknown", "missing") | special_missing] <- NA_character_
  x
}

clean_label_category <- function(x) {
  x <- as.character(x)
  x <- str_squish(x)
  x[is.na(clean_text(x))] <- NA_character_
  x <- str_replace(x, "^\\[[^\\]]+\\]\\s*", "")
  x <- str_replace(x, "^-?[0-9]+\\.?\\s*", "")
  x <- str_squish(x)
  x[x == ""] <- NA_character_
  x
}

sanitize_numeric <- function(x, invalid_codes = c(666, 777, 888, 999, 6666, 7777, 8888, 9999, 96, 97, 98, 99)) {
  x <- as_basic_numeric(x)
  x[x %in% invalid_codes] <- NA_real_
  x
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

deduplicate_by_id <- function(df) {
  if (!"id" %in% names(df)) {
    return(df)
  }
  if (!anyDuplicated(df$id)) {
    return(df)
  }
  df |>
    group_by(id) |>
    summarise(across(everything(), first_non_missing), .groups = "drop")
}

read_any_table <- function(path, n_max = Inf) {
  ext <- tolower(tools::file_ext(path))
  out <- switch(
    ext,
    dta = haven::read_dta(path, n_max = n_max),
    sav = haven::read_sav(path, n_max = n_max),
    csv = readr::read_csv(path, n_max = n_max, show_col_types = FALSE, progress = FALSE),
    tsv = readr::read_tsv(path, n_max = n_max, show_col_types = FALSE, progress = FALSE),
    stop(sprintf("暂不支持的文件格式：%s", path))
  )
  names(out) <- clean_names_simple(names(out))
  out
}

inspect_source_file <- function(path) {
  cols <- names(read_any_table(path, n_max = 0))
  tibble(
    path = normalizePath(path, winslash = "/", mustWork = TRUE),
    file_name = basename(path),
    columns = list(cols)
  )
}

filename_score <- function(file_name, patterns) {
  file_name <- str_to_lower(file_name)
  sum(map_lgl(patterns, ~ str_detect(file_name, .x)))
}

role_score <- function(file_name, columns, role, cfg) {
  patterns <- cfg$filename_patterns[[role]] %||% character()
  signatures <- cfg$role_signatures[[role]] %||% character()
  filename_part <- filename_score(file_name, patterns)
  signature_part <- sum(signatures %in% columns)
  filename_part + signature_part * 5
}

list_source_files <- function(raw_dir) {
  list.files(
    raw_dir,
    pattern = "\\.(dta|sav|csv|tsv)$",
    full.names = TRUE,
    ignore.case = TRUE
  )
}

resolve_source_files <- function(raw_dir, cfg) {
  files <- list_source_files(raw_dir)
  if (length(files) == 0) {
    stop(
      paste0(
        "02/raw/ 中未找到 CHARLS 原始文件。请至少放入 harmonized 文件和 2015 听力问卷文件；",
        "若有 Blood 2015 文件也一并放入。"
      )
    )
  }

  meta <- map_dfr(files, inspect_source_file)

  meta <- meta |>
    rowwise() |>
    mutate(
      score_harmonized = role_score(file_name, columns[[1]], "harmonized", cfg),
      score_hearing_2015 = role_score(file_name, columns[[1]], "hearing_2015", cfg),
      score_blood_2015 = role_score(file_name, columns[[1]], "blood_2015", cfg)
    ) |>
    ungroup()

  choose_role <- function(role, required = TRUE) {
    override_path <- cfg$source_overrides[[role]]
    if (!is.null(override_path)) {
      abs_path <- normalizePath(override_path, winslash = "/", mustWork = TRUE)
      return(abs_path)
    }

    score_col <- paste0("score_", role)
    cand <- meta |>
      filter(.data[[score_col]] > 0) |>
      arrange(desc(.data[[score_col]]), file_name)

    if (nrow(cand) == 0) {
      if (required) {
        found <- paste(meta$file_name, collapse = "; ")
        stop(sprintf("未能自动识别 %s 文件。当前 raw/ 内文件：%s", role, found))
      }
      return(NA_character_)
    }

    cand$path[[1]]
  }

  resolved <- tibble(
    role = c("harmonized", "hearing_2015", "blood_2015"),
    path = c(
      choose_role("harmonized", required = TRUE),
      choose_role("hearing_2015", required = TRUE),
      choose_role("blood_2015", required = FALSE)
    )
  )

  list(meta = meta, resolved = resolved)
}

pick_existing_name <- function(df, candidates) {
  hits <- intersect(candidates, names(df))
  if (length(hits) == 0) {
    return(NULL)
  }
  hits[[1]]
}

pull_field <- function(df, candidates, type = c("text", "numeric"), required = FALSE, label = NULL) {
  type <- match.arg(type)
  source_name <- pick_existing_name(df, candidates)

  if (is.null(source_name)) {
    if (required) {
      stop(sprintf("缺少必要变量：%s。候选变量名：%s", label %||% "unknown", paste(candidates, collapse = ", ")))
    }
    value <- if (type == "numeric") rep(NA_real_, nrow(df)) else rep(NA_character_, nrow(df))
    return(list(value = value, source = NA_character_))
  }

  value <- if (type == "numeric") sanitize_numeric(df[[source_name]]) else as_basic_character(df[[source_name]])
  list(value = value, source = source_name)
}

standardize_binary <- function(x) {
  txt <- clean_text(as_basic_character(x))
  num <- sanitize_numeric(x)
  out <- rep(NA_integer_, length(txt))

  yes_pattern <- "(^|[^a-z])yes($|[^a-z])|current|present|have|used"
  no_pattern <- "(^|[^a-z])no($|[^a-z])|never|none|not at all|not have|unused"

  out[str_detect(txt, yes_pattern)] <- 1L
  out[str_detect(txt, no_pattern)] <- 0L
  out[is.na(out) & str_detect(txt, "^\\[?1\\]?|^1\\.|public insurance")] <- 1L
  out[is.na(out) & str_detect(txt, "^\\[?0\\]?|^0\\.|urban community|urban hukou|not coupled")] <- 0L

  out[is.na(out) & !is.na(num) & num %in% c(0, 1)] <- as.integer(num[is.na(out) & !is.na(num) & num %in% c(0, 1)])
  out[is.na(out) & !is.na(num) & num == 1] <- 1L
  out[is.na(out) & !is.na(num) & num == 2] <- 0L
  out
}

standardize_sex <- function(x) {
  txt <- clean_text(as_basic_character(x))
  num <- sanitize_numeric(x)
  out <- rep(NA_character_, length(txt))

  out[str_detect(txt, "male|man|boy")] <- "Male"
  out[str_detect(txt, "female|woman|girl")] <- "Female"
  out[is.na(out) & !is.na(num) & num == 1] <- "Male"
  out[is.na(out) & !is.na(num) & num == 2] <- "Female"
  out
}

standardize_hearing_status <- function(x) {
  txt <- clean_text(as_basic_character(x))
  num <- sanitize_numeric(x)

  main <- rep(NA_integer_, length(txt))
  strict <- rep(NA_integer_, length(txt))

  good_pattern <- "excellent|very good|good"
  fair_pattern <- "fair"
  poor_pattern <- "poor"

  main[str_detect(txt, good_pattern)] <- 0L
  strict[str_detect(txt, good_pattern)] <- 0L

  main[str_detect(txt, fair_pattern)] <- 1L
  strict[str_detect(txt, fair_pattern)] <- 0L

  main[str_detect(txt, poor_pattern)] <- 1L
  strict[str_detect(txt, poor_pattern)] <- 1L

  valid_num <- !is.na(num) & num %in% 1:5
  main[is.na(main) & valid_num & num %in% c(1, 2, 3)] <- 0L
  strict[is.na(strict) & valid_num & num %in% c(1, 2, 3, 4)] <- 0L
  main[is.na(main) & valid_num & num %in% c(4, 5)] <- 1L
  strict[is.na(strict) & valid_num & num == 5] <- 1L

  tibble(
    hearing_loss_self_main = main,
    hearing_loss_self_strict = strict
  )
}

standardize_education_group <- function(x) {
  txt <- clean_text(as_basic_character(x))
  num <- sanitize_numeric(x)
  out <- rep(NA_character_, length(txt))

  out[str_detect(txt, "illiterate|no schooling|primary|elementary|less than lower secondary|less than")] <- "低"
  out[is.na(out) & str_detect(txt, "middle school|junior|high school|upper secondary|secondary|vocational")] <- "中"
  out[is.na(out) & str_detect(txt, "college|university|tertiary|associate|bachelor|master|doctor")] <- "高"

  out[is.na(out) & !is.na(num) & num == 1] <- "低"
  out[is.na(out) & !is.na(num) & num == 2] <- "中"
  out[is.na(out) & !is.na(num) & num >= 3] <- "高"
  out
}

standardize_marital <- function(x) {
  txt <- clean_text(as_basic_character(x))
  out <- rep(NA_character_, length(txt))

  out[str_detect(txt, "married|partnered|cohabit|living with spouse")] <- "已婚/同居"
  out[str_detect(txt, "widow")] <- "丧偶"
  out[str_detect(txt, "divorc|separat")] <- "离婚/分居"
  out[str_detect(txt, "never married|single")] <- "未婚"
  out
}

standardize_self_rated_health <- function(x) {
  txt <- clean_text(as_basic_character(x))
  num <- sanitize_numeric(x)
  out <- rep(NA_character_, length(txt))

  out[str_detect(txt, "excellent")] <- "Excellent"
  out[str_detect(txt, "very good")] <- "Very good"
  out[str_detect(txt, "(^|[^a-z])good($|[^a-z])")] <- "Good"
  out[str_detect(txt, "fair")] <- "Fair"
  out[str_detect(txt, "poor")] <- "Poor"

  out[is.na(out) & !is.na(num) & num == 1] <- "Excellent"
  out[is.na(out) & !is.na(num) & num == 2] <- "Very good"
  out[is.na(out) & !is.na(num) & num == 3] <- "Good"
  out[is.na(out) & !is.na(num) & num == 4] <- "Fair"
  out[is.na(out) & !is.na(num) & num == 5] <- "Poor"
  out
}

standardize_hukou_status <- function(x) {
  txt <- clean_label_category(x)
  low <- str_to_lower(txt)

  case_when(
    str_detect(low, "agricult|rural") ~ "农业户口",
    str_detect(low, "non-agricult|urban") ~ "非农业户口",
    str_detect(low, "unified") ~ "统一居民户口",
    str_detect(low, "do not have|no hukou") ~ "无户口",
    TRUE ~ txt
  )
}

standardize_labor_force_status <- function(x) {
  txt <- clean_label_category(x)
  low <- str_to_lower(txt)

  case_when(
    str_detect(low, "agri self") ~ "农业自雇",
    str_detect(low, "agri employed") ~ "农业雇员",
    str_detect(low, "non-agri employed") ~ "非农就业",
    str_detect(low, "non-agri self") ~ "非农自雇",
    str_detect(low, "family business") ~ "家庭经营",
    str_detect(low, "unemployed") ~ "失业",
    str_detect(low, "retired") ~ "退休",
    str_detect(low, "never work") ~ "从未工作",
    TRUE ~ txt
  )
}

derive_smoking <- function(ever, current) {
  ever_bin <- standardize_binary(ever)
  current_bin <- standardize_binary(current)

  case_when(
    current_bin == 1L ~ "当前吸烟",
    current_bin == 0L & ever_bin == 1L ~ "既往吸烟",
    ever_bin == 0L ~ "从不吸烟",
    TRUE ~ NA_character_
  )
}

derive_alcohol <- function(ever, current) {
  ever_bin <- standardize_binary(ever)
  current_bin <- standardize_binary(current)

  case_when(
    current_bin == 1L ~ "当前饮酒",
    current_bin == 0L & ever_bin == 1L ~ "既往饮酒",
    ever_bin == 0L ~ "从不饮酒",
    TRUE ~ NA_character_
  )
}

to_activity_binary <- function(x) {
  txt <- clean_text(as_basic_character(x))
  num <- sanitize_numeric(x)
  out <- rep(NA_integer_, length(txt))

  out[str_detect(txt, "(^|[^a-z])no($|[^a-z])|never|hardly ever|none|no activity")] <- 0L
  out[str_detect(txt, "(^|[^a-z])yes($|[^a-z])|every day|more than once|once a week|one to three times|activity")] <- 1L

  out[is.na(out) & !is.na(num) & num == 0] <- 0L
  out[is.na(out) & !is.na(num) & num > 0] <- 1L
  out
}

derive_phys_active <- function(vigorous, moderate, light) {
  v1 <- to_activity_binary(vigorous)
  v2 <- to_activity_binary(moderate)
  v3 <- to_activity_binary(light)

  mat <- cbind(v1, v2, v3)
  any_one <- apply(mat, 1, function(z) any(z == 1, na.rm = TRUE))
  all_zero <- apply(mat, 1, function(z) {
    z <- z[!is.na(z)]
    length(z) > 0 && all(z == 0)
  })

  case_when(
    any_one ~ 1L,
    all_zero ~ 0L,
    TRUE ~ NA_integer_
  )
}

standardize_height_cm <- function(x) {
  x <- sanitize_numeric(x)
  med <- suppressWarnings(median(x, na.rm = TRUE))
  if (is.finite(med) && med > 1 && med < 3) {
    x <- x * 100
  }
  x[x < 100 | x > 250] <- NA_real_
  x
}

standardize_weight_kg <- function(x) {
  x <- sanitize_numeric(x)
  x[x < 20 | x > 250] <- NA_real_
  x
}

standardize_waist_cm <- function(x) {
  x <- sanitize_numeric(x)
  med <- suppressWarnings(median(x, na.rm = TRUE))
  if (is.finite(med) && med > 1 && med < 3) {
    x <- x * 100
  }
  x[x < 30 | x > 200] <- NA_real_
  x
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

build_harmonized_dataset <- function(df) {
  id <- pull_field(df, c("id", "idind", "personid", "pid"), "text", TRUE, "harmonized ID")
  sex <- pull_field(df, c("ragender", "gender", "sex"), "text")
  age <- pull_field(df, c("r3agey", "ragey", "age"), "numeric")
  education <- pull_field(df, c("raeducl", "education", "edu"), "text")
  marital <- pull_field(df, c("r3mstat", "marital_status", "mstat"), "text")
  smoke_ever <- pull_field(df, c("r3smokev", "smokev", "smoke_ever"), "text")
  smoke_now <- pull_field(df, c("r3smoken", "smoken", "smoke_now"), "text")
  drink_ever <- pull_field(df, c("r3drinkev", "drinkev", "drink_ever"), "text")
  drink_now <- pull_field(df, c("r3drinkl", "drinkl", "drink_now"), "text")
  vig_act <- pull_field(df, c("r3vgact_c", "vigorous_activity", "vig_act"), "text")
  mod_act <- pull_field(df, c("r3mdact_c", "moderate_activity", "mod_act"), "text")
  light_act <- pull_field(df, c("r3ltact_c", "light_activity", "light_act"), "text")
  htn <- pull_field(df, c("r3hibpe", "hibpe", "hypertension"), "text")
  dm <- pull_field(df, c("r3diabe", "diabe", "diabetes"), "text")
  srh <- pull_field(df, c("r3shlta", "shlta", "self_health"), "text")
  cesd10 <- pull_field(df, c("r3cesd10", "cesd10"), "numeric")
  sleep <- pull_field(df, c("r3sleep", "r3slphrs", "r3slpdur", "sleep"), "numeric")
  sbp <- pull_field(df, c("r3systo", "r3msbp", "r3sbp", "sbp", "systolic_bp"), "numeric")
  bmi <- pull_field(df, c("r3mbmi", "bmi"), "numeric")
  height <- pull_field(df, c("r3mheight", "height", "height_cm"), "numeric")
  weight <- pull_field(df, c("r3mweight", "weight", "weight_kg"), "numeric")
  waist <- pull_field(df, c("r3mwaist", "waist", "waist_cm"), "numeric")
  adl_4 <- pull_field(df, c("r3adla_c"), "numeric")
  adl_6 <- pull_field(df, c("r3adlab_c"), "numeric")
  iadl_3 <- pull_field(df, c("r3iadla"), "numeric")
  iadl_5 <- pull_field(df, c("r3iadlza"), "numeric")
  mobility <- pull_field(df, c("r3mobilsev"), "numeric")
  word_recall <- pull_field(df, c("r3tr20"), "numeric")
  immediate_recall <- pull_field(df, c("r3imrc"), "numeric")
  delayed_recall <- pull_field(df, c("r3dlrc"), "numeric")
  orientation <- pull_field(df, c("r3orient"), "numeric")
  serial7 <- pull_field(df, c("r3ser7"), "numeric")
  drawing <- pull_field(df, c("r3draw"), "numeric")
  life_satisfaction <- pull_field(df, c("r3satlife"), "numeric")
  social_activity <- pull_field(df, c("r3socwk"), "text")
  stroke <- pull_field(df, c("r3stroke"), "text")
  heart <- pull_field(df, c("r3hearte"), "text")
  lung <- pull_field(df, c("r3lunge"), "text")
  kidney <- pull_field(df, c("r3kidneye"), "text")
  arthritis <- pull_field(df, c("r3arthre"), "text")
  psychiatric <- pull_field(df, c("r3psyche"), "text")
  asthma <- pull_field(df, c("r3asthmae"), "text")
  cancer <- pull_field(df, c("r3cancre"), "text")
  liver <- pull_field(df, c("r3livere"), "text")
  digestive <- pull_field(df, c("r3digeste"), "text")
  memory_problem <- pull_field(df, c("r3memrye"), "text")
  hospital <- pull_field(df, c("r3hosp1y"), "text")
  doctor_visit <- pull_field(df, c("r3doctor1m"), "text")
  doctor_visit_count <- pull_field(df, c("r3doctim1m"), "numeric")
  oop_doctor <- pull_field(df, c("r3oopdoc1m"), "numeric")
  oop_hospital <- pull_field(df, c("r3oophos1y"), "numeric")
  public_insurance <- pull_field(df, c("r3higov"), "text")
  residence_rural <- pull_field(df, c("h3rural"), "numeric")
  hukou_rural <- pull_field(df, c("r3rural2"), "numeric")
  hukou_status <- pull_field(df, c("r3hukou"), "text")
  household_size <- pull_field(df, c("h3hhres"), "numeric")
  coupled_household <- pull_field(df, c("h3cpl"), "numeric")
  currently_working <- pull_field(df, c("r3work"), "text")
  labor_force_status <- pull_field(df, c("r3lbrf_c"), "text")
  work_limitation <- pull_field(df, c("r3hlthlm"), "text")
  financial_assets <- pull_field(df, c("h3atotfa"), "numeric")
  nonhousing_wealth <- pull_field(df, c("h3atotf"), "numeric")
  total_wealth <- pull_field(df, c("h3atotb"), "numeric")

  data <- tibble(
    id = id$value,
    sex_raw = sex$value,
    age = age$value,
    education_raw = education$value,
    marital_raw = marital$value,
    smoke_ever_raw = smoke_ever$value,
    smoke_now_raw = smoke_now$value,
    drink_ever_raw = drink_ever$value,
    drink_now_raw = drink_now$value,
    vig_act_raw = vig_act$value,
    mod_act_raw = mod_act$value,
    light_act_raw = light_act$value,
    hypertension_raw = htn$value,
    diabetes_raw = dm$value,
    self_rated_health_raw = srh$value,
    depression_score = cesd10$value,
    sleep_duration = sleep$value,
    sbp = sbp$value,
    bmi_raw = bmi$value,
    height_raw = height$value,
    weight_raw = weight$value,
    waist_raw = waist$value,
    adl_4_score = adl_4$value,
    adl_6_score = adl_6$value,
    iadl_3_score = iadl_3$value,
    iadl_5_score = iadl_5$value,
    mobility_score = mobility$value,
    word_recall_total = word_recall$value,
    immediate_recall = immediate_recall$value,
    delayed_recall = delayed_recall$value,
    orientation_score = orientation$value,
    serial7_score = serial7$value,
    drawing_task = drawing$value,
    life_satisfaction = life_satisfaction$value,
    social_activity_raw = social_activity$value,
    stroke_history_raw = stroke$value,
    heart_disease_history_raw = heart$value,
    lung_disease_history_raw = lung$value,
    kidney_disease_history_raw = kidney$value,
    arthritis_history_raw = arthritis$value,
    psychiatric_history_raw = psychiatric$value,
    asthma_history_raw = asthma$value,
    cancer_history_raw = cancer$value,
    liver_disease_history_raw = liver$value,
    digestive_disease_history_raw = digestive$value,
    memory_problem_history_raw = memory_problem$value,
    hospital_last_year_raw = hospital$value,
    doctor_visit_last_month_raw = doctor_visit$value,
    doctor_visit_count_last_month = doctor_visit_count$value,
    oop_doctor_last_month = oop_doctor$value,
    oop_hospital_last_year = oop_hospital$value,
    public_health_insurance_raw = public_insurance$value,
    residence_rural_raw = residence_rural$value,
    hukou_rural_raw = hukou_rural$value,
    hukou_status_raw = hukou_status$value,
    household_size = household_size$value,
    coupled_household_raw = coupled_household$value,
    currently_working_raw = currently_working$value,
    labor_force_status_raw = labor_force_status$value,
    work_limitation_health_raw = work_limitation$value,
    financial_assets = financial_assets$value,
    nonhousing_wealth = nonhousing_wealth$value,
    total_wealth = total_wealth$value
  ) |>
    mutate(
      sex = standardize_sex(sex_raw),
      education = education_raw,
      education_group = standardize_education_group(education_raw),
      marital_status = coalesce(standardize_marital(marital_raw), marital_raw),
      smoking = derive_smoking(smoke_ever_raw, smoke_now_raw),
      alcohol_use = derive_alcohol(drink_ever_raw, drink_now_raw),
      phys_active = derive_phys_active(vig_act_raw, mod_act_raw, light_act_raw),
      hypertension_history = standardize_binary(hypertension_raw),
      diabetes_history = standardize_binary(diabetes_raw),
      self_rated_health = coalesce(standardize_self_rated_health(self_rated_health_raw), self_rated_health_raw),
      height_cm = standardize_height_cm(height_raw),
      weight_kg = standardize_weight_kg(weight_raw),
      waist_cm = standardize_waist_cm(waist_raw),
      bmi = case_when(
        !is.na(bmi_raw) & bmi_raw > 10 & bmi_raw < 80 ~ bmi_raw,
        !is.na(height_cm) & !is.na(weight_kg) ~ weight_kg / (height_cm / 100)^2,
        TRUE ~ NA_real_
      ),
      whtr = if_else(!is.na(waist_cm) & !is.na(height_cm), waist_cm / height_cm, NA_real_),
      social_activity = standardize_binary(social_activity_raw),
      stroke_history = standardize_binary(stroke_history_raw),
      heart_disease_history = standardize_binary(heart_disease_history_raw),
      lung_disease_history = standardize_binary(lung_disease_history_raw),
      kidney_disease_history = standardize_binary(kidney_disease_history_raw),
      arthritis_history = standardize_binary(arthritis_history_raw),
      psychiatric_history = standardize_binary(psychiatric_history_raw),
      asthma_history = standardize_binary(asthma_history_raw),
      cancer_history = standardize_binary(cancer_history_raw),
      liver_disease_history = standardize_binary(liver_disease_history_raw),
      digestive_disease_history = standardize_binary(digestive_disease_history_raw),
      memory_problem_history = standardize_binary(memory_problem_history_raw),
      hospital_last_year = standardize_binary(hospital_last_year_raw),
      doctor_visit_last_month = standardize_binary(doctor_visit_last_month_raw),
      public_health_insurance = standardize_binary(public_health_insurance_raw),
      residence_rural = standardize_binary(residence_rural_raw),
      hukou_rural = standardize_binary(hukou_rural_raw),
      hukou_status = standardize_hukou_status(hukou_status_raw),
      coupled_household = standardize_binary(coupled_household_raw),
      currently_working = standardize_binary(currently_working_raw),
      labor_force_status = standardize_labor_force_status(labor_force_status_raw),
      work_limitation_health = standardize_binary(work_limitation_health_raw),
      age_group = make_age_group(age)
    )

  mapping <- tibble(
    dataset = "harmonized",
    standard_name = c(
      "id", "sex_raw", "age", "education_raw", "marital_raw",
      "smoke_ever_raw", "smoke_now_raw", "drink_ever_raw", "drink_now_raw",
      "vig_act_raw", "mod_act_raw", "light_act_raw", "hypertension_raw",
      "diabetes_raw", "self_rated_health_raw", "depression_score",
      "sleep_duration", "sbp", "bmi_raw", "height_raw", "weight_raw", "waist_raw",
      "adl_4_score", "adl_6_score", "iadl_3_score", "iadl_5_score",
      "mobility_score", "word_recall_total", "immediate_recall",
      "delayed_recall", "orientation_score", "serial7_score", "drawing_task",
      "life_satisfaction", "social_activity_raw", "stroke_history_raw",
      "heart_disease_history_raw", "lung_disease_history_raw",
      "kidney_disease_history_raw", "arthritis_history_raw",
      "psychiatric_history_raw", "asthma_history_raw", "cancer_history_raw",
      "liver_disease_history_raw", "digestive_disease_history_raw",
      "memory_problem_history_raw", "hospital_last_year_raw",
      "doctor_visit_last_month_raw", "doctor_visit_count_last_month",
      "oop_doctor_last_month", "oop_hospital_last_year",
      "public_health_insurance_raw", "residence_rural_raw", "hukou_rural_raw",
      "hukou_status_raw", "household_size", "coupled_household_raw",
      "currently_working_raw", "labor_force_status_raw",
      "work_limitation_health_raw", "financial_assets", "nonhousing_wealth",
      "total_wealth"
    ),
    source_name = c(
      id$source, sex$source, age$source, education$source, marital$source,
      smoke_ever$source, smoke_now$source, drink_ever$source, drink_now$source,
      vig_act$source, mod_act$source, light_act$source, htn$source,
      dm$source, srh$source, cesd10$source,
      sleep$source, sbp$source, bmi$source, height$source, weight$source, waist$source,
      adl_4$source, adl_6$source, iadl_3$source, iadl_5$source,
      mobility$source, word_recall$source, immediate_recall$source,
      delayed_recall$source, orientation$source, serial7$source, drawing$source,
      life_satisfaction$source, social_activity$source, stroke$source,
      heart$source, lung$source, kidney$source, arthritis$source,
      psychiatric$source, asthma$source, cancer$source, liver$source,
      digestive$source, memory_problem$source, hospital$source, doctor_visit$source,
      doctor_visit_count$source, oop_doctor$source, oop_hospital$source,
      public_insurance$source, residence_rural$source, hukou_rural$source,
      hukou_status$source, household_size$source, coupled_household$source,
      currently_working$source, labor_force_status$source, work_limitation$source,
      financial_assets$source, nonhousing_wealth$source, total_wealth$source
    )
  )

  list(data = deduplicate_by_id(data), mapping = mapping)
}

build_hearing_dataset <- function(df) {
  id <- pull_field(df, c("id", "idind", "personid", "pid"), "text", TRUE, "hearing file ID")
  da038 <- pull_field(df, c("da038"), "text")
  da039 <- pull_field(df, c("da039"), "text", TRUE, "DA039")

  hearing_flag <- standardize_hearing_status(da039$value)

  data <- tibble(
    id = id$value,
    da038_raw = da038$value,
    da039_raw = da039$value,
    hearing_aid_use = standardize_binary(da038$value)
  ) |>
    bind_cols(hearing_flag)

  mapping <- tibble(
    dataset = "hearing_2015",
    standard_name = c("id", "da038_raw", "da039_raw"),
    source_name = c(id$source, da038$source, da039$source)
  )

  list(data = deduplicate_by_id(data), mapping = mapping)
}

build_blood_dataset <- function(df) {
  id <- pull_field(df, c("id", "idind", "personid", "pid"), "text", TRUE, "blood file ID")
  hba1c <- pull_field(df, c("bl_hba1c", "bl_hbalc", "hba1c"), "numeric")
  fpg <- pull_field(df, c("bl_glu", "glucose", "fpg"), "numeric")
  tg <- pull_field(df, c("bl_tg", "tg", "triglyceride"), "numeric")
  hdl <- pull_field(df, c("bl_hdl", "hdl"), "numeric")
  ldl <- pull_field(df, c("bl_ldl", "ldl"), "numeric")
  tc <- pull_field(df, c("bl_cho", "bl_tc", "tc", "cholesterol"), "numeric")
  creatinine <- pull_field(df, c("bl_crea", "creatinine"), "numeric")
  uric_acid <- pull_field(df, c("bl_ua", "uric_acid", "ua"), "numeric")
  cystatin_c <- pull_field(df, c("bl_cysc", "cystatin_c"), "numeric")
  crp <- pull_field(df, c("bl_crp", "crp"), "numeric")

  data <- tibble(
    id = id$value,
    hba1c = hba1c$value,
    fpg = fpg$value,
    tg = tg$value,
    hdl = hdl$value,
    ldl = ldl$value,
    tc = tc$value,
    creatinine = creatinine$value,
    uric_acid = uric_acid$value,
    cystatin_c = cystatin_c$value,
    crp = crp$value
  )

  mapping <- tibble(
    dataset = "blood_2015",
    standard_name = c("id", "hba1c", "fpg", "tg", "hdl", "ldl", "tc", "creatinine", "uric_acid", "cystatin_c", "crp"),
    source_name = c(
      id$source, hba1c$source, fpg$source, tg$source, hdl$source, ldl$source,
      tc$source, creatinine$source, uric_acid$source, cystatin_c$source, crp$source
    )
  )

  list(data = deduplicate_by_id(data), mapping = mapping)
}

build_empty_blood_dataset <- function(ids) {
  tibble(
    id = ids,
    hba1c = NA_real_,
    fpg = NA_real_,
    tg = NA_real_,
    hdl = NA_real_,
    ldl = NA_real_,
    tc = NA_real_,
    creatinine = NA_real_,
    uric_acid = NA_real_,
    cystatin_c = NA_real_,
    crp = NA_real_
  )
}

build_sample_flow <- function(df_merged, df_analysis) {
  tibble(
    step = c(
      "合并后总样本",
      "有年龄信息",
      "年龄 >= 60",
      "年龄 >= 60 且主结局非缺失",
      "年龄 >= 60 且严格结局非缺失"
    ),
    n = c(
      nrow(df_merged),
      sum(!is.na(df_merged$age)),
      nrow(df_analysis),
      sum(!is.na(df_analysis$hearing_loss_self_main)),
      sum(!is.na(df_analysis$hearing_loss_self_strict))
    )
  )
}

build_missing_summary <- function(df) {
  df |>
    summarise(across(
      c(
        hearing_loss_self_main, hearing_loss_self_strict, hearing_aid_use,
        age, sex, education_group, marital_status, smoking, alcohol_use,
        phys_active, hypertension_history, diabetes_history, self_rated_health,
        depression_score, sleep_duration, sbp, height_cm, weight_kg, waist_cm,
        bmi, whtr, adl_4_score, adl_6_score, iadl_3_score, iadl_5_score,
        mobility_score, word_recall_total, immediate_recall, delayed_recall,
        orientation_score, serial7_score, drawing_task, life_satisfaction,
        social_activity, stroke_history, heart_disease_history,
        lung_disease_history, kidney_disease_history, arthritis_history,
        psychiatric_history, asthma_history, cancer_history, liver_disease_history,
        digestive_disease_history, memory_problem_history, hospital_last_year,
        doctor_visit_last_month, doctor_visit_count_last_month,
        oop_doctor_last_month, oop_hospital_last_year, public_health_insurance,
        residence_rural, hukou_rural, hukou_status, household_size,
        coupled_household, currently_working, labor_force_status,
        work_limitation_health, financial_assets, nonhousing_wealth, total_wealth,
        hba1c, fpg, tg, hdl, ldl, tc, creatinine, uric_acid, cystatin_c, crp
      ),
      ~ sum(is.na(.x))
    )) |>
    pivot_longer(everything(), names_to = "variable", values_to = "n_missing") |>
    mutate(
      n_total = nrow(df),
      pct_missing = round(n_missing / n_total * 100, 2)
    ) |>
    arrange(desc(pct_missing), variable)
}

main <- function() {
  resolved <- resolve_source_files(RAW_DIR, config)

  write_csv(
    resolved$resolved,
    file.path(TABLE_DIR, "charls_2015_source_files.csv")
  )

  harm_path <- resolved$resolved$path[resolved$resolved$role == "harmonized"]
  hearing_path <- resolved$resolved$path[resolved$resolved$role == "hearing_2015"]
  blood_path <- resolved$resolved$path[resolved$resolved$role == "blood_2015"]

  harm_raw <- read_any_table(harm_path)
  hearing_raw <- read_any_table(hearing_path)

  harm_res <- build_harmonized_dataset(harm_raw)
  hearing_res <- build_hearing_dataset(hearing_raw)

  if (!is.na(blood_path)) {
    blood_raw <- read_any_table(blood_path)
    blood_res <- build_blood_dataset(blood_raw)
  } else {
    warning("未检测到 Blood 2015 文件，当前将保留生物标志物为空。")
    blood_res <- list(
      data = build_empty_blood_dataset(unique(harm_res$data$id)),
      mapping = tibble(
        dataset = "blood_2015",
        standard_name = c("id", "hba1c", "fpg", "tg", "hdl", "ldl", "tc", "creatinine", "uric_acid", "cystatin_c", "crp"),
        source_name = NA_character_
      )
    )
  }

  merged_raw <- harm_res$data |>
    left_join(hearing_res$data, by = "id") |>
    left_join(blood_res$data, by = "id") |>
    mutate(
      study = "CHARLS",
      country = "China",
      wave = "2015"
    )

  analysis_df <- merged_raw |>
    filter(!is.na(age), age >= config$age_min) |>
    select(
      study, country, wave, id,
      hearing_loss_self_main, hearing_loss_self_strict, hearing_aid_use,
      age, age_group, sex,
      education, education_group, marital_status,
      smoking, alcohol_use, phys_active,
      hypertension_history, diabetes_history,
      self_rated_health, depression_score, sleep_duration, sbp,
      height_cm, weight_kg, waist_cm, bmi, whtr,
      adl_4_score, adl_6_score, iadl_3_score, iadl_5_score, mobility_score,
      word_recall_total, immediate_recall, delayed_recall, orientation_score,
      serial7_score, drawing_task, life_satisfaction, social_activity,
      stroke_history, heart_disease_history, lung_disease_history,
      kidney_disease_history, arthritis_history, psychiatric_history,
      asthma_history, cancer_history, liver_disease_history,
      digestive_disease_history, memory_problem_history,
      hospital_last_year, doctor_visit_last_month, doctor_visit_count_last_month,
      oop_doctor_last_month, oop_hospital_last_year, public_health_insurance,
      residence_rural, hukou_rural, hukou_status, household_size,
      coupled_household, currently_working, labor_force_status,
      work_limitation_health, financial_assets, nonhousing_wealth, total_wealth,
      hba1c, fpg, tg, hdl, ldl, tc, creatinine, uric_acid, cystatin_c, crp
    )

  variable_map <- bind_rows(harm_res$mapping, hearing_res$mapping, blood_res$mapping)
  sample_flow <- build_sample_flow(merged_raw, analysis_df)
  missing_summary <- build_missing_summary(analysis_df)

  write_csv(merged_raw, file.path(CLEAN_DIR, "charls_2015_merged_raw.csv"))
  write_csv(analysis_df, file.path(CLEAN_DIR, "charls_2015_analysis.csv"))
  write_csv(variable_map, file.path(TABLE_DIR, "charls_2015_variable_map.csv"))
  write_csv(sample_flow, file.path(TABLE_DIR, "charls_2015_sample_flow.csv"))
  write_csv(missing_summary, file.path(TABLE_DIR, "charls_2015_missing_summary.csv"))

  message("CHARLS 2015 整理完成。")
  message(sprintf("分析样本量（>= %s 岁）：%s", config$age_min, nrow(analysis_df)))
  message(sprintf("输出目录：%s", normalizePath(WORK_DIR, winslash = "/", mustWork = TRUE)))
}

main()
