# plumber.R - 老年听力损失风险预测 API
# 使用 mlr3 训练好的 CHARLS / NHANES 模型进行预测与 SHAP 个体解释

library(plumber)
library(mlr3)
library(mlr3learners)
library(mlr3pipelines)
library(data.table)
library(jsonlite)

# ============================================================
# 全局：加载模型与背景数据
# ============================================================

# plumber::plumb() 会将工作目录切换到脚本所在目录 (webapp/backend/)
# 向上一级到达 webapp 根目录
BASE_DIR <- normalizePath(file.path(getwd(), ".."), winslash = "/", mustWork = TRUE)
message("[plumber] webapp 根目录: ", BASE_DIR)

MODEL_PATH_CHARLS <- file.path(BASE_DIR, "models", "charls_best_mlr3_learner.rds")
MODEL_PATH_NHANES  <- file.path(BASE_DIR, "models", "nhanes_best_mlr3_learner.rds")
TEMPLATE_PATH_CHARLS <- file.path(BASE_DIR, "data", "charls_ml_analysis_dataset.csv")
TEMPLATE_PATH_NHANES  <- file.path(BASE_DIR, "data", "nhanes_ml_analysis_dataset.csv")

message("[plumber] 加载模型...")
lrn_charls <- readRDS(MODEL_PATH_CHARLS)
lrn_nhanes  <- readRDS(MODEL_PATH_NHANES)

message("[plumber] 加载背景数据（用作模板和 SHAP 背景）...")
# 使用 ML 分析数据集（含 _missing 列，结构与训练时完全一致）
bg_charls <- fread(TEMPLATE_PATH_CHARLS)
bg_nhanes  <- fread(TEMPLATE_PATH_NHANES)
# 随机取 200 行作为 SHAP 背景
set.seed(42)
bg_charls <- bg_charls[sample(.N, min(200, .N))]
bg_nhanes  <- bg_nhanes[sample(.N, min(200, .N))]

message("[plumber] CHARLS 背景: ", nrow(bg_charls), " 行, NHANES 背景: ", nrow(bg_nhanes), " 行")
message("[plumber] 就绪。")

# ============================================================
# CORS 过滤器
# ============================================================
#* @filter cors
function(req, res) {
  res$setHeader("Access-Control-Allow-Origin", "*")
  res$setHeader("Access-Control-Allow-Methods", "GET, POST, OPTIONS")
  res$setHeader("Access-Control-Allow-Headers", "Content-Type")
  if (req$REQUEST_METHOD == "OPTIONS") {
    res$status <- 200
    return(list())
  }
  plumber::forward()
}

#' 将用户 JSON 输入构造为完整 data.table（模板行只覆盖用户填的列）
build_input_dt <- function(user_json, required_cols, template_dt) {
  # 从模板取一行——保留原始值作为默认，不全部置 NA
  dt <- template_dt[1, ..required_cols]
  
  # 只覆盖用户明确提供的值
  for (nm in names(user_json)) {
    if (nm %in% required_cols) {
      val <- user_json[[nm]]
      if (is.list(val)) val <- unlist(val)
      target_type <- typeof(dt[[nm]])
      if (target_type == "integer") {
        val <- as.integer(val)
      } else if (target_type %in% c("double", "numeric")) {
        val <- as.numeric(val)
      } else if (target_type == "character") {
        val <- as.character(val)
      } else if (target_type == "logical") {
        val <- as.logical(val)
      }
      set(dt, 1L, nm, val)
    }
  }
  
  # 更新 _missing 指示列
  for (cn in required_cols) {
    if (grepl("_missing$", cn)) {
      base_cn <- sub("_missing$", "", cn)
      if (base_cn %in% required_cols) {
        set(dt, 1L, cn, as.integer(is.na(dt[[base_cn]])))
      }
    }
  }
  
  return(dt)
}

#' 标准化用户输入值以匹配训练数据格式
#' 训练数据中所有分类变量均为小写+下划线格式
normalize_input <- function(user_json) {
  # 性别
  if ("sex" %in% names(user_json)) {
    user_json[["sex"]] <- tolower(as.character(user_json[["sex"]]))
  }
  # 教育水平：中文映射到英文小写
  if ("education_group" %in% names(user_json)) {
    edu_map <- c("低" = "low", "中" = "middle", "高" = "high",
                 "low" = "low", "middle" = "middle", "high" = "high")
    val <- as.character(user_json[["education_group"]])
    if (val %in% names(edu_map)) {
      user_json[["education_group"]] <- unname(edu_map[val])
    } else {
      user_json[["education_group"]] <- tolower(val)
    }
  }
  # 自评健康
  if ("self_rated_health" %in% names(user_json)) {
    srh_map <- c(
      "Excellent" = "excellent", "excellent" = "excellent",
      "Very good" = "very_good", "very good" = "very_good", "very_good" = "very_good",
      "Good" = "good", "good" = "good",
      "Fair" = "fair", "fair" = "fair",
      "Poor" = "poor", "poor" = "poor"
    )
    val <- as.character(user_json[["self_rated_health"]])
    if (val %in% names(srh_map)) {
      user_json[["self_rated_health"]] <- unname(srh_map[val])
    } else {
      user_json[["self_rated_health"]] <- gsub(" ", "_", tolower(val))
    }
  }
  # 种族（仅 NHANES）
  if ("race_ethnicity" %in% names(user_json)) {
    race_map <- c(
      "Non-Hispanic White" = "non_hispanic_white",
      "Mexican American" = "mexican_american",
      "Other Hispanic" = "other_hispanic",
      "Non-Hispanic Black" = "non_hispanic_black",
      "Non-Hispanic Asian" = "non_hispanic_asian",
      "Other / Multi-Racial" = "other_multiracial"
    )
    val <- as.character(user_json[["race_ethnicity"]])
    if (val %in% names(race_map)) {
      user_json[["race_ethnicity"]] <- unname(race_map[val])
    } else {
      user_json[["race_ethnicity"]] <- gsub("[ /-]+", "_", tolower(val))
    }
  }
  # 婚姻状态
  if ("marital_status" %in% names(user_json)) {
    marital_map <- c(
      "已婚/同居" = "married_partnered",
      "离婚/分居" = "divorced_separated",
      "丧偶" = "widowed",
      "未婚" = "never_married"
    )
    val <- as.character(user_json[["marital_status"]])
    if (val %in% names(marital_map)) {
      user_json[["marital_status"]] <- unname(marital_map[val])
    } else {
      user_json[["marital_status"]] <- gsub("[/]+", "_", tolower(val))
    }
  }
  # 吸烟
  if ("smoking" %in% names(user_json)) {
    smoke_map <- c("从不吸烟" = "never", "既往吸烟" = "former", "当前吸烟" = "current")
    val <- as.character(user_json[["smoking"]])
    if (val %in% names(smoke_map)) {
      user_json[["smoking"]] <- unname(smoke_map[val])
    }
  }
  # 饮酒
  if ("alcohol_use" %in% names(user_json)) {
    alcohol_map <- c("从不饮酒" = "never", "既往饮酒" = "former", "当前饮酒" = "current")
    val <- as.character(user_json[["alcohol_use"]])
    if (val %in% names(alcohol_map)) {
      user_json[["alcohol_use"]] <- unname(alcohol_map[val])
    }
  }
  # 体力活动
  if ("phys_active" %in% names(user_json)) {
    pa_map <- c("是" = "yes", "否" = "no", "是" = "yes", "1" = "yes", "0" = "no")
    val <- as.character(user_json[["phys_active"]])
    if (val %in% names(pa_map)) {
      user_json[["phys_active"]] <- unname(pa_map[val])
    }
  }
  # 听力保护（多分类，不是二元）
  if ("hearing_protection_use" %in% names(user_json)) {
    # 训练数据值: no_noise_exposure / never / sometimes / usually_always
    val <- as.character(user_json[["hearing_protection_use"]])
    if (val %in% c("是", "有", "yes", "1", "true")) {
      user_json[["hearing_protection_use"]] <- "usually_always"
    } else if (val %in% c("否", "无", "no", "0", "false")) {
      user_json[["hearing_protection_use"]] <- "never"
    }
  }
  # 二元变量：统一转为训练数据中的 "yes"/"no" 字符型
  for (vn in c("noise_work", "noise_recreation", "cancer_history", "arthritis_history",
               "diabetes_enhanced", "hypertension_enhanced")) {
    if (vn %in% names(user_json)) {
      val <- as.character(user_json[[vn]])
      if (val %in% c("是", "有", "yes", "1", "true")) {
        user_json[[vn]] <- "yes"
      } else if (val %in% c("否", "无", "no", "0", "false")) {
        user_json[[vn]] <- "no"
      }
    }
  }
  # 生活满意度、社会活动：保留为字符型
  for (vn in c("life_satisfaction", "social_activity")) {
    if (vn %in% names(user_json)) {
      val <- as.character(user_json[[vn]])
      if (val %in% c("是", "有", "yes", "1", "true")) {
        user_json[[vn]] <- "yes"
      } else if (val %in% c("否", "无", "no", "0", "false")) {
        user_json[[vn]] <- "no"
      }
    }
  }
  return(user_json)
}

#' 预测并获取 SHAP
predict_with_shap <- function(lrn, user_dt, bg_dt, nsim = 30) {
  pred <- lrn$predict_newdata(user_dt)
  prob <- pred$prob[1, 2]
  
  shap_raw <- NULL
  if (requireNamespace("fastshap", quietly = TRUE)) {
    tryCatch({
      pred_wrapper <- function(object, newdata) {
        newdata_dt <- as.data.table(newdata)
        p <- object$predict_newdata(newdata_dt)
        return(p$prob[, 2])
      }
      feat_names <- names(user_dt)
      X <- as.data.frame(user_dt[, ..feat_names])
      bg_X <- as.data.frame(bg_dt[, ..feat_names])
      shap_mat <- fastshap::explain(lrn, X = X, pred_wrapper = pred_wrapper, nsim = nsim, newdata = bg_X)
      shap_raw <- as.data.table(shap_mat)
    }, error = function(e) {
      message("[SHAP] 计算失败: ", e$message)
    })
  }
  
  list(probability = round(as.numeric(prob), 4), shap_values = shap_raw)
}

#' 聚合 SHAP 值为用户友好的特征重要性列表
format_shap <- function(shap_dt, top_n = 12) {
  if (is.null(shap_dt) || ncol(shap_dt) == 0) return(NULL)
  
  # 取第一行的 SHAP 值
  vals <- as.numeric(shap_dt[1])
  nms  <- names(shap_dt)
  
  # 过滤 _missing 后缀的列
  keep <- !grepl("_missing$", nms)
  vals <- vals[keep]
  nms  <- nms[keep]
  
  # 按绝对值排序，取 top_n
  ord <- order(abs(vals), decreasing = TRUE)
  top_idx <- head(ord, top_n)
  
  result <- data.frame(
    variable = nms[top_idx],
    shap_value = round(vals[top_idx], 5),
    direction = ifelse(vals[top_idx] >= 0, "增加风险", "降低风险"),
    stringsAsFactors = FALSE
  )
  
  return(result)
}

# ============================================================
# API 路由
# ============================================================

#* @apiTitle 老年听力损失风险预测 API

#* 健康检查
#* @get /health
function() {
  list(status = "ok", timestamp = Sys.time())
}

#* 预测听力损失风险概率 + SHAP 个体解释
#* @post /predict
#* @param population:[string] 人群选择: "china" 或 "usa"
#* @param age:[double] 年龄
#* @param sex:[string] 性别: "male" 或 "female"
#* @param ... 其他变量
#* @serializer unboxedJSON
function(req, res, population = "usa") {
  
  # 确定使用哪个模型
  if (tolower(population) == "china") {
    lrn    <- lrn_charls
    bg_dt  <- bg_charls
    label  <- "CHARLS (中国)"
    feat_names <- lrn$state$train_task$feature_names
  } else {
    lrn    <- lrn_nhanes
    bg_dt  <- bg_nhanes
    label  <- "NHANES (美国)"
    feat_names <- lrn$state$train_task$feature_names
  }
  
  # 从请求体获取用户输入
  body <- req$postBody
  if (is.null(body) || body == "") {
    body <- req$body
  }
  
  # 解析 JSON
  if (is.raw(body)) body <- rawToChar(body)
  user_input <- tryCatch(
    fromJSON(body, simplifyVector = TRUE),
    error = function(e) {
      res$status <- 400
      return(list(error = paste("JSON解析失败:", e$message)))
    }
  )
  
  if (!is.null(user_input$error)) return(user_input)
  
  # 移除 population 字段（它不是模型输入特征）
  user_input$population <- NULL
  
  # 标准化输入值为训练数据格式（小写+下划线）
  user_input <- normalize_input(user_input)
  
  # 构造输入 data.table
  input_dt <- build_input_dt(user_input, feat_names, bg_dt)
  
  # 预测
  prob_raw <- lrn$predict_newdata(input_dt)
  probability <- round(as.numeric(prob_raw$prob[1, 2]), 4)
  
  # SHAP 个体解释（可选，通过请求参数 ?shap=true 启用）
  shap_formatted <- NULL
  if (isTRUE(req$query$shap == "true")) {
    shap_result <- tryCatch({
      predict_with_shap(lrn, input_dt, bg_dt, nsim = 20)
    }, error = function(e) {
      message("[SHAP] ", e$message)
      NULL
    })
    if (!is.null(shap_result)) {
      shap_formatted <- format_shap(shap_result$shap_values)
    }
  }
  
  # 返回
  list(
    success = TRUE,
    model = label,
    model_type = "正则化 Logistic (cv.glmnet)",
    probability = probability,
    risk_level = if (probability >= 0.7) "高风险" 
                 else if (probability >= 0.4) "中风险"
                 else "低风险",
    shap_explanation = if (!is.null(shap_formatted)) {
      lapply(1:nrow(shap_formatted), function(i) {
        list(
          variable = shap_formatted$variable[i],
          shap_value = shap_formatted$shap_value[i],
          direction = shap_formatted$direction[i]
        )
      })
    } else {
      NULL
    },
    input_summary = list(
      n_features_provided = sum(!is.na(input_dt[1])),
      n_features_total = ncol(input_dt)
    )
  )
}

#* 获取模型信息
#* @get /model-info
#* @serializer unboxedJSON
function(population = "usa") {
  if (population == "china") {
    lrn <- lrn_charls
    feat_names <- lrn$state$train_task$feature_names
  } else {
    lrn <- lrn_nhanes
    feat_names <- lrn$state$train_task$feature_names
  }
  
  # 只返回基础特征（去掉 _missing 和派生特征）
  base_features <- feat_names[!grepl("_missing$|_sq$|_group_ml$|age_|log_|_quartile|_combo", feat_names)]
  
  list(
    population = population,
    model_id = lrn$id,
    n_features = length(feat_names),
    features = as.list(head(base_features, 40))
  )
}
