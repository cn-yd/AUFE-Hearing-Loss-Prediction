# 老年听力损失风险预测 Web App

基于 CHARLS（中国）与 NHANES（美国）多队列机器学习模型的听力损失风险预测工具。

## 目录结构

```
webapp/
├── start.bat              ← 双击启动（Windows）
├── index.html             ← 前端页面
├── README.md
├── backend/
│   └── plumber.R          ← R Plumber API（端口 8000）
├── models/
│   ├── charls_best_mlr3_learner.rds   ← CHARLS 正则化 Logistic（AUC 0.700）
│   └── nhanes_best_mlr3_learner.rds   ← NHANES 正则化 Logistic（AUC 0.714）
└── data/
    ├── charls_ml_analysis_dataset.csv
    ├── nhanes_ml_analysis_dataset.csv
    └── hearing_derived_analysis.csv
```

## 环境要求

- **R 4.0+**，已安装以下包：
  - `plumber`
  - `mlr3`、`mlr3learners`、`mlr3pipelines`
  - `data.table`、`jsonlite`
  - `fastshap`（可选，用于 SHAP 个体解释）
- 浏览器（Chrome / Edge / Firefox）

## 启动

1. 双击 `start.bat`
2. 等待控制台出现 `Running plumber API at http://0.0.0.0:8000`
3. 浏览器打开 `index.html`

## 使用

1. 选择人群模型（🇺🇸 美国 NHANES / 🇨🇳 中国 CHARLS）
2. 填写表单（基本信息、健康状态、生活方式等）
3. 点击「计算听力损失风险」获取预测概率
4. 点击「计算风险 + SHAP 解释」查看各变量的个体贡献

## API

| 端点 | 方法 | 说明 |
|------|------|------|
| `/predict` | POST | 预测听力损失风险概率 |
| `/predict?shap=true` | POST | 预测 + SHAP 个体解释 |
| `/health` | GET | 健康检查 |

## 模型信息

| 模型 | 训练数据 | 算法 | 内部测试 AUROC |
|------|---------|------|:--:|
| CHARLS | 中国健康与养老追踪调查 2015 波次（N=9,106） | 正则化 Logistic | 0.700 |
| NHANES | 美国国家健康与营养调查 2015-2020（N=5,322） | 正则化 Logistic | 0.714 |

## 免责声明

本工具仅供2026年春夏统计预测与决策课程的学术研究与模型方法展示，不构成临床诊断或医疗建议。
