# 18.传统流行病学基准模型

本步骤用于建立传统流行病学 Logistic 回归基准模型，输出 OR、95%CI 和 P 值，并与机器学习变量重要度进行对照。

## 输入

- `05.派生指标构建/clean/hearing_derived_analysis.csv`
- `09.CHARLS机器学习建模/table/charls_ml_permutation_importance.csv`
- `10.NHANES机器学习建模/table/nhanes_ml_permutation_importance.csv`
- `16.跨队列可迁移性与人群差异分析/table/transferability_risk_variables.csv`

## 主要分析

- CHARLS 建立普通多因素 Logistic 回归。
- NHANES 建立复杂抽样加权 Logistic 回归，使用 MEC 5.2 年权重、分层和 PSU。
- 建立 NHANES 特异加权模型，纳入种族/族裔、PIR 和噪声暴露变量。
- 输出 OR、95%CI、P 值和格式化结果。
- 将 OR 结果与机器学习置换重要度、高迁移风险变量进行合并。
- 绘制中美核心风险因素 OR 森林图、NHANES 特异因素 OR 森林图和统计-机器学习一致性图。

## 输出

- `clean/`：传统模型使用的核心分析数据。
- `table/`：样本流程、核心 OR 表、NHANES 特异 OR 表、机器学习一致性表和方法说明。
- `plot/`：核心 OR 森林图、NHANES 特异 OR 森林图、OR 与机器学习重要度对照图。

## 运行方式

```r
source("18.传统流行病学基准模型/18_传统流行病学基准模型.R", encoding = "UTF-8")
```

或：

```powershell
Rscript "18.传统流行病学基准模型/18_传统流行病学基准模型.R"
```

## 注意

- 该步骤用于解释性和医学可读性补充，不替代机器学习主模型。
- OR 结果为关联分析，不应解释为因果效应。
- NHANES 特异模型不能与 CHARLS 直接一一比较，因为部分变量只在 NHANES 中可用。
