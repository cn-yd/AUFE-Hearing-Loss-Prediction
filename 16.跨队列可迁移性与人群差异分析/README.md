# 16.跨队列可迁移性与人群差异分析

本步骤用于解释跨队列外部验证表现不佳的潜在原因，重点量化 CHARLS 与 NHANES 的人群分布差异及其与模型重要度的关系。

## 输入

- `05.派生指标构建/clean/hearing_derived_analysis.csv`
- `11.跨队列外部验证/table/cross_cohort_shared_predictor_dictionary.csv`
- `09.CHARLS机器学习建模/table/charls_ml_permutation_importance.csv`
- `10.NHANES机器学习建模/table/nhanes_ml_permutation_importance.csv`
- `09.CHARLS机器学习建模/table/charls_ml_feature_group_dictionary.csv`
- `10.NHANES机器学习建模/table/nhanes_ml_feature_group_dictionary.csv`
- `11.跨队列外部验证/table/cross_cohort_best_external_models.csv`
- `11.跨队列外部验证/table/cross_cohort_recalibration_best_by_brier.csv`

## 主要分析

- 比较 CHARLS 与 NHANES 共享变量的分布差异。
- 连续变量和二分类变量使用 SMD，多分类变量使用最大类别比例差。
- 将分布差异与两队列模型置换重要度连接。
- 计算迁移风险评分，识别既存在明显分布差异、又对预测排序重要的变量。

## 输出

- `clean/`：跨队列可迁移性分析数据。
- `table/`：协变量差异表、迁移风险变量表、变量域风险表和方法说明。
- `plot/`：协变量差异棒棒糖图、分布差异-重要度象限图、变量域迁移风险图。

## 运行方式

```r
source("16.跨队列可迁移性与人群差异分析/16_跨队列可迁移性与人群差异分析.R", encoding = "UTF-8")
```

或：

```powershell
Rscript "16.跨队列可迁移性与人群差异分析/16_跨队列可迁移性与人群差异分析.R"
```

## 注意

- 本步骤不重新训练模型，只解释迁移性问题。
- 高迁移风险变量会被第 `17` 步用于消融分析。
