# 14.模型评价与校准优化

本步骤汇总前序模型预测结果，进行统一的模型性能评价、Bootstrap 置信区间、校准曲线和决策曲线分析。

## 输入

- `09.CHARLS机器学习建模/clean/charls_ml_test_predictions.csv`
- `10.NHANES机器学习建模/clean/nhanes_ml_test_predictions.csv`
- `11.跨队列外部验证/clean/cross_cohort_external_validation_predictions.csv`
- `11.跨队列外部验证/clean/cross_cohort_recalibrated_predictions.csv`
- `12.NHANES纯音测听验证/clean/audiometry_validation_predictions.csv`
- `13.敏感性分析/clean/sensitivity_strict_ml_predictions.csv`

## 主要分析

- 统一整理内部测试、跨队列验证、再校准验证、纯音测听验证和敏感性分析预测结果。
- 计算 AUROC、PR-AUC、Brier、logloss、校准截距和校准斜率。
- 使用 Bootstrap 计算 AUC 置信区间。
- 绘制校准曲线。
- 进行 DCA 决策曲线分析。
- 选择不同场景下的最佳模型。

## 输出

- `clean/`：统一后的所有预测结果。
- `table/`：统一性能表、Bootstrap AUC CI、校准曲线点、DCA 曲线点、场景最佳模型和方法说明。
- `plot/`：AUC 置信区间森林图、校准曲线和 DCA 曲线。

## 运行方式

```r
source("14.模型评价与校准优化/14_模型评价与校准优化.R", encoding = "UTF-8")
```

或：

```powershell
Rscript "14.模型评价与校准优化/14_模型评价与校准优化.R"
```

## 注意

- 本步骤依赖多个前序模型输出，建议在第 `09-13` 步全部跑完后再运行。
- DCA 曲线用于评估临床决策净获益，不替代 AUC 和校准评价。
