# 15.亚组性能与结局误差分析

本步骤用于补充模型在不同人群亚组中的表现，并分析 NHANES 自评听力损失相对纯音测听结局的误差来源。

## 输入

- `05.派生指标构建/clean/hearing_derived_analysis.csv`
- `05.派生指标构建/clean/nhanes_audiometry_derived_validation.csv`
- `09.CHARLS机器学习建模/clean/charls_ml_test_predictions.csv`
- `10.NHANES机器学习建模/clean/nhanes_ml_test_predictions.csv`
- `09.CHARLS机器学习建模/table/charls_ml_performance_test.csv`
- `10.NHANES机器学习建模/table/nhanes_ml_performance_test.csv`

## 主要分析

- 选取内部测试集中表现最佳的模型预测。
- 按年龄、性别、BMI、功能受限、共病负担等亚组计算模型 AUC。
- 绘制亚组 AUC 图和风险校准散点图。
- 在 NHANES 纯音测听样本中比较自评结局与 PTA 结局，识别假阴性和假阳性分布。
- 建立结局误差相关因素模型。

## 输出

- `clean/`：带亚组信息的最佳模型内部测试预测。
- `table/`：亚组性能表、自评与测听误差分布、误差因素模型和方法说明。
- `plot/`：亚组 AUC、风险校准散点、自评/测听误差分布和误差因素森林图。

## 运行方式

```r
source("15.亚组性能与结局误差分析/15_亚组性能与结局误差分析.R", encoding = "UTF-8")
```

或：

```powershell
Rscript "15.亚组性能与结局误差分析/15_亚组性能与结局误差分析.R"
```

## 注意

- 亚组结果受样本量和事件数限制，脚本设置了最小样本量和事件数阈值。
- 结局误差分析只在有纯音测听资料的 NHANES 子样本中进行。
