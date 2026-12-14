# 13.敏感性分析

本步骤用于检验主要结果对结局定义和模型设定的稳健性。

## 输入

- `05.派生指标构建/clean/hearing_derived_analysis.csv`
- `09.CHARLS机器学习建模/table/charls_ml_performance_test.csv`
- `10.NHANES机器学习建模/table/nhanes_ml_performance_test.csv`

## 主要分析

- 使用严格自评听力损失结局重新进行机器学习建模。
- 比较主结局与严格结局的患病率差异。
- 比较主结局模型与严格结局模型的 AUC。
- 重新检验 WHtR 与严格结局的关联方向和稳定性。

## 输出

- `clean/`：严格结局机器学习数据和预测结果。
- `table/`：严格结局模型性能、状态表、缺失情况、结局患病率和 WHtR 模型结果。
- `plot/`：主结局与严格结局 AUC 对比、患病率对比和 WHtR 结果对比。

## 运行方式

```r
source("13.敏感性分析/13_敏感性分析.R", encoding = "UTF-8")
```

或：

```powershell
Rscript "13.敏感性分析/13_敏感性分析.R"
```

## 注意

- 本步骤不改变主分析结局，只作为稳健性补充。
- 若严格结局事件率明显下降，AUC 和校准结果可能受事件数影响。
