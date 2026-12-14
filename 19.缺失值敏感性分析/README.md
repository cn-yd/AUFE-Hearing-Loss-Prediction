# 19.缺失值敏感性分析

本步骤用于评估机器学习模型表现是否依赖缺失值处理策略，重点比较插补、缺失指示变量、删除高缺失变量和完全病例分析的结果。

## 输入

- `05.派生指标构建/clean/hearing_derived_analysis.csv`
- `11.跨队列外部验证/table/cross_cohort_shared_predictor_dictionary.csv`

## 主要分析

- 使用 CHARLS 与 NHANES 共享变量构建缺失值敏感性数据。
- 比较四种缺失值处理策略：
  - `impute_with_indicators`：插补 + 缺失指示变量。
  - `impute_only`：仅插补，不添加缺失指示变量。
  - `drop_high_missing_impute`：删除最大缺失率 >=20% 的变量后插补。
  - `low_missing_complete_case`：仅保留最大缺失率 <20% 的变量，并做完全病例分析。
- 每种策略均进行 CHARLS 和 NHANES 内部测试，以及双向跨队列外部验证。
- 默认使用 `mlr3` 正则化 Logistic，重点评估处理策略对 AUC、Brier、logloss 和校准指标的影响。

## 输出

- `clean/`：缺失值敏感性分析数据。
- `table/`：缺失概况、策略规格、模型状态、性能表、策略差异表和方法说明。
- `plot/`：不同缺失策略的 AUC 对比图、Brier 对比图和外部验证 AUC 变化图。

## 运行方式

```r
source("19.缺失值敏感性分析/19_缺失值敏感性分析.R", encoding = "UTF-8")
```

或：

```powershell
Rscript "19.缺失值敏感性分析/19_缺失值敏感性分析.R"
```

## 注意

- 完全病例分析不使用所有共享变量，否则 NHANES 样本量会过小；本步骤将完全病例限定在低缺失变量集。
- 本步骤用于稳健性检验，不替代第 `09-11` 步的主模型结果。
