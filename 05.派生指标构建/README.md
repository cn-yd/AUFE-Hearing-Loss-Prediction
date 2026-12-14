# 05.派生指标构建

本步骤读取第 `04` 步生成的协调数据，构建后续描述性分析、非线性分析和机器学习建模使用的派生指标。

## 输入

- `04.结局与协变量协调/clean/hearing_harmonized_analysis.csv`
- `04.结局与协变量协调/clean/nhanes_audiometry_harmonized_validation.csv`

## 主要派生指标

- `BMI` 分组
- `WHtR` 分组和 `WHtR>=0.5`
- `TyG`
- `AIP`
- `VAI`
- `eGFR CKD-EPI 2021`
- 增强高血压定义
- 增强糖尿病定义
- 血脂异常组分
- 代谢风险数量
- 部分右偏指标的 log 转换

## 输出

`clean/`：

- `hearing_derived_analysis.csv`
- `nhanes_audiometry_derived_validation.csv`

`table/`：

- `derived_variable_dictionary.csv`
- `derived_missing_summary.csv`
- `derived_distribution_summary.csv`

## 运行方式

```r
source("05.派生指标构建/05_派生指标构建.R", encoding = "UTF-8")
```

或进入本目录运行：

```r
source("05_派生指标构建.R", encoding = "UTF-8")
```
