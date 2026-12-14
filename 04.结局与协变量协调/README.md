# 04.结局与协变量协调

本步骤用于将 `CHARLS` 与 `NHANES` 的听力结局、协变量和权重变量整理为统一字段，供后续：

- `05.派生指标构建`
- `06.加权描述性分析`
- `07.WHtR非线性分析`
- `08.中美交互模型`
- `09-13` 后续建模与验证

直接调用。

## 输入来源

优先读取以下文件：

- `02.CHARLS听力数据整理/clean/charls_2015_analysis.csv`
- `03.NHANES听力数据整理/clean/nhanes_hearing_self_analysis.csv`

## 运行逻辑

脚本支持两种模式：

1. 双队列模式
- 当 `CHARLS` 与 `NHANES` 输入文件都存在时，输出中美统一协调数据

2. 单队列过渡模式
- 当 `CHARLS` 结果尚未生成时，先输出 `NHANES-only` 协调版
- 同时给出提示，方便后续补跑 `02` 后再重新执行

## 主要输出

`clean/` 中：

- `hearing_harmonized_combined.csv`
- `hearing_harmonized_analysis.csv`
- `nhanes_audiometry_harmonized_validation.csv`

`table/` 中：

- `harmonized_input_status.csv`
- `harmonized_variable_dictionary.csv`
- `variable_harmonization_map.csv`
- `outcome_definition_compare.csv`
- `harmonized_sample_flow.csv`
- `harmonized_missing_summary.csv`

## 运行方式

```r
source("04.结局与协变量协调/04_结局与协变量协调.R", encoding = "UTF-8")
```

或在本目录运行：

```r
source("04_结局与协变量协调.R", encoding = "UTF-8")
```

## 注意

- 本步骤不重新定义原始数据库变量，只做统一口径整理。
- 自评听力主结局与严格结局沿用第 `02/03` 步定义。
- 由于 `CHARLS` 与 `NHANES` 原始口径并不完全相同，统一变量是“分析层协调”，不是“数据库天然同口径”。
- `NHANES` 纯音测听数据单独输出为验证集，不与中美自评主分析混写。
