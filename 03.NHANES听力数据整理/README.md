# 03.NHANES听力数据整理

本步骤用于整理美国 `NHANES` 老年听力损失研究所需的数据，形成后续：

- `04.结局与协变量协调`
- `05.派生指标构建`
- `10.NHANES机器学习建模`
- `12.NHANES纯音测听验证`

所需的基础数据表。

## 目录结构

- `raw/`：放置原始 `NHANES .XPT` 文件
- `clean/`：输出清洗后的分析数据
- `table/`：输出变量映射、样本流程、缺失汇总等表格
- `plot/`：预留绘图目录

## 支持的数据范围

当前脚本优先支持以下两类数据：

1. 自评听力主分析
- `2015-2016`
- `2017-2018`
- `2017-March 2020 pre-pandemic`

2. 纯音测听敏感性验证
- 若 `raw/` 中检测到 `AUX` 模块，则额外整理纯音测听验证数据

## 建议放入的模块

核心必需模块：

- `DEMO`
- `AUQ`
- `BMX`

推荐协变量模块：

- `BPX`
- `BPQ`
- `DIQ`
- `SMQ`
- `ALQ`
- `PAQ`
- `SLQ`
- `DPQ`
- `HSQ`
- `GHB`
- `GLU`
- `TRIGLY`
- `HDL`
- `TCHOL`
- `BIOPRO`
- `HSCRP`
- `CYSC`

纯音测听验证模块：

- `AUX`

## 运行方式

在项目根目录或本文件夹下运行：

```r
source("03.NHANES听力数据整理/03_NHANES听力数据整理.R", encoding = "UTF-8")
```

默认采用双模式：

1. 若 `raw/` 中已有本地 `XPT` 文件，则优先使用本地文件
2. 若没有可用的本地 `XPT`，则自动尝试通过 `nhanesA` 在线下载对应模块

因此，当前步骤不再强制要求你先手工下载 `XPT`。

## 主要输出

`clean/` 中：

- `nhanes_hearing_self_merged_raw.csv`
- `nhanes_hearing_self_analysis.csv`
- `nhanes_audiometry_validation.csv`

`table/` 中：

- `nhanes_source_files.csv`
- `nhanes_variable_map.csv`
- `nhanes_self_sample_flow.csv`
- `nhanes_self_missing_summary.csv`
- `nhanes_audiometry_missing_summary.csv`

## 注意

- 若 `raw/` 中没有可识别的 `XPT` 文件，脚本会自动尝试使用 `nhanesA` 在线下载。
- 若本地文件不完整，脚本也会尝试回退到 `nhanesA` 下载模式。
- 若网络异常且本地也没有可用数据，脚本才会报错。
- 若部分模块缺失，脚本会尽量保留主分析数据，并将缺失变量留空。
- `NHANES` 各周期变量命名可能略有差异，脚本采用“候选变量名 + 文件名模式”的自动识别策略。
