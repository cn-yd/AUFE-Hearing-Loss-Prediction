# 01.GBD负担下载与整理

本目录用于完成老年听力损失的 GBD 宏观疾病负担整理。

当前设计为：

1. 从 `GBD Results Tool` 手动下载官方 CSV
2. 将原始文件放入 `raw/`
3. 运行 `01_GBD听力损失负担整理.R`
4. 在本目录下生成清洗结果、表格和趋势图

## 研究对象

- 疾病：`Age-related and other hearing loss`
- 地区：`Global`、`China`、`United States`
- 年份：`1990-2021`
- 指标优先：
  - `Prevalence`
  - `YLDs (Years Lived with Disability)`
- 结果口径优先：
  - `Age-standardized rate`
  - 2021 年年龄分层率

## 建议下载方式

在官方 `GBD Results Tool` 中，建议至少下载以下几类 CSV：

1. `Prevalence`，`Rate`，`Age-standardized`
2. `YLDs (Years Lived with Disability)`，`Rate`，`Age-standardized`
3. `Prevalence`，`Rate`，2021 年各年龄组

如需做性别分层，下载时保留：

- `Both`
- `Male`
- `Female`

## 目录说明

- `raw/`
  - 存放从 GBD 官方下载的原始 CSV 或 ZIP
- `clean/`
  - 存放清洗后的标准化数据
- `table/`
  - 存放整理后的汇总表
- `plot/`
  - 存放趋势图

## 运行方式

在 R 中从项目根目录运行：

```r
source("01.GBD负担下载与整理/01_GBD听力损失负担整理.R")
```

或进入脚本目录后运行：

```r
source("01_GBD听力损失负担整理.R")
```

## 当前输出设计

脚本运行成功后，预计生成：

- `clean/gbd_hearing_master.csv`
- `clean/gbd_hearing_asr.csv`
- `clean/gbd_hearing_age_2021.csv`
- `table/gbd_hearing_asr_change_1990_2021.csv`
- `table/gbd_hearing_asr_eapc_1990_2021.csv`
- `table/gbd_hearing_asr_2021_compare.csv`
- `table/gbd_hearing_age_2021_compare.csv`
- `plot/gbd_prevalence_asr_trend.png`
- `plot/gbd_ylds_asr_trend.png`
- `plot/gbd_prevalence_age_pattern_2021.png`
- `plot/gbd_asr_pct_change_1990_2021.png`
- `plot/gbd_asr_eapc_1990_2021.png`

## 注意

- 本脚本默认不负责自动登录或自动下载 GBD 数据。
- 若 GBD 导出字段名存在轻微差异，脚本会尝试自动标准化。
- 如果下载的是 ZIP，脚本会自动解压并读取其中的 CSV。
- 当前 `raw/` 第一层已整理为规范命名的 CSV，原始下载 ZIP 保留在 `raw/archive/`。
- 当前年龄标化趋势数据已包含 `Both`、`Male`、`Female`；2021 年年龄分层患病率目前仅包含 `Both`。
