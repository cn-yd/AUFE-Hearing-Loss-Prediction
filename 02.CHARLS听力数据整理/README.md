# 02.CHARLS听力数据整理

本目录用于整理 `CHARLS` 老年听力损失分析所需的中国样本数据，当前优先围绕 `2015` 波次开展。

## 目标

本步主要完成以下工作：

1. 识别并读取 `CHARLS harmonized` 文件
2. 识别并读取 `2015` 原始问卷文件中的听力变量
3. 可选识别并读取 `Blood 2015` 生物标志物文件
4. 合并生成 `>=60 岁` 的标准化分析数据
5. 导出样本流程、变量映射和缺失概况

## 建议放入 `raw/` 的文件

建议至少放入以下 2-3 个文件，文件名不必完全一致，脚本会先按文件名、再按变量名自动识别：

1. `harmonized CHARLS` 数据文件
2. `2015` 原始个体/健康/问卷数据文件
   需要至少包含 `DA038`、`DA039`
3. `Blood 2015` 生物标志物文件
   若暂时没有，脚本仍可运行，但生物标志物变量会保留为缺失

推荐格式：

- `.dta`
- `.sav`
- `.csv`
- `.tsv`

当前已验证可识别的文件名：

- `Harmonized Dataset.dta`
- `Health_Status_and_Functioning.dta`
- `Blood.dta`

当前 codebook PDF 已用本地 `fitz` 提取为 Markdown，便于搜索变量：

- `raw/Harmonized_Codebook.local.md`
- `raw/CHARLS_2015_Codebook.local.md`

说明：MinerU API 对整本 codebook 有页数限制，当前两个 PDF 均超过限制，因此这里使用本地文本抽取版 Markdown 作为变量检索材料。

## 当前脚本提取的核心变量

- 结局相关：
  - `DA039` 自评听力
  - `DA038` 助听器使用
- 人口学：
  - 性别、年龄、教育、婚姻
- 生活方式：
  - 吸烟、饮酒、体力活动、睡眠时长
- 慢病与健康：
  - 高血压史、糖尿病史、自评健康、抑郁评分、收缩压
- 体测：
  - 身高、体重、腰围、BMI、WHtR
- 生物标志物：
  - `HbA1c`、空腹血糖、甘油三酯、HDL、LDL、总胆固醇、肌酐、尿酸、胱抑素C、CRP

## 输出文件

脚本运行成功后，预计输出：

- `clean/charls_2015_merged_raw.csv`
- `clean/charls_2015_analysis.csv`
- `table/charls_2015_source_files.csv`
- `table/charls_2015_variable_map.csv`
- `table/charls_2015_sample_flow.csv`
- `table/charls_2015_missing_summary.csv`

## 运行方式

在项目根目录运行：

```r
source("02.CHARLS听力数据整理/02_CHARLS听力数据整理.R")
```

或进入本目录后运行：

```r
source("02_CHARLS听力数据整理.R")
```

## 注意

- 当前脚本优先支持 `2015` 波次。
- `hearing_loss_self_main` 定义为：`fair/poor = 1`
- `hearing_loss_self_strict` 定义为：`poor = 1`
- 如部分 CHARLS 变量名与你下载的数据版本不同，脚本会报出缺失变量或缺失文件的明确提示，后续可再针对实际文件名细调。
- 当前 `sleep_duration` 在现有三个文件中暂未找到可直接对齐 NHANES 的睡眠时长变量，输出中保留为缺失。
