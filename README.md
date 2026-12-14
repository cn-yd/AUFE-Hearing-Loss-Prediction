# 老年听力损失疾病负担、中美风险因素差异与机器学习预测研究

> **课程信息**：2026 年安徽财经大学（AUFE）研究生春季课程《统计预测与决策》项目

本项目围绕**老年听力损失（Hearing Loss）**开展多维度流行病学与机器学习预测研究，整合了全球疾病负担数据库（**GBD**）、中国健康与养老追踪调查（**CHARLS**）与美国国家健康与营养调查（**NHANES**）三大队列/数据库资源，并配套开发了基于 `R Plumber` 的交互式风险预测 Web 应用。

> 本仓库公开了研究全流程（`01`–`19`）的 **R 分析脚本**、**各模块说明文档（`README.md`）**、**全局绘图样式配置（`00_plot_style.R`）** 以及 **Web 预测应用源码（`webapp/`）**。因数据使用协议与版权要求，原始数据、清洗后的数据集及模型权重文件未包含在本仓库中。

---

## 目录结构

### 一、数据分析与建模流程（01–19）

| 模块目录 | 脚本文件 | 说明文档 | 主要内容 |
|---|---|---|---|
| `01.GBD负担下载与整理/` | `01_GBD听力损失负担整理.R` | [README](01.GBD负担下载与整理/README.md) | GBD 听力损失患病率、YLDs、年龄标化趋势与 EAPC 分析 |
| `02.CHARLS听力数据整理/` | `02_CHARLS听力数据整理.R` | [README](02.CHARLS听力数据整理/README.md) | CHARLS 2015 波次听力结局、人口学与血检指标整理 |
| `03.NHANES听力数据整理/` | `03_NHANES听力数据整理.R` | [README](03.NHANES听力数据整理/README.md) | NHANES 听力自报与纯音测听（PTA）及协变量整理 |
| `04.结局与协变量协调/` | `04_结局与协变量协调.R` | [README](04.结局与协变量协调/README.md) | 中美双队列结局定义与协变量口径统一协调 |
| `05.派生指标构建/` | `05_派生指标构建.R` | [README](05.派生指标构建/README.md) | 构建 TyG、VAI、eGFR、WHtR 等代谢与体脂派生指标 |
| `06.加权描述性分析/` | `06_加权描述性分析.R` | [README](06.加权描述性分析/README.md) | 考虑复杂抽样权重的基线特征与患病率描述性分析 |
| `07.WHtR非线性分析/` | — | [README](07.WHtR非线性分析/README.md) | 历史路径兼容占位目录（已归档） |
| `08.中美交互模型/` | `08_中美交互模型.R` | [README](08.中美交互模型/README.md) | 中美队列交互作用模型与风险因素异质性检验 |
| `09.CHARLS机器学习建模/` | `09_CHARLS机器学习建模.R` | [README](09.CHARLS机器学习建模/README.md) | 基于 `mlr3` 框架的 CHARLS 队列机器学习建模与调优 |
| `10.NHANES机器学习建模/` | `10_NHANES机器学习建模.R` | [README](10.NHANES机器学习建模/README.md) | 基于 `mlr3` 框架的 NHANES 队列机器学习建模与调优 |
| `11.跨队列外部验证/` | `11_跨队列外部验证.R` | [README](11.跨队列外部验证/README.md) | CHARLS 与 NHANES 模型双向跨队列外部验证与再校准 |
| `12.NHANES纯音测听验证/` | `12_NHANES纯音测听验证.R` | [README](12.NHANES纯音测听验证/README.md) | 使用 NHANES 客观纯音测听（PTA）结局进行外部验证 |
| `13.敏感性分析/` | `13_敏感性分析.R` | [README](13.敏感性分析/README.md) | 严格结局定义下的机器学习敏感性分析 |
| `14.模型评价与校准优化/` | `14_模型评价与校准优化.R` | [README](14.模型评价与校准优化/README.md) | 校准曲线、临床决策曲线（DCA）与 Bootstrap AUC 置信区间 |
| `15.亚组性能与结局误差分析/` | `15_亚组性能与结局误差分析.R` | [README](15.亚组性能与结局误差分析/README.md) | 分层亚组模型性能评估与预测误差特征分析 |
| `16.跨队列可迁移性与人群差异分析/` | `16_跨队列可迁移性与人群差异分析.R` | [README](16.跨队列可迁移性与人群差异分析/README.md) | 跨人群可迁移性评估与风险因素分布差异分析 |
| `17.变量域增量建模与迁移稳健性消融/` | `17_变量域增量建模与迁移稳健性消融.R` | [README](17.变量域增量建模与迁移稳健性消融/README.md) | 不同变量域增量纳入与特征消融对跨队列迁移性能的影响 |
| `18.传统流行病学基准模型/` | `18_传统流行病学基准模型.R` | [README](18.传统流行病学基准模型/README.md) | 传统 Logistic 回归基准模型（OR）与 ML 特征重要性一致性对比 |
| `19.缺失值敏感性分析/` | `19_缺失值敏感性分析.R` | [README](19.缺失值敏感性分析/README.md) | 多种缺失值处理策略对模型判别与校准性能的敏感性对比 |

### 二、全局配置与 Web 应用

- `00_plot_style.R`：全局 `ggplot2` 配色方案与主题样式设置。
- `webapp/`：老年听力损失风险预测 Web 应用源码（详见 [webapp/README.md](webapp/README.md)）：
  - `webapp/index.html`：交互式前端界面（支持切换 NHANES / CHARLS 模型、风险概率计算与个体 SHAP 解释展示）。
  - `webapp/backend/plumber.R`：基于 R `plumber` 的后端预测 API（默认端口 `8000`，提供 `/predict`、`/health` 接口）。
  - `webapp/start.bat`：Windows 一键启动脚本。

---

## 环境要求

- **R**：建议 R 4.0 及以上版本
- **核心 R 包**：
  - 数据处理与可视化：`data.table`、`dplyr`、`tidyr`、`ggplot2`、`survey`
  - 机器学习与解释：`mlr3`、`mlr3learners`、`mlr3pipelines`、`mlr3tuning`、`fastshap`
  - Web 服务：`plumber`、`jsonlite`

---

## 数据声明与复现说明

1. **原始数据获取**：
   - **GBD 2021**：可从 [IHME GBD Results Tool](https://vizhub.healthdata.org/gbd-results/) 公开下载。
   - **CHARLS**：需向 [北京大学 CHARLS 项目组](https://charls.pku.edu.cn/) 申请注册并下载数据。
   - **NHANES**：可从 [CDC NHANES 官网](https://www.cdc.gov/nchs/nhanes/) 公开下载。
2. **脚本运行**：
   - 将对应原始数据放入各模块目录的 `raw/` 子目录后，按 `01` → `19` 顺序在项目根目录运行对应 `.R` 脚本即可复现中间数据集、统计表格与可视化图表。
3. **Web 应用启动**：
   - 需先运行 `09`、`10` 模块生成训练好的模型文件（`.rds`）并放置于 `webapp/models/`，随后运行 `webapp/start.bat` 启动后端 API 并在浏览器打开 `webapp/index.html`。

---

## 免责声明

本项目代码与 Web 工具仅用于学术研究与统计建模方法展示，不构成任何临床诊断或医疗建议。
