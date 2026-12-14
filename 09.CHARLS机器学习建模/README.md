# 09.CHARLS机器学习建模

本步骤使用 CHARLS 数据建立老年听力损失机器学习预测模型，作为中国队列内部建模结果。

## 输入

- `05.派生指标构建/clean/hearing_derived_analysis.csv`

## 主要分析

- 筛选 CHARLS 样本并构建机器学习分析数据。
- 使用 `mlr3` 体系训练多个分类模型。
- 当前包含基线模型、正则化 Logistic、决策树、随机森林、XGBoost、LightGBM 和 CatBoost。
- 输出交叉验证、测试集性能、ROC 曲线、置换重要度和变量域重要度。
- 保存 CHARLS 最优模型对象，供后续外部验证和模型评价使用。

## 输出

- `clean/`：CHARLS 机器学习数据、训练/测试划分、测试集预测和 ROC 点。
- `table/`：模型性能、训练状态、变量字典、缺失情况、调参记录和置换重要度。
- `plot/`：AUC 对比、ROC 曲线、变量重要度图。
- `model/`：最优 `mlr3` learner 对象。

## 运行方式

```r
source("09.CHARLS机器学习建模/09_CHARLS机器学习建模.R", encoding = "UTF-8")
```

或：

```powershell
Rscript "09.CHARLS机器学习建模/09_CHARLS机器学习建模.R"
```

## 注意

- 本步骤计算时间相对较长，尤其是 LightGBM、CatBoost 和调参部分。
- 若底层包不可用，脚本会通过状态表记录失败原因。
- 后续第 `11`、`14`、`15` 步会读取本步骤输出。
