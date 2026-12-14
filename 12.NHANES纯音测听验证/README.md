# 12.NHANES纯音测听验证

本步骤利用 NHANES 纯音测听数据验证自评听力损失模型，并建立基于客观听力结局的 NHANES 模型。

## 输入

- `05.派生指标构建/clean/nhanes_audiometry_derived_validation.csv`
- `10.NHANES机器学习建模/clean/nhanes_ml_analysis_dataset.csv`
- `10.NHANES机器学习建模/model/nhanes_best_mlr3_learner.rds`

## 主要分析

- 构建 NHANES 纯音测听验证样本。
- 比较自评听力损失与纯音测听结局的对应关系。
- 将自评结局训练出的 NHANES 最优模型应用到纯音测听样本。
- 分别以 `PTA4 > 20 dB` 和 `PTA4 > 35 dB` 作为客观结局训练模型。
- 输出客观结局模型性能和 ROC 曲线。

## 输出

- `clean/`：纯音测听不同结局的建模数据、验证预测和 ROC 点。
- `table/`：样本流程、客观结局模型性能、自评模型外推到测听样本的性能和方法说明。
- `plot/`：自评模型对测听样本的验证图、客观结局模型 AUC 和 ROC 图。
- `model/`：PTA20 和 PTA35 最优模型对象。

## 运行方式

```r
source("12.NHANES纯音测听验证/12_NHANES纯音测听验证.R", encoding = "UTF-8")
```

或：

```powershell
Rscript "12.NHANES纯音测听验证/12_NHANES纯音测听验证.R"
```

## 注意

- 这是处理自评结局噪声的重要验证步骤。
- NHANES 纯音测听样本量和调查周期有限，解释时应说明样本来源限制。
