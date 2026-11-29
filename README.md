# ChainGuard

[中文](#中文) · [English](#english)

## 中文

ChainGuard 是一个面向深圳和纽约的餐饮食品安全检查决策支持项目。它把公开检查数据、风险预测和工时约束排班接入同一个 R Shiny 应用。四个页面分别用于生成巡检计划、查看模型表现、探索检查数据和查询门店。

### 运行

在仓库根目录执行以下命令，或在 RStudio 打开 `app.R` 并点击 **Run App**。

```sh
Rscript setup.R
Rscript -e 'shiny::runApp(".")'
```

应用读取仓库内的 RData 快照。运行 `Rscript prep.R` 可从 `data/` 中的输入表重新构建快照。深圳日常检查表以 `.csv.gz` 保存，脚本直接读取压缩文件。

### 方法和结果

深圳模型预测日常检查是否发现重点不符合项，纽约模型预测周期初检是否超过 13 分。两城分别按时间切分数据，使用检查前的门店历史和地区背景，并在验证集上选模和校准。深圳最终使用 ExtraTrees，纽约使用 CatBoost 与 ExtraTrees 的加权集成。

| 城市 | 测试期 | ROC-AUC | AP | 风险排名前 10% 的命中率 | 36 小时逐日回放命中率 |
| --- | --- | ---: | ---: | ---: | ---: |
| 深圳 | 2026 年 1–10 月 | 0.934 | 0.656 | 49.05% | 52.23%（1,384 / 2,650） |
| 纽约 | 2025 年 | 0.652 | 0.555 | 66.41% | 55.34%（1,720 / 3,108） |

逐日回放按历史检查日分批。每次检查按 3 小时计，36 小时最多安排 12 家。每批按风险分数降序选取，可在等工时约束下最大化所选门店的风险分数之和。

### 复现

- [探索性分析](analysis/ChainGuard_EDA.Rmd) 从检查记录和纽约检查链重建描述性分析。运行 `Rscript -e 'rmarkdown::render("analysis/ChainGuard_EDA.Rmd")'`，使用 `rmarkdown` 和 Pandoc。
- [历史排班回放](analysis/replay.R) 从候选表和标签复算测试期及验证期结果。运行 `Rscript analysis/replay.R`。
- [数据目录](data/) 包含检查、地图、天气、纽约 311、风险分数和排班输入。[来源清单](data/01_fact_input/source_inventory_v2.csv)记录各来源的用途。

使用 Python 3.12 运行以下命令，可重建特征、训练各候选模型并生成风险分数。将城市参数改成 `new_york` 可重跑纽约。

```sh
python -m pip install -r prediction/requirements.txt
python prediction/features.py --city shenzhen
python prediction/train.py --city shenzhen
python prediction/score.py --city shenzhen
```

## English

ChainGuard is a decision support system for restaurant food safety inspections in Shenzhen and New York City. It brings public inspection data, risk scoring, and labor-constrained scheduling into one R Shiny app. Its four views cover planning, model performance, exploratory analysis, and store lookup.

### Run the app

Run these commands from the repository root, or open `app.R` in RStudio and click **Run App**.

```sh
Rscript setup.R
Rscript -e 'shiny::runApp(".")'
```

The app opens with the included RData snapshots. Use `Rscript prep.R` to rebuild them from the input tables in `data/`. The scripts read the compressed Shenzhen routine inspection CSV directly.

### Methods and results

The Shenzhen model predicts a key-item finding in a routine inspection. The New York model predicts a score above 13 in a cycle initial inspection. Each city uses a chronological split, lagged inspection history and local context, and validation-set model selection and calibration. The final models are ExtraTrees for Shenzhen and a weighted CatBoost–ExtraTrees ensemble for New York.

| City | Test period | ROC-AUC | AP | Top-10% hit rate | 36-hour daily replay hit rate |
| --- | --- | ---: | ---: | ---: | ---: |
| Shenzhen | Jan–Oct 2026 | 0.934 | 0.656 | 49.05% | 52.23% (1,384 / 2,650) |
| New York | 2025 | 0.652 | 0.555 | 66.41% | 55.34% (1,720 / 3,108) |

The replay uses each historical inspection date as a batch. At three hours per visit, a 36-hour budget allows up to 12 visits. With equal visit durations, picking the highest-scored stores maximizes the sum of predicted risks under that budget.

### Reproduce the analysis

- [Exploratory analysis](analysis/ChainGuard_EDA.Rmd) recreates summaries from inspection records and New York inspection sequences. Run `Rscript -e 'rmarkdown::render("analysis/ChainGuard_EDA.Rmd")'` with `rmarkdown` and Pandoc.
- [Historical scheduling replay](analysis/replay.R) reproduces the validation and test summaries from the candidate and outcome tables. Run `Rscript analysis/replay.R`.
- [Data](data/) contains inspection, geographic, weather, NYC 311, scoring, and scheduling inputs. The [source inventory](data/01_fact_input/source_inventory_v2.csv) describes their roles.

Use Python 3.12 to rebuild features, train the candidate models, and export store scores. Replace `shenzhen` with `new_york` to run the New York pipeline.

```sh
python -m pip install -r prediction/requirements.txt
python prediction/features.py --city shenzhen
python prediction/train.py --city shenzhen
python prediction/score.py --city shenzhen
```
