# A5 — Real Shopping Behaviour Benchmark (Online Retail II)

Reproducible pure-R benchmark evaluating Kinetix Track B methods on **~1.07M real human e-commerce transactions** from the UCI **Online Retail II** dataset (`CC BY 4.0`, 2009–2011) with strict point-in-time temporal splits (`zero .rds`).

## Benchmarks Covered

1. **Demand Forecast**: Global LightGBM quantile (`q10`/`q50`/`q90`, sharing `R/domain/demand_features.R` with Track B #1) vs pure-R **ETS** and **Seasonal Naive (7-day)** baselines (`WAPE`, `MAE`, `RMSE`, `mean_pinball_loss`, `coverage_80`).
2. **Similar Items / Bought-Together**: **Item2Vec** (`word2vec` skip-gram over invoice SKU sequences) vs **Co-occurrence Counts** and **Popularity** baselines on future holdout baskets (`Recall@10`, `NDCG@10`, `HitRate@10`).
3. **Customer Churn / Repeat Purchase**: **LightGBM** and **Accelerated Oblique Random Survival Forests (`aorsf`)** with strict point-in-time RFM features (`R/domain/benchmark_evaluators.R`) vs **Recency Rule** baseline (`ROC-AUC`, `PR-AUC`, `Brier Score`, `C-Index`).

## Running on Kaggle CPU (D9)

Create a new Kaggle Notebook (Accelerator: **None / CPU**, Internet: **ON**) and run a single `%%bash` cell:

```bash
%%bash
set -euo pipefail
rm -rf /kaggle/working/kinetix-insight-service
git clone --depth 1 --branch development https://github.com/WildanFrananda/kinetix-insight-service.git /kaggle/working/kinetix-insight-service
bash /kaggle/working/kinetix-insight-service/training/a5_online_retail_benchmark/kaggle_run.sh
```

Outputs exported to `/kaggle/working/a5_benchmark_export.tar.gz`:
- `a5_benchmark_results.json` (full measured metrics across all 3 tasks)
- `ARTICLE.md` (draft Hugging Face Community Article populated with measured tables)
- `LICENSES/` (saved UCI page & SHA-256 of `online_retail_ii.zip`)
