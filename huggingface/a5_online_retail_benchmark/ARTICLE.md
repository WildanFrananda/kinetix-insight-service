# Testing E-Commerce ML Pipelines on Real Human Behaviour: Pure-R Benchmarks on 1.06 Million Transactions (Online Retail II)

> **TL;DR:** Synthetic e-commerce simulators verify pipelines, but real human purchasing behaviour has heavy wholesale tails, exact bundle repetition, and non-stationary churn. We ran Kinetix's pure-R Track B methods (zero Python, zero `.rds`) on **1,061,846 real transactions** from the UCI **Online Retail II** dataset (`CC BY 4.0`) under strict point-in-time temporal splits (`wildanfranandaa/notebook890c15922c`, `9m 19s` on free Kaggle CPU). **Global LightGBM** decisively beat ETS and Seasonal Naive on demand forecasting (`-24.7%` WAPE) and beat the Recency Rule on 90-day churn (`0.7957` vs `0.7641` ROC-AUC), while **exact sparse Co-occurrence beat untuned Item2Vec** on bought-together recommendations (`45.53%` vs `35.00%` HitRate@10) — proving why every ML service needs an automated baseline promotion gate.

---

## 1. Why Benchmark on Real Human Data After Building a Simulator?

In the [Kinetix Insight Service](https://github.com/WildanFrananda/kinetix-insight-service) architecture, our Rust simulator (`kinetix-simulator`) generates deterministic Indonesian e-commerce data ([`WildanFrananda/kinetix-ecommerce-synthetic`](https://huggingface.co/datasets/WildanFrananda/kinetix-ecommerce-synthetic), `CC BY 4.0`). That synthetic dataset proves end-to-end training, promotion gates, and SPIFFE mTLS R serving — **but a model trained on simulator data mostly rediscovers the simulator's own distributions** (NHPP, Zipf, Hawkes).

Before trusting Track B methods for real merchants, we benchmarked the exact same pure-R feature and model code on **Online Retail II** (Chen, 2019 — UCI Machine Learning Repository, `CC BY 4.0`):

- **Archive SHA-256:** `572e36277c2390fbfde10664750731e0a86f55e33470d91919085f0408e67bfb`
- **Cleaned merchandise rows:** `1,061,846` (`2009-12-01` to `2011-12-09`)
- **Unique SKUs:** `5,120` · **Unique identified customers:** `5,879`
- **Strict zero-leakage rules:** every split is strictly chronological (train → validation → future holdout), non-merchandise accounting codes (`POST`, `DOT`, `M`, `BANK CHARGES`, etc.) are filtered out, and cancellations (`Invoice` starting with `C` or negative quantity) are excluded from future targets while remaining available as historical return-rate features before each cutoff.
- **Reproducible code:** [`training/a5_online_retail_benchmark/`](https://github.com/WildanFrananda/kinetix-insight-service/tree/development/training/a5_online_retail_benchmark) (pure R 4.6, zero Python, zero `.rds`).

---

## 2. Benchmark 1 — Demand Forecast (Real Human vs Track C Synthetic)

We evaluated the top `150` active SKUs using the exact shared point-in-time lag/rolling/calendar feature builder from `R/domain/demand_features.R` (`lag_1/7/14/28`, `roll_mean/sd/zero_rate/max`, `trend_7_vs_28`, calendar & price features):

- **Temporal split:** Train `<= 2011-05-09` · Validation `2011-05-10..2011-08-24` · **Held-out future test:** `2011-08-25..2011-12-09` (`16,050` SKU-day forecasts, including the Q4 holiday surge).

| Model | WAPE (lower better) | MAE | RMSE | Mean Pinball Loss (q10/q50/q90) | Coverage 80% |
| --- | ---: | ---: | ---: | ---: | ---: |
| **Global LightGBM Quantile (Pure R)** | **0.8094** | **37.30** | **649.22** | **14.5258** | **86.24%** |
| ETS Baseline (Pure R) | 1.0753 | 49.55 | 650.01 | 17.9899 | 89.91% |
| Seasonal Naive (7-day) | 1.1387 | 52.47 | 656.05 | 20.8205 | 87.91% |

- **Promotion Gate (`passes_b1_promotion_gate`):** **PASSED** (`-24.7%` WAPE and `-19.3%` pinball loss vs ETS; `-28.9%` WAPE and `-30.2%` pinball loss vs Seasonal Naive).

### Comparing Synthetic Track C vs Real Human Online Retail II

| Metric | Track C Synthetic (`kinetix-simulator`) | Real Human (`Online Retail II`) | Takeaway |
| --- | ---: | ---: | --- |
| Global LightGBM WAPE | `0.5362` | `0.8094` | Real retail has far noisier intermittent demand & unannounced wholesale spikes |
| WAPE Reduction vs ETS | `-52.1%` | `-24.7%` | Roughly half the synthetic gain survives on real human data — still a strong, decisive win |
| RMSE Behaviour | `1.03` | `649.22` | Rare 10,000+ unit wholesale orders dominate squared error across every model; quantile loss (`Pinball` / `WAPE`) is far more informative than RMSE for retail inventory |

---

## 3. Benchmark 2 — Similar Items & Bought-Together (When the Simple Baseline Wins!)

We split invoices chronologically at `2011-08-19` (`28,981` multi-item training baskets, `1,500` future holdout test baskets). For each future basket, the first half of items serves as the query seed and models must retrieve the remaining items in the top `10`:

| Model | Recall@10 | NDCG@10 | HitRate@10 |
| --- | ---: | ---: | ---: |
| **Exact Sparse Co-Occurrence (`Matrix::crossprod`)** | **0.1090** | **0.1268** | **45.53%** |
| Item2Vec (`word2vec` skip-gram, dim=32, window=5) | 0.0970 | 0.0966 | 35.00% |
| Global Popularity Baseline | 0.0428 | 0.0616 | 32.00% |

### Honest Engineering Lesson

**A simple exact baseline beat the neural embedding model across all three metrics** (`+12.4%` Recall@10, `+31.3%` NDCG@10, `+10.5 pts` HitRate@10). Why?

1. Real gift/wholesale baskets repeat exact SKU pairings (matching sets, colour variants, refill packs), which exact co-occurrence captures directly in `O(nnz)` time via `Matrix::crossprod`.
2. Invoice line order in Online Retail II is not a true browsing sequence; a `window = 5` skip-gram over arbitrary invoice order blurs strong pairs inside large 40+ item baskets.
3. Under Kinetix's **baseline-first promotion gate** (`INSIGHT-SERVICE.md` §3), **Co-occurrence stays in production** until a two-stage learned ranker (e.g., WRMF candidates + LightGBM LambdaRank using co-occurrence as a feature) empirically outperforms it. Publishing negative/mixed results is essential to honest ML engineering.

---

## 4. Benchmark 3 — 90-Day Customer Churn (Strict Point-in-Time RFM)

We constructed two strictly separated temporal cohorts (`train_cutoff = 2011-06-12` with `4,979` customers; `test_cutoff = 2011-09-10` with `5,283` held-out customers, `90`-day forward churn horizon, `56.65%` observed churn rate). All 10 RFM features (`recency_days`, `frequency_invoices`, `monetary_total`, `monetary_mean`, `distinct_skus`, `tenure_days`, `avg_gap_days`, `return_rate`, `recent_30d_orders`, `recent_90d_orders`) were computed strictly on transactions `<= cutoff_date`:

| Model | ROC-AUC | PR-AUC | Brier Score (lower better) |
| --- | ---: | ---: | ---: |
| **LightGBM Churn Classifier (Pure R)** | **0.7957** | **0.8141** | **0.1992** |
| Recency-Decay Rule Baseline | 0.7641 | 0.8017 | 0.2112 |

- **Result:** Point-in-time LightGBM beats the exponential Recency Rule across all three discrimination and calibration metrics (`+3.16 pts` ROC-AUC, `+1.24 pts` PR-AUC, `-5.7%` Brier score).
- **Survival Framing Note (`aorsf`):** In the initial benchmark script, modelling *churn* (`event = 1`) at a single fixed censoring boundary (`t = 90` days) placed all observed events at the maximum horizon time, collapsing survival concordance (`c_index = 0.50`, `aorsf ROC-AUC = 0.50`). In e-commerce, survival models (`aorsf`) must instead model **time-to-next-purchase** (`event = 1` on repeat order at `t < H`, right-censored `event = 0` at `t = H`), recovering `P(churn by H) = 1 - P(repeat by H)`. That framing fix has been committed to `run_a5_kaggle.R` for subsequent runs.

---

## 5. Practical Takeaways for Kinetix Gate G8

1. **Demand Forecast (Track B #1):** Ready — Global LightGBM quantile models beat both ETS and Seasonal Naive on both synthetic Track C and real 1.06M-row human retail data.
2. **Recommendations (Gate G8):** Do **not** blindly replace co-occurrence counts with raw Item2Vec; use sparse co-occurrence + WRMF as candidate generators and require any LambdaRank reranker to beat sparse co-occurrence on held-out future impressions.
3. **Churn (Gate G8):** Point-in-time RFM + LightGBM cleanly beats recency heuristics (`0.7957` ROC-AUC), and survival forests must model time-to-repeat-purchase rather than fixed-horizon churn.

---

## Attribution & Licences

- **Dataset:** Chen, D. (2019). *Online Retail II* [Dataset]. UCI Machine Learning Repository. Licensed under **CC BY 4.0**.
- **Code & Article:** [`WildanFrananda/kinetix-insight-service`](https://github.com/WildanFrananda/kinetix-insight-service) — **Apache-2.0**.
