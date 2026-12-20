---
pretty_name: Kinetix Indonesian E-Commerce Synthetic Dataset
language:
  - id
  - en
license: cc-by-4.0
task_categories:
  - tabular-classification
  - time-series-forecasting
tags:
  - synthetic
  - ecommerce
  - indonesia
  - fraud-detection
  - demand-forecasting
  - kinetix
configs:
  - config_name: daily_sku_demand
    default: true
    data_files:
      - split: train
        path: daily_sku_demand.parquet
  - config_name: orders
    data_files:
      - split: train
        path: orders.parquet
  - config_name: fraud_labels
    data_files:
      - split: train
        path: fraud_labels.parquet
  - config_name: sessions
    data_files:
      - split: train
        path: sessions.parquet
  - config_name: order_items
    data_files:
      - split: train
        path: order_items.parquet
  - config_name: payments
    data_files:
      - split: train
        path: payments.parquet
  - config_name: deliveries
    data_files:
      - split: train
        path: deliveries.parquet
  - config_name: reviews
    data_files:
      - split: train
        path: reviews.parquet
  - config_name: products
    data_files:
      - split: train
        path: products.parquet
  - config_name: merchants
    data_files:
      - split: train
        path: merchants.parquet
  - config_name: users
    data_files:
      - split: train
        path: users.parquet
---

# Kinetix Indonesian E-Commerce Synthetic Dataset

> **100% Synthetic Data Notice:** Every user, merchant, order, payment, courier delivery, review, and fraud ring in this dataset is generated deterministically by the open-source Rust simulator `kinetix-simulator` (Apache-2.0). Zero real user or production records exist here.

## Provenance

- **Generator:** `kinetix-simulator` v0.1.0
- **Deterministic Seed:** `20261216`
- **Simulated Horizon:** `2026-01-01` (365 days)
- **Currency:** `IDR`
- **Licence:** CC BY 4.0

## Stochastic Structure

- **Arrivals:** Non-homogeneous Poisson process with WIB/WITA/WIT diurnal curves, weekly seasonality, Indonesian Payday (`25th–2nd`), Twin-Date promos, Harbolnas (`11.11` & `12.12`), Ramadan ramp, and Lebaran drop.
- **Catalogue & Buyers:** 12 canonical Kinetix categories, Zipf SKU popularity, Latent Dirichlet buyer affinities, Logit price elasticity, Lognormal basket values, and Hawkes flash-sale bursts.
- **Fulfilment & Reviews:** 16 Indonesian cities with wet-season monsoon and rush-hour congestion delay factors, Gaussian GPS telemetry noise, and Ordinal Logit 1–5 star ratings.
- **Ground-Truth Fraud Rings:** Five labelled attack patterns (`account_takeover`, `promo_voucher_abuse`, `fake_order_brushing`, `velocity_card_testing`, `merchant_buyer_courier_collusion`).

## Table Row Counts

| Table | Rows |
| --- | ---: |
| `daily_sku_demand.parquet` | 219000 |
| `deliveries.parquet` | 44203 |
| `fraud_labels.parquet` | 45767 |
| `merchants.parquet` | 120 |
| `order_items.parquet` | 45767 |
| `orders.parquet` | 45767 |
| `payments.parquet` | 45767 |
| `products.parquet` | 600 |
| `reviews.parquet` | 15454 |
| `sessions.parquet` | 210646 |
| `users.parquet` | 4000 |

## Injected Ground-Truth Fraud Breakdown

Total labelled fraud orders: **2053** (4.49% of orders).

| Fraud Type | Orders |
| --- | ---: |
| `account_takeover` | 373 |
| `fake_order_brushing` | 456 |
| `merchant_buyer_courier_collusion` | 248 |
| `promo_voucher_abuse` | 661 |
| `velocity_card_testing` | 315 |

## Limitations and Intended Use

- Intended for ML pipeline verification, demand-forecasting benchmarks, fraud-ring feature engineering, and academic reproducibility.
- Must **not** be treated as evidence of real human consumer behaviour without validation on real datasets.
