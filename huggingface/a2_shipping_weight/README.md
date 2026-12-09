---
language:
- en
- id
license: cc-by-4.0
library_name: lightgbm
pipeline_tag: tabular-regression
tags:
- ecommerce
- shipping-weight
- quantile-regression
- lightgbm
- r
- no-rds
---

# Kinetix Shipping-Weight Quantile Estimator (`WildanFrananda/kinetix-shipping-weight-lgb`)

A compact (`~4.8 MB` total across three native LightGBM text models) quantile-regression ensemble (`q10`, `q50`, `q90`) trained in pure R on the **Amazon Berkeley Objects (ABO)** catalogue (`CC BY 4.0`) to estimate e-commerce parcel shipping weight in grams (`lower_grams`, `median_grams`, `upper_grams`) from product title, description, optional dimensions, and category.

- **Training & serving code:** [`WildanFrananda/kinetix-insight-service`](https://github.com/WildanFrananda/kinetix-insight-service)
- **Source dataset:** [Amazon Berkeley Objects (ABO)](https://amazon-berkeley-objects.s3.amazonaws.com/index.html) (`archives/abo-listings.tar`, CC BY 4.0)
- **Cross-lingual evaluation set:** [Open Food Facts Indonesia](https://world.openfoodfacts.org) (ODbL 1.0, evaluation only — zero Indonesian rows used in training)

## Artefact Format (Zero `.rds`)

No R `.rds` serialization files are published or loaded (avoiding R deserialization risks such as `CVE-2024-27322`):

- `weight_q10.txt` (`1.7 MB`): Native LightGBM text booster trained with `objective = "quantile", alpha = 0.10` on `log1p(weight_grams)`.
- `weight_q50.txt` (`1.9 MB`): Native LightGBM text booster trained with `objective = "quantile", alpha = 0.50` on `log1p(weight_grams)`.
- `weight_q90.txt` (`1.2 MB`): Native LightGBM text booster trained with `objective = "quantile", alpha = 0.90` on `log1p(weight_grams)`.
- `category_weight_baseline.json`: Per-category empirical quantile baseline used for promotion-gate comparison.
- `manifest.json`: Model metadata, exact `12` dense features, `4,096` FNV-1a hashed text buckets, R version (`4.6.1`), and UTC training timestamp (`2026-12-08T04:04:41Z`).
- `eval_report.json`: Complete machine-readable evaluation report on both ABO test and Open Food Facts Indonesia.
- `LICENSES/`: Archived ABO bucket index, `ABO-LICENSE-CC-BY-4.0.txt`, and `OFF-ODbL-1.0.html`.

## Evaluation

Trained on `93,437` ABO listings (`2,584` validation, `1,067` held-out test) with strict **brand + title-prefix group splitting** to prevent near-duplicate SKU leakage across splits. Targets are evaluated in `log1p(grams)` (pinball loss and MAE) and raw grams (median absolute percentage error and 80% interval coverage).

### 1. Held-Out ABO Test (`1,067` Listings)

| Model | Mean Pinball Loss | Pinball q10 | Pinball q50 | Pinball q90 | MAE (`log1p`) | Median APE | 80% Coverage |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| Category Quantile Baseline | 0.3926 | 0.3315 | 0.6360 | 0.2103 | 1.2720 | 79.02% | 81.72% |
| **LightGBM Quantile (`q10/q50/q90`)** | **0.1824** | **0.1448** | **0.2573** | **0.1450** | **0.5146** | **35.58%** | **69.26%** |

### 2. Zero-Shot Cross-Lingual Evaluation: Open Food Facts Indonesia (`443` Products)

Zero Indonesian listings were used during training; transfer relies on language-agnostic unit/pack cues (`g`, `kg`, `ml`, `l`, `6x250ml`, `isi 5`, etc.) plus character 4-grams.

| Model / Input | Mean Pinball Loss | MAE (`log1p`) | Median APE | 80% Coverage |
| --- | ---: | ---: | ---: | ---: |
| Category Quantile Baseline | 0.3842 | 1.2484 | 150.00% | 80.14% |
| LightGBM (Indonesian title only, no quantity string) | 0.3308 | 1.1197 | 99.96% | 68.85% |
| **LightGBM (Indonesian title + quantity text)** | **0.1753** | **0.5454** | **33.34%** | **70.20%** |

## Usage in Pure R

```r
m10 <- lightgbm::lgb.load("weight_q10.txt")
m50 <- lightgbm::lgb.load("weight_q50.txt")
m90 <- lightgbm::lgb.load("weight_q90.txt")

x <- build_product_sparse_matrix(
  titles = "Indomie Goreng Original 5x85g",
  descriptions = "mie instan goreng",
  category_slugs = "grocery-beverages",
  length_mm = 0.0,
  width_mm = 0.0,
  height_mm = 0.0,
  n_buckets = 4096L,
  include_category = TRUE
)
pred <- predict_weight_quantiles(m10, m50, m90, x)
```

Shared pure-R feature code lives in [`R/domain/product_text_features.R`](https://github.com/WildanFrananda/kinetix-insight-service/blob/development/R/domain/product_text_features.R).

## Intended Use and Honest Limitations

- **Intended use:** Assistive shipping-weight estimation when onboarding new merchant products and shadow anomaly checks against courier weight declarations.
- **Do not overwrite merchant-verified shipping weights silently:** Present `median_grams` and `[lower_grams, upper_grams]` as editable suggestions.
- **Known limitations:**
  - **Under-coverage (`69.26%` ABO / `70.20%` OFF vs nominal `80%`):** Raw quantile LightGBM trees are slightly narrow out-of-sample; conformal calibration on real merchant weigh-ins is planned for v2.
  - **Dimension sensitivity for bulky goods:** Without box dimensions (`length_mm`, `width_mm`, `height_mm`) or explicit weight cues, heavy furniture/appliances can be underestimated.
  - **English-heavy training vocabulary:** Indonesian titles without explicit unit/quantity text degrade toward category priors (`median_ape = 99.96%` vs `33.34%` when quantity text is present).

## Licence and Attribution

Licensed under **CC BY 4.0**. Trained on [Amazon Berkeley Objects (ABO)](https://amazon-berkeley-objects.s3.amazonaws.com/index.html) (`CC BY 4.0`, copyright Amazon). Cross-lingual evaluation uses [Open Food Facts](https://world.openfoodfacts.org) (`ODbL 1.0`, evaluation only; no Open Food Facts data was used in training).
