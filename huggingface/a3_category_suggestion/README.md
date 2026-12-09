---
language:
- en
- id
license: cc-by-4.0
library_name: lightgbm
pipeline_tag: text-classification
tags:
- ecommerce
- category-classification
- lightgbm
- r
- no-rds
---

# Kinetix Product Category Suggestion (`WildanFrananda/kinetix-category-suggest-lgb`)

A compact (`3.0 MB`) 12-class multiclass LightGBM text classifier trained in pure R on the **Amazon Berkeley Objects (ABO)** catalogue (`CC BY 4.0`) to suggest top-k canonical Kinetix storefront categories from product title, description, quantity cues, and optional dimensions.

Canonical 12-class taxonomy: `apparel`, `footwear`, `accessories`, `electronics`, `home-furniture`, `kitchen-dining`, `grocery-beverages`, `beauty-personal-care`, `bags-luggage`, `sports-outdoors`, `books-stationery`, `toys-baby`.

- **Training & serving code:** [`WildanFrananda/kinetix-insight-service`](https://github.com/WildanFrananda/kinetix-insight-service)
- **Source dataset:** [Amazon Berkeley Objects (ABO)](https://amazon-berkeley-objects.s3.amazonaws.com/index.html) (`archives/abo-listings.tar`, CC BY 4.0)

## Artefact Format (Zero `.rds`)

No R `.rds` serialization files are published or loaded (avoiding R deserialization risks such as `CVE-2024-27322`):

- `category_lgb.txt` (`3.0 MB`): Native LightGBM text booster (`objective = "multiclass", num_class = 12`).
- `manifest.json`: Model metadata, exact `12` dense features, `8,192` FNV-1a hashed text buckets, class ID ↔ slug/name table, R version (`4.6.1`), and UTC training timestamp (`2026-12-08T04:04:41Z`).
- `eval_report.json`: Complete machine-readable evaluation report comparing LightGBM against the keyword baseline.
- `LICENSES/`: Archived ABO bucket index and `ABO-LICENSE-CC-BY-4.0.txt`.

## Evaluation

Trained on `122,139` mapped ABO listings (`7,909` validation, `3,666` held-out test) with strict **brand + title-prefix group splitting** to prevent near-duplicate SKU leakage across splits.

| Model | Test Samples | Top-1 Accuracy | Top-3 Accuracy | Macro F1 |
| --- | ---: | ---: | ---: | ---: |
| Keyword Rule Baseline | 3,666 | 48.25% | 76.98% | 0.4154 |
| **LightGBM Multiclass (`category_lgb.txt`)** | **3,666** | **91.08%** | **95.23%** | **0.5175** |

### Per-Class F1 on Held-Out ABO Test (`3,666` Listings)

| Category Slug | Support | Baseline F1 | LightGBM F1 |
| --- | ---: | ---: | ---: |
| `footwear` | 1,731 | 0.6805 | **0.9914** |
| `accessories` | 582 | 0.7670 | **0.9826** |
| `home-furniture` | 621 | 0.5532 | **0.8904** |
| `grocery-beverages` | 316 | 0.3709 | **0.8390** |
| `beauty-personal-care` | 199 | 0.3175 | **0.7034** |
| `bags-luggage` | 43 | 0.6747 | 0.5079 |
| `electronics` | 14 | 0.2353 | **0.3750** |
| `kitchen-dining` | 7 | 0.0667 | **0.3333** |
| `books-stationery` | 9 | 0.1053 | **0.2000** |
| `sports-outdoors` | 15 | 0.6667 | 0.1818 |
| `toys-baby` | 35 | 0.4583 | 0.1176 |
| `apparel` | 94 | 0.0891 | 0.0870 |

## Usage in Pure R

```r
mcat <- lightgbm::lgb.load("category_lgb.txt")
x <- build_product_sparse_matrix(
  titles = "Nike Air Running Shoes Men Size 42",
  descriptions = "lightweight athletic sneaker",
  category_slugs = "",
  length_mm = 0.0,
  width_mm = 0.0,
  height_mm = 0.0,
  n_buckets = 8192L,
  include_category = FALSE
)
probs <- stats::predict(mcat, x)
```

Shared pure-R feature and taxonomy code lives in [`R/domain/kinetix_categories.R`](https://github.com/WildanFrananda/kinetix-insight-service/blob/development/R/domain/kinetix_categories.R) and [`R/domain/product_text_features.R`](https://github.com/WildanFrananda/kinetix-insight-service/blob/development/R/domain/product_text_features.R).

## Intended Use and Honest Limitations

- **Intended use:** Assistive top-3 category suggestions in merchant product creation forms where the merchant confirms or overrides the chosen category.
- **Never auto-assign silently:** Always keep human-in-the-loop confirmation.
- **Known limitations:**
  - **Strong ABO class imbalance:** ABO is heavily concentrated in `footwear`, `accessories`, `home-furniture`, `grocery-beverages`, and `beauty-personal-care`, whereas `electronics`, `kitchen-dining`, `books-stationery`, `sports-outdoors`, `toys-baby`, and non-private-label `apparel` have low held-out support under brand-grouped splitting and consequently lower recall.
  - **English-dominant training text:** Indonesian product titles without international brand/product tokens can misclassify into dominant ABO classes until v2 fine-tuning on real Indonesian merchant catalog data.

## Licence and Attribution

Licensed under **CC BY 4.0**. Trained on [Amazon Berkeley Objects (ABO)](https://amazon-berkeley-objects.s3.amazonaws.com/index.html) (`CC BY 4.0`, copyright Amazon).
