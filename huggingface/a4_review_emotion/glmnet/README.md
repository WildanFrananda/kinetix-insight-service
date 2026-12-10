---
language:
- id
license: cc-by-4.0
pipeline_tag: text-classification
tags:
- ecommerce
- indonesian
- emotion-classification
- glmnet
- tfidf
- r
- json
- no-rds
---

# Indonesian E-Commerce Review Emotion — Pure-R TF-IDF `glmnet` JSON (`WildanFrananda/indonesian-review-emotion-glmnet`)

A lightweight (`649 KB`), zero-dependency-at-inference 5-class Indonesian product-review emotion classifier (`anger`, `fear`, `happy`, `love`, `sadness`) trained in pure R (`glmnet` L2-regularized multinomial logistic regression over word 1–2 grams and character 3–5 grams) on the **PRDECT-ID** Tokopedia review dataset (`CC BY 4.0`).

- **Training & serving code:** [`WildanFrananda/kinetix-insight-service`](https://github.com/WildanFrananda/kinetix-insight-service) (pinned commit `2c6382d58e282043e89dea4c884ba761e7d00056`)
- **Higher-accuracy GPU neural companion:** [`WildanFrananda/indonesian-review-emotion-indobert`](https://huggingface.co/WildanFrananda/indonesian-review-emotion-indobert) (Pure-R `torch` IndoBERT, `macro_f1 = 0.6845`, `475 MB` `safetensors`)
- **Source dataset:** [PRDECT-ID](https://data.mendeley.com/datasets/574v66hf2v/1) (Sutoyo et al., 2022, *Data in Brief*, DOI `10.1016/j.dib.2022.108554`, CC BY 4.0)

## Artefact Format (Zero `.rds`, Pure JSON)

No R `.rds` serialization files are published or loaded (avoiding `CVE-2024-27322`). Inference requires only base R + `jsonlite` (`~1 ms` per review, `<5 MB` RAM):

- `glmnet_emotion.json` (`649 KB`): Exact `12,000`-term vocabulary, smoothed IDF vector, 5 class intercepts, and linear weights (`format: "glmnet_linear_json"`).
- `manifest.json`: Model metadata, class ordering, R version (`4.6.2`), and UTC timestamp (`2026-12-10T01:00:04Z`).
- `eval_report.json`: Complete validation and held-out test comparison against the pure-R `torch` IndoBERT model on identical splits.
- `LICENSES/ATTRIBUTION.txt`: PRDECT-ID citation and CC BY 4.0 attribution.

## Evaluation on Held-Out PRDECT-ID Test (`791` Deduplicated Reviews)

The `5,400` raw PRDECT-ID reviews were deduplicated on normalized review text (`5,274` unique reviews) before stratified splitting (`3,692` train / `791` validation / `791` test).

| Model | Artefact Size | Test Accuracy | Test Macro F1 |
| --- | ---: | ---: | ---: |
| **TF-IDF + `glmnet` JSON (`glmnet_emotion.json`)** | **649 KB** | **63.08%** | **0.5755** |
| Pure-R `torch` IndoBERT (`model.safetensors`) | 475 MB | 71.18% | 0.6845 |

### Per-Emotion F1 (Held-Out Test)

| Emotion | Sentiment Mapping | Support | Precision | Recall | F1 |
| --- | --- | ---: | ---: | ---: | ---: |
| `anger` | `negative` | 101 | 0.5738 | 0.3465 | 0.4321 |
| `fear` | `negative` | 134 | 0.4375 | 0.3657 | 0.3984 |
| `happy` | `positive` | 261 | 0.7192 | 0.8736 | 0.7889 |
| `love` | `positive` | 118 | 0.7619 | 0.5424 | 0.6337 |
| `sadness` | `negative` | 177 | 0.5668 | 0.6949 | 0.6244 |

## Usage in Pure Base R

```r
source("R/domain/review_text_features.R")

raw <- jsonlite::fromJSON("glmnet_emotion.json", simplifyVector = TRUE)
model <- list(
  classes = as.character(raw$classes),
  vocab = prepare_review_tfidf_index(raw$terms, raw$idf),
  intercepts = as.double(raw$intercepts),
  weight_matrix = matrix(as.double(raw$weights), nrow = length(raw$classes), ncol = length(raw$terms))
)
probs <- predict_linear_emotion_probs(
  "Kecewa berat barang rusak penjual tidak tanggung jawab!",
  model
)
```

Shared pure-R text normalization and scoring code lives in [`R/domain/review_text_features.R`](https://github.com/WildanFrananda/kinetix-insight-service/blob/development/R/domain/review_text_features.R).

## Intended Use and Honest Limitations

- **Intended use:** Fast, low-memory CPU shadow scoring in `kinetix-insight-service` for review triage queues and aggregate merchant sentiment dashboards.
- **Known limitations:**
  - **Lower recall on `anger` (`0.3465`) and `fear` (`0.3657`):** Bag-of-n-grams linear models miss compositional negation and sarcasm; use [`WildanFrananda/indonesian-review-emotion-indobert`](https://huggingface.co/WildanFrananda/indonesian-review-emotion-indobert) (`macro_f1 = 0.6845`) when higher accuracy on nuanced complaints is required and GPU/torch inference budget is available.
  - **Domain scope:** Trained on PRDECT-ID Tokopedia product reviews; review distributions outside e-commerce will shift performance.

## Licence and Attribution

Licensed under **CC BY 4.0**. Trained on [PRDECT-ID](https://data.mendeley.com/datasets/574v66hf2v/1) (Sutoyo et al., 2022, *Data in Brief*, DOI `10.1016/j.dib.2022.108554`, `CC BY 4.0`).
