---
language:
- id
license: cc-by-4.0
library_name: torch
pipeline_tag: text-classification
tags:
- ecommerce
- indonesian
- emotion-classification
- indobert
- r
- r-torch
- safetensors
- no-rds
---

# Indonesian E-Commerce Review Emotion — Pure-R `torch` IndoBERT (`WildanFrananda/indonesian-review-emotion-indobert`)

A 5-class Indonesian product-review emotion classifier (`anger`, `fear`, `happy`, `love`, `sadness`) fine-tuned **end-to-end in pure R** (`torch 0.17.0` + `safetensors 0.3.0` on a free NVIDIA Tesla T4 GPU) from `indobenchmark/indobert-base-p1` on the **PRDECT-ID** Tokopedia product review dataset (`CC BY 4.0`).

- **Training & serving code:** [`WildanFrananda/kinetix-insight-service`](https://github.com/WildanFrananda/kinetix-insight-service) (pinned commit `2c6382d58e282043e89dea4c884ba761e7d00056`)
- **Lightweight CPU companion baseline:** [`WildanFrananda/indonesian-review-emotion-glmnet`](https://huggingface.co/WildanFrananda/indonesian-review-emotion-glmnet) (`649 KB` pure-JSON TF-IDF + `glmnet` model)
- **Source dataset:** [PRDECT-ID](https://data.mendeley.com/datasets/574v66hf2v/1) (Sutoyo et al., 2022, *Data in Brief*, DOI `10.1016/j.dib.2022.108554`, CC BY 4.0)
- **Pretrained backbone:** [`indobenchmark/indobert-base-p1`](https://huggingface.co/indobenchmark/indobert-base-p1) (MIT, commit `c2cd0b51ddce6580eb35263b39b0a1e5fb0a39e2`)

## Artefact Format (Zero `.rds`, Zero Pickle)

No R `.rds` or Python pickle files are published or loaded (avoiding deserialization risks such as `CVE-2024-27322`):

- `model.safetensors` (`475 MB`, `201` float32 tensors): 12-layer BERT encoder (`199` tensors) + 5-class classification head (`classifier.weight [5, 768]`, `classifier.bias [5]`) exported directly via `safetensors::safe_save_file()`.
- `config.json`: Architecture parameters (`hidden_size = 768`, `num_hidden_layers = 12`, `num_attention_heads = 12`, `vocab_size = 50000`, `pad_token_id = 0`) and `id2label` / `label2id` mappings.
- `vocab.txt`: 50,000-token IndoBERT WordPiece vocabulary (`[PAD]=0`, `[UNK]=1`, `[CLS]=2`, `[SEP]=3`).
- `manifest.json`: Model metadata, class ordering, base checkpoint provenance, R version (`4.6.2`), and UTC timestamp (`2026-12-10T01:00:04Z`).
- `eval_report.json`: Full validation and held-out test metrics comparing pure-R `torch` IndoBERT against the TF-IDF `glmnet` baseline.
- `LICENSES/`: `ATTRIBUTION.txt` and source weight checksum (`indobert_pytorch_model.bin.sha256`).

## Evaluation on Held-Out PRDECT-ID Test (`791` Deduplicated Reviews)

The `5,400` raw PRDECT-ID reviews were deduplicated on normalized review text (`5,274` unique reviews) before stratified splitting (`3,692` train / `791` validation / `791` test) to prevent duplicate-text leakage across splits.

| Model | Test Samples | Accuracy | Macro F1 |
| --- | ---: | ---: | ---: |
| TF-IDF + `glmnet` Multinomial JSON Baseline | 791 | 63.08% | 0.5755 |
| **Pure-R `torch` IndoBERT (`model.safetensors`)** | **791** | **71.18%** | **0.6845** |

### Per-Emotion F1 (Held-Out Test)

| Emotion | Sentiment Mapping | Support | `glmnet` Baseline F1 | Pure-R IndoBERT F1 | Delta |
| --- | --- | ---: | ---: | ---: | ---: |
| `anger` | `negative` | 101 | 0.4321 | **0.5946** | +0.1625 |
| `fear` | `negative` | 134 | 0.3984 | **0.5536** | +0.1552 |
| `happy` | `positive` | 261 | 0.7889 | **0.8460** | +0.0571 |
| `love` | `positive` | 118 | 0.6337 | **0.7407** | +0.1070 |
| `sadness` | `negative` | 177 | 0.6244 | **0.6875** | +0.0631 |

### Fine-Tuning Curve (4 Epochs, Tesla T4 GPU, `max_len = 128`)

| Epoch | Train Loss | Validation Accuracy | Validation Macro F1 |
| ---: | ---: | ---: | ---: |
| 1 | 1.0056 | 69.28% | 0.6390 |
| 2 | 0.6281 | 69.53% | 0.6566 |
| 3 | 0.4410 | 70.54% | 0.6654 |
| 4 | 0.2804 | 71.43% | 0.6794 |

## Usage in Pure R

Note: Tensor names in `model.safetensors` follow the native pure-R `torch` module hierarchy (`bert.embeddings.layer_norm.weight`, etc.) defined in [`training/a4_review_emotion/indobert_torch.R`](https://github.com/WildanFrananda/kinetix-insight-service/blob/development/training/a4_review_emotion/indobert_torch.R).

```r
source("R/domain/review_text_features.R")
source("R/domain/wordpiece_tokenizer.R")
source("training/a4_review_emotion/indobert_torch.R")

cfg <- jsonlite::fromJSON("config.json", simplifyVector = TRUE)
vocab <- build_wordpiece_vocab(readLines("vocab.txt", warn = FALSE, encoding = "UTF-8"))
model <- create_indobert_classifier(cfg, num_labels = 5L)
load_pretrained_indobert(model, "model.safetensors")

encoded <- encode_texts_wordpiece_matrix(
  texts = c("Barang bagus banget pengiriman cepat, puas belanja disini!"),
  wp_vocab = vocab,
  max_len = 128L
)
probs <- predict_indobert_probs(model, encoded, batch_size = 1L, device = "cpu")
```

## Intended Use and Honest Limitations

- **Intended use:** Flagging strongly negative Indonesian product reviews (`anger`, `fear`, `sadness`) for human moderation triage and summarizing merchant sentiment trends.
- **Never auto-ban or auto-hide reviews silently:** Always keep human review or thresholded escalation in the loop.
- **Known limitations:**
  - **Subtle distinction between `fear`, `anger`, and `sadness`:** `fear` (`F1 = 0.5536`) and `anger` (`F1 = 0.5946`) frequently overlap in Indonesian e-commerce complaints (for example, expressing worry about a counterfeit or fragile item alongside frustration).
  - **Domain scope:** Trained exclusively on Tokopedia product reviews from PRDECT-ID (`max_len = 128` WordPiece tokens); long reviews are truncated, and non-commerce text or heavy regional slang outside the dataset may degrade accuracy.
  - **Runtime footprint:** At `475 MB` float32, CPU inference is much slower than the companion `649 KB` `glmnet` JSON model (`~1 ms`); Kinetix serves `glmnet` by default in lean CPU containers and supports loading this `safetensors` model when GPU/torch runtimes are provisioned.

## Licence and Attribution

Licensed under **CC BY 4.0**. Trained on [PRDECT-ID](https://data.mendeley.com/datasets/574v66hf2v/1) (Sutoyo et al., 2022, *Data in Brief*, DOI `10.1016/j.dib.2022.108554`, `CC BY 4.0`) using pretrained weights from [`indobenchmark/indobert-base-p1`](https://huggingface.co/indobenchmark/indobert-base-p1) (`MIT`).
