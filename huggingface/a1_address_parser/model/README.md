---
language:
- id
license: odbl
library_name: crfsuite
pipeline_tag: token-classification
datasets:
- WildanFrananda/indonesian-address-synthetic
tags:
- indonesian
- address-parsing
- crf
- r
- no-rds
---

# Indonesian Address Parser CRF (`WildanFrananda/indonesian-address-crf`)

A compact (~836 KB) linear-chain Conditional Random Field (`crfsuite`, L-BFGS) trained in pure R to parse noisy Indonesian free-text addresses into nine structured fields: `street`, `number`, `rt`, `rw`, `village`, `district`, `city`, `province`, and `postal_code`.

```text
in : "jln mawar no.12 rt3/rw5 menteng jakpus"
out: street=Jl. Mawar · number=12 · rt=003 · rw=005 · district=Menteng · city=Jakarta Pusat
```

- **Training & serving code:** [`WildanFrananda/kinetix-insight-service`](https://github.com/WildanFrananda/kinetix-insight-service)
- **Dataset:** [`WildanFrananda/indonesian-address-synthetic`](https://huggingface.co/datasets/WildanFrananda/indonesian-address-synthetic)
- **Interactive Demo (Static Client-Side CRF):** [`WildanFrananda/indonesian-address-parser`](https://huggingface.co/spaces/WildanFrananda/indonesian-address-parser)

## Artefact Format (Zero `.rds`)

No R `.rds` serialization files are published or loaded (avoiding R deserialization risks such as `CVE-2024-27322`):

- `address.crfsuite` (`836 KB`): Native CRFSuite L-BFGS model binary (`c1 = 0.1`, `c2 = 0.1`, `feature.minfreq = 3`, `max_iterations = 100`).
- `gazetteer.json` (`914 KB`): Lowercased Indonesian regional lookup sets (`83,202` regions: `villages`, `districts`, `cities`, `provinces`).
- `manifest.json`: Model metadata, exact `41` feature columns, R version (`4.6.1`), and UTC training timestamp (`2026-12-07T03:56:43Z`).
- `eval_report.json`: Complete machine-readable evaluation report comparing CRFSuite against the gazetteer baseline.

## Evaluation

Evaluated on **5,000 real hand-typed OpenStreetMap `addr:*` addresses in Indonesia** (`test_osm_real`) with **strict anti-leakage holdout** (`3,279` real test street names removed from the synthetic training street pool), alongside `5,000` synthetic validation addresses (`validation_synthetic`).

| Model | Dataset Split | Samples | Macro F1 | Exact-Match Share |
| --- | --- | ---: | ---: | ---: |
| Gazetteer + Regex Baseline | `test_osm_real` (real OSM) | 5,000 | 0.5090 | 0.1460 |
| **CRFSuite (`address.crfsuite`)** | **`test_osm_real` (real OSM)** | **5,000** | **0.6849** | **0.6026** |
| Gazetteer + Regex Baseline | `validation_synthetic` | 5,000 | 0.7038 | 0.1420 |
| **CRFSuite (`address.crfsuite`)** | **`validation_synthetic`** | **5,000** | **0.9851** | **0.9030** |

### Per-Field F1 on `test_osm_real` (5,000 Real OSM Addresses)

| Field | Support | Baseline F1 | CRFSuite F1 | Delta |
| --- | ---: | ---: | ---: | ---: |
| `street` | 5,000 | 0.2669 | **0.7804** | +0.5135 |
| `number` | 3,274 | 0.7069 | **0.8446** | +0.1377 |
| `village` | 90 | 0.0149 | **0.1144** | +0.0995 |
| `district` | 778 | 0.1577 | **0.4997** | +0.3420 |
| `city` | 3,051 | 0.6398 | **0.7429** | +0.1031 |
| `province` | 970 | 0.7850 | **0.8225** | +0.0375 |
| `postal_code` | 2,263 | **0.9916** | 0.9899 | -0.0017 |

*(On `validation_synthetic`, `rt` and `rw` have support `2,275` each and reach F1 `1.0000` vs baseline `0.9132`/`0.9148`; OSM `addr:*` records in Indonesia carry `0` `rt`/`rw` tags.)*

## Usage in Pure R

```r
model <- crfsuite::as.crf("address.crfsuite")
raw_gaz <- jsonlite::fromJSON("gazetteer.json", simplifyVector = TRUE)
manifest <- jsonlite::fromJSON("manifest.json", simplifyVector = TRUE)
gazetteer <- prepare_gazetteer_sets(raw_gaz)

tokens <- tokenize_address("jln mawar no.12 rt3/rw5 menteng jakpus")
feat_df <- build_crf_token_features(tokens, gazetteer, doc_id = 1L)
crf_x <- build_crf_attribute_matrix(feat_df, as.character(manifest$feature_columns))
pred <- stats::predict(model, newdata = crf_x, group = feat_df$doc_id)
parsed <- assemble_tagged_address(tokens, as.character(pred$label))
```

The shared pure-R domain functions (`tokenize_address`, `prepare_gazetteer_sets`, `build_crf_token_features`, `build_crf_attribute_matrix`, `assemble_tagged_address`) live in [`R/domain/`](https://github.com/WildanFrananda/kinetix-insight-service/tree/main/R/domain).

## Intended Use and Honest Limitations

- **Intended use:** Assistive address form pre-fill and geocoding normalization where a human confirms the suggested fields.
- **Do not overwrite addresses silently:** High-stakes shipping/billing mutations should always present parsed fields as suggestions for user confirmation.
- **Known limitations:**
  - **Synthetic-to-real gap (`0.9851` → `0.6849` macro F1):** Synthetic training addresses follow cleaner Indonesian administrative hierarchies than real OSM mapper entries, where `addr:suburb`/`addr:village` is sparsely tagged (`90 / 5,000` records) and frequently mixed with `addr:district`. This lowers `village` precision (`0.0652`, F1 `0.1144`) on OSM because real OSM addresses often omit `addr:suburb` while containing local place tokens that overlap village names.
  - **Indonesian only (`id`):** Non-Indonesian addresses are out of scope.
  - **Unit/building descriptors:** Mall names, tower/floor/unit notes (e.g., `Lt. 3 Blok B`), and landmark phrases (`dekat Indomaret`) are not separate target fields and may attach to `street` or `O`.
  - **Sparse `rt`/`rw` in OSM:** `rt`/`rw` extraction is validated on synthetic data (`F1 = 1.0000`) rather than OSM because OSM `addr:*` tags rarely record RT/RW.

## Licence and Attribution

Licensed under **ODbL 1.0** because training streets and real evaluation addresses derive from OpenStreetMap (© OpenStreetMap contributors). Administrative region tables derive from `cahyadsn/wilayah` (MIT, commit `c2eff0881e3c75b8822f8c84ea9d23affc11aadb`).
