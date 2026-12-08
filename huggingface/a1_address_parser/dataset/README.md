---
pretty_name: Indonesian Address Parser Dataset (Synthetic + Real OSM Test)
language:
- id
license: odbl
task_categories:
- token-classification
tags:
- indonesian
- address-parsing
- openstreetmap
- synthetic
- crfsuite
- r
configs:
- config_name: default
  data_files:
  - split: train
    path: train.parquet
  - split: validation
    path: validation.parquet
  - split: test
    path: test_osm_real.parquet
---

# Indonesian Address Parser Dataset (`WildanFrananda/indonesian-address-synthetic`)

Structured Indonesian free-text address parsing dataset built in pure R for training and evaluating token-level address parsers across nine fields: `street`, `number`, `rt`, `rw`, `village`, `district`, `city`, `province`, and `postal_code`.

Training & generation code: [`WildanFrananda/kinetix-insight-service`](https://github.com/WildanFrananda/kinetix-insight-service/tree/main/training/a1_address_parser).

## Privacy and Provenance Statement

- **Zero user or production data:** Every training and validation example is synthetically composed from public Indonesian administrative region lists (`83,202` village-level tuples) and public OpenStreetMap highway names (`171,240` extracted). Every test example comes solely from public OpenStreetMap `addr:*` objects.
- **Anti-leakage holdout:** All `3,279` street names appearing in `test_osm_real.parquet` were removed from the street pool (`167,961` leak-free training streets remaining) before generating `train.parquet` and `validation.parquet`.

## Splits

| Split | File | Source | Rows | Purpose |
| --- | --- | --- | ---: | --- |
| `train` | `train.parquet` | Synthetic (Kepmendagri regions + leak-free OSM streets + Indonesian noise, seed `42`) | 35,000 | Model training |
| `validation` | `validation.parquet` | Synthetic (same distribution, seed `142`) | 5,000 | Hyperparameter validation |
| `test` | `test_osm_real.parquet` | Real hand-typed OpenStreetMap `addr:*` objects in Indonesia (seed `342`) | 5,000 | Out-of-distribution real evaluation |

## Columns

- `doc_id` (`int32`): Split-local record identifier.
- `split` (`string`): `train`, `validation`, or `test_osm_real`.
- `raw_address` (`string`): Free-text Indonesian address string.
- `street`, `number`, `rt`, `rw`, `village`, `district`, `city`, `province`, `postal_code` (`string`): Structured gold fields (`""` when absent).
- `tokens_json` (`string`): JSON array of tokens produced by the shared tokenizer (`R/domain/address_tokenizer.R`).
- `labels_json` (`string`): JSON array of BIO tags (`B-*`, `I-*`, `O`) for synthetic splits (`[]` for `test_osm_real`, which is scored at field level).

## Sources and Licences

Because street names and real test addresses are derived from OpenStreetMap, this dataset is published under the **Open Database License (ODbL 1.0)**.

1. **OpenStreetMap Indonesia extract** (`https://download.geofabrik.de/asia/indonesia/indonesia-latest.osm.pbf`, SHA-256 `1f4edbaad67a2d6cd8ad4d51b324aebb5e4871e3eeec4454c6e4deab496cd724`, retrieved `2026-12-07T03:56:43Z`), © OpenStreetMap contributors, licensed under **ODbL 1.0** (`LICENSES/ODbL-1.0.html`).
2. **Indonesian administrative regions** (Kepmendagri `300.2.2-2138/2025`) from `cahyadsn/wilayah` at commit `c2eff0881e3c75b8822f8c84ea9d23affc11aadb`, licensed under **MIT** (`LICENSES/wilayah-MIT-LICENSE.txt`).

Machine-readable provenance and counts are recorded in `source_metadata.json`.
