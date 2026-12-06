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

## Privacy and Provenance Statement

- **Zero user or production data:** Every training and validation example is synthetically composed from public Indonesian administrative region lists and public OpenStreetMap street names. Every test example comes solely from public OpenStreetMap `addr:*` objects.
- **Anti-leakage holdout:** All street names appearing in `test_osm_real.parquet` are removed from the street pool before generating `train.parquet` and `validation.parquet`.

## Splits

| Split | File | Source | Rows | Purpose |
| --- | --- | --- | --- | --- |
| `train` | `train.parquet` | Synthetic (Kepmendagri regions + OSM highway names + Indonesian noise) | _TBD after Kaggle run_ | Model training |
| `validation` | `validation.parquet` | Synthetic (same distribution, distinct RNG seed) | _TBD after Kaggle run_ | Hyperparameter validation |
| `test` | `test_osm_real.parquet` | Real hand-typed OpenStreetMap `addr:*` objects in Indonesia | _TBD after Kaggle run_ | Out-of-distribution real evaluation |

## Columns

- `doc_id` (`int32`): Split-local record identifier.
- `split` (`string`): `train`, `validation`, or `test_osm_real`.
- `raw_address` (`string`): Free-text Indonesian address string.
- `street`, `number`, `rt`, `rw`, `village`, `district`, `city`, `province`, `postal_code` (`string`): Structured gold fields (`""` when absent).
- `tokens_json` (`string`): JSON array of tokens produced by the shared tokenizer.
- `labels_json` (`string`): JSON array of BIO tags (`B-*`, `I-*`, `O`) for synthetic splits (`[]` for `test_osm_real`, which is scored at field level).

## Sources and Licences

Because street names and real test addresses are derived from OpenStreetMap, this dataset is published under the **Open Database License (ODbL 1.0)**.

1. **OpenStreetMap Indonesia extract** (`https://download.geofabrik.de/asia/indonesia/indonesia-latest.osm.pbf`), © OpenStreetMap contributors, licensed under **ODbL 1.0** (`LICENSES/ODbL-1.0.html`).
2. **Indonesian administrative regions** (Kepmendagri `300.2.2-2138/2025`) from `cahyadsn/wilayah` at commit `c2eff0881e3c75b8822f8c84ea9d23affc11aadb`, licensed under **MIT** (`LICENSES/wilayah-MIT-LICENSE.txt`).

Exact retrieval timestamps and SHA-256 digests are recorded in `source_metadata.json`.
