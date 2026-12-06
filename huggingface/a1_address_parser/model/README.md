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

A lightweight linear-chain Conditional Random Field (`crfsuite`) trained in pure R to parse noisy Indonesian free-text addresses into nine structured fields: `street`, `number`, `rt`, `rw`, `village`, `district`, `city`, `province`, and `postal_code`.

```text
in : "jln mawar no.12 rt3/rw5 menteng jakpus"
out: street=Jl. Mawar · number=12 · rt=003 · rw=005 · village=Menteng · city=Jakarta Pusat
```

## Artefact Format (Zero `.rds`)

No R `.rds` serialization files are published or loaded (avoiding R deserialization risks such as `CVE-2024-27322`):

- `address.crfsuite`: Native CRFSuite L-BFGS model binary.
- `gazetteer.json`: Lowercased regional lookup sets (`villages`, `districts`, `cities`, `provinces`).
- `manifest.json`: Model metadata, exact `feature_columns`, R version, and training timestamp.
- `eval_report.json`: Machine-readable evaluation report comparing CRF against the gazetteer baseline on both synthetic validation and real held-out OpenStreetMap `addr:*` addresses.

## Evaluation (Real Held-Out OpenStreetMap `addr:*` Test Set)

> Fill in exact measured numbers from `eval_report.json` after the Kaggle training run. Never publish unverified estimates.

| Model | Dataset Split | Macro F1 | Exact-Match Share |
| --- | --- | --- | --- |
| Gazetteer + Regex Baseline | `test_osm_real` | _TBD_ | _TBD_ |
| **CRFSuite (`address.crfsuite`)** | `test_osm_real` | _TBD_ | _TBD_ |
| Gazetteer + Regex Baseline | `validation_synthetic` | _TBD_ | _TBD_ |
| **CRFSuite (`address.crfsuite`)** | `validation_synthetic` | _TBD_ | _TBD_ |

### Per-Field F1 on `test_osm_real`

| Field | Support | Baseline F1 | CRFSuite F1 |
| --- | --- | --- | --- |
| `street` | _TBD_ | _TBD_ | _TBD_ |
| `number` | _TBD_ | _TBD_ | _TBD_ |
| `village` | _TBD_ | _TBD_ | _TBD_ |
| `district` | _TBD_ | _TBD_ | _TBD_ |
| `city` | _TBD_ | _TBD_ | _TBD_ |
| `province` | _TBD_ | _TBD_ | _TBD_ |
| `postal_code` | _TBD_ | _TBD_ | _TBD_ |

## Usage in Pure R

```r
model <- crfsuite::as.crf("address.crfsuite")
gazetteer <- jsonlite::fromJSON("gazetteer.json", simplifyVector = TRUE)
manifest <- jsonlite::fromJSON("manifest.json", simplifyVector = TRUE)
```

Pass tokens through the shared feature builder (`R/domain/address_features.R`), bind attributes with `crfsuite::crf_cbind_attributes(feat_df, terms = manifest$feature_columns, by = "doc_id")`, and predict with `stats::predict(model, newdata = crf_x, group = crf_x$doc_id)`.

## Intended Use and Limitations

- **Intended use:** Assistive address form pre-fill and geocoding normalization where a human confirms the suggested fields.
- **Do not use silently without review:** High-stakes legal/billing address mutations should always require explicit user confirmation.
- **Known limitations:**
  - Trained only on Indonesian addresses (`id`); non-Indonesian addresses are out of scope.
  - Complex mall/apartment unit descriptors (floor, tower, wing) are not separate target fields and may attach to `street` or `O`.
  - Uncommon informal abbreviations outside the regional gazetteer and city alias table may degrade `village`/`district` recall.
  - Real OSM `addr:*` records rarely include `rt`/`rw`, so `rt`/`rw` accuracy is verified on synthetic validation rather than OSM.

## Licence and Attribution

Licensed under **ODbL 1.0** because training streets and evaluation addresses derive from OpenStreetMap (© OpenStreetMap contributors). Administrative region tables derive from `cahyadsn/wilayah` (MIT, commit `c2eff0881e3c75b8822f8c84ea9d23affc11aadb`).
