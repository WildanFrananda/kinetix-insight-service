# kinetix-insight-service

Pure-R learned-model scoring and prediction microservice for the Kinetix e-commerce platform, licensed under Apache-2.0.

## Responsibilities

- Serves learned ML models (and verified baselines) over mutual-TLS SPIFFE gRPC (`:50061`) using `rgrpc` and `RProtoBuf`.
- Exposes liveness (`/health`), readiness (`/health/ready`), and Prometheus metrics (`/metrics`) over HTTP (`:8015`).
- Returns explicit `SCORING_OUTCOME_UNSCORED` whenever a model is unavailable rather than inventing defaults, and stamps `model_id` plus `model_version` on every scored prediction.
- Refuses `.rds` model serialization (`CVE-2024-27322`), loading only format-native model files (`crfsuite`, LightGBM text, `safetensors`, JSON) pinned by commit hash.

## Local verification

All tooling runs inside Docker via `bin/dev`:

```sh
bin/dev sh bin/ci
```

## Public Models & Training Pipelines

- **`A1` Indonesian Address Parser** (`training/a1_address_parser/`, `huggingface/a1_address_parser/`): Pure-R CRFSuite token tagger (`crfsuite`) trained on Kaggle CPU from Kepmendagri regions (`cahyadsn/wilayah`, MIT) and Geofabrik Indonesia OSM street names (ODbL), evaluated on held-out real hand-typed OSM `addr:*` addresses against a gazetteer baseline, and published to Hugging Face without `.rds` files.

## Ports

| Port | Protocol | Purpose |
| :--- | :--- | :--- |
| `50061` | gRPC (mTLS SPIFFE) | `insight.v1.InsightService`, `grpc.health.v1.Health`, `grpc.reflection.v1.ServerReflection` |
| `8015` | HTTP | `/health`, `/health/ready`, `/metrics` |

## License

Apache License 2.0 — see `LICENSE`.
