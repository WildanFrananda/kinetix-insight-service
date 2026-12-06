# kinetix-insight-service

`kinetix-insight-service` is Kinetix's pure-R learned-model scoring and prediction service. The master plan, rulings (`D1`–`D20`) and order of work (`G0`–`G8`) live in `kinetix-infrastructure/docs/INSIGHT-SERVICE.md`.

## Boundaries and the UNSCORED rule

Insight holds **learned models only** (plus the simple baseline each model must beat before promotion). It scores and predicts; the owning services decide:

- `order` decides whether to block a checkout on a fraud score;
- `identity` decides whether to suspend a principal or show an address suggestion;
- `payment` decides whether to hold or return money;
- `search` decides ranking;
- `pricing` decides prices;
- `matching` decides courier dispatch and geocoding suggestions;
- `catalog` shows weight and category suggestions for seller confirmation.

When insight has no model loaded for a task, or cannot score an input, it answers an explicit `SCORING_OUTCOME_UNSCORED` (`UNSCORED_REASON_MODEL_UNAVAILABLE` or `UNSCORED_REASON_EMPTY_INPUT`), never a fabricated zero risk, empty suggestion, or silent default. Every `SCORED` response carries `model_id` and `model_version`.

## Everything runs in Docker

Nothing is installed on the host laptop. `bin/dev` runs commands inside the pinned R 4.6.2 toolchain (`toolchain/compose.yaml`, built on `rocker/r-ver:4.6.2` pinned by digest, with Smallstep `step` CLI verified by SHA-256 in `toolchain/step.sha256`).

```sh
bin/dev bin/ci          # full gate: contracts, test PKI, house style, boundaries, styler, lintr, testthat
bin/dev bin/test        # testthat suite only
bin/dev down            # stop toolchain and drop cache volumes
bin/r-lsp               # stdio Docker bridge used by VS Code REditorSupport.r (.vscode/settings.json)
```

Full-dataset training runs (Track A CPU models and Track A GPU stretch) execute on Kaggle Notebooks using the shared R feature code from this repository (`D9`, ruled 2026-12-06); the laptop runs coding, linting, unit/contract tests on small fixtures, and container verification only. The Rust traffic simulator lives in its own separate repository.

## Architecture and layout

Hexagonal architecture, flat layout, pure R:

- `R/types/`: S3 value constructors, strictly one constructor (`new_<file_stem>`) per file, named after the type.
- `R/domain/`: pure base R logic (`spiffe_identity.R`, `caller_authorizer.R`, `address_tokenizer.R`) with zero external package calls and zero I/O, enforced by `scripts/check_boundaries.R`.
- `R/application/` and `R/application/ports/`: port contracts (`address_model_port.R`) and application orchestrators (`address_scoring_service.R`) supporting `live` and `shadow` model slots.
- `R/infrastructure/`:
  - `config/`: fail-fast environment configuration (`read_service_config.R`) with zero default fallbacks; collects every missing or invalid setting in one pass and never prints values.
  - `observability/`: structured single-line JSON stdout logging (`json_logger.R`) and Prometheus exposition (`metrics_registry.R`) implementing `kinetix_build_info`, `kinetix_grpc_server_calls_total`, `kinetix_http_requests_total`, `kinetix_http_request_duration_seconds`, and `kinetix_insight_predictions_total` seeded at zero.
  - `registry/`: model directory loader (`directory_model_store.R`) reading commit-pinned (`40`-hex SHA-1) JSON manifests, `crfsuite` binaries, and JSON gazetteers while refusing `.rds` files on sight (`CVE-2024-27322`).
  - `http/`: `httpuv` observability server on `:8015` (`/health`, `/health/ready`, `/metrics`).
  - `grpc/`: asynchronous `rgrpc` 0.1.3 mTLS server on `:50061` enforcing SPIFFE URI SAN (`spiffe://<trust_domain>/service/<peer>`) and per-method `KINETIX_GRPC_ALLOWED_CALLERS`, serving `insight.v1.InsightService`, `grpc.health.v1.Health`, and `grpc.reflection.v1.ServerReflection`.
- `R/main.R`: single hand-wired composition root.
- `tests/`: `testthat` suites in `tests/testthat/` and hand-written fakes in `tests/fakes/` (no mocking frameworks, no test code inside `R/`).

## Enforced house rules

1. **Zero comments in code** (`R/`, `scripts/`, `tests/`), enforced via R parse tree inspection in `scripts/check_house_style.R`. Reasoning belongs here or in test names.
2. **100% English** across code, identifiers, log messages, and repository markdown.
3. **Explicit `return(...)`** on every function, enforced by `.lintr` (`return_linter(return_style = "explicit")`).
4. **Same-line opening braces** and clean vertical spacing (no blank line immediately inside `{` or immediately before `}`), enforced by `scripts/check_house_style.R`, `styler`, and `lintr`.
5. **No `.rds` artefacts anywhere** in the repository or `KINETIX_INSIGHT_MODEL_DIR`.
6. **Contracts first**: `.proto` definitions live exclusively in `kinetix-contracts` (`proto/insight/v1/insight.proto`) and are synced into gitignored `.contracts/` by `bin/sync-contracts`.

## Contract release sequence

Before pushing a branch that bumps `insight.v1` to CI:

1. Commit, merge, and tag `kinetix-contracts` (for example `v1.9.0`).
2. Set `TAG` and `COMMIT` in `bin/sync-contracts` to that tagged commit hash.
3. Run `bin/dev bin/ci` and build the production `Dockerfile`.
