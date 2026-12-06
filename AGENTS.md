# AGENTS.md — kinetix-insight-service

Read `CLAUDE.md` in this repository, root `AGENTS.md`, root `CONTEXT.md`, and `kinetix-infrastructure/docs/INSIGHT-SERVICE.md` before modifying any file here.

## Mandatory invariants

- **One language: R.** Never add Python, Go, shell business logic, or a second runtime language.
- **Zero comments in code.** `scripts/check_house_style.R` fails on any `#` comment in `R/`, `scripts/`, or `tests/`.
- **Explicit `return(...)`** in every R function, enforced by `lintr`.
- **Hexagonal purity.** `R/domain/` uses base R only (no `::`, no I/O, no environment reads). Every S3 type constructor lives in its own file under `R/types/` (`new_<stem>`).
- **Fail-fast configuration.** Every setting in `R/infrastructure/config/read_service_config.R` comes from environment variables with zero defaults and never logs secret or raw values.
- **Never `.rds`.** Published and served model artefacts use format-native files (`crfsuite`, LightGBM text, `safetensors`, JSON, Parquet), never `.rds`.
- **`UNSCORED` on missing model.** Never return a fabricated prediction, silent fallback, or fake confidence when a model slot is unready.
- **Gate:** run `bin/dev bin/ci` and verify every check passes with non-zero test counts.
