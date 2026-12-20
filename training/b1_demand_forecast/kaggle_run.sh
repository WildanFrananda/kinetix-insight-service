#!/bin/sh
set -eu

INPUT_PARQUET="${1:-/kaggle/input/kinetix-ecommerce-synthetic/daily_sku_demand.parquet}"
OUT_DIR="${2:-/kaggle/working/b1_demand_forecast}"
MAX_SKUS="${3:-600}"

Rscript training/b1_demand_forecast/train_b1_demand.R "$INPUT_PARQUET" "$OUT_DIR" "$MAX_SKUS"
