#!/usr/bin/env bash
set -euo pipefail

REPO_ROOT="${1:-/kaggle/working/kinetix-insight-service}"
WORK_DIR="${2:-/tmp/a5_work}"
EXPORT_DIR="${3:-/kaggle/working/a5_benchmark_export}"

UCI_ZIP_URL="https://archive.ics.uci.edu/static/public/502/online+retail+ii.zip"
UCI_PAGE_URL="https://archive.ics.uci.edu/dataset/502/online+retail+ii"

mkdir -p "${WORK_DIR}" "${EXPORT_DIR}/LICENSES"

echo "[1/4] Installing R dependencies (S7, readxl, jsonlite, lightgbm, word2vec, aorsf, survival)..."
export DEBIAN_FRONTEND=noninteractive
apt-get update -qq
apt-get install -y -qq curl unzip
for pkg in r-cran-s7 r-cran-matrix r-cran-readxl r-cran-jsonlite r-cran-lightgbm r-cran-word2vec r-cran-aorsf r-cran-survival; do
  if apt-cache show "${pkg}" >/dev/null 2>&1; then
    apt-get install -y -qq "${pkg}"
  fi
done
MAKEFLAGS="-j$(nproc)" Rscript -e '
  options(repos = c(CRAN = "https://cloud.r-project.org"), timeout = 600)
  needed <- c("S7", "Matrix", "readxl", "jsonlite", "lightgbm", "word2vec", "aorsf", "survival")
  missing <- needed[!vapply(needed, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing) > 0L) {
    install.packages(missing)
  }
'

echo "[2/4] Downloading UCI Online Retail II (CC BY 4.0) and archiving provenance..."
curl --retry 5 --retry-delay 2 -fsSL "${UCI_PAGE_URL}" -o "${EXPORT_DIR}/LICENSES/uci-online-retail-ii-page.html" || true
if [ ! -f "${WORK_DIR}/online_retail_ii.zip" ]; then
  curl --retry 5 --retry-delay 2 -fsSL "${UCI_ZIP_URL}" -o "${WORK_DIR}/online_retail_ii.zip"
fi
sha256sum "${WORK_DIR}/online_retail_ii.zip" > "${EXPORT_DIR}/LICENSES/online_retail_ii.zip.sha256"
unzip -o "${WORK_DIR}/online_retail_ii.zip" -d "${WORK_DIR}"

XLSX_FILE="$(find "${WORK_DIR}" -maxdepth 2 -iname '*online_retail_II*.xlsx' | head -n 1)"
if [ -z "${XLSX_FILE}" ]; then
  echo "ERROR: online_retail_II.xlsx not found after unzip" >&2
  exit 1
fi

echo "[3/4] Running A5 pure-R benchmark (Demand Forecast + Similar Items + Churn)..."
Rscript "${REPO_ROOT}/training/a5_online_retail_benchmark/run_a5_kaggle.R" \
  "${REPO_ROOT}" \
  "${XLSX_FILE}" \
  "${EXPORT_DIR}"

if find "${EXPORT_DIR}" -iname '*.rds' | grep -q .; then
  echo "ERROR: forbidden .rds artefact detected in ${EXPORT_DIR}" >&2
  exit 1
fi

echo "[4/4] Packaging /kaggle/working/a5_benchmark_export.tar.gz..."
tar -czf /kaggle/working/a5_benchmark_export.tar.gz -C "${EXPORT_DIR}" .
ls -lh /kaggle/working/a5_benchmark_export.tar.gz "${EXPORT_DIR}"
