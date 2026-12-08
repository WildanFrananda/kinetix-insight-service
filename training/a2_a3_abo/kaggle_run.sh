#!/usr/bin/env bash
set -euo pipefail

REPO_ROOT="${1:-/kaggle/working/kinetix-insight-service}"
WORK_DIR="${2:-/tmp/a2_a3_work}"
EXPORT_DIR="${3:-/kaggle/working/a2_a3_export}"

ABO_BASE="https://amazon-berkeley-objects.s3.amazonaws.com"
ODBL_URL="https://opendatacommons.org/licenses/odbl/1-0/index.html"

mkdir -p "${WORK_DIR}/abo" "${WORK_DIR}/off" "${EXPORT_DIR}/a2_weight_model/LICENSES" "${EXPORT_DIR}/a3_category_model/LICENSES" "${EXPORT_DIR}/dataset/LICENSES"

echo "[1/5] Installing R dependencies (lightgbm, Matrix, data.table, jsonlite, nanoparquet)..."
export DEBIAN_FRONTEND=noninteractive
apt-get update -qq
apt-get install -y -qq curl
for pkg in r-cran-matrix r-cran-data.table r-cran-jsonlite r-cran-nanoparquet r-cran-lightgbm; do
  if apt-cache show "${pkg}" >/dev/null 2>&1; then
    apt-get install -y -qq "${pkg}"
  fi
done
MAKEFLAGS="-j$(nproc)" Rscript -e '
  options(repos = c(CRAN = "https://cloud.r-project.org"), timeout = 600)
  needed <- c("Matrix", "data.table", "jsonlite", "nanoparquet", "lightgbm")
  missing <- needed[!vapply(needed, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing) > 0L) {
    install.packages(missing)
  }
'

echo "[2/5] Archiving ABO CC BY 4.0 bucket page, license, and Open Food Facts ODbL license..."
curl --retry 5 --retry-delay 2 -fsSL "${ABO_BASE}/index.html" -o "${EXPORT_DIR}/dataset/LICENSES/abo-bucket-index.html"
curl --retry 5 --retry-delay 2 -fsSL "${ABO_BASE}/LICENSE-CC-BY-4.0.txt" -o "${EXPORT_DIR}/dataset/LICENSES/ABO-LICENSE-CC-BY-4.0.txt"
curl --retry 5 --retry-delay 2 -fsSL "${ODBL_URL}" -o "${EXPORT_DIR}/dataset/LICENSES/OFF-ODbL-1.0.html"

cp "${EXPORT_DIR}/dataset/LICENSES/"* "${EXPORT_DIR}/a2_weight_model/LICENSES/"
cp "${EXPORT_DIR}/dataset/LICENSES/abo-bucket-index.html" "${EXPORT_DIR}/dataset/LICENSES/ABO-LICENSE-CC-BY-4.0.txt" "${EXPORT_DIR}/a3_category_model/LICENSES/"

echo "[3/5] Downloading and extracting abo-listings.tar (83 MB)..."
if [ ! -f "${WORK_DIR}/abo-listings.tar" ]; then
  curl --retry 5 --retry-delay 2 --speed-limit 20000 --speed-time 60 -fsSL "${ABO_BASE}/archives/abo-listings.tar" -o "${WORK_DIR}/abo-listings.tar"
fi
sha256sum "${WORK_DIR}/abo-listings.tar" > "${EXPORT_DIR}/dataset/LICENSES/abo-listings.tar.sha256"
tar -xf "${WORK_DIR}/abo-listings.tar" -C "${WORK_DIR}/abo"

echo "[4/5] Fetching Open Food Facts Indonesia evaluation pages..."
for page in 1 2 3 4 5 6 7 8; do
  if [ ! -s "${WORK_DIR}/off/page_${page}.json" ]; then
    curl --retry 5 --retry-delay 3 -fsSL \
      -A "KinetixInsightEval/1.0 (https://github.com/WildanFrananda/kinetix-insight-service)" \
      "https://world.openfoodfacts.org/cgi/search.pl?action=process&tagtype_0=countries&tag_contains_0=contains&tag_0=indonesia&fields=code,product_name,product_name_id,quantity,product_quantity,product_quantity_unit&page_size=250&page=${page}&json=1" \
      -o "${WORK_DIR}/off/page_${page}.json" || true
    sleep 1
  fi
done

echo "[5/5] Training A2 (LightGBM Quantile Weight) and A3 (LightGBM Multiclass Category)..."
Rscript "${REPO_ROOT}/training/a2_a3_abo/train_a2_a3_kaggle.R" \
  "${REPO_ROOT}" \
  "${WORK_DIR}/abo" \
  "${WORK_DIR}/off" \
  "${EXPORT_DIR}"

echo "Packaging /kaggle/working/a2_a3_export.tar.gz..."
tar -czf /kaggle/working/a2_a3_export.tar.gz -C "${EXPORT_DIR}" .
ls -lh /kaggle/working/a2_a3_export.tar.gz "${EXPORT_DIR}/a2_weight_model" "${EXPORT_DIR}/a3_category_model"
