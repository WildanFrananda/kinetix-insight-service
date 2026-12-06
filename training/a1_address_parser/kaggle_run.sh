#!/usr/bin/env bash
set -euo pipefail

REPO_ROOT="${1:-/kaggle/working/kinetix-insight-service}"
WORK_DIR="${2:-/kaggle/working/a1_work}"
EXPORT_DIR="${3:-/kaggle/working/a1_export}"
TRAIN_N="${4:-50000}"
VAL_N="${5:-5000}"
TEST_MAX="${6:-5000}"
MAX_ITER="${7:-150}"

WILAYAH_COMMIT="c2eff0881e3c75b8822f8c84ea9d23affc11aadb"
WILAYAH_SQL_URL="https://raw.githubusercontent.com/cahyadsn/wilayah/${WILAYAH_COMMIT}/db/wilayah.sql"
WILAYAH_LICENSE_URL="https://raw.githubusercontent.com/cahyadsn/wilayah/${WILAYAH_COMMIT}/LICENSE"
OSM_PBF_URL="https://download.geofabrik.de/asia/indonesia/indonesia-latest.osm.pbf"
ODBL_URL="https://opendatacommons.org/licenses/odbl/1-0/index.html"

mkdir -p "${WORK_DIR}" "${EXPORT_DIR}/dataset/LICENSES" "${EXPORT_DIR}/model/LICENSES"

echo "[1/5] Installing system and R dependencies (osmium-tool, r2u binaries, crfsuite 0.4.2)..."
export DEBIAN_FRONTEND=noninteractive
apt-get update -qq
apt-get install -y -qq osmium-tool r-cran-jsonlite r-cran-data.table r-cran-nanoparquet curl
Rscript -e '
  options(timeout = 600, download.file.method = "curl", download.file.extra = "--retry 5 --retry-delay 2 -fsSL")
  if (!requireNamespace("crfsuite", quietly = TRUE)) {
    install.packages(
      "https://cran.r-project.org/src/contrib/Archive/crfsuite/crfsuite_0.4.2.tar.gz",
      repos = NULL,
      type = "source"
    )
  }
'

echo "[2/5] Downloading pinned cahyadsn/wilayah (${WILAYAH_COMMIT}) and licenses..."
curl --retry 5 --retry-delay 2 -fsSL "${WILAYAH_SQL_URL}" -o "${WORK_DIR}/wilayah.sql"
curl --retry 5 --retry-delay 2 -fsSL "${WILAYAH_LICENSE_URL}" -o "${EXPORT_DIR}/dataset/LICENSES/wilayah-MIT-LICENSE.txt"
cp "${EXPORT_DIR}/dataset/LICENSES/wilayah-MIT-LICENSE.txt" "${EXPORT_DIR}/model/LICENSES/wilayah-MIT-LICENSE.txt"
curl --retry 5 --retry-delay 2 -fsSL "${ODBL_URL}" -o "${EXPORT_DIR}/dataset/LICENSES/ODbL-1.0.html"
cp "${EXPORT_DIR}/dataset/LICENSES/ODbL-1.0.html" "${EXPORT_DIR}/model/LICENSES/ODbL-1.0.html"

echo "[3/5] Downloading Geofabrik Indonesia OSM PBF..."
if [ ! -f "${WORK_DIR}/indonesia-latest.osm.pbf" ]; then
  curl --retry 5 --retry-delay 2 -fSL "${OSM_PBF_URL}" -o "${WORK_DIR}/indonesia-latest.osm.pbf"
fi
sha256sum "${WORK_DIR}/indonesia-latest.osm.pbf" > "${EXPORT_DIR}/dataset/LICENSES/indonesia-latest.osm.pbf.sha256"

echo "[4/5] Extracting Indonesian highway streets and real hand-typed addr:* objects via osmium..."
if [ ! -s "${WORK_DIR}/id_highways.opl" ]; then
  osmium tags-filter "${WORK_DIR}/indonesia-latest.osm.pbf" w/highway --omit-referenced --overwrite -o "${WORK_DIR}/id_highways.osm.pbf"
  osmium cat "${WORK_DIR}/id_highways.osm.pbf" -f opl | grep 'name=' > "${WORK_DIR}/id_highways.opl"
fi

if [ ! -s "${WORK_DIR}/id_addr.opl" ]; then
  osmium tags-filter "${WORK_DIR}/indonesia-latest.osm.pbf" nwr/addr:street --omit-referenced --overwrite -o "${WORK_DIR}/id_addr.osm.pbf"
  osmium cat "${WORK_DIR}/id_addr.osm.pbf" -f opl > "${WORK_DIR}/id_addr.opl"
fi

echo "[5/5] Running pure R A1 training, real-OSM evaluation, and Parquet/CRFSuite export..."
Rscript "${REPO_ROOT}/training/a1_address_parser/train_a1_kaggle.R" \
  "${REPO_ROOT}" \
  "${WORK_DIR}/wilayah.sql" \
  "${WORK_DIR}/id_highways.opl" \
  "${WORK_DIR}/id_addr.opl" \
  "${EXPORT_DIR}" \
  "${TRAIN_N}" \
  "${VAL_N}" \
  "${TEST_MAX}" \
  "${MAX_ITER}"

echo "Packaging export archive at /kaggle/working/a1_export.tar.gz..."
tar -czf /kaggle/working/a1_export.tar.gz -C "${EXPORT_DIR}" .
ls -lh /kaggle/working/a1_export.tar.gz "${EXPORT_DIR}/dataset" "${EXPORT_DIR}/model"
