#!/usr/bin/env bash
set -euo pipefail

if [ "$#" -lt 2 ]; then
  echo "usage: $0 <a1_export_dir> <staging_root> [hf_model_commit_sha]" >&2
  exit 1
fi

SCRIPT_DIR="$(cd "$(dirname "$0")" && pwd)"
REPO_ROOT="$(cd "${SCRIPT_DIR}/../.." && pwd)"
EXPORT_DIR="$1"
STAGING_ROOT="$2"
MODEL_COMMIT="${3:-}"

if find "${EXPORT_DIR}" -iname '*.rds' | grep -q .; then
  echo "ERROR: forbidden .rds file detected in ${EXPORT_DIR}" >&2
  exit 1
fi

DS_STAGE="${STAGING_ROOT}/indonesian-address-synthetic"
MOD_STAGE="${STAGING_ROOT}/indonesian-address-crf"
SPC_STAGE="${STAGING_ROOT}/indonesian-address-parser"

rm -rf "${SPC_STAGE}"
mkdir -p "${DS_STAGE}" "${MOD_STAGE}" "${SPC_STAGE}/data"

cp "${REPO_ROOT}/huggingface/a1_address_parser/dataset/README.md" "${DS_STAGE}/README.md"
cp -R "${EXPORT_DIR}/dataset/." "${DS_STAGE}/"

cp "${REPO_ROOT}/huggingface/a1_address_parser/model/README.md" "${MOD_STAGE}/README.md"
cp -R "${EXPORT_DIR}/model/." "${MOD_STAGE}/"
rm -f "${MOD_STAGE}/crf_weights.json"

cp "${REPO_ROOT}/huggingface/a1_address_parser/space/README.md" "${SPC_STAGE}/README.md"
cp "${REPO_ROOT}/huggingface/a1_address_parser/space/index.html" "${SPC_STAGE}/index.html"
cp "${REPO_ROOT}/huggingface/a1_address_parser/space/styles.css" "${SPC_STAGE}/styles.css"
cp "${REPO_ROOT}/huggingface/a1_address_parser/space/crf_engine.js" "${SPC_STAGE}/crf_engine.js"
cp "${REPO_ROOT}/huggingface/a1_address_parser/space/app.js" "${SPC_STAGE}/app.js"

if [ ! -f "${EXPORT_DIR}/model/crf_weights.json" ]; then
  echo "ERROR: missing ${EXPORT_DIR}/model/crf_weights.json (run export_crf_weights.R first)" >&2
  exit 1
fi

cp "${EXPORT_DIR}/model/crf_weights.json" "${SPC_STAGE}/data/crf_weights.json"
cp "${EXPORT_DIR}/model/gazetteer.json" "${SPC_STAGE}/data/gazetteer.json"
cp "${EXPORT_DIR}/model/manifest.json" "${SPC_STAGE}/data/manifest.json"

if [ -n "${MODEL_COMMIT}" ]; then
  sed "s/0000000000000000000000000000000000000000/${MODEL_COMMIT}/g" \
    "${SPC_STAGE}/data/manifest.json" > "${SPC_STAGE}/data/manifest.json.tmp"
  mv "${SPC_STAGE}/data/manifest.json.tmp" "${SPC_STAGE}/data/manifest.json"
fi

echo "Staged Hugging Face directories under ${STAGING_ROOT}:"
echo "  - ${DS_STAGE}"
echo "  - ${MOD_STAGE}"
echo "  - ${SPC_STAGE}"
