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

mkdir -p "${DS_STAGE}" "${MOD_STAGE}" "${SPC_STAGE}/domain"

cp "${REPO_ROOT}/huggingface/a1_address_parser/dataset/README.md" "${DS_STAGE}/README.md"
cp -R "${EXPORT_DIR}/dataset/." "${DS_STAGE}/"

cp "${REPO_ROOT}/huggingface/a1_address_parser/model/README.md" "${MOD_STAGE}/README.md"
cp -R "${EXPORT_DIR}/model/." "${MOD_STAGE}/"

cp "${REPO_ROOT}/huggingface/a1_address_parser/space/README.md" "${SPC_STAGE}/README.md"
cp "${REPO_ROOT}/huggingface/a1_address_parser/space/Dockerfile" "${SPC_STAGE}/Dockerfile"
cp "${REPO_ROOT}/huggingface/a1_address_parser/space/app.R" "${SPC_STAGE}/app.R"
cp "${REPO_ROOT}/R/types/parsed_address.R" "${SPC_STAGE}/domain/parsed_address.R"
cp "${REPO_ROOT}/R/domain/address_tokenizer.R" "${SPC_STAGE}/domain/address_tokenizer.R"
cp "${REPO_ROOT}/R/domain/address_features.R" "${SPC_STAGE}/domain/address_features.R"
cp "${REPO_ROOT}/R/domain/address_gazetteer_baseline.R" "${SPC_STAGE}/domain/address_gazetteer_baseline.R"

if [ -n "${MODEL_COMMIT}" ]; then
  sed "s/^ARG HF_MODEL_COMMIT=.*/ARG HF_MODEL_COMMIT=${MODEL_COMMIT}/" \
    "${SPC_STAGE}/Dockerfile" > "${SPC_STAGE}/Dockerfile.tmp"
  mv "${SPC_STAGE}/Dockerfile.tmp" "${SPC_STAGE}/Dockerfile"
fi

echo "Staged Hugging Face directories under ${STAGING_ROOT}:"
echo "  - ${DS_STAGE}"
echo "  - ${MOD_STAGE}"
echo "  - ${SPC_STAGE}"
