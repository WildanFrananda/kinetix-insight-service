#!/usr/bin/env bash
set -euo pipefail

REPO_ROOT="${1:-/kaggle/working/kinetix-insight-service}"
WORK_DIR="${2:-/tmp/a4_work}"
EXPORT_DIR="${3:-/kaggle/working/a4_export}"

export CUDA="12.8"
export TORCH_INSTALL="1"

PRDECT_COMMIT="32343a60b0257bf6d14964efbc32f5097201ce2b"
PRDECT_URL="https://huggingface.co/datasets/ZakyF/PRDECT-ID/resolve/${PRDECT_COMMIT}/PRDECT-ID%20Dataset.csv"
INDOBERT_COMMIT="c2cd0b51ddce6580eb35263b39b0a1e5fb0a39e2"
INDOBERT_BASE="https://huggingface.co/indobenchmark/indobert-base-p1/resolve/${INDOBERT_COMMIT}"

mkdir -p "${WORK_DIR}/indobert" \
  "${EXPORT_DIR}/a4_glmnet_baseline/LICENSES" \
  "${EXPORT_DIR}/a4_indobert_model/LICENSES" \
  "${EXPORT_DIR}/dataset/LICENSES"

echo "[1/5] Checking GPU and installing pure-R dependencies (S7, glmnet, torch, safetensors, cuda12.8)..."
nvidia-smi --query-gpu=name,memory.total,driver_version --format=csv || true
export DEBIAN_FRONTEND=noninteractive
apt-get update -qq
apt-get install -y -qq curl
for pkg in r-cran-s7 r-cran-matrix r-cran-glmnet r-cran-jsonlite r-cran-nanoparquet r-cran-torch r-cran-safetensors; do
  if apt-cache show "${pkg}" >/dev/null 2>&1; then
    apt-get install -y -qq "${pkg}"
  fi
done

Rscript -e '
  options(repos = c(CRAN = "https://cloud.r-project.org"), timeout = 900)
  needed <- c("S7", "Matrix", "glmnet", "jsonlite", "nanoparquet", "torch", "safetensors")
  missing <- needed[!vapply(needed, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing) > 0L) {
    install.packages(missing)
  }
  if (!requireNamespace("cuda12.8", quietly = TRUE)) {
    install.packages("cuda12.8", repos = c("https://mlverse.r-universe.dev", "https://cloud.r-project.org"))
  }
  if (!torch::torch_is_installed()) {
    torch::install_torch(type = "12.8")
  }
'

CUDA12_DIRS="$(find /usr/local/lib/R /usr/lib/R /root -name 'libcudart.so.12*' -printf '%h\n' 2>/dev/null | sort -u | paste -sd: || true)"
EXTRA_NVIDIA_DIRS="$(find /usr/local/lib/R /usr/lib/R /root -path '*cuda12.8*' -name '*.so*' -printf '%h\n' 2>/dev/null | sort -u | paste -sd: || true)"
export LD_LIBRARY_PATH="${CUDA12_DIRS}:${EXTRA_NVIDIA_DIRS}:${LD_LIBRARY_PATH:-}"

echo "[2/5] Downloading PRDECT-ID (CC BY 4.0) and archiving licence attribution..."
curl --retry 5 --retry-delay 2 -fsSL "${PRDECT_URL}" -o "${WORK_DIR}/prdect_id.csv"
sha256sum "${WORK_DIR}/prdect_id.csv" > "${EXPORT_DIR}/dataset/LICENSES/prdect_id.csv.sha256"
cat <<'EOF' > "${EXPORT_DIR}/dataset/LICENSES/ATTRIBUTION.txt"
PRDECT-ID: Product Reviews Dataset for Emotions Classification Tasks - Indonesian
DOI: 10.17632/574v66hf2v.1 (https://data.mendeley.com/datasets/574v66hf2v/1)
Paper: Sutoyo et al. (2022), Data in Brief, DOI: 10.1016/j.dib.2022.108554
Licence: CC BY 4.0 (https://creativecommons.org/licenses/by/4.0/)
Mirrored copy pinned at: ZakyF/PRDECT-ID commit 32343a60b0257bf6d14964efbc32f5097201ce2b

Pretrained backbone (A4 stretch): indobenchmark/indobert-base-p1
Commit: c2cd0b51ddce6580eb35263b39b0a1e5fb0a39e2
Licence: MIT
EOF
cp "${EXPORT_DIR}/dataset/LICENSES/ATTRIBUTION.txt" "${EXPORT_DIR}/a4_glmnet_baseline/LICENSES/"
cp "${EXPORT_DIR}/dataset/LICENSES/ATTRIBUTION.txt" "${EXPORT_DIR}/a4_indobert_model/LICENSES/"

echo "[3/5] Downloading indobenchmark/indobert-base-p1 (MIT) config, vocab, and converting legacy 2020 weights to safetensors..."
curl --retry 5 --retry-delay 2 -fsSL "${INDOBERT_BASE}/config.json" -o "${WORK_DIR}/indobert/config.json"
curl --retry 5 --retry-delay 2 -fsSL "${INDOBERT_BASE}/vocab.txt" -o "${WORK_DIR}/indobert/vocab.txt"
if [ ! -f "${WORK_DIR}/indobert/model.safetensors" ]; then
  curl --retry 5 --retry-delay 2 --speed-limit 20000 --speed-time 60 -fsSL "${INDOBERT_BASE}/pytorch_model.bin" -o "${WORK_DIR}/indobert/pytorch_model.bin"
  sha256sum "${WORK_DIR}/indobert/pytorch_model.bin" > "${EXPORT_DIR}/a4_indobert_model/LICENSES/indobert_pytorch_model.bin.sha256"
  python3 - "${WORK_DIR}/indobert/pytorch_model.bin" "${WORK_DIR}/indobert/model.safetensors" <<'PY'
import sys
import torch
from safetensors.torch import save_file
sd = torch.load(sys.argv[1], map_location="cpu", weights_only=False)
clean = {
    k: v.detach().cpu().contiguous().clone()
    for k, v in sd.items()
    if k.startswith(("embeddings.", "encoder.", "pooler.", "bert."))
}
save_file(clean, sys.argv[2])
print(f"Converted {len(clean)} IndoBERT tensors to {sys.argv[2]}")
PY
  rm -f "${WORK_DIR}/indobert/pytorch_model.bin"
fi

echo "[4/5] Training A4 baseline (TF-IDF + glmnet) and A4 stretch (Pure-R torch IndoBERT on GPU)..."
Rscript -e 'library(cuda12.8); library(torch); cat("CUDA ready:", torch::cuda_is_available(), "devices:", torch::cuda_device_count(), "\n")'
Rscript "${REPO_ROOT}/training/a4_review_emotion/train_a4_kaggle.R" \
  "${REPO_ROOT}" \
  "${WORK_DIR}/prdect_id.csv" \
  "${WORK_DIR}/indobert" \
  "${EXPORT_DIR}"

echo "[5/5] Verifying zero .rds and packaging /kaggle/working/a4_export.tar.gz..."
if find "${EXPORT_DIR}" -iname '*.rds' | grep -q .; then
  echo "ERROR: forbidden .rds file found in export" >&2
  exit 1
fi
tar -czf /kaggle/working/a4_export.tar.gz -C "${EXPORT_DIR}" .
ls -lh /kaggle/working/a4_export.tar.gz "${EXPORT_DIR}/a4_glmnet_baseline" "${EXPORT_DIR}/a4_indobert_model"
