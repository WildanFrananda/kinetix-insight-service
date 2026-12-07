FROM rocker/r-ver:4.6.2@sha256:b344cf44c8cfb787d9e091cb88a9694fbc771e7600edaa7b545030babfc05bf3

ARG HF_MODEL_REPO=WildanFrananda/indonesian-address-crf
ARG HF_MODEL_COMMIT=cbe8b510a9b54c5700c4f3bf1a75ff7d987e912f

ENV R_REMOTES_NO_ERRORS_FROM_WARNINGS=true
ENV A1_MODEL_DIR=/app/model

RUN apt-get update && apt-get install -y --no-install-recommends \
    ca-certificates \
    curl \
    libcurl4-openssl-dev \
    libssl-dev \
    zlib1g-dev \
  && rm -rf /var/lib/apt/lists/*

RUN MAKEFLAGS="-j$(nproc)" Rscript -e ' \
  options(timeout = 600, download.file.method = "curl", download.file.extra = "--retry 5 --retry-delay 2 -fsSL"); \
  install.packages(c("shiny", "jsonlite", "data.table"), repos = "https://cloud.r-project.org"); \
  install.packages("https://cran.r-project.org/src/contrib/Archive/crfsuite/crfsuite_0.4.2.tar.gz", repos = NULL, type = "source") \
'

RUN useradd -m -u 1000 user \
  && mkdir -p /app/model /app/domain \
  && chown -R user:user /app

WORKDIR /app
COPY --chown=user:user domain/ /app/domain/
COPY --chown=user:user app.R /app/app.R

RUN echo "${HF_MODEL_COMMIT}" | grep -Eq '^[0-9a-f]{40}$' \
  && curl -fsSL "https://huggingface.co/${HF_MODEL_REPO}/resolve/${HF_MODEL_COMMIT}/address.crfsuite" -o /app/model/address.crfsuite \
  && curl -fsSL "https://huggingface.co/${HF_MODEL_REPO}/resolve/${HF_MODEL_COMMIT}/gazetteer.json" -o /app/model/gazetteer.json \
  && curl -fsSL "https://huggingface.co/${HF_MODEL_REPO}/resolve/${HF_MODEL_COMMIT}/manifest.json" -o /app/model/manifest.json \
  && chown -R user:user /app/model

USER 1000:1000
EXPOSE 7860

CMD ["Rscript", "-e", "shiny::runApp('/app', host = '0.0.0.0', port = 7860L)"]
