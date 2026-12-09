FROM rocker/r-ver:4.6.2@sha256:b344cf44c8cfb787d9e091cb88a9694fbc771e7600edaa7b545030babfc05bf3 AS builder

RUN apt-get update \
 && apt-get install -y --no-install-recommends \
    ca-certificates \
    cmake \
    curl \
    g++ \
    git \
    libgrpc++-dev \
    libprotobuf-dev \
    libprotoc-dev \
    libssl-dev \
    libuv1-dev \
    make \
    pkgconf \
    protobuf-compiler \
    protobuf-compiler-grpc \
    zlib1g-dev \
 && rm -rf /var/lib/apt/lists/*

WORKDIR /src

COPY DESCRIPTION renv.lock ./

RUN mkdir -p /opt/insight-r-lib \
 && MAKEFLAGS="-j$(nproc)" R -q -e 'options(repos = c(CRAN = "https://cloud.r-project.org"), timeout = 600, download.file.method = "curl", download.file.extra = "--retry 5 --retry-delay 2 --retry-all-errors -fsSL"); install.packages("renv"); renv::restore(project = "/src", library = "/opt/insight-r-lib", packages = c("rgrpc", "RProtoBuf", "httpuv", "later", "jsonlite", "crfsuite", "lightgbm", "S7"), prompt = FALSE); .libPaths(c("/opt/insight-r-lib", .libPaths())); stopifnot(rgrpc::grpc_available(), requireNamespace("crfsuite", quietly = TRUE), requireNamespace("lightgbm", quietly = TRUE), requireNamespace("S7", quietly = TRUE))'

COPY bin/sync-contracts ./bin/sync-contracts

RUN sh bin/sync-contracts

FROM rocker/r-ver:4.6.2@sha256:b344cf44c8cfb787d9e091cb88a9694fbc771e7600edaa7b545030babfc05bf3 AS final

ARG KINETIX_INSIGHT_SERVICE_VERSION=dev

RUN apt-get update \
 && apt-get upgrade -y --no-install-recommends \
 && apt-get install -y --no-install-recommends \
    ca-certificates \
    curl \
    libgomp1 \
    libgrpc++1.51t64 \
    libgrpc29t64 \
    libprotobuf32t64 \
    libssl3t64 \
    libuv1t64 \
    zlib1g \
 && rm -rf /var/lib/apt/lists/* \
 && groupadd --system --gid 10001 insight \
 && useradd --system --uid 10001 --gid 10001 --no-create-home insight \
 && mkdir -p /app /var/lib/insight/models \
 && chown -R 10001:10001 /app /var/lib/insight

WORKDIR /app

COPY --from=builder /opt/insight-r-lib /opt/insight-r-lib
COPY --from=builder --chown=10001:10001 /src/.contracts/proto /app/.contracts/proto
COPY --chown=10001:10001 R /app/R

ENV R_LIBS_SITE=/opt/insight-r-lib:/usr/local/lib/R/site-library:/usr/local/lib/R/library
ENV KINETIX_INSIGHT_SERVICE_VERSION=${KINETIX_INSIGHT_SERVICE_VERSION}

USER 10001:10001

EXPOSE 8015 50061

HEALTHCHECK --interval=10s --timeout=5s --start-period=20s --retries=3 \
    CMD curl -fsS http://127.0.0.1:8015/health/ready > /dev/null || exit 1

ENTRYPOINT ["Rscript", "/app/R/main.R"]
