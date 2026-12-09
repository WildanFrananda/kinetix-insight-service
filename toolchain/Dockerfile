FROM alpine:3.22.2@sha256:4b7ce07002c69e8f3d704a9c5d6fd3053be500b7f1c69fc0d80990c2ad8dd412 AS step

ARG TARGETARCH

COPY step.sha256 /tmp/step.sha256

RUN tarball="step_linux_0.30.2_${TARGETARCH}.tar.gz" \
 && wget -q -O "/tmp/$tarball" "https://github.com/smallstep/cli/releases/download/v0.30.2/$tarball" \
 && cd /tmp \
 && grep " $tarball\$" step.sha256 | sha256sum -c - \
 && tar -xzf "/tmp/$tarball" -C /tmp \
 && install -m 0755 /tmp/step_0.30.2/bin/step /step

FROM rocker/r-ver:4.6.2@sha256:b344cf44c8cfb787d9e091cb88a9694fbc771e7600edaa7b545030babfc05bf3

RUN apt-get update \
 && apt-get upgrade -y --no-install-recommends \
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
    libxml2-dev \
    make \
    openssl \
    pkgconf \
    protobuf-compiler \
    protobuf-compiler-grpc \
    zlib1g-dev \
 && rm -rf /var/lib/apt/lists/*

COPY --from=step /step /usr/local/bin/step

RUN MAKEFLAGS="-j$(nproc)" R -q -e 'options(repos = c(CRAN = "https://cloud.r-project.org"), timeout = 600, download.file.method = "curl", download.file.extra = "--retry 5 --retry-delay 2 --retry-all-errors -fsSL"); install.packages("renv"); renv::install(c("rgrpc", "RProtoBuf", "httpuv", "later", "jsonlite", "crfsuite@0.4.2", "testthat", "lintr", "styler", "xml2"), library = "/usr/local/lib/R/site-library", prompt = FALSE); pkgs <- c("renv", "rgrpc", "RProtoBuf", "httpuv", "later", "jsonlite", "crfsuite", "testthat", "lintr", "styler", "xml2"); for (p in pkgs) if (!requireNamespace(p, quietly = TRUE)) stop("missing package: ", p); stopifnot(rgrpc::grpc_available())'

RUN MAKEFLAGS="-j$(nproc)" R -q -e 'options(repos = c(CRAN = "https://cloud.r-project.org"), timeout = 600, download.file.method = "curl", download.file.extra = "--retry 5 --retry-delay 2 --retry-all-errors -fsSL"); renv::install("languageserver", library = "/usr/local/lib/R/site-library", prompt = FALSE); stopifnot(requireNamespace("languageserver", quietly = TRUE))'

RUN MAKEFLAGS="-j$(nproc)" R -q -e 'options(repos = c(CRAN = "https://cloud.r-project.org"), timeout = 600, download.file.method = "curl", download.file.extra = "--retry 5 --retry-delay 2 --retry-all-errors -fsSL"); renv::install("lightgbm@4.7.0", library = "/usr/local/lib/R/site-library", prompt = FALSE); stopifnot(requireNamespace("lightgbm", quietly = TRUE), requireNamespace("Matrix", quietly = TRUE))'

RUN MAKEFLAGS="-j$(nproc)" R -q -e 'options(repos = c(CRAN = "https://cloud.r-project.org"), timeout = 600, download.file.method = "curl", download.file.extra = "--retry 5 --retry-delay 2 --retry-all-errors -fsSL"); renv::install(c("S7", "glmnet"), library = "/usr/local/lib/R/site-library", prompt = FALSE); stopifnot(requireNamespace("S7", quietly = TRUE), requireNamespace("glmnet", quietly = TRUE))'
