build_inference_sparse_row <- function(
  title,
  description,
  category_slug,
  length_mm,
  width_mm,
  height_mm,
  n_buckets,
  include_category
) {
  cat_arg <- if (isTRUE(include_category)) as.character(category_slug) else ""
  dense <- build_product_dense_matrix(
    titles = as.character(title),
    descriptions = as.character(description),
    category_slugs = cat_arg,
    length_mm = as.double(length_mm),
    width_mm = as.double(width_mm),
    height_mm = as.double(height_mm)
  )
  dense_sparse <- Matrix::Matrix(dense, sparse = TRUE)

  triplets <- build_hashed_triplets(paste(title, description), n_buckets = as.integer(n_buckets))
  text_sparse <- Matrix::sparseMatrix(
    i = triplets$i,
    j = triplets$j,
    x = triplets$x,
    dims = c(triplets$nrow, triplets$ncol)
  )

  combined <- Matrix::cbind2(dense_sparse, text_sparse)
  colnames(combined) <- c(product_dense_feature_names(), paste0("h_", seq_len(as.integer(n_buckets))))
  return(combined)
}

load_weight_model_slot <- function(model_dir, alias_name = "live") {
  bad_rds <- scan_forbidden_rds_files(model_dir)
  if (length(bad_rds) > 0L) {
    stop("forbidden .rds artefact detected in model directory", call. = FALSE)
  }

  slot_dir <- file.path(model_dir, "shipping_weight", alias_name)
  manifest_path <- file.path(slot_dir, "manifest.json")
  if (!file.exists(manifest_path)) {
    return(new_unavailable_weight_port())
  }

  manifest <- jsonlite::fromJSON(manifest_path, simplifyVector = TRUE)
  if (!grepl("^[0-9a-f]{40}$", as.character(manifest$commit_sha))) {
    stop(sprintf("manifest %s must carry a 40-char hex commit_sha", manifest_path), call. = FALSE)
  }

  desc <- new_model_descriptor(
    model_id = as.character(manifest$model_id),
    model_version = as.character(manifest$model_version),
    format = as.character(manifest$format),
    commit_sha = as.character(manifest$commit_sha)
  )

  if (!identical(desc@format, "lightgbm_text")) {
    stop(sprintf("unsupported shipping_weight model format: %s", desc@format), call. = FALSE)
  }

  q10_path <- file.path(slot_dir, as.character(manifest$model_files$q10))
  q50_path <- file.path(slot_dir, as.character(manifest$model_files$q50))
  q90_path <- file.path(slot_dir, as.character(manifest$model_files$q90))
  for (p in c(q10_path, q50_path, q90_path)) {
    if (!file.exists(p) || grepl("\\.rds$", p, ignore.case = TRUE)) {
      stop(sprintf("invalid or missing LightGBM weight model file: %s", p), call. = FALSE)
    }
  }

  m_q10 <- lightgbm::lgb.load(q10_path)
  m_q50 <- lightgbm::lgb.load(q50_path)
  m_q90 <- lightgbm::lgb.load(q90_path)
  n_buckets <- as.integer(manifest$n_hash_buckets)

  return(
    list(
      is_ready = function() {
        return(TRUE)
      },
      descriptor = function() {
        return(desc)
      },
      estimate_weight = function(title, description, category_slug, length_mm, width_mm, height_mm) {
        x_row <- build_inference_sparse_row(
          title = title,
          description = description,
          category_slug = category_slug,
          length_mm = length_mm,
          width_mm = width_mm,
          height_mm = height_mm,
          n_buckets = n_buckets,
          include_category = TRUE
        )
        p10 <- max(1.0, min(1000000.0, expm1(as.double(stats::predict(m_q10, x_row))[[1L]])))
        p50 <- max(p10, min(1000000.0, expm1(as.double(stats::predict(m_q50, x_row))[[1L]])))
        p90 <- max(p50, min(1000000.0, expm1(as.double(stats::predict(m_q90, x_row))[[1L]])))
        spread <- max(0.0, log1p(p90) - log1p(p10))
        conf <- 1.0 / (1.0 + spread)
        return(
          new_weight_estimate(
            lower_grams = p10,
            median_grams = p50,
            upper_grams = p90,
            confidence = conf
          )
        )
      }
    )
  )
}

load_category_model_slot <- function(model_dir, alias_name = "live") {
  bad_rds <- scan_forbidden_rds_files(model_dir)
  if (length(bad_rds) > 0L) {
    stop("forbidden .rds artefact detected in model directory", call. = FALSE)
  }

  slot_dir <- file.path(model_dir, "category_suggest", alias_name)
  manifest_path <- file.path(slot_dir, "manifest.json")
  if (!file.exists(manifest_path)) {
    return(new_unavailable_category_port())
  }

  manifest <- jsonlite::fromJSON(manifest_path, simplifyVector = TRUE)
  if (!grepl("^[0-9a-f]{40}$", as.character(manifest$commit_sha))) {
    stop(sprintf("manifest %s must carry a 40-char hex commit_sha", manifest_path), call. = FALSE)
  }

  desc <- new_model_descriptor(
    model_id = as.character(manifest$model_id),
    model_version = as.character(manifest$model_version),
    format = as.character(manifest$format),
    commit_sha = as.character(manifest$commit_sha)
  )

  if (!identical(desc@format, "lightgbm_text")) {
    stop(sprintf("unsupported category_suggest model format: %s", desc@format), call. = FALSE)
  }

  model_path <- file.path(slot_dir, as.character(manifest$model_file))
  if (!file.exists(model_path) || grepl("\\.rds$", model_path, ignore.case = TRUE)) {
    stop(sprintf("invalid or missing LightGBM category model file: %s", model_path), call. = FALSE)
  }

  m_cat <- lightgbm::lgb.load(model_path)
  n_buckets <- as.integer(manifest$n_hash_buckets)
  cat_df <- kinetix_category_catalog()

  return(
    list(
      is_ready = function() {
        return(TRUE)
      },
      descriptor = function() {
        return(desc)
      },
      suggest_category = function(title, description, length_mm, width_mm, height_mm, top_k) {
        x_row <- build_inference_sparse_row(
          title = title,
          description = description,
          category_slug = "",
          length_mm = length_mm,
          width_mm = width_mm,
          height_mm = height_mm,
          n_buckets = n_buckets,
          include_category = FALSE
        )
        raw_probs <- as.double(stats::predict(m_cat, x_row))
        ord <- order(raw_probs, decreasing = TRUE)
        limit <- min(as.integer(top_k), nrow(cat_df))
        out <- vector("list", limit)
        for (i in seq_len(limit)) {
          idx <- ord[[i]]
          out[[i]] <- new_category_suggestion(
            category_slug = cat_df$slug[[idx]],
            category_name = cat_df$name[[idx]],
            score = raw_probs[[idx]]
          )
        }
        return(out)
      }
    )
  )
}
