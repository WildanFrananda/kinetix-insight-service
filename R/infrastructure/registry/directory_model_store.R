scan_forbidden_rds_files <- function(model_dir) {
  if (!dir.exists(model_dir)) {
    return(character(0))
  }

  found <- list.files(
    path = model_dir,
    pattern = "\\.rds$",
    ignore.case = TRUE,
    recursive = TRUE,
    full.names = TRUE
  )

  return(found)
}

load_address_model_slot <- function(model_dir, alias_name = "live") {
  bad_rds <- scan_forbidden_rds_files(model_dir)
  if (length(bad_rds) > 0L) {
    stop("forbidden .rds artefact detected in model directory", call. = FALSE)
  }

  slot_dir <- file.path(model_dir, "address_parser", alias_name)
  manifest_path <- file.path(slot_dir, "manifest.json")
  if (!file.exists(manifest_path)) {
    return(
      list(
        is_ready = function() {
          return(FALSE)
        },
        descriptor = function() {
          return(NULL)
        },
        parse_tokens = function(tokens) {
          stop("address_parser model slot is not loaded")
        }
      )
    )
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

  gaz_path <- file.path(slot_dir, "gazetteer.json")
  raw_gazetteer <- if (file.exists(gaz_path)) {
    jsonlite::fromJSON(gaz_path, simplifyVector = TRUE)
  } else {
    list(villages = character(0), districts = character(0), cities = character(0), provinces = character(0))
  }
  gazetteer <- prepare_gazetteer_sets(raw_gazetteer)

  if (identical(desc$format, "gazetteer")) {
    return(
      list(
        is_ready = function() {
          return(TRUE)
        },
        descriptor = function() {
          return(desc)
        },
        parse_tokens = function(tokens) {
          return(tag_with_gazetteer(tokens, gazetteer))
        }
      )
    )
  }

  if (identical(desc$format, "crfsuite")) {
    crf_file <- file.path(slot_dir, as.character(manifest$model_file))
    if (!file.exists(crf_file) || grepl("\\.rds$", crf_file, ignore.case = TRUE)) {
      stop(sprintf("invalid or missing crfsuite model file: %s", crf_file), call. = FALSE)
    }

    crf_model <- crfsuite::as.crf(crf_file)
    attr_cols <- as.character(manifest$feature_columns)

    return(
      list(
        is_ready = function() {
          return(TRUE)
        },
        descriptor = function() {
          return(desc)
        },
        parse_tokens = function(tokens) {
          feat_df <- build_crf_token_features(tokens, gazetteer)
          crf_data <- crfsuite::crf_cbind_attributes(
            feat_df,
            terms = attr_cols,
            by = "doc_id"
          )
          pred <- stats::predict(crf_model, newdata = crf_data, group = crf_data$doc_id)
          conf <- if (!is.null(pred$marginal) && length(pred$marginal) > 0L) {
            mean(as.double(pred$marginal), na.rm = TRUE)
          } else {
            1.0
          }
          return(
            list(
              parsed = assemble_tagged_address(tokens, as.character(pred$label)),
              confidence = conf
            )
          )
        }
      )
    )
  }

  stop(sprintf("unsupported address_parser model format: %s", desc$format), call. = FALSE)
}
