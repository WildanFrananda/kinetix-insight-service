source(
  file.path(insight_repo_root, "training", "a4_review_emotion", "train_a4_kaggle.R"),
  local = FALSE,
  encoding = "UTF-8"
)

testthat::test_that("review_text_features normalizes Indonesian slang and builds TF-IDF vocabulary", {
  testthat::expect_equal(normalize_review_text("Bagusssss banget!!! https://x.id"), "baguss banget!!!")
  testthat::expect_equal(emotion_to_sentiment("happy"), "positive")
  testthat::expect_equal(emotion_to_sentiment("love"), "positive")
  testthat::expect_equal(emotion_to_sentiment("anger"), "negative")
  testthat::expect_equal(emotion_to_sentiment("fear"), "negative")
  testthat::expect_equal(emotion_to_sentiment("sadness"), "negative")

  grams <- extract_review_ngrams("Barang bagus banget!")
  testthat::expect_true("f:has_excl" %in% grams)
  testthat::expect_true("w:bagus" %in% grams)
  testthat::expect_true("b:barang_bagus" %in% grams)
})

testthat::test_that("pure-R wordpiece_tokenizer matches IndoBERT special IDs and subword splitting", {
  vocab <- build_wordpiece_vocab(
    c("[PAD]", "[UNK]", "[CLS]", "[SEP]", "[MASK]", "barang", "bagus", "##nya", "banget", "!")
  )
  testthat::expect_equal(vocab$pad_id, 0L)
  testthat::expect_equal(vocab$unk_id, 1L)
  testthat::expect_equal(vocab$cls_id, 2L)
  testthat::expect_equal(vocab$sep_id, 3L)

  enc <- tokenize_wordpiece_ids("Barang bagusnya banget!", vocab, max_len = 10L)
  testthat::expect_equal(enc$input_ids, c(2L, 5L, 6L, 7L, 8L, 9L, 3L, 0L, 0L, 0L))
  testthat::expect_equal(enc$attention_mask, c(1L, 1L, 1L, 1L, 1L, 1L, 1L, 0L, 0L, 0L))
  testthat::expect_equal(enc$token_count, 7L)
})

testthat::test_that("A4 glmnet baseline trains, exports pure JSON with zero .rds, and matches R inference", {
  make_em_rows <- function(emotion, templates, n_each) {
    revs <- vapply(
      seq_len(n_each),
      function(i) {
        return(sprintf("%s ulasan produk ke %d", templates[[((i - 1L) %% length(templates)) + 1L]], i))
      },
      ""
    )
    return(
      data.frame(
        "Customer Review" = revs,
        "Emotion" = rep(emotion, n_each),
        "Sentiment" = rep(emotion_to_sentiment(emotion), n_each),
        "Category" = rep("Electronics", n_each),
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
    )
  }

  raw_df <- do.call(
    rbind,
    list(
      make_em_rows("anger", c("barang rusak parah penjual bohong!", "kecewa berat pengiriman lambat sekali!"), 20L),
      make_em_rows("fear", c("takut barang palsu ragu kuatir rusak", "khawatir tidak ori takut cepat rusak"), 20L),
      make_em_rows("happy", c("barang bagus pengiriman cepat puas mantap", "mantap berfungsi baik respon ramah"), 20L),
      make_em_rows(
        "love",
        c("suka banget cinta produk ini terbaik favorit", "jatuh cinta kualitas super bagus sekali"),
        20L
      ),
      make_em_rows(
        "sadness",
        c("sedih barang penyok tidak sesuai harapan", "sayang sekali cacat bikin sedih kecewa"),
        20L
      )
    )
  )

  out_dir <- tempfile("a4-fixture-")
  on.exit(unlink(out_dir, recursive = TRUE), add = TRUE)

  fake_writer <- function(df, dir_path, name) {
    p <- file.path(dir_path, paste0(name, ".json"))
    jsonlite::write_json(df, p, auto_unbox = TRUE)
    return(p)
  }

  report <- run_a4_training_pipeline(
    raw_df = raw_df,
    export_dir = out_dir,
    indobert_dir = NULL,
    min_df = 1L,
    max_features = 500L,
    seed = 42L,
    dataset_writer = fake_writer
  )

  json_path <- file.path(out_dir, "a4_glmnet_baseline", "glmnet_emotion.json")
  testthat::expect_true(file.exists(json_path))
  testthat::expect_equal(length(scan_forbidden_rds_files(out_dir)), 0L)
  testthat::expect_gt(report$glmnet_baseline$test$macro_f1, 0.70)

  raw_m <- jsonlite::fromJSON(json_path, simplifyVector = TRUE)
  w_mat <- if (is.matrix(raw_m$weights)) raw_m$weights else do.call(rbind, raw_m$weights)
  loaded_m <- list(
    classes = as.character(raw_m$classes),
    vocab = prepare_review_tfidf_index(raw_m$terms, raw_m$idf),
    intercepts = as.double(raw_m$intercepts),
    weight_matrix = w_mat
  )
  probs <- predict_linear_emotion_probs("barang bagus pengiriman cepat puas mantap", loaded_m)
  testthat::expect_equal(names(which.max(probs)), "happy")
  testthat::expect_equal(sum(probs), 1.0, tolerance = 1e-6)
})
