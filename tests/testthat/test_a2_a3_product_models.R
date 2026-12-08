source(
  file.path(insight_repo_root, "training", "a2_a3_abo", "abo_parser.R"),
  local = FALSE,
  encoding = "UTF-8"
)
source(
  file.path(insight_repo_root, "training", "a2_a3_abo", "train_a2_a3_kaggle.R"),
  local = FALSE,
  encoding = "UTF-8"
)

testthat::test_that("kinetix_category_catalog and map_abo_product_type cover canonical categories", {
  cat_df <- kinetix_category_catalog()
  testthat::expect_equal(nrow(cat_df), 12L)
  testthat::expect_true(all(c("apparel", "footwear", "accessories") %in% cat_df$slug))
  testthat::expect_equal(map_abo_product_type("SHOES"), "footwear")
  testthat::expect_equal(map_abo_product_type("CELLULAR_PHONE_CASE"), "electronics")
  testthat::expect_equal(map_abo_product_type("HOME_LIGHTING_AND_LAMPS"), "home-furniture")
  testthat::expect_equal(map_abo_product_type("COFFEE"), "grocery-beverages")
  testthat::expect_equal(map_abo_product_type("UNKNOWN_UNMAPPED_THING"), "")
})

testthat::test_that("extract_quantity_cues parses English and Indonesian weight, volume, and pack cues", {
  c1 <- extract_quantity_cues("Indomie Mi Goreng 85g isi 5")
  testthat::expect_equal(c1$weight_grams, 85.0)
  testthat::expect_equal(c1$pack_count, 5.0)

  c2 <- extract_quantity_cues("Teh Botol Sosro 6x250ml")
  testthat::expect_equal(c2$volume_ml, 1500.0)
  testthat::expect_equal(c2$pack_count, 6.0)

  c3 <- extract_quantity_cues("Organic Coffee Beans 2.5 lb Bag")
  testthat::expect_gt(c3$weight_grams, 1130.0)
  testthat::expect_lt(c3$weight_grams, 1140.0)

  c4 <- extract_quantity_cues("Susu UHT Full Cream 1 Liter")
  testthat::expect_equal(c4$volume_ml, 1000.0)
})

testthat::test_that("ABO and Open Food Facts parsers normalize units and filter invalid rows", {
  abo_lines <- c(
    paste0(
      "{\"item_id\":\"B001\",\"item_name\":[{\"language_tag\":\"en_US\",\"value\":\"Leather Running Shoes\"}],",
      "\"brand\":[{\"language_tag\":\"en_US\",\"value\":\"TestBrand\"}],",
      "\"product_type\":[{\"value\":\"SHOES\"}],",
      "\"item_weight\":[{\"unit\":\"pounds\",\"value\":2.0}],",
      "\"item_dimensions\":{\"length\":{\"unit\":\"inches\",\"value\":12},",
      "\"width\":{\"unit\":\"inches\",\"value\":8},\"height\":{\"unit\":\"inches\",\"value\":5}}}"
    ),
    paste0(
      "{\"item_id\":\"B002\",\"item_name\":[{\"language_tag\":\"en_US\",\"value\":\"Unmapped Widget\"}],",
      "\"product_type\":[{\"value\":\"COMPLETELY_UNKNOWN\"}]}"
    )
  )

  parsed_abo <- parse_abo_jsonl_lines(abo_lines)
  testthat::expect_equal(nrow(parsed_abo), 1L)
  testthat::expect_equal(parsed_abo$category_slug[[1L]], "footwear")
  testthat::expect_gt(parsed_abo$weight_grams[[1L]], 900.0)
  testthat::expect_gt(parsed_abo$length_mm[[1L]], 300.0)

  off_json <- paste0(
    "{\"products\":[",
    "{\"code\":\"111\",\"product_name\":\"Instant Noodles\",\"product_name_id\":\"Mie Goreng Asli\",",
    "\"quantity\":\"80 g\",\"product_quantity\":80,\"product_quantity_unit\":\"g\"},",
    "{\"code\":\"222\",\"product_name\":\"Olive Oil\",\"quantity\":\"1 l\",",
    "\"product_quantity\":1000,\"product_quantity_unit\":\"ml\"}",
    "]}"
  )

  parsed_off <- parse_off_indonesia_pages(c(off_json))
  testthat::expect_equal(nrow(parsed_off), 2L)
  testthat::expect_equal(parsed_off$title[[1L]], "Mie Goreng Asli")
  testthat::expect_equal(parsed_off$weight_grams, c(80.0, 1000.0))
})

testthat::test_that("A2 and A3 training pipeline exports native LightGBM text models with zero .rds", {
  make_rows <- function(slug, titles, base_g) {
    n <- length(titles)
    return(
      data.frame(
        item_id = paste0(slug, "_", seq_len(n)),
        title = titles,
        description = paste("Quality", titles),
        brand = paste0("Brand", seq_len(n)),
        product_type = toupper(slug),
        category_slug = rep(slug, n),
        weight_grams = base_g + seq_len(n) * 15.0,
        length_mm = rep(200.0, n),
        width_mm = rep(150.0, n),
        height_mm = rep(100.0, n),
        stringsAsFactors = FALSE
      )
    )
  }

  abo_df <- do.call(
    rbind,
    list(
      make_rows("apparel", paste("Cotton T-Shirt Tee Shirt", 1:25, "250g"), 250.0),
      make_rows("footwear", paste("Leather Running Shoes Sneaker", 1:25, "950g"), 950.0),
      make_rows("electronics", paste("USB Phone Charger Cable Adapter", 1:25, "180g"), 180.0),
      make_rows("home-furniture", paste("Wooden Dining Chair Desk", 1:25, "6500g"), 6500.0),
      make_rows("grocery-beverages", paste("Organic Roasted Coffee Beans", 1:25, "500g"), 500.0)
    )
  )

  off_df <- data.frame(
    code = c("off1", "off2", "off3"),
    title = c("Kopi Arabika Bubuk", "Teh Melati Celup", "Biskuit Coklat"),
    quantity = c("250 g", "100 g", "150 g"),
    title_with_qty = c("Kopi Arabika Bubuk 250 g", "Teh Melati Celup 100 g", "Biskuit Coklat 150 g"),
    category_slug = rep("grocery-beverages", 3L),
    weight_grams = c(250.0, 100.0, 150.0),
    stringsAsFactors = FALSE
  )

  out_dir <- tempfile("a2-a3-fixture-")
  on.exit(unlink(out_dir, recursive = TRUE), add = TRUE)

  fake_writer <- function(df, dir_path, name) {
    p <- file.path(dir_path, paste0(name, ".json"))
    jsonlite::write_json(df, p, auto_unbox = TRUE)
    return(p)
  }

  report <- run_a2_a3_training_pipeline(
    abo_df = abo_df,
    off_id_df = off_df,
    export_dir = out_dir,
    n_buckets_a2 = 256L,
    n_buckets_a3 = 256L,
    nrounds_a2 = 20L,
    nrounds_a3 = 20L,
    nthreads = 2L,
    seed = 42L,
    dataset_writer = fake_writer
  )

  testthat::expect_true(file.exists(file.path(out_dir, "a2_weight_model", "weight_q10.txt")))
  testthat::expect_true(file.exists(file.path(out_dir, "a2_weight_model", "weight_q50.txt")))
  testthat::expect_true(file.exists(file.path(out_dir, "a2_weight_model", "weight_q90.txt")))
  testthat::expect_true(file.exists(file.path(out_dir, "a3_category_model", "category_lgb.txt")))
  testthat::expect_equal(length(scan_forbidden_rds_files(out_dir)), 0L)
  testthat::expect_equal(report$counts$off_id_eval, 3L)

  reloaded <- lightgbm::lgb.load(file.path(out_dir, "a2_weight_model", "weight_q50.txt"))
  testthat::expect_true(inherits(reloaded, "lgb.Booster"))
})
