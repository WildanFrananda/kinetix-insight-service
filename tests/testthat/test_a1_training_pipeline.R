source(
  file.path(insight_repo_root, "training", "a1_address_parser", "osm_parser.R"),
  local = FALSE,
  encoding = "UTF-8"
)
source(
  file.path(insight_repo_root, "training", "a1_address_parser", "train_a1_kaggle.R"),
  local = FALSE,
  encoding = "UTF-8"
)
source(
  file.path(insight_repo_root, "training", "a1_address_parser", "export_crf_weights.R"),
  local = FALSE,
  encoding = "UTF-8"
)

testthat::test_that("decode_opl_text and parse_opl_tags decode Osmium OPL hex escapes cleanly", {
  raw_line <- paste0(
    "n12345 v2 dV c1 t2026-12-01T00:00:00Z i1 umapper ",
    "Taddr:street=Jalan%20%Jend.%20%Sudirman%2c%%20%Kav.%20%5,addr:housenumber=12A,",
    "addr:city=Jakarta%20%Selatan,addr:postcode=12190,note=100%25%%20%ok%3d%true ",
    "x106.8229 y-6.2088"
  )

  tags <- parse_opl_tags(raw_line)
  testthat::expect_equal(tags[["addr:street"]], "Jalan Jend. Sudirman, Kav. 5")
  testthat::expect_equal(tags[["addr:housenumber"]], "12A")
  testthat::expect_equal(tags[["addr:city"]], "Jakarta Selatan")
  testthat::expect_equal(tags[["addr:postcode"]], "12190")
  testthat::expect_equal(tags[["note"]], "100% ok=true")
})

testthat::test_that("OSM OPL extractors exclude held-out test streets from training streets", {
  highway_lines <- c(
    "w1 v1 dV c1 t2026-12-01T00:00:00Z i1 ua Thighway=primary,name=Jalan%20%Sudirman Nn101,n102,n103",
    "w2 v1 dV c1 t2026-12-01T00:00:00Z i1 ua Thighway=residential,name=Jalan%20%Mawar Nn201,n202",
    "w3 v1 dV c1 t2026-12-01T00:00:00Z i1 ua Thighway=residential,name=Gang%20%Melati Nn301,n302",
    "w4 v1 dV c1 t2026-12-01T00:00:00Z i1 ua Tbuilding=yes,name=Mall%20%Besar Nn401,n402"
  )

  addr_lines <- c(
    paste0(
      "n10 v1 dV c1 t2026-12-01T00:00:00Z i1 ua ",
      "Taddr:street=Jl.%20%Sudirman,addr:housenumber=10,addr:city=Jakarta%20%Pusat,addr:postcode=10220 ",
      "x106.82 y-6.20"
    ),
    "n11 v1 dV c1 t2026-12-01T00:00:00Z i1 ua Taddr:street=Jalan%20%Sendirian x106.83 y-6.21"
  )

  streets <- extract_streets_from_opl_lines(highway_lines)
  testthat::expect_equal(streets, c("Gang Melati", "Jalan Mawar", "Jalan Sudirman"))

  real_osm <- extract_osm_addresses_opl(addr_lines, max_records = 100L)
  testthat::expect_equal(length(real_osm), 1L)
  testthat::expect_equal(real_osm[[1L]]$gold$street, "Jl. Sudirman")
  testthat::expect_equal(real_osm[[1L]]$gold$number, "10")
  testthat::expect_equal(real_osm[[1L]]$gold$postal_code, "10220")

  leak_free <- exclude_heldout_streets(streets, real_osm)
  testthat::expect_equal(leak_free, c("Gang Melati", "Jalan Mawar"))
})

testthat::test_that("run_a1_training_pipeline exports non-rds artefacts and real OSM eval report", {
  work_dir <- tempfile("a1-train-fixture-")
  export_dir <- file.path(work_dir, "export")
  dir.create(work_dir, recursive = TRUE)
  on.exit(unlink(work_dir, recursive = TRUE), add = TRUE)

  wilayah_sql <- file.path(work_dir, "wilayah.sql")
  writeLines(
    c(
      "('31','DKI Jakarta'),",
      "('31.71','Kota Adm. Jakarta Pusat'),",
      "('31.71.06','Menteng'),",
      "('31.71.06.1001','Menteng'),",
      "('31.71.06.1002','Pegangsaan'),",
      "('32','Jawa Barat'),",
      "('32.73','Kota Bandung'),",
      "('32.73.09','Lengkong'),",
      "('32.73.09.1001','Cijagra'),",
      "('35','Jawa Timur'),",
      "('35.78','Kota Surabaya'),",
      "('35.78.08','Gubeng'),",
      "('35.78.08.1001','Gubeng');"
    ),
    wilayah_sql
  )

  highways_opl <- file.path(work_dir, "highways.opl")
  writeLines(
    c(
      "w1 v1 dV c1 t2026-12-01T00:00:00Z i1 ua Thighway=primary,name=Jalan%20%Merdeka Nn1,n2",
      "w2 v1 dV c1 t2026-12-01T00:00:00Z i1 ua Thighway=primary,name=Jalan%20%Asia%20%Afrika Nn3,n4",
      "w3 v1 dV c1 t2026-12-01T00:00:00Z i1 ua Thighway=residential,name=Jalan%20%Braga Nn5,n6",
      "w4 v1 dV c1 t2026-12-01T00:00:00Z i1 ua Thighway=residential,name=Jalan%20%Diponegoro Nn7,n8",
      "w5 v1 dV c1 t2026-12-01T00:00:00Z i1 ua Thighway=residential,name=Jalan%20%Pemuda Nn9,n10",
      "w6 v1 dV c1 t2026-12-01T00:00:00Z i1 ua Thighway=primary,name=Jalan%20%Thamrin Nn11,n12",
      "w7 v1 dV c1 t2026-12-01T00:00:00Z i1 ua Thighway=primary,name=Jalan%20%Gatot%20%Subroto Nn13,n14"
    ),
    highways_opl
  )

  addr_opl <- file.path(work_dir, "addr.opl")
  writeLines(
    c(
      paste0(
        "n1 v1 dV c1 t2026-12-01T00:00:00Z i1 ua Taddr:street=Jalan%20%Thamrin,addr:housenumber=15,",
        "addr:suburb=Menteng,addr:city=Jakarta%20%Pusat,addr:postcode=10310 x106.82 y-6.19"
      ),
      paste0(
        "n2 v1 dV c1 t2026-12-01T00:00:00Z i1 ua Taddr:street=Jalan%20%Gatot%20%Subroto,addr:housenumber=88A,",
        "addr:suburb=Cijagra,addr:district=Lengkong,addr:city=Bandung,addr:postcode=40265 x107.61 y-6.92"
      )
    ),
    addr_opl
  )

  fake_writer <- function(df, out_dir, split_name) {
    out_path <- file.path(out_dir, paste0(split_name, ".json"))
    jsonlite::write_json(df, out_path, auto_unbox = TRUE)
    return(out_path)
  }

  report <- run_a1_training_pipeline(
    wilayah_sql_path = wilayah_sql,
    highways_opl_path = highways_opl,
    addr_opl_path = addr_opl,
    export_dir = export_dir,
    train_count = 80L,
    val_count = 16L,
    test_max = 10L,
    max_iter = 35L,
    seed = 77L,
    dataset_writer = fake_writer
  )

  testthat::expect_equal(report$counts$streets_excluded_for_leakage, 2L)
  testthat::expect_equal(report$counts$test_osm_real, 2L)
  testthat::expect_true(file.exists(file.path(export_dir, "model", "address.crfsuite")))
  testthat::expect_true(file.exists(file.path(export_dir, "model", "gazetteer.json")))
  testthat::expect_true(file.exists(file.path(export_dir, "model", "manifest.json")))
  testthat::expect_true(file.exists(file.path(export_dir, "model", "eval_report.json")))
  testthat::expect_true(file.exists(file.path(export_dir, "dataset", "source_metadata.json")))
  testthat::expect_equal(length(scan_forbidden_rds_files(export_dir)), 0L)

  weights_path <- file.path(export_dir, "model", "crf_weights.json")
  export_crf_weights_json(
    file.path(export_dir, "model", "address.crfsuite"),
    weights_path,
    model_commit = "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"
  )
  testthat::expect_true(file.exists(weights_path))
  exported <- jsonlite::fromJSON(weights_path, simplifyVector = FALSE)
  testthat::expect_true(length(exported$labels) >= 2L)
  testthat::expect_equal(length(exported$transitions), length(exported$labels))
  testthat::expect_equal(exported$model_commit, "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa")
})
