load_space_domain <- function() {
  domain_files <- c(
    file.path("domain", "parsed_address.R"),
    file.path("domain", "address_tokenizer.R"),
    file.path("domain", "address_features.R"),
    file.path("domain", "address_gazetteer_baseline.R")
  )

  for (path in domain_files) {
    if (!file.exists(path)) {
      stop(sprintf("missing required domain file: %s", path), call. = FALSE)
    }
    source(path, local = FALSE, encoding = "UTF-8")
  }

  return(invisible(TRUE))
}

load_space_model <- function() {
  model_dir <- Sys.getenv("A1_MODEL_DIR", unset = "")
  if (!nzchar(model_dir)) {
    stop("A1_MODEL_DIR must be configured", call. = FALSE)
  }

  manifest_path <- file.path(model_dir, "manifest.json")
  gaz_path <- file.path(model_dir, "gazetteer.json")
  manifest <- jsonlite::fromJSON(manifest_path, simplifyVector = TRUE)
  crf_path <- file.path(model_dir, as.character(manifest$model_file))
  if (!file.exists(crf_path) || grepl("\\.rds$", crf_path, ignore.case = TRUE)) {
    stop(sprintf("invalid crfsuite model file: %s", crf_path), call. = FALSE)
  }

  raw_gaz <- jsonlite::fromJSON(gaz_path, simplifyVector = TRUE)
  return(
    list(
      manifest = manifest,
      crf = crfsuite::as.crf(crf_path),
      gazetteer = prepare_gazetteer_sets(raw_gaz),
      feature_columns = as.character(manifest$feature_columns)
    )
  )
}

parse_with_space_crf <- function(bundle, raw_text) {
  tokens <- tokenize_address(raw_text)
  if (length(tokens) == 0L) {
    return(
      list(
        tokens = character(0),
        labels = character(0),
        parsed = new_parsed_address(),
        confidence = 0.0
      )
    )
  }

  feat_df <- build_crf_token_features(tokens, bundle$gazetteer, doc_id = 1L)
  crf_x <- crfsuite::crf_cbind_attributes(feat_df, terms = bundle$feature_columns, by = "doc_id")
  pred <- stats::predict(bundle$crf, newdata = crf_x, group = crf_x$doc_id)
  labels <- as.character(pred$label)
  conf <- if (!is.null(pred$marginal) && length(pred$marginal) > 0L) {
    mean(as.double(pred$marginal), na.rm = TRUE)
  } else {
    1.0
  }

  return(
    list(
      tokens = tokens,
      labels = labels,
      parsed = assemble_tagged_address(tokens, labels),
      confidence = conf
    )
  )
}

build_fields_table <- function(crf_parsed, base_parsed) {
  fields <- c("street", "number", "rt", "rw", "village", "district", "city", "province", "postal_code")
  return(
    data.frame(
      Field = fields,
      CRFSuite = vapply(fields, function(f) as.character(crf_parsed[[f]]), ""),
      GazetteerBaseline = vapply(fields, function(f) as.character(base_parsed[[f]]), ""),
      stringsAsFactors = FALSE
    )
  )
}

run_space_app <- function() {
  load_space_domain()
  bundle <- load_space_model()

  samples <- c(
    "jln mawar no.12 rt3/rw5 menteng jakpus 10310",
    "jl. asia afrika 88a cijagra lengkong bdg 40265",
    "gg melati no 4b rt 02 rw 07 dago coblong bandung",
    "jalan jend sudirman kav 52 kebayoran baru jaksel dki jakarta 12190"
  )

  ui <- shiny::fluidPage(
    shiny::titlePanel("Indonesian Address Parser (Pure R + CRFSuite)"),
    shiny::p(
      paste0(
        "Model: ",
        bundle$manifest$model_id,
        " v",
        bundle$manifest$model_version,
        " (native CRFSuite binary, zero .rds)"
      )
    ),
    shiny::fluidRow(
      shiny::column(
        width = 8L,
        shiny::textAreaInput(
          inputId = "raw_address",
          label = "Indonesian Free-Text Address",
          value = samples[[1L]],
          rows = 3L,
          width = "100%"
        ),
        shiny::actionButton("sample1", "Sample: Jakpus"),
        shiny::actionButton("sample2", "Sample: Bandung"),
        shiny::actionButton("sample3", "Sample: Gang + RT/RW"),
        shiny::actionButton("sample4", "Sample: Sudirman")
      ),
      shiny::column(
        width = 4L,
        shiny::h4("Mean Token Confidence"),
        shiny::verbatimTextOutput("confidence_text")
      )
    ),
    shiny::hr(),
    shiny::h4("Parsed Fields (CRFSuite vs Gazetteer Baseline)"),
    shiny::tableOutput("fields_table"),
    shiny::h4("Token-Level BIO Sequence"),
    shiny::tableOutput("tokens_table")
  )

  server <- function(input, output, session) {
    shiny::observeEvent(input$sample1, {
      shiny::updateTextAreaInput(session, "raw_address", value = samples[[1L]])
    })
    shiny::observeEvent(input$sample2, {
      shiny::updateTextAreaInput(session, "raw_address", value = samples[[2L]])
    })
    shiny::observeEvent(input$sample3, {
      shiny::updateTextAreaInput(session, "raw_address", value = samples[[3L]])
    })
    shiny::observeEvent(input$sample4, {
      shiny::updateTextAreaInput(session, "raw_address", value = samples[[4L]])
    })

    result_reactive <- shiny::reactive({
      raw_text <- as.character(input$raw_address)
      crf_res <- parse_with_space_crf(bundle, raw_text)
      base_res <- tag_with_gazetteer(crf_res$tokens, bundle$gazetteer)
      return(list(crf = crf_res, baseline = base_res))
    })

    output$confidence_text <- shiny::renderText({
      res <- result_reactive()
      return(sprintf("%.4f", res$crf$confidence))
    })

    output$fields_table <- shiny::renderTable({
      res <- result_reactive()
      return(build_fields_table(res$crf$parsed, res$baseline$parsed))
    })

    output$tokens_table <- shiny::renderTable({
      res <- result_reactive()
      return(
        data.frame(
          Token = res$crf$tokens,
          CRF_Tag = res$crf$labels,
          Baseline_Tag = res$baseline$labels,
          stringsAsFactors = FALSE
        )
      )
    })

    return(invisible(NULL))
  }

  return(shiny::shinyApp(ui = ui, server = server))
}

if (nzchar(Sys.getenv("A1_MODEL_DIR", unset = ""))) {
  run_space_app()
}
