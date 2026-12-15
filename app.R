# app.R — Global Linguistic Similarity (GLS) in the Wild
# Run locally in RStudio with Run App, or use shiny::runApp("app.R").
# R >= 4.1. First use of a language needs internet unless its models are cached.
# Model folders default to ./udpipe_models and ./GloVe. No transcripts are uploaded.
# Tested with R 4.5.0, shiny 1.10.0, quanteda 4.5.1, udpipe 0.8.16,
# officer 0.6.7, stopwords 2.3, DT 0.33 and shinyFiles 0.9.3.

packages <- c("shiny", "shinythemes", "shinyFiles", "DT", "officer", "xml2",
              "fs", "stringr", "readr", "dplyr", "quanteda", "Matrix",
              "stopwords", "udpipe", "matrixStats", "googledrive", "httr", "data.table")
missing_pkgs <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_pkgs)) {
  stop("Run this in the R console, then restart the app.\ninstall.packages(c(",
       paste(sprintf('"%s"', missing_pkgs), collapse = ", "), "))", call. = FALSE)
}
if (!"disabled" %in% names(formals(shiny::updateActionButton))) {
  stop('Please update Shiny with install.packages("shiny") and restart R.', call. = FALSE)
}
library(shiny)
library(shinythemes)
library(shinyFiles)
library(DT)
library(stringr)

# ---- DOCX helpers ----
# Each Word paragraph can contain several labelled turns separated by Shift+Enter.
docx_lines <- function(file_path) {
  body <- tryCatch(officer::docx_body_xml(officer::read_docx(file_path)),
                   error = function(e) stop("Cannot read this Word document. Check that it opens and is saved as DOCX.", call. = FALSE))
  xml2::xml_remove(xml2::xml_find_all(body, "//w:del | //w:instrText | //w:delText"))
  xml2::xml_set_text(xml2::xml_find_all(body, "//w:br | //w:cr"), "\n")
  xml2::xml_set_text(xml2::xml_find_all(body, "//w:tab"), " ")
  p <- xml2::xml_find_all(body, "//w:body//w:p[not(ancestor::w:p)]")
  lines <- unlist(str_split(xml2::xml_text(p), "\r\n?|\n"), use.names = FALSE)
  str_squish(as.character(lines))
}

process_dyad_file <- function(file_path, speaker_terms) {
  lines <- docx_lines(file_path)
  id <- tools::file_path_sans_ext(basename(file_path))
  if (!nzchar(str_trim(id))) stop("The filename needs a dyad ID.")
  # Match labels literally, including regex punctuation. Try longer labels first.
  who <- integer(length(lines))
  speech <- character(length(lines))
  delim <- "^(?:\\s*:|\\s+[-–—]|[-–—]\\s+)\\s*(.*)$"
  for (j in order(nchar(speaker_terms), decreasing = TRUE)) {
    label <- speaker_terms[j]
    hit <- which(who == 0L & startsWith(lines, label))
    if (!length(hit)) next
    rest <- str_match(substring(lines[hit], nchar(label) + 1L), delim)[, 2]
    matched <- !is.na(rest)
    who[hit[matched]] <- j
    speech[hit[matched]] <- rest[matched]
  }
  speech <- str_squish(str_replace_all(speech, "\\[[^\\]]*\\]", " "))
  full_text <- vapply(seq_along(speaker_terms), function(j) {
    paste(speech[who == j & nzchar(speech)], collapse = " ")
  }, character(1))
  if (any(!nzchar(full_text))) {
    stop("No usable speech for ", paste(speaker_terms[!nzchar(full_text)], collapse = " and "),
         ". Check labels, capitalization and delimiters.", call. = FALSE)
  }
  skipped <- which(who == 0L & nzchar(lines))
  list(data = data.frame(dyad_id = id, speaker = speaker_terms, full_text = full_text),
       note = if (length(skipped)) sprintf(
         "%d unlabelled or other-speaker line(s) excluded. Review line(s) %s%s.",
         length(skipped), paste(head(skipped, 8), collapse = ", "),
         if (length(skipped) > 8) " …" else "") else "")
}

read_folder <- function(path, terms) {
  terms <- str_squish(terms)
  if (length(terms) != 2L || anyNA(terms) || any(!nzchar(terms)) || anyDuplicated(terms))
    stop("Enter two different speaker labels.", call. = FALSE)
  files <- as.character(fs::dir_ls(path, type = "file"))
  files <- files[grepl("\\.docx$", files, ignore.case = TRUE) &
                   !startsWith(basename(files), "~$")]
  if (!length(files)) stop("No DOCX files found. Select the folder containing the transcripts.")
  ids <- tools::file_path_sans_ext(basename(files))
  dup <- duplicated(ids) | duplicated(ids, fromLast = TRUE)
  rows <- vector("list", length(files))
  notes <- character(length(files))
  for (i in seq_along(files)) {
    setProgress(value = (i - 1) / length(files),
                detail = sprintf("Reading %d of %d", i, length(files)))
    item <- tryCatch({
      if (dup[i]) stop("Duplicate dyad ID. Give each transcript a unique filename.")
      process_dyad_file(files[i], terms)
    }, error = function(e) list(data = NULL, note = paste("Skipped.", conditionMessage(e))))
    rows[i] <- list(item$data)
    if (nzchar(item$note)) notes[i] <- paste(basename(files[i]), "—", item$note)
  }
  setProgress(value = 1)
  list(data = dplyr::bind_rows(rows), notes = notes[nzchar(notes)], total = length(files))
}

# ---- Language resources ----
# Explicit treebanks avoid language aliases selecting a different model.
languages <- data.frame(
  row.names = c("english", "hebrew", "arabic", "spanish", "german", "french", "russian"),
  code = c("en", "he", "ar", "es", "de", "fr", "ru"),
  source = c("snowball", "stopwords-iso", "misc", rep("snowball", 4)),
  treebank = c("english-ewt", "hebrew-htb", "arabic-padt", "spanish-ancora",
               "german-gsd", "french-gsd", "russian-syntagrus"),
  glove_id = c("1ERyLsxN7XxKeojUe0UwONWDhktWLXhlD", "1JKcIw9y76tWB6ceP_ZQP2CFlhe6BGiv1",
               "1ohPRwMHYnC18QBjzPLQOYA3-7oXaHGD7", "1m4-tzHby3xhCvN9i8ZgVns93LD1gTMVR",
               "19KNxzHTnnzpNJSzI000VPBFIs_Q0ngQJ", "1ZgpNcL7jfWmE8rWDs7L2x6XD69Zv6w_6",
               "1zv3UX8swqeH2-pGI3qQP0QCvdi9-j4Kc")
)

get_stopwords_safe <- function(lang) {
  tryCatch(stopwords::stopwords(languages[lang, "code"], source = languages[lang, "source"]),
           error = function(e) character())
}

model_folder <- function(folder) {
  if (!dir.exists(folder)) dir.create(folder, recursive = TRUE, showWarnings = FALSE)
  if (dir.exists(folder) && file.access(folder, 2) == 0) return(folder)
  alt <- file.path(tools::R_user_dir("GLS", "cache"), basename(folder))
  if (!dir.exists(alt)) dir.create(alt, recursive = TRUE, showWarnings = FALSE)
  if (file.access(alt, 2) != 0) stop("Cannot write the model cache. Check folder permissions.")
  alt
}

# Validate the download before installing it. Preserve any unusable user file.
cache_model <- function(from, to) {
  if (file.exists(to)) {
    backup <- tempfile(paste0(basename(to), ".invalid-"), tmpdir = dirname(to))
    if (!file.rename(to, backup)) stop("Cannot replace the invalid cached model.")
  }
  if (!file.rename(from, to)) stop("Cannot save the model. Check folder permissions.")
}

load_udpipe <- function(lang, folder = "udpipe_models") {
  treebank <- languages[lang, "treebank"]
  filename <- paste0(treebank, "-ud-2.5-191206.udpipe")
  path <- file.path(folder, filename)
  if (file.exists(path)) {
    cached <- tryCatch(udpipe::udpipe_load_model(path), error = function(e) NULL)
    if (!is.null(cached)) return(cached)
  }
  dest <- model_folder(folder)
  if (!identical(folder, dest) && file.exists(file.path(dest, filename)))
    return(udpipe::udpipe_load_model(file.path(dest, filename)))
  stage <- tempfile("udpipe-", tmpdir = dest)
  if (!dir.create(stage)) stop("Cannot prepare the UDPipe download folder.")
  on.exit(unlink(stage, recursive = TRUE), add = TRUE)
  old <- options(timeout = max(300, getOption("timeout", 60)))
  on.exit(options(old), add = TRUE)
  info <- udpipe::udpipe_download_model(language = treebank, model_dir = stage,
                                        udpipe_model_repo = "jwijffels/udpipe.models.ud.2.5")
  if (!isFALSE(info$download_failed) || !file.exists(info$file_model))
    stop("The UDPipe download failed. Check the connection or place ", filename,
         " in the udpipe_models folder and try again.", call. = FALSE)
  model <- udpipe::udpipe_load_model(info$file_model)
  path <- file.path(dest, filename)
  cache_model(info$file_model, path)
  model$file <- path
  model
}

validate_glove <- function(x) {
  if (is.data.frame(x)) {
    x <- as.data.frame(x)
    if (ncol(x) && (is.character(x[[1]]) || is.factor(x[[1]]))) {
      rownames(x) <- as.character(x[[1]])
      x <- x[, -1, drop = FALSE]
    } else if (.row_names_info(x, type = 1L) < 0L) {
      stop("GloVe is missing word labels.")
    }
    x <- as.matrix(x)
  }
  keys <- rownames(x)
  if (!is.matrix(x) || !is.numeric(x) || !nrow(x) || !ncol(x) ||
      is.null(keys) || anyNA(keys) || any(!nzchar(trimws(keys))) ||
      anyDuplicated(keys) || !all(is.finite(x)))
    stop("Expected a finite numeric GloVe matrix with unique word labels.", call. = FALSE)
  if (is.null(colnames(x))) colnames(x) <- paste0("V", seq_len(ncol(x)))
  x
}

# Public downloads use an anonymous request, without changing the user's Drive login.
# The Hebrew Wikipedia text file starts with 30,000 complete 300d rows in this range.
download_glove <- function(lang, target) {
  request <- googledrive::request_generate("drive.files.get", token = NULL,
    params = list(fileId = languages[lang, "glove_id"], alt = "media"))
  range <- if (lang == "hebrew") httr::add_headers(Range = "bytes=0-85788965") else NULL
  res <- googledrive::request_make(request, range, httr::timeout(300),
                                   httr::write_disk(target, overwrite = TRUE))
  if (!httr::status_code(res) %in% c(200L, 206L))
    stop("The public GloVe file could not be downloaded.")
  if (lang != "hebrew") return(readRDS(target))
  tbl <- data.table::fread(target, nrows = 30000L, sep = " ", header = FALSE,
    colClasses = list(character = 1L, numeric = 2:301), quote = "", na.strings = NULL,
    showProgress = FALSE, encoding = "UTF-8", data.table = FALSE)
  if (nrow(tbl) != 30000L || ncol(tbl) != 301L) stop("Incomplete Hebrew GloVe download.")
  mat <- as.matrix(tbl[, -1, drop = FALSE])
  rownames(mat) <- tbl[[1]]
  mat
}

load_glove_rds <- function(lang, glove_dir = "GloVe") {
  name <- paste0("glove_vectors_", languages[lang, "code"], "wiki.rds")
  path <- file.path(glove_dir, name)
  if (file.exists(path)) {
    cached <- tryCatch(validate_glove(readRDS(path)), error = function(e) NULL)
    if (!is.null(cached)) return(cached)
  }
  dest <- model_folder(glove_dir)
  if (!identical(dest, glove_dir) && file.exists(file.path(dest, name)))
    return(validate_glove(readRDS(file.path(dest, name))))
  tmp <- tempfile("glove-", tmpdir = dest)
  on.exit(unlink(tmp), add = TRUE)
  g <- validate_glove(download_glove(lang, tmp))
  if (lang == "hebrew") saveRDS(g, tmp)
  cache_model(tmp, file.path(dest, name))
  g
}

# ---- Scoring helpers ----
check_corpus <- function(dat) {
  fields <- c("dyad_id", "speaker", "full_text")
  if (!is.data.frame(dat) || !nrow(dat) || !all(fields %in% names(dat)))
    stop("Prepare a corpus in Phase 1 first.")
  if (anyNA(dat[fields]) || any(vapply(dat[fields], function(x) any(!nzchar(trimws(x))), logical(1))) ||
      any(table(dat$dyad_id) != 2L) || anyDuplicated(dat[c("dyad_id", "speaker")]))
    stop("Each dyad needs exactly two different speakers with usable text.")
  invisible(TRUE)
}

check_trim <- function(mode, minimum) {
  if (!is.numeric(minimum) || length(minimum) != 1L || !is.finite(minimum))
    stop("Enter a minimum document frequency.")
  switch(mode,
    prop = if (minimum < 0 || minimum > 1) stop("Enter a proportion from 0 to 1."),
    rank = if (minimum < 1 || minimum != floor(minimum)) stop("Enter a positive whole-number rank."),
    count = if (minimum < 0 || minimum != floor(minimum)) stop("Enter a nonnegative whole-number count."),
    stop("Select a document frequency type."))
}

weighted_dfm <- function(toks, settings) {
  x <- quanteda::dfm(toks)
  if (settings$trim)
    x <- quanteda::dfm_trim(x, min_docfreq = settings$minimum, docfreq_type = settings$mode)
  if (settings$tfidf && ncol(x)) x <- quanteda::dfm_tfidf(x)
  x
}

# Retain the GUI's type-level annotation. Exact matches prevent file order from
# choosing between case variants. No dependency parses are used by GLS.
annotate_types <- function(toks, model) {
  words <- sort(unique(unlist(as.list(toks), use.names = FALSE)), method = "radix")
  if (!length(words)) stop("No words remain. Check your transcript and text filters.")
  ann <- udpipe::udpipe_annotate(model, x = words, parser = "none")
  dict <- as.data.frame(ann)[, c("token", "lemma", "upos")]
  dict <- dict[stats::complete.cases(dict) & dict$token %in% words, , drop = FALSE]
  dict <- dict[!duplicated(dict$token), , drop = FALSE]
  if (!nrow(dict)) stop("UDPipe could not tag any words. Check the language and text filters.")
  replace <- function(value) quanteda::tokens_replace(
    toks, dict$token, value, valuetype = "fixed", case_insensitive = FALSE)
  pos <- quanteda::tokens_keep(replace(dict$upos), unique(dict$upos),
                               valuetype = "fixed", case_insensitive = FALSE)
  list(lemmas = replace(dict$lemma), pos = quanteda::dfm(pos))
}

# Look up each distinct word once. Frequency weights give the same mean as
# repeating a GloVe row for every occurrence, with less memory for long documents.
document_vectors <- function(lemmas, embeddings, lang) {
  types <- quanteda::types(lemmas)
  keys <- rownames(embeddings)
  index <- match(types, keys)
  if (lang == "english" && anyNA(index)) {
    missing <- is.na(index)
    index[missing] <- match(str_to_lower(types[missing], locale = "en"), keys)
  }
  vectors <- lapply(as.list(lemmas), function(tokens) {
    ids <- index[match(tokens, types)]
    ids <- ids[!is.na(ids)]
    if (!length(ids)) return(rep(NA_real_, ncol(embeddings)))
    rows <- unique(ids)
    weights <- tabulate(match(ids, rows), nbins = length(rows))
    matrixStats::colWeightedMeans(embeddings[rows, , drop = FALSE], w = weights)
  })
  result <- do.call(rbind, vectors)
  dimnames(result) <- list(quanteda::docnames(lemmas), colnames(embeddings))
  result
}

# Only compute the requested pairs. A valid zero means no overlap, while
# a missing or zero-length vector has no defined cosine.
pair_cosine <- function(x, first, second) {
  if (inherits(x, "dfm")) x <- methods::as(x, "dgCMatrix")
  norms <- sqrt(Matrix::rowSums(x * x))
  a <- x[first, , drop = FALSE]
  b <- x[second, , drop = FALSE]
  denom <- norms[first] * norms[second]
  valid <- is.finite(denom) & denom > 0
  out <- rep(NA_real_, length(first))
  dot <- Matrix::rowSums(a * b)
  out[valid] <- pmax(-1, pmin(1, dot[valid] / denom[valid]))
  out
}

# Keep perfect similarities finite without changing the original cosine or missing values.
fisher_z <- function(r) {
  r_safe <- pmin(pmax(r, -1 + 1e-7), 1 - 1e-7)
  atanh(r_safe)
}

matrix_frame <- function(x, rows, preview = FALSE) {
  cols <- seq_len(if (preview) min(100L, ncol(x)) else ncol(x))
  slice <- x[rows, cols, drop = FALSE]
  id <- "doc_id"
  while (id %in% colnames(x)) id <- paste0(".", id)
  if (inherits(x, "dfm"))
    return(quanteda::convert(slice, to = "data.frame", docid_field = id))
  frame <- data.frame(doc_id = rownames(slice), slice, row.names = NULL, check.names = FALSE)
  names(frame)[1] <- id
  frame
}

write_matrix_csv <- function(x, file) {
  # Convert in blocks of about a million cells so large sparse exports stay bounded.
  chunk <- max(1L, min(1000L, floor(1e6 / max(1L, ncol(x)))))
  for (start in seq.int(1L, nrow(x), by = chunk)) {
    rows <- seq.int(start, min(start + chunk - 1L, nrow(x)))
    readr::write_csv(matrix_frame(x, rows), file, append = start > 1L,
                     col_names = start == 1L, na = "NA", progress = FALSE)
  }
}

# ========== MODULE A: Ingest DOCX ==========
mod_ingest_ui <- function(id) {
  ns <- NS(id)
  tagList(
    h3(tags$b("Phase 1: Prepare Corpus")),
    fluidRow(
      column(4,
        h4("A) Select Transcript Folder"),
        shinyDirButton(ns("input_dir"), "Select Directory", "Choose a folder with .docx files"),
        textOutput(ns("input_dir_path")),
        helpText("Use one Word file per conversation. The filename becomes its dyad ID."),
        h4("B) Participant Identifiers"),
        textInput(ns("speaker1"), "Speaker 1", "Target"),
        textInput(ns("speaker2"), "Speaker 2", "Regulator"),
        helpText("Match capitalization. Start each turn on a new line with a label followed by a colon or spaced hyphen. Square-bracketed cues are removed."),
        actionButton(ns("process_btn"), "Process DOCX → Corpus", icon = icon("gears"),
                     class = "btn-primary", disabled = TRUE),
        uiOutput(ns("download_ui"))
      ),
      column(8, h4("Corpus Preview"),
             uiOutput(ns("import_status")), DTOutput(ns("corpus_table")))
    ), tags$hr()
  )
}

mod_ingest_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    roots <- c(home = fs::path_home())
    shinyDirChoose(input, "input_dir", roots = roots, allowDirCreate = FALSE)
    selected_dir <- reactive({
      if (is.null(input$input_dir) || !is.list(input$input_dir)) return(NULL)
      path <- parseDirPath(roots, input$input_dir)
      if (length(path) == 1L && dir.exists(path)) as.character(path) else NULL
    })
    processed_data <- reactiveVal(NULL)
    status <- reactiveVal(NULL)
    labels <- reactive(str_squish(c(input$speaker1, input$speaker2)))
    output$input_dir_path <- renderText(selected_dir())

    # Invalidate the old corpus even if the next folder is empty or fails to open.
    observe({
      terms <- labels()
      folder <- selected_dir()
      processed_data(NULL)
      valid <- length(terms) == 2L && all(nzchar(terms)) && !anyDuplicated(terms)
      status(if (!valid) list(error = "Enter two different speaker labels.") else NULL)
      updateActionButton(session, "process_btn", disabled = is.null(folder) || !valid)
    }, priority = 100)

    observeEvent(input$process_btn, {
      processed_data(NULL)
      status(NULL)
      tryCatch({
        folder <- selected_dir()
        if (is.null(folder)) stop("Select a transcript folder first.")
        batch <- withProgress(message = "Reading DOCX files…", value = 0, {
          read_folder(folder, labels())
        })
        count <- nrow(batch$data) %/% 2L
        if (count) {
          check_corpus(batch$data)
          processed_data(batch$data)
        }
        status(list(count = count, total = batch$total, notes = batch$notes))
      }, error = function(e) status(list(error = conditionMessage(e))))
    })

    output$import_status <- renderUI({
      s <- status()
      if (is.null(s)) return(helpText("Select a folder, check both labels and process the transcripts."))
      if (!is.null(s$error)) return(div(class = "alert alert-danger", s$error))
      div(class = if (s$count == 0L) "alert alert-danger" else if (length(s$notes))
            "alert alert-warning" else "alert alert-success",
          tags$strong(if (s$total == 1L) {
            if (s$count == 1L) "1 conversation ready." else "No complete conversation found."
          } else sprintf("%d of %d conversations ready.", s$count, s$total)),
          if (length(s$notes)) tags$details(
            tags$summary("Review skipped files and lines"),
            tags$ul(lapply(s$notes, tags$li))))
    })

    output$corpus_table <- renderDT({
      preview <- req(processed_data())
      preview$full_text <- str_trunc(preview$full_text, 350)
      datatable(preview, options = list(pageLength = 2, scrollX = TRUE),
                rownames = FALSE, filter = "top", class = "stripe")
    })
    output$download_ui <- renderUI({
      req(processed_data())
      downloadButton(ns("download_corpus"), "Download Corpus (CSV)")
    })
    output$download_corpus <- downloadHandler(
      filename = function() paste0("dyadic_corpus_", Sys.Date(), ".csv"),
      content = function(file) readr::write_csv(req(processed_data()), file)
    )
    list(corpus = reactive(processed_data()))
  })
}

# ========== MODULE B: GLS analysis ==========
mod_GLS_ui <- function(id) {
  ns <- NS(id)
  tagList(
    h3(tags$b("Phase 2: Global Linguistic Similarity (GLS) Analysis")),
    fluidRow(
      column(4,
        selectInput(ns("language_selection"), "Language",
                    choices = setNames(rownames(languages), str_to_title(rownames(languages)))),
        tags$details(
          tags$summary(tags$b("Text Preprocessing Parameters")),
          checkboxInput(ns("remove_punct"), "Remove punctuation", TRUE),
          checkboxInput(ns("remove_symbols"), "Remove symbols", TRUE),
          checkboxInput(ns("remove_numbers"), "Remove numbers", FALSE),
          checkboxInput(ns("remove_stopwords"), "Remove stopwords", TRUE),
          helpText("The next two settings affect token and lemma counts only."),
          checkboxInput(ns("apply_tfidf"), "Apply TF-IDF weights", TRUE),
          checkboxInput(ns("apply_trim"), "Trim infrequent terms", TRUE),
          conditionalPanel("input.apply_trim", ns = ns,
            selectInput(ns("docfreq_type"), "Document frequency type",
                        choices = c("Count" = "count", "Proportion" = "prop", "Rank" = "rank")),
            numericInput(ns("min_docfreq"), "Minimum document frequency", 2, min = 0, step = 1)
          )
        ),
        uiOutput(ns("single_note")),
        checkboxInput(ns("enable_semantic"), "Compute Semantic Similarity (GloVe)", FALSE),
        helpText("Models download on first use and are cached locally. Your transcripts stay on this computer."),
        checkboxInput(ns("apply_fisher_z"), "Add Fisher z-transformed scores", FALSE),
        conditionalPanel("input.apply_fisher_z", ns = ns,
          helpText("The table and CSV keep the raw scores. Fisher z applies atanh to each cosine after limiting it to ±0.9999999.")),
        actionButton(ns("run_cosine"), "Calculate GLS Scores", class = "btn-primary", disabled = TRUE),
        uiOutput(ns("analysis_status")),
        conditionalPanel("output.showRaw", ns = ns,
          actionButton(ns("use_counts"), "Turn off trimming and TF-IDF"))
      ),
      column(8,
        tabsetPanel(id = ns("main_tabs"), selected = "preview",
          tabPanel("Data Preview", value = "preview",
            checkboxInput(ns("show_full_text"), "Show full text in preview", FALSE),
            DTOutput(ns("data_preview"))),
          tabPanel("Cosine Similarity", value = "cosine",
            uiOutput(ns("result_note")), DTOutput(ns("cosine_output")),
            uiOutput(ns("download_cosine_ui"))),
          tabPanel("Processed Matrices", value = "matrices",
            uiOutput(ns("matrix_controls")), textOutput(ns("matrix_info")),
            DTOutput(ns("dfm_combined_table")), uiOutput(ns("download_combined_ui")))
        )
      )
    )
  )
}

mod_GLS_server <- function(id, corpus_reactive) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    # All outputs read one completed run. Preview and tab changes never invalidate it.
    results <- reactiveVal(NULL)
    problem <- reactiveVal(NULL)
    retry <- reactiveVal(0L)
    cache <- new.env(parent = emptyenv())

    dataset <- reactive({
      dat <- req(corpus_reactive())
      check_corpus(dat)
      dat
    })
    single <- reactive({
      dat <- corpus_reactive()
      !is.null(dat) && nrow(dat) == 2L
    })
    settings <- reactive({
      trim <- isTRUE(input$apply_trim)
      list(tfidf = isTRUE(input$apply_tfidf), trim = trim,
           mode = if (trim) input$docfreq_type, minimum = if (trim) input$min_docfreq,
           semantic = isTRUE(input$enable_semantic))
    })
    filters <- reactive({
      list(language = input$language_selection, punct = isTRUE(input$remove_punct),
           symbols = isTRUE(input$remove_symbols), numbers = isTRUE(input$remove_numbers),
           stopwords = isTRUE(input$remove_stopwords))
    })
    observe({
      dat <- corpus_reactive()
      filters()
      settings()
      results(NULL)
      problem(NULL)
      updateActionButton(session, "run_cosine", disabled = is.null(dat) || !nrow(dat))
      updateTabsetPanel(session, "main_tabs", selected = "preview")
    }, priority = 80)

    # Select raw counts for one conversation. Restore the batch settings on return.
    observeEvent(corpus_reactive(), {
      if (single()) {
        if (is.null(cache$batch_settings)) cache$batch_settings <- settings()
        updateCheckboxInput(session, "apply_trim", value = FALSE)
        updateCheckboxInput(session, "apply_tfidf", value = FALSE)
      } else if (!is.null(cache$batch_settings)) {
        updateCheckboxInput(session, "apply_trim", value = cache$batch_settings$trim)
        updateCheckboxInput(session, "apply_tfidf", value = cache$batch_settings$tfidf)
        cache$batch_settings <- NULL
      }
    }, priority = 70)
    output$single_note <- renderUI({
      req(single())
      helpText("For one conversation, trimming and TF-IDF start off. Keeping only shared words and then applying TF-IDF gives every retained word zero weight.")
    })
    observeEvent(input$docfreq_type, {
      prop <- input$docfreq_type == "prop"
      updateNumericInput(session, "min_docfreq", value = if (prop) 0.1 else 2,
        min = if (input$docfreq_type == "rank") 1 else 0,
        max = if (prop) 1 else .Machine$integer.max, step = if (prop) 0.01 else 1)
    }, ignoreInit = TRUE)
    observeEvent(input$use_counts, {
      updateCheckboxInput(session, "apply_trim", value = FALSE)
      updateCheckboxInput(session, "apply_tfidf", value = FALSE)
    })

    short_dataset <- reactive({
      dat <- dataset()
      if (!isTRUE(input$show_full_text)) {
        dat$full_text <- str_trunc(sub("([.!?]).*", "\\1", dat$full_text), 220)
      }
      dat
    })
    output$data_preview <- renderDT({
      datatable(short_dataset(), options = list(pageLength = 8, scrollX = TRUE), rownames = FALSE)
    })

    # This lazy reactive depends only on the corpus and token-level filters.
    # It is read inside the button handler and reused for weighting-only changes.
    features <- reactive({
      retry()
      dat <- dataset()
      f <- filters()
      lang <- f$language
      if (!isTRUE(lang %in% rownames(languages))) stop("Choose a language.")
      ids <- make.unique(paste(dat$dyad_id, dat$speaker, sep = " :: "))
      corp <- quanteda::corpus(dat$full_text, docnames = ids,
                               docvars = dat[c("dyad_id", "speaker")])
      toks <- quanteda::tokens(corp, remove_punct = f$punct, remove_symbols = f$symbols,
                               remove_numbers = f$numbers)
      notes <- character()
      if (f$stopwords) {
        sw <- get_stopwords_safe(lang)
        if (length(sw)) {
          toks <- quanteda::tokens_remove(toks, sw, valuetype = "fixed")
        } else notes <- "No stopword list was available. Words were kept."
      }
      if (!sum(quanteda::ntoken(toks)))
        stop("No words remain. Turn off one or more text filters and try again.")
      setProgress(0.14, detail = paste("Loading UDPipe for", str_to_title(lang)))
      if (!identical(cache$language, lang)) {
        cache$glove <- NULL
        cache$ud <- NULL
        cache$language <- lang
      }
      if (is.null(cache$ud)) cache$ud <- load_udpipe(lang)
      setProgress(0.28, detail = "Finding lemmas and parts of speech")
      annotated <- annotate_types(toks, cache$ud)
      list(tokens = toks, lemmas = annotated$lemmas, pos = annotated$pos, notes = notes)
    })

    dyad_cosine_df <- function() {
      dat <- dataset()
      opts <- settings()
      if (opts$trim) check_trim(opts$mode, opts$minimum)
      lang <- filters()$language
      withProgress(message = "Calculating GLS scores…", value = 0, {
        setProgress(0.05, detail = "Checking speakers and preparing tokens")
        feat <- features()
        notes <- feat$notes
        setProgress(0.50, detail = "Building document-feature matrices")
        matrices <- list("Token DFM" = weighted_dfm(feat$tokens, opts),
                         "Lemma DFM" = weighted_dfm(feat$lemmas, opts),
                         "POS DFM" = feat$pos)
        setProgress(0.65, detail = "Comparing speakers within each conversation")
        first <- which(!duplicated(dat$dyad_id))
        rest <- which(duplicated(dat$dyad_id))
        second <- rest[match(dat$dyad_id[first], dat$dyad_id[rest])]
        scores <- data.frame(dyad_id = dat$dyad_id[first],
                             speaker1 = dat$speaker[first], speaker2 = dat$speaker[second])
        fields <- c("token_cosine", "lemma_cosine", "pos_cosine")
        for (i in seq_along(fields)) {
          scores[[fields[i]]] <- pair_cosine(matrices[[i]], first, second)
        }
        sparse <- anyNA(scores[fields[1:2]])
        if (anyNA(scores[fields])) {
          notes <- c(notes, "Some speakers have no usable features after filtering. Their affected scores are shown as NA.")
          if (sparse && (opts$trim || opts$tfidf))
            notes <- c(notes, "Turn off trimming and TF-IDF, then recalculate to try raw counts.")
        }
        if (opts$semantic) {
          setProgress(0.73, detail = paste("Loading GloVe for", str_to_title(lang)))
          scores$semantic_cosine <- NA_real_
          vectors <- tryCatch({
            if (is.null(cache$glove)) cache$glove <- load_glove_rds(lang)
            setProgress(0.85, detail = "Averaging word vectors")
            document_vectors(feat$lemmas, cache$glove, lang)
          }, error = function(e) {
            message("GLS semantic stage: ", sub("https?://.*", "[download]", conditionMessage(e)))
            NULL
          })
          if (is.null(vectors)) {
            notes <- c(notes, paste0("Semantic scores unavailable. Check your connection or place ",
              "glove_vectors_", languages[lang, "code"], "wiki.rds in the GloVe folder and retry."))
          } else {
            matrices[["Semantic Matrix"]] <- vectors
            scores$semantic_cosine <- pair_cosine(vectors, first, second)
            uncovered <- rownames(vectors)[rowSums(is.finite(vectors)) == 0L]
            if (length(uncovered))
              notes <- c(notes, paste("No GloVe matches for", paste(uncovered, collapse = ", ")))
            if (anyNA(scores$semantic_cosine) && !length(uncovered))
              notes <- c(notes, "A semantic vector has zero length and cannot be compared.")
          }
        }
        setProgress(0.96, detail = "Checking results")
        matrices <- Filter(function(m) ncol(m) > 0L, matrices)
        result <- list(scores = scores, matrices = matrices, notes = notes,
                       offer_counts = sparse && (opts$trim || opts$tfidf))
        setProgress(1, detail = "Finished")
        result
      })
    }

    observeEvent(input$run_cosine, {
      results(NULL)
      problem(NULL)
      tryCatch({
        if (is.null(corpus_reactive())) stop("Prepare a corpus in Phase 1 first.")
        run <- dyad_cosine_df()
        results(run)
        updateTabsetPanel(session, "main_tabs", selected = "cosine")
      }, error = function(e) {
        # Drop a cached reactive error so Retry can recover after a network failure.
        retry(retry() + 1L)
        problem(conditionMessage(e))
      })
    }, priority = -1)

    output$showRaw <- reactive(isTRUE(results()$offer_counts))
    outputOptions(output, "showRaw", suspendWhenHidden = FALSE)
    output$analysis_status <- renderUI({
      if (!is.null(problem())) return(div(class = "alert alert-danger", problem()))
      if (is.null(corpus_reactive())) return(helpText("Prepare a valid speaker pair in Phase 1 first."))
      run <- results()
      if (is.null(run)) return(helpText("Check the language and settings, then calculate scores."))
      if (length(run$notes)) {
        div(class = "alert alert-warning", tags$strong("Results need review"),
            tags$ul(lapply(run$notes, tags$li)))
      } else div(class = "alert alert-success",
                 sprintf("Analysis complete. %d %s scored.", nrow(run$scores),
                         if (nrow(run$scores) == 1L) "conversation" else "conversations"))
    })

    output$result_note <- renderUI({
      if (is.null(results())) return(helpText("Calculate scores to see the results here."))
      helpText("UDPipe tags each distinct word form without sentence context. For example, “saw” in “I saw” and “a saw” may receive the same lemma and tag. NA means the score is undefined or unavailable. The CSV retains full precision.")
    })
    # Transform full-precision scores on demand without rerunning the analysis.
    score_table <- reactive({
      scores <- req(results())$scores
      if (isTRUE(input$apply_fisher_z)) {
        z_names <- c(token_cosine = "z_c2c_token", lemma_cosine = "z_c2c_lemma",
                     pos_cosine = "z_c2c_pos", semantic_cosine = "z_c2c_glove")
        fields <- intersect(names(z_names), names(scores))
        scores[unname(z_names[fields])] <- lapply(scores[fields], fisher_z)
      }
      scores
    })
    output$cosine_output <- renderDT({
      preview <- score_table()
      numeric_cols <- vapply(preview, is.numeric, logical(1))
      preview[numeric_cols] <- lapply(preview[numeric_cols], round, digits = 4L)
      labels <- c(dyad_id = "Dyad", speaker1 = "Speaker 1", speaker2 = "Speaker 2",
                  token_cosine = "Token", lemma_cosine = "Lemma", pos_cosine = "POS",
                  semantic_cosine = "Semantic", z_c2c_token = "Token (z)",
                  z_c2c_lemma = "Lemma (z)", z_c2c_pos = "POS (z)", z_c2c_glove = "Semantic (z)")
      datatable(preview, rownames = FALSE, colnames = unname(labels[names(preview)]),
                options = list(pageLength = 10, scrollX = TRUE,
                               columnDefs = list(list(targets = "_all", defaultContent = "NA"))))
    })
    output$download_cosine_ui <- renderUI({
      req(results())
      downloadButton(ns("download_cosine"), "Download similarity CSV")
    })
    output$download_cosine <- downloadHandler(
      filename = function() paste0("dyad_similarity_", Sys.Date(), ".csv"),
      content = function(file) readr::write_csv(score_table(), file, na = "NA")
    )

    output$matrix_controls <- renderUI({
      if (is.null(results())) return(helpText("Calculate scores to view the available matrices."))
      choices <- names(results()$matrices)
      if (!length(choices)) return(helpText("No features remain. Check the text filters."))
      selectInput(ns("dfm_selector"), "Choose Matrix", choices = choices)
    })
    selected_matrix <- reactive({
      mats <- req(results())$matrices
      key <- req(input$dfm_selector)
      req(key %in% names(mats))
      mats[[key]]
    })
    output$matrix_info <- renderText({
      x <- selected_matrix()
      sprintf("Showing %d of %d rows and %d of %d features. The CSV includes the full matrix.",
              min(100L, nrow(x)), nrow(x), min(100L, ncol(x)), ncol(x))
    })
    output$dfm_combined_table <- renderDT({
      x <- selected_matrix()
      df <- matrix_frame(x, seq_len(min(100L, nrow(x))), preview = TRUE)
      datatable(df, rownames = FALSE, options = list(pageLength = 6, scrollX = TRUE))
    })
    output$download_combined_ui <- renderUI({
      req(selected_matrix())
      downloadButton(ns("download_combined_dfm"), paste("Download", input$dfm_selector))
    })
    output$download_combined_dfm <- downloadHandler(
      filename = function() paste0(gsub(" ", "_", tolower(input$dfm_selector)), "_", Sys.Date(), ".csv"),
      content = function(file) write_matrix_csv(selected_matrix(), file)
    )
  })
}

# ========== APP ==========
ui <- fluidPage(
  theme = shinytheme("spacelab"),
  tags$head(tags$style(HTML("
    .container-fluid {max-width: 1540px; padding: 0 max(15px, 3%) 30px;}
    .shiny-text-output, .alert, td {overflow-wrap: anywhere;}
    .alert {margin-top: 12px; max-height: 230px; overflow: auto;}
    .tab-content {padding-top: 14px;}
    .help-block {color: #52606b;}
    .alert-warning {color: #795010;}
    .alert-success {color: #27572f;}
    .alert-danger {color: #862d2a;}
    .nav-tabs a, p a {color: #255e8e;}
    details > summary {display: list-item; cursor: pointer; padding: 6px 0;}
    .shiny-download-link {margin: 10px 4px 12px 0;}
    .btn {white-space: normal;}
    .shiny-busy .action-button {pointer-events: none;}
    .shiny-busy .shiny-download-link {pointer-events: none;}
    .dataTables_wrapper {max-width: 100%;}
  "))),
  titlePanel("Global Linguistic Similarity (GLS) in the Wild"),
  tags$p("Prepare dyadic Word transcripts and compare speakers using tokens, lemmas, parts of speech and optional semantic vectors."),
  tags$p("Developed in the ",
         tags$a(href = "https://people1.socsci.tau.ac.il/mu/yaarayeshurun/",
                target = "_blank", rel = "noopener", "SOCON (in the wild) Lab"),
         " as part of Eldad Aviv’s thesis."),
  tags$hr(),
  mod_ingest_ui("ingest"),
  mod_GLS_ui("GLS")
)

server <- function(input, output, session) {
  ingest <- mod_ingest_server("ingest")
  mod_GLS_server("GLS", corpus_reactive = ingest$corpus)
}

shinyApp(ui, server)
