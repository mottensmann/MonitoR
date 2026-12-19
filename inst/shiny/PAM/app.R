## PAM Shiny-App

### required libraries ---------------------------------------
pkgs <- c(
  "bsicons",
  "bslib",
  "DT",
  "htmltools",
  "shiny",
  "shinyFiles",
  "shinyjs",
  "tidyverse",
  "readxl",
  "thematic",
  "writexl"
)

MonitoR::.check_pkgs(pkgs = pkgs)
message("This is the PAM Shiny-App")

## UI --------------------------------------------------------
ui <- page_navbar(
  title = tags$span(bsicons::bs_icon("binoculars-fill"), "BirdNET Analysis App"),
  theme = bs_theme(version = 5, bootswatch = "flatly"),
  fillable = FALSE,
  header = tagList(
    shinyjs::useShinyjs(),
    tags$head(
      tags$script(HTML("
      Shiny.addCustomMessageHandler('add_file_click_handlers', function(message) {
        $(document).on('click', '.file-link', function(e) {
          e.preventDefault();
          var filePath = $(this).data('file');
          Shiny.setInputValue('file_to_open', filePath, {priority: 'event'});
        });
      });
    "))
    )
  ),

  ### Tab 1: Configuration -----------------------------------
  nav_panel(
    title = "Settings",
    icon = bsicons::bs_icon("gear"),
    layout_columns(
      col_widths = c(6, 6),
      card(
        card_header("Data Settings"),
        input_switch("recursive", "Recursive directory search", value = TRUE),
        input_switch("rerun", "Skip existing results", value = TRUE),
        selectInput("lang", "Language", choices = c("de", "en")),
        numericInput("nmax", "Max events (extract)", value = 99),
        numericInput("nval", "Max events (validate)", value = 10)
      ),
      card(
        card_header("Meta Data"),
        layout_columns(
          col_widths = c(4, 4, 4),
          textInput("location", "Location", value = "None"),
          numericInput("lat", "Lat (N)", value = NA),
          numericInput("lon", "Lon (E)", value = NA)
        ),
        layout_columns(
          col_widths = c(4, 4, 4),
          selectInput("device", "Recorder",
            choices = c("AudioMoth", "SongMeter")
          ),
          textInput("micro", "Ext. Mic.", value = ""),
          selectInput("model", "AI Model",
            choices = c("BirdNET v2.4", "BirdNET v3.0", "Perch v2")
          )
        ),
        layout_columns(
          col_widths = c(4, 4, 4),
          numericInput("min_conf", "Min. Conf.",
            value = 0.7, min = 0, max = 1, step = 0.05
          ),
          numericInput("overlap", "Overlap",
            value = 0, min = 0, max = 1, step = 0.1
          ),
          numericInput("sensitivity", "Sensitivity",
            value = 1.25, min = 0.5, max = 1.5, step = 0.05
          )
        ),
      )
    ),
    card(
      card_header("File Settings"),
      layout_columns(
        col_widths = c(6, 6),
        div(
          tags$label("Input", class = "form-label"),
          shinyDirButton(
            "path",
            "Select directory",
            "Select directory",
            class = "w-100"
          ),
          div(
            class = "mt-2 p-2 bg-light rounded text-monospace text-break",
            style = "font-size: 0.9rem; min-height: 40px;",
            textOutput("path_display")
          )
        ),
        div(
          tags$label("Archive", class = "form-label"),
          shinyDirButton(
            "path2archive",
            "Select directory",
            "Select directory",
            class = "w-100"
          ),
          div(
            class = "mt-2 p-2 bg-light rounded text-monospace text-break",
            style = "font-size: 0.9rem; min-height: 40px;",
            textOutput("path2archive_display")
          )
        ),
        div(
          tags$label("Database (.xlsx)", class = "form-label"),
          shinyFilesButton(
            "db",
            "Select archive (db.xlsx)",
            "Select database (db.xlsx)",
            multiple = FALSE, class = "w-100"
          ),
          div(
            class = "mt-2 p-2 bg-light rounded text-monospace text-break",
            style = "font-size: 0.9rem; min-height: 40px;",
            textOutput("db_display")
          )
        ),
        div(
          tags$label("Database (.gpkg)", class = "form-label"),
          shinyFilesButton(
            "gpkg",
            "Select archive (pam_db.gpkg)",
            "Select archive (pam_db.gpkg)",
            multiple = FALSE, class = "w-100"
          ),
          div(
            class = "mt-2 p-2 bg-light rounded text-monospace text-break",
            style = "font-size: 0.9rem; min-height: 40px;",
            textOutput("gpkg_display")
          )
        ),
        div(
          tags$label("Archive (Backup)", class = "form-label"),
          shinyDirButton(
            "path2backup",
            "Select directory",
            "Select directory",
            multiple = FALSE, class = "w-100"
          ),
          div(
            class = "mt-2 p-2 bg-light rounded text-monospace text-break",
            style = "font-size: 0.9rem; min-height: 40px;",
            textOutput("path2backup_display")
          )
        )
      )
    )
  ),

  ### Tab 2: Processing --------------------------------------
  nav_panel(
    title = "Processing",
    icon = bsicons::bs_icon("play-btn"),
    layout_columns(
      col_widths = c(3, 9),
      card(
        card_header("Run Steps"),
        p(class = "text-muted small", "Execute each step in sequence."),
        accordion(
          open = TRUE,
          accordion_panel(
            title = "1 · Preprocessing",
            icon = bsicons::bs_icon("folder2-open"),
            actionButton("run_rename", "Rename files to datetime",
              class = "btn-outline-success w-100 mb-1"
            ),
            actionButton("run_split_waves", "Split waves",
              class = "btn-outline-success w-100 mb-1"
            )
          ),
          accordion_panel(
            title = "2 · AI Classification",
            icon = bsicons::bs_icon("cpu"),
            # hr(class = "my-2"),
            actionButton("run_birdnet_r", "Run BirdNET (birdnetR)",
              class = "btn-outline-success w-100"
            )
          ),
          accordion_panel(
            title = "3 · Postprocessing",
            icon = bsicons::bs_icon("file-earmark-spreadsheet"),
            actionButton("run_format", "Format results",
              class = "btn-outline-success w-100 mb-1"
            ),
            actionButton("run_filter", "Filter by species (ornitho_de)",
              class = "btn-outline-success w-100 mb-1"
            ),
            actionButton("run_extract", "Extract detections",
              class = "btn-outline-success w-100"
            )
          ),
          accordion_panel(
            title = "4 · Archiving",
            icon = bsicons::bs_icon("archive"),
            actionButton("run_visuals", "Save visuals",
              class = "btn-outline-success w-100"
            ),
            actionButton("run_archive", "Archive (single records)",
              class = "btn-outline-danger w-100"
            ),
            actionButton("run_results_db", "Archive (merged records)",
              class = "btn-outline-danger w-100"
            ),
            actionButton("run_results_backup", "Archive (backup)",
              class = "btn-outline-danger w-100"
            )
          )
        )
      ),
      card(
        full_screen = TRUE,
        card_header(
          class = "d-flex justify-content-between align-items-center",
          "Log",
          actionButton("clear_log", "Clear",
            class = "btn-sm btn-outline-secondary"
          )
        ),
        verbatimTextOutput("log", placeholder = TRUE)
      )
    )
  ),

  ### Tab 3: Results -----------------------------------------
  nav_panel(
    title = "Results",
    icon = bsicons::bs_icon("database"),
    layout_columns(
      col_widths = c(3, 9),
      card(
        card_header("Controls"),
        actionButton("load_results", paste("Load", "results"),
          icon = icon("folder-open"), class = "btn-primary w-100 mb-3"
        ),
        actionButton("save_results", paste("Save", "results"),
          icon = icon("floppy-disk"), class = "btn-success w-100 mb-3"
        ),
        uiOutput("taxon_ui"),
        input_switch("sync_filter", "Filter table by taxon", value = TRUE),
        input_switch("filter_quality", "Show 'Validate !' only", value = FALSE),
        hr(),
        uiOutput("summary_boxes")
      ),
      navset_card_underline(
        full_screen = TRUE,
        nav_panel(
          "Detections",
          DT::dataTableOutput("results_table")
        ),
        nav_panel(
          "Activity plot",
          plotOutput("activity_plot", height = "420px")
        ),
        nav_panel(
          "Heatmap",
          plotOutput("heatmap_plot", height = "420px")
        )
      )
    )
  )
)


## Server ----------------------------------------------------
server <- function(input, output, session) {
  ### App init -----------------------------------------------
  thematic::thematic_shiny()

  # Add JavaScript handler for file link clicks
  session$sendCustomMessage(type = "add_file_click_handlers", message = list())

  #### Log helpers -------------------------------------------
  log_rv <- reactiveVal(character(0))

  add_log <- function(msg, level = "INFO") {
    ts <- format(Sys.time(), "%H:%M:%S")
    tag <- switch(level,
      INFO = "✔",
      WARN = "⚠",
      ERROR = "✖",
      "·"
    )
    log_rv(c(log_rv(), paste0("[", ts, "] ", tag, " ", msg)))
  }

  output$log <- renderText(paste(log_rv(), collapse = "\n"))
  observeEvent(input$clear_log, log_rv(character(0)))

  ### Step 0: Pick folder ------------------------------------

  # Volumes einmalig laden; fester Vektor fuer shinyFiles 0.9.3
  roots <- c(Home = path.expand("~"), suppressWarnings(shinyFiles::getVolumes()()))

  # --- Persistent cache (~/.monitor.txt) ---
  cache_file <- path.expand("~/.monitor.txt")

  read_cache <- function() {
    defaults <- list(
      path = "",
      path2archive = "",
      db = "",
      gpkg = "",
      path2backup = ""
    )
    tryCatch(
      {
        if (!file.exists(cache_file)) {
          return(defaults)
        }
        lines <- readLines(cache_file, warn = FALSE)
        lines <- lines[grepl("=", lines, fixed = TRUE)]
        # am ersten "=" trennen: leere Werte und Werte mit "=" bleiben erhalten
        keys <- trimws(sub("=.*$", "", lines))
        vals <- trimws(sub("^[^=]*=", "", lines))
        for (i in seq_along(keys)) defaults[[keys[i]]] <- vals[i]
        defaults
      },
      error = function(e) defaults
    )
  }

  write_cache <- function(key, value) {
    tryCatch(
      {
        current <- read_cache()
        current[[key]] <- value
        lines <- paste0(names(current), "=", unlist(current))
        writeLines(lines, cache_file)
      },
      error = function(e) warning("Could not write cache: ", e$message)
    )
  }

  cache <- read_cache()

  # --- input$path (data folder) ---
  last_dir <- if (dir.exists(cache$path)) cache$path else roots[1]
  selected_dir <- reactiveVal(last_dir)

  shinyDirChoose(input, "path", roots = roots, session = session)
  observeEvent(input$path, {
    if (is.null(input$path) || any(is.na(input$path))) {
      return()
    }
    new_dir <- parseDirPath(roots, input$path)
    if (length(new_dir) == 0 || !nzchar(new_dir)) {
      return()
    }
    selected_dir(new_dir)
    write_cache("path", new_dir)
  })

  output$path_display <- renderText({
    path <- selected_dir()
    if (is.null(path) || !nzchar(path)) "No folder selected" else path
  })

  # --- input$path2archive (archive folder) ---
  last_archive <- if (dir.exists(cache$path2archive)) cache$path2archive else roots[1]
  selected_archive <- reactiveVal(last_archive)

  shinyDirChoose(input, "path2archive", roots = roots, session = session)
  observeEvent(input$path2archive, {
    if (is.null(input$path2archive) || any(is.na(input$path2archive))) {
      return()
    }
    new_dir <- parseDirPath(roots, input$path2archive)
    if (length(new_dir) == 0 || !nzchar(new_dir)) {
      return()
    }
    selected_archive(new_dir)
    write_cache("path2archive", new_dir)
  })

  output$path2archive_display <- renderText({
    path <- selected_archive()
    if (is.null(path) || !nzchar(path)) "No folder selected" else path
  })

  # --- input$path2archive_backup (backup archive folder) ---
  last_backup <- if (dir.exists(cache$path2backup)) cache$path2backup else roots[1]
  selected_backup <- reactiveVal(last_backup)

  shinyDirChoose(input, "path2backup", roots = roots, session = session)
  observeEvent(input$path2backup, {
    if (is.null(input$path2backup) || any(is.na(input$path2backup))) {
      return()
    }
    new_dir <- parseDirPath(roots, input$path2backup)
    if (length(new_dir) == 0 || !nzchar(new_dir)) {
      return()
    }
    selected_backup(new_dir)
    write_cache("path2backup", new_dir)
  })

  output$path2backup_display <- renderText({
    path <- selected_backup()
    if (is.null(path) || !nzchar(path)) "No folder selected" else path
  })

  # --- input$db (database .xlsx file) ---
  last_db <- if (nzchar(cache$db) && file.exists(cache$db)) cache$db else ""
  selected_db <- reactiveVal(last_db)

  shinyFileChoose(input, "db",
    roots = roots, session = session,
    filetypes = c("xlsx")
  )
  observeEvent(input$db, {
    if (is.null(input$db) || any(is.na(input$db))) {
      return()
    }
    new_file <- parseFilePaths(roots, input$db)
    if (length(new_file) == 0 || nrow(new_file) == 0) {
      return()
    }
    fp <- as.character(new_file$datapath)
    selected_db(fp)
    write_cache("db", fp)
  })

  output$db_display <- renderText({
    fp <- selected_db()
    if (is.null(fp) || !nzchar(fp)) "No file selected" else fp
  })

  # --- input$gpkg (database .gpkg file) ---
  last_gpkg <- if (nzchar(cache$gpkg) && file.exists(cache$gpkg)) cache$gpkg else ""
  selected_gpkg <- reactiveVal(last_gpkg)

  shinyFileChoose(input, "gpkg",
    roots = roots, session = session,
    filetypes = c("gpkg")
  )
  observeEvent(input$gpkg, {
    if (is.null(input$gpkg) || any(is.na(input$gpkg))) {
      return()
    }
    new_file <- parseFilePaths(roots, input$gpkg)
    if (length(new_file) == 0 || nrow(new_file) == 0) {
      return()
    }
    fp <- as.character(new_file$datapath)
    selected_gpkg(fp)
    write_cache("gpkg", fp)
  })

  output$gpkg_display <- renderText({
    fp <- selected_gpkg()
    if (is.null(fp) || !nzchar(fp)) "No file selected" else fp
  })

  # --- Data Settings & Meta Data inputs (persistent) ---
  cached_inputs <- c(
    recursive   = "switch",
    rerun       = "switch",
    lang        = "select",
    location    = "text",
    lat         = "numeric",
    lon         = "numeric",
    device      = "select",
    micro       = "text",
    model       = "select",
    min_conf    = "numeric",
    overlap     = "numeric",
    sensitivity = "numeric"
  )

  restore_input <- function(id, type, val) {
    switch(type,
      switch  = bslib::update_switch(id, value = identical(val, "TRUE"), session = session),
      select  = updateSelectInput(session, id, selected = val),
      text    = updateTextInput(session, id, value = val),
      numeric = updateNumericInput(session, id, value = suppressWarnings(as.numeric(val)))
    )
  }

  # gespeicherte Werte einmalig nach dem ersten Rendern setzen
  session$onFlushed(function() {
    for (id in names(cached_inputs)) {
      val <- cache[[id]]
      if (!is.null(val)) restore_input(id, cached_inputs[[id]], val)
    }
  }, once = TRUE)

  # Aenderungen speichern (ignoreInit: Startwerte ueberschreiben den Cache nicht)
  lapply(names(cached_inputs), function(id) {
    observeEvent(input[[id]],
      {
        val <- input[[id]]
        val <- if (length(val) == 0 || is.na(val)) "" else as.character(val)
        if (!identical(read_cache()[[id]], val)) write_cache(id, val)
      },
      ignoreInit = TRUE
    )
  })


  ### Step 1: Preprocessing ----------------------------------
  observeEvent(input$run_rename, {
    req(selected_dir())
    add_log(paste("Renaming files in:", selected_dir()))
    tryCatch(
      {
        MonitoR::strip_device_id(input_dir = selected_dir())
        add_log("Files renamed successfully")
        message("Files renamed successfully\n")
      },
      error = function(e) add_log(e$message, "ERROR")
    )
  })

  observeEvent(input$run_split_waves, {
    req(selected_dir())
    add_log(paste("Splitting waves in:", selected_dir()))
    tryCatch(
      {
        MonitoR::split_waves(path = selected_dir())
        add_log("Waves split successfully")
        message("Waves split successfully\n")
      },
      error = function(e) add_log(e$message, "ERROR")
    )
  })

  ### Step 2: birdnet ----------------------------------------
  observeEvent(input$run_birdnet_r, {
    req(selected_dir())
    add_log("Scanning for wav files ...")
    message("Scanning for wav files ...")
    tryCatch(
      {
        wav_files <- list.files(
          selected_dir(),
          pattern = "\\.wav$",
          full.names = TRUE, recursive = input$recursive, ignore.case = TRUE
        )
        ## ignore subfolder 'extracted' if present
        wav_files <- wav_files[!stringr::str_detect(wav_files, "extracted")]
        if (length(wav_files) == 0) {
          add_log("No .wav files found in the specified path.", "WARN")
          message("No .wav files found in the specified path.", "WARN")
          return()
        }
        add_log(paste("Found", length(wav_files), "file(s)"))
        add_log(paste0("Starting birdnetR ", "(", input$model, ")", " ..."))
        message(paste("Found", length(wav_files), "file(s)"))
        message(paste0("Starting birdnetR ", "(", input$model, ")", " ..."))

        MonitoR::run_birdnet(
          wave_files = wav_files,
          min_confidence = input$min_conf,
          overlap = input$overlap,
          sigmoid_sensitivity = input$sensitivity,
          model = input$model,
          skip.existing.results = input$rerun
        )
        add_log(paste0("Classification ", "(", input$model, ")", " completed"))
        message(paste0("Classification ", "(", input$model, ")", " completed\n"))
      },
      error = function(e) add_log(e$message, "ERROR")
    )
  })

  #### Step 3.1.1: Format BirdNET results --------------------
  observeEvent(input$run_format, {
    req(selected_dir())
    add_log(paste("Reformatting", input$model, "results ..."))
    message(paste("Reformatting", input$model, "results ..."))
    tryCatch(
      {
        meta <- MonitoR::meta(
          Location    = if (nzchar(input$location)) input$location else NA,
          Lat         = input$lat,
          Lon         = input$lon,
          Device      = input$device,
          Micro       = if (nzchar(input$micro)) input$micro else NA,
          Min_conf    = input$min_conf,
          Overlap     = input$overlap,
          Sensitivity = input$sensitivity,
          model       = input$model # input$slist
        )
        data <- lapply(
          selected_dir(), NocMigR2::BirdNET,
          am_config = TRUE, # input$am_config,
          recursive = input$recursive,
          meta = meta,
          model = input$model
        )
        n <- nrow(data[[1]][["Records"]])
        add_log(paste(input$model, "results formatted: ", n, "records found"))
        message(paste(input$model, "results formatted: ", n, "records found\n"))
      },
      error = function(e) add_log(e$message, "ERROR")
    )
  })

  #### Step 3.1.2: Filter BirdNET results --------------------
  observeEvent(input$run_filter, {
    req(selected_dir())
    add_log("Filter by species list ...")
    message("Filter by species list ...")
    tryCatch(
      {
        data <- MonitoR::birdNET_select(path = selected_dir(), model = input$model)
        add_log(paste(input$model, "results filtered: ", nrow(data), "records retained"))
        message(paste(input$model, "results filtered: ", nrow(data), "records retained\n"))
      },
      error = function(e) add_log(e$message, "ERROR")
    )
  })

  #### Step 3.2: Extract BirdNET results ---------------------
  observeEvent(input$run_extract, {
    req(selected_dir())
    add_log(paste("Extracting", input$model, "results ..."))
    message(paste("Extracting", input$model, "results ..."))
    tryCatch(
      {
        lapply(
          selected_dir(), NocMigR2::BirdNET_extract,
          hyperlink = FALSE,
          model = input$model,
          nmax = input$nmax,
          nval = input$nval
        )
        add_log("Extraction completed")
      },
      error = function(e) add_log(e$message, "ERROR")
    )
  })

  ### Step 4.1: Save visuals -----------------------------------
  observeEvent(input$run_visuals, {
    req(selected_dir())
    add_log("Saving visuals ...")
    tryCatch(
      {
        MonitoR::export_visuals(path = selected_dir(), model = input$model, lang = input$lang, only_verified = T)
        add_log("done")
      },
      error = function(e) add_log(e$message, "ERROR")
    )
  })

  ### Step 4.2: Archive (single records) ---------------------------------------
  observeEvent(input$run_archive, {
    req(selected_dir(), selected_archive(), selected_db(), selected_gpkg())
    add_log("Archiving results (single records) ...")
    message("Archiving results (single records) ...")
    tryCatch(
      {
        NocMigR2::BirdNET_archive_pam(
          BirdNET_results = file.path(selected_dir(), ifelse(input$model == "Perch v2", "Perch.xlsx", "BirdNET.xlsx")),
          path2archive    = selected_archive(),
          db.xlsx         = selected_db(),
          db.gpkg         = selected_gpkg()
        )
        add_log("Archiving (single records) completed")
        message("Archiving (single records) completed\n")
      },
      error = function(e) add_log(e$message, "ERROR")
    )
  })

  ### Step 4.3: Archive (merged records) ---------------------------------------
  observeEvent(input$run_results_db, {
    req(selected_dir(), selected_archive(), selected_db(), selected_gpkg())
    add_log("Archiving results (merged records) ...")
    message("Archiving results (merged records) ...")
    tryCatch(
      {
        MonitoR::results_db(
          db         = selected_gpkg(),
          path       = selected_dir(),
          archive    = selected_archive(),
          recursive  = F,
          pattern    = ifelse(input$model == "Perch v2", "Perch.xlsx", "BirdNET.xlsx"),
          .plot      = T,
          .overwrite = F
        )
        add_log("Archiving (merged records) completed")
        message("Archiving (merged records) completed\n")
      },
      error = function(e) add_log(e$message, "ERROR")
    )
  })

  ### Step 4.4: Archive (Backup) ---------------------------------------
  observeEvent(input$run_results_backup, {
    req(selected_dir(), selected_archive(), selected_db(), selected_gpkg())
    add_log("Backup archived results ...")
    message("Backup archived results ...\n")
    tryCatch(
      {
        dir_to <- selected_backup()
        MonitoR::results_backup(
          dir_from   = selected_archive(),
          dir_to     = dir_to,
          gpkg_from  = selected_gpkg(),
          gpkg_to    = file.path(dirname(dir_to), basename(selected_gpkg()))
        )
        add_log("Backup archived results completed")
        message("Backup archived results completed\n")
      },
      error = function(e) add_log(e$message, "ERROR")
    )
  })

  ### Results: load BirdNET.xlsx -----------------------------
  results_data <- reactiveVal(NULL)

  observeEvent(input$load_results, {
    req(selected_dir())
    fp <- file.path(selected_dir(), ifelse(input$model == "Perch v2", "Perch.xlsx", "BirdNET.xlsx"))
    if (!file.exists(fp)) {
      showNotification(paste(ifelse(input$model == "Perch v2", "Perch.xlsx", "BirdNET.xlsx")), "not found. Run the workflow first.", type = "error")
      return()
    }

    hdr <- names(read_xlsx(fp, n_max = 0))
    ct <- rep("guess", length(hdr))
    ct[hdr %in% c("Verification", "Comment", "Correction", "ID")] <- "text"
    df <- read_xlsx(fp, col_types = ct)
    # Ensure editable columns exist
    if (!"Verification" %in% names(df)) df$Verification <- NA_character_
    # Ensure editable columns are always character (not logical when all-NA)
    for (cl in c("Verification", "Comment", "Correction", "ID")) {
      if (!cl %in% names(df)) df[[cl]] <- NA_character_
    }

    results_data(df)
  })

  # Save edited data back to xlsx
  observeEvent(input$save_results, {
    req(results_data(), selected_dir())
    fp <- file.path(selected_dir(), ifelse(input$model == "Perch v2", "Perch.xlsx", "BirdNET.xlsx"))
    tryCatch(
      {
        # Write Records sheet; preserve Meta sheet if present
        meta_fp <- file.path(selected_dir(), ifelse(input$model == "Perch v2", "Perch.xlsx", "BirdNET.xlsx"))
        meta_df <- tryCatch(read_xlsx(meta_fp, sheet = "Meta"), error = function(e) NULL)
        sheets <- list(Records = results_data())
        if (!is.null(meta_df)) sheets$Meta <- meta_df
        writexl::write_xlsx(sheets, fp)
        showNotification("Saved successfully.", type = "message")
      },
      error = function(e) {
        showNotification(paste("Save failed:", e$message), type = "error")
      }
    )
  })

  # Store the edited data
  output$taxon_ui <- renderUI({
    req(results_data())
    taxa <- sort(unique(results_data()$Taxon))

    # Aktuellen Wert merken, falls bereits gesetzt
    current <- isolate(input$taxon)
    selected <- if (!is.null(current) && current %in% taxa) current else taxa[1]

    selectInput("taxon", "Focal taxon",
      choices = taxa,
      selected = selected, width = "100%"
    )
  })

  output$summary_boxes <- renderUI({
    req(results_data())
    df <- results_data()
    n <- nrow(df)
    ntax <- n_distinct(df$Taxon)
    tagList(
      value_box("Detections", n, theme = "primary", showcase = bsicons::bs_icon("soundwave")),
      value_box("Species", ntax, theme = "success", showcase = bsicons::bs_icon("feather"))
    )
  })

  # Handle file link clicks to open in Audacity
  observeEvent(input$file_to_open, {
    file_path <- input$file_to_open
    if (is.null(file_path) || !nzchar(file_path)) {
      return()
    }

    # If path is relative, try to construct full path from selected directory
    if (!file.exists(file_path) && !is.null(selected_dir())) {
      full_path <- file.path(selected_dir(), file_path)
      if (file.exists(full_path)) {
        file_path <- full_path
      }
    }

    if (file.exists(file_path)) {
      if (.Platform[["OS.type"]] == "windows") {
        tryCatch(
          {
            # Open file with default application (Audacity if associated)
            shell.exec(file_path)
            showNotification(paste("Opening:", basename(file_path)), type = "message")
          },
          error = function(e) {
            showNotification(paste("Error opening file:", e$message), type = "error")
          }
        )
      } else if (.Platform[["OS.type"]] == "unix") {
        system2("audacity", shQuote(normalizePath(file_path)), wait = FALSE)
      }
    } else {
      showNotification(paste("File not found:", file_path), type = "error")
    }
  })

  display_col_order <- reactiveVal(NULL) # tracks column order of the rendered table

  # Create a reactive for filtered data that updates when taxon OR sync_filter changes.
  # .rid stores the row index in results_data() so we can map back after DT filtering.
  filtered_data <- reactive({
    req(results_data(), input$taxon)
    df <- results_data()
    df$.rid <- seq_len(nrow(df))

    if (isTruthy(input$sync_filter) && !is.null(input$taxon)) {
      df <- df |> filter(Taxon == input$taxon)
    }
    if (isTruthy(input$filter_quality) && "Quality" %in% names(df)) {
      df <- df |> filter(Quality == "Validate !")
    }
    df
  })

  output$results_table <- DT::renderDataTable(
    {
      df <- filtered_data()

      file_col <- "File"
      if (!is.null(file_col) && nrow(df) > 0) {
        df <- df |>
          mutate(
            !!file_col := paste0(
              '<a href="javascript:void(0);" class="file-link" data-file="',
              !!sym(file_col),
              '" style="color: #0066cc; text-decoration: underline; cursor: pointer;">',
              basename(!!sym(file_col)),
              "</a>"
            )
          )
      }

      # Column order: Taxon, File, rest (no T2)
      all_cols <- names(df)
      first_col <- all_cols[1]
      if (!is.null(file_col)) {
        remaining_cols <- setdiff(all_cols, c(first_col, file_col, "T2"))
        df <- df |> select(!!first_col, !!file_col, all_of(remaining_cols))
      } else {
        remaining_cols <- setdiff(all_cols, c(first_col, "T2"))
        df <- df |> select(!!first_col, all_of(remaining_cols))
      }

      # Cache display column order for use in the cell-edit observer
      display_col_order(names(df))

      col_names <- names(df)
      rid_idx <- which(col_names == ".rid") - 1L # 0-based, for JS and columnDefs

      DT::datatable(
        df,
        filter = "top",
        escape = FALSE,
        rownames = FALSE,
        editable = FALSE, # editing is handled by custom JS (see callback)
        options = list(
          pageLength = 15,
          scrollX    = TRUE,
          stateSave  = TRUE,
          # Hide the .rid helper column from users
          columnDefs = list(list(visible = FALSE, targets = rid_idx))
        ),
        callback = DT::JS(paste0("
        var ridCol   = ", rid_idx, ";
        var verifCol = -1;
        table.columns().every(function() {
          var header = $(this.header()).text().trim();
          if (header === 'Verification') { verifCol = this.index(); }
        });

        // Text columns -> own Shiny input each (same pattern as Verification)
        var inputMap = {
          'ID':         'id_cell_edit',
          'Correction': 'correction_cell_edit',
          'Comment':    'comment_cell_edit'
        };
        var textCols = {};
        table.columns().every(function() {
          var h = $(this.header()).text().trim();
          if (inputMap.hasOwnProperty(h)) { textCols[this.index()] = inputMap[h]; }
        });

        table.on('click', 'td', function(e) {
          var cell = table.cell(this);
          var idx  = cell.index();
          if (!idx) return;
          var inputName = textCols[idx.column];
          if (!inputName) return;

          var td = $(this);
          if (td.find('input.txt-edit').length) return;

          var curVal = cell.data() == null ? '' : String(cell.data());
          var done   = false;
          td.html('<input type=\"text\" class=\"txt-edit\" style=\"width:100%;padding:2px\">');
          var inp = td.find('input.txt-edit');
          inp.val(curVal).focus();

          function commit(save) {
            if (done) return;
            done = true;
            var newVal = inp.val();
            if (save && newVal !== curVal) {
              var rid = table.cell(idx.row, ridCol).data();
              cell.data(newVal);
              Shiny.setInputValue(
                inputName,
                {row: rid, value: newVal, _nonce: Math.random()},
                {priority: 'event'}
              );
            } else {
              td.html(curVal);
            }
          }
          inp.on('keydown', function(ev) {
            if (ev.key === 'Enter')       { commit(true);  }
            else if (ev.key === 'Escape') { commit(false); }
          });
          inp.on('blur', function() { commit(true); });
        });

        table.on('click', 'td', function(e) {
          if (verifCol < 0) return;
          var colIdx = table.cell(this).index().column;
          if (colIdx !== verifCol) return;

          e.stopImmediatePropagation();

          var cell   = table.cell(this);
          var curVal = cell.data() == null ? '' : String(cell.data());
          var td     = $(this);
          if (td.find('select.verif-dd').length) return;

          td.html(
            '<select class=\"verif-dd\" style=\"width:100%;padding:2px\">' +
            '<option value=\"\">—</option>' +
            '<option value=\"T\">T</option>' +
            '<option value=\"F\">F</option>' +
            '<option value=\"?\">?</option>' +
            '</select>'
          );
          var sel = td.find('select.verif-dd');
          sel.val(curVal).focus();

          sel.on('change', function() {
            var newVal = $(this).val();
            // Read .rid from this row's data — works regardless of DT filtering/pagination
            var rid    = table.cell(cell.index().row, ridCol).data();
            cell.data(newVal);
            Shiny.setInputValue(
              'verification_cell_edit',
              {row: rid, value: newVal, _nonce: Math.random()},
              {priority: 'event'}
            );
          });

          sel.on('blur', function() {
            setTimeout(function() {
              if (td.find('select.verif-dd').length) { td.html(curVal); }
            }, 200);
          });
        });
      "))
      )
    },
    server = TRUE
  )

  # Observer for Verification (dropdown, custom JS event)
  # info$row is .rid — the direct row index in results_data() — set by JS
  observeEvent(input$verification_cell_edit, {
    info <- input$verification_cell_edit
    df <- results_data()
    df[info$row, "Verification"] <- as.character(info$value)
    results_data(df)
  })

  # Observers for Correction / Comment (custom JS events, like Verification)
  # info$row is .rid — the direct row index in results_data()
  text_edit_inputs <- c(
    ID         = "id_cell_edit",
    Correction = "correction_cell_edit",
    Comment    = "comment_cell_edit"
  )

  lapply(names(text_edit_inputs), function(col) {
    observeEvent(input[[text_edit_inputs[[col]]]], {
      info <- input[[text_edit_inputs[[col]]]]
      df <- results_data()
      req(col %in% names(df))
      # keep the column's type (e.g. numeric ID)
      val <- if (is.numeric(df[[col]])) {
        suppressWarnings(as.numeric(info$value))
      } else {
        as.character(info$value)
      }
      df[[col]][info$row] <- as.character(info$value)
      results_data(df)
    })
  })

  output$activity_plot <- renderPlot({
    req(results_data(), input$taxon)
    tryCatch(
      MonitoR::birdNET_graph(
        db = results_data(),
        taxon = isolate(input$taxon),
        model = input$model,
        lang = input$lang,
        .location = input$location,
        .lat = input$lat,
        .lon = input$lon
      ),
      error = function(e) {
        plot.new()
        text(0.5, 0.5, paste("Error:", e$message), col = "red")
      }
    )
  })

  output$heatmap_plot <- renderPlot({
    req(results_data(), input$taxon)
    tryCatch(
      MonitoR::birdNET_heatmap(
        db = results_data(),
        taxon = isolate(input$taxon),
        lang = input$lang,
        .location = input$location,
        .lat = input$lat,
        .lon = input$lon
      ),
      error = function(e) {
        plot.new()
        text(0.5, 0.5, paste("Error:", e$message), col = "red")
      }
    )
  })
}

shinyApp(ui, server)
