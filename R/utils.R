#' Rename file names to YYYYMMDD_HHMMSS format
#' @description
#' Retrieve timestamps from file meta data and rename accordingly. If output_dir is specified files are copied, otherwise renamed.
#'
#' @param input_dir input folder
#' @param output_dir output folder
#' @param recursive boolean
#' @param pattern file extension
#' @param prefix string
#' @param dtime 'mtime' or 'ctime'
#' @param tz time zone
#' @export
#'
rename_photo2datetime <- function(input_dir,
                                  output_dir = NULL,
                                  recursive = T,
                                  pattern = c("JPG", "JPEG", "PNG", 'MP4'),
                                  prefix = NULL,
                                  dtime = c("ctime", "mtime"),
                                  tz = '') {
  pattern <- match.arg(pattern)
  dtime <- match.arg(dtime)

  message('Check for ', pattern, ' files in ', input_dir, ' ...\n')
  ## list files
  if (!is.null(pattern)) {
    files <- list.files(input_dir, full.names = T, recursive = recursive, pattern = pattern)
  } else {
    files <- list.files(input_dir, full.names = T, recursive = recursive)
  }

  if (length(files) >= 1) {
    ## Retrieve date & time
    message('retrieve timestamps ... \n')
    if (pattern %in% c("JPG", "JPEG", "PNG")) {
      timestamp <- exifr::read_exif(files, tags = 'DateTimeOriginal')[['DateTimeOriginal']] |>
        as.POSIXct(format = "%Y:%m:%d %H:%M:%S", tz = tz)
    } else if (pattern == 'MP4') {
      timestamp <- exifr::read_exif(files, tags = 'CreateDate')[['CreateDate']] |>
        as.POSIXct(format = "%Y:%m:%d %H:%M:%S", tz = tz) +
        ## convert to local time
        2*60*60
    } else {
      timestamp <- as.vector(sapply(files, function(x) file.info(x)[[dtime]]))
      timestamp <- as.POSIXct(timestamp, origin = "1970-01-01", tz = tz)
    }
    timestamp <- format(timestamp, "%Y%m%d_%H%M%S")

    ## Create file name from timestamp
    if (any(duplicated(timestamp))) timestamp <- paste0(timestamp, '_', 1:length(timestamp))
    if (!is.null(prefix)) timestamp <- paste0(prefix, '_', timestamp)
    timestamp <- paste0(timestamp, '.', tools::file_ext(files))

    ## rename file
    message('rename files ... \n')
    if (is.null(output_dir)) {
      out <- pbapply::pblapply(1:length(files), function(x) {
        file.rename(from = file.path(dirname(files[x]), basename(files[x])),
                    to = file.path(dirname(files[x]), timestamp[x]))
      })
      ## copy
    } else if (!is.null(output_dir)) {
      if (!dir.exists(output_dir)) dir.create(output_dir, showWarnings = FALSE)
      out <- pbapply::pblapply(1:length(files), function(x) {
        file.copy(from = file.path(dirname(files[x]), basename(files[x])),
                  to = file.path(output_dir, timestamp[x]))
      })
    }
  } else {
    message('No ', pattern, ' files found')
  }


}

#' Strip device used as prefix id from file names otherwise representing just a time-stamp.
#' @description
#' Retrieves timestamps from file names, expecting format YYYMMDD_HHMMSS as the sub-fix.
#'
#' @details
#' Use with caution as the functions simply retrieves the last 14 characters of the file name. If unsure set \code{.simulate = TRUE}. Folders named 'extracted' are skipped!
#'
#'
#' @param input_dir input folder
#' @param recursive boolean
#' @param pattern file pattern
#' @param ignore.case boolean
#' @param .simulate boolean
#' @export
#'
strip_device_id <- function(input_dir, pattern = ".WAV", recursive = T, ignore.case = T, .simulate = F) {

  ## list files based on pattern
  wave_files <- list.files(input_dir, full.names = T, recursive = T, pattern = pattern, ignore.case = ignore.case)

  # Filter out any files from the folder "extracted"
  wave_files <- wave_files[!grepl("extracted/", wave_files)]

  ## prompt a warning if path is HOME
  if (tools::file_path_as_absolute(input_dir) == path.expand("~")) {
    message("You probably run strip_device_id() by mistake on the entire Home directoy. Check input_dir carefully\n",
            "Current directory set to: ", input_dir, '\n')
    answer <- readline("\nProceed now? [yes/no]: ")
    answer <- tolower(trimws(answer))
    if (answer == 'no') {
      stop("Processing skipped")
    } else if (answer == 'yes') {
      message('Processing continues\n')
    } else {
      stop(answer, ' is not an expected answer. Quit')
    }
  }

  ## Retrieve date & time
  files_new <- substr(wave_files, nchar(wave_files) - 14 - nchar(pattern), nchar(wave_files))

  if (isTRUE(.simulate)) {
    cat("Preview of file renaming!")
    x <- data.frame(old = basename(wave_files),
                    new = files_new)
    utils::head(x)
  } else {
    ## compare strings
    if (all(identical(basename(wave_files), files_new))) {
      cat("Files already named correctly!")
    } else {
      x <- file.rename(from = file.path(dirname(wave_files), basename(wave_files)),
                       to = file.path(dirname(wave_files), files_new))
    }
  }
}

#' read audacity labels
#'
#' @param path path
#' @param pattern pattern to recognise
#' @param delim delim
#' @importFrom readr read_delim
#' @importFrom pbapply pblapply
#' @export
#'
read_audacity <- function(path, pattern = c('BirdNET.results.txt', 'BirdNET.labels.txt'), delim = '\t') {
  pattern <- match.arg(pattern)

  if (delim == '\t') {
    if (pattern == 'BirdNET.results.txt') {
      labs <- c("start", "end", "label", "score")
    } else if (pattern == 'BirdNET.labels.txt') {
      labs <- c("start", "end", "label")
    }
  } else {
    labs <- FALSE
  }

  files <- list.files(path, recursive = T, pattern = pattern, full.names = T)

  if (length(files) >= 1) {
    # read audacity marks
    cat("Read audacity marks:\n")
    results <- pbapply::pblapply(files,
                                 readr::read_delim,
                                 delim = delim,
                                 progress = FALSE,
                                 col_names = labs,
                                 show_col_types = FALSE)
    return(do.call('rbind',results))
  }
}

#' splits species names
#'
#' @description
#' Split BirdNET species name in scientific and common name. If model perch v2 is used, try to lookup common names from BirdNET species list.
#'
#' @param x string
#' @inheritParams birdNET_process
#' @keywords internal
split_species_names <- function(x, model = c('BirdNET v2.4', 'BirdNET v3.0', 'Perch v2')) {
  model <- match.arg(model)
  if (model %in% c('BirdNET v2.4', 'BirdNET v3.0')) {
    parts <- strsplit(x, "_")
    df <- as.data.frame(do.call(rbind, parts), stringsAsFactors = FALSE)
    names(df) <- c("scientific_name", "common_name")
  } else if (model == 'Perch v2') {
    slist <- read_birdnet_slist(.cached = T, model = model)[,c("name_scientific", "name_de")]
    names(slist) <- c("scientific_name", "common_name")
    df <- dplyr::left_join(
      data.frame(scientific_name = x),
      slist,
      by = 'scientific_name')
  }
  return(df)
}

#' Split wave files in 10 minute segments
#' @description
#' Split long wave files in segments and overwrite input files. For safety reasons,
#' files are first saved to a directory \code{temp} before replacing the input.
#'
#'
#' @param path path
#' @param pattern file format, .wav or .mp3
#' @export
#'
split_waves <- function(path, pattern = c('.wav', '.mp3')) {
  pattern <- match.arg(pattern)
  ## get input files
  waves <- list.files(path = path,
                      pattern = pattern,
                      ignore.case = T,
                      recursive = T,
                      full.names = T)

  # Filter out any files from the folder "extracted"
  waves <- waves[!grepl("extracted/", waves)]

  ## check if recording length > 600
  rec.length <- sapply(waves, function(wav) {
    audio <- tuneR::readWave(filename = wav, header = TRUE)
    sec <- audio$samples / audio$sample.rate
    return(sec)
  })

  if (all(rec.length <= 600)) {
    message('All ', length(waves), ' files at max 600 sec. Skip split waves.')
  } else {

    if (interactive()) message('* ', length(waves), ' audio files to process\n')

    ## create TempDir
    TempDir <- file.path(path, 'TempDir')
    dir.create(TempDir, showWarnings = T)

    out <- lapply(1:length(waves), function(x) {
      message('* Process ', basename(waves[x]), '\n')

      ## read header of waves
      audio <- tuneR::readWave(filename = waves[x], header = TRUE)
      ## estimate length in seconds
      sec <- audio$samples / audio$sample.rate
      ## define breaks to write audio chunks (keep unique) if
      ## last is identical to duration
      breaks <- unique(c(seq(from = 0, to = sec, by = 600), sec))
      ## get time from file name
      head <- lubridate::make_datetime(
        year = as.numeric(substr(basename(waves[x]), 1, 4)),
        month = as.numeric(substr(basename(waves[x]), 5, 6)),
        day = as.numeric(substr(basename(waves[x]), 7, 8)),
        hour = as.numeric(substr(basename(waves[x]), 10, 11)),
        min =  as.numeric(substr(basename(waves[x]), 12, 13)),
        sec = as.numeric(substr(basename(waves[x]), 14, 15)))

      ## define segments
      df <- data.frame(
        ctime = head,
        from = breaks[1:(length(breaks) - 1)],
        to = breaks[-1],
        seconds = diff(breaks),
        file = basename(waves[x]),
        path = path,
        TempDir = TempDir)

      ## adjust times for date_time label as header
      if (nrow(df) > 1) {
        for (i in 2:nrow(df)) {
          df[i, "ctime"] <- df[i - 1, "ctime"] + df[i - 1, "seconds"]
        }
      }

      ## create file names based on ctime of recordings
      df[["new.name"]] <- paste0(format(df[["ctime"]], "%Y%m%d_%H%M%S"),toupper(pattern))

      message("extract segments")
      silent <- lapply(1:nrow(df), function(i) {
        ## read audio
        audio <- tuneR::readWave(filename = waves[x],
                                 from = df[i, "from"],
                                 to = df[i, "to"],
                                 units = "seconds")
        #suppressWarnings(tuneR::writeWave(audio, filename = file.path(path, df[i, "new.name"])))
        suppressWarnings(tuneR::writeWave(audio, filename = file.path(TempDir, df[i, "new.name"])))
        rm(audio)
        gc(full = T, verbose = F)
      })
      ## copy from TempDir back to path
      file.copy(from = file.path(df[["TempDir"]], df[["new.name"]]),
                to = file.path(df[["path"]], df[["new.name"]]),
                overwrite = T)
    })
    unlink(TempDir, recursive = T)
  }
}

#' Interactively check, load and optionally install missing R packages
#'
#' @param pkgs Character vector of package names to check/install.
#' @export
#'
.check_pkgs <- function(pkgs) {

  pkgs_missing <- pkgs[!sapply(pkgs, requireNamespace, quietly = TRUE)]
  pkgs_available <- pkgs[sapply(pkgs, requireNamespace, quietly = TRUE)]

  if (length(pkgs_missing) > 0) {

    message("\nThe following packages are not installed:")
    message(paste0("  - ", pkgs_missing, collapse = "\n"))
    answer <- readline("\nInstall now? [y/n]: ")

    if (!tolower(trimws(answer)) %in% c("y", "yes")) {
      message("Installation skipped.")

    } else if (tolower(trimws(answer)) %in% c("y", "yes")) {
      results <- lapply(pkgs_missing, function(pkg) {
        message("\nInstalling: ", pkg)
        utils::install.packages(pkg, quiet = TRUE)
      })
      pkgs_available <- pkgs[sapply(pkgs, requireNamespace, quietly = TRUE)]

    }
  }
  invisible(lapply(pkgs_available, library, character.only = TRUE))
}

#' Filter label.txt based on matches with slist
#'
#' @inheritParams birdNET_select
#'
filter_audacity_labels <- function(path, model, slist) {

  label <- Taxon <- NA

  ## BirdNET vs Perch
  if (model %in% c('BirdNET v2.4', 'BirdNET v3.0')) {
    my_pattern    <- "BirdNET.labels.txt"
  } else if (model == 'Perch v2') {
    my_pattern <- 'Perch.labels.txt'
  }

  ## helper function to extact taxon name
  get_taxon <- function(name_x) stringr::str_split(name_x, ' ')[[1]][1]

  ## Identify files
  files <- list.files(path, my_pattern, full.names = T,recursive = T)

  if (length(files) > 0) {
    out <- lapply(files, function(x) {
      ## read labels
      lab <-  NocMigR2::read.audacity(x)  |>
        ## retrieve taxon names
        dplyr::mutate(Taxon = lapply(label, get_taxon)) |>
        ## filter by taxon
        dplyr::filter(Taxon %in% slist[["name_de"]])

      ## write to file
      seewave::write.audacity(
        x = data.frame(
          label = lab[["label"]],
          t1 = lab[["t1"]],
          t2 = lab[["t2"]]),
        filename = x)
    })
  }
}

#' Read and format BirdNET.xlsx
#' @param file file
#' @inheritParams birdNET_process
#' @keywords internal
.read_results <- function(file, model) {

  Min_conf <- Overlap <- Sensitivity <- Hz <- Sleep <- Rec <- Verification <-
    Taxon <- Gain <- Slist <- NA

  cols <- readxl::read_xlsx(file, n_max = 0)

  if (length(cols) == 12) {
    data <- suppressWarnings(readxl::read_xlsx(
      path = file,
      sheet = 'Records',
      col_types = c(
        'text',    #Taxon
        'text',    #Detector
        'text',    #ID
        'date',    #T1
        'date',    #T2
        'numeric', #Score
        'text',    #Verification
        'text',    #Correction
        'text',    #Quality
        'text',    #Comment
        'date',    #T0
        'text'     #File
      ))) |>
      dplyr::mutate(Verification = dplyr::case_when(
        tolower(Verification) %in% c("t", "true", "true postive") ~ 'T',
        tolower(Verification) %in% c("f", "false", "false postive") ~ 'F')) |>
      dplyr::select(c("Taxon", "T1", "Verification", "Score"))
  } else if (length(cols) == 13) {
    data <- suppressWarnings(readxl::read_xlsx(
      path = file,
      sheet = 'Records',
      col_types = c(
        'text',    #Taxon
        'text',    #Detector
        'text',    #ID
        'date',    #T1
        'date',    #T2
        'numeric', #Score
        'text',    #Verification
        'text',    #Correction
        'text',    #Quality
        'text',    #Comment
        'date',    #T0
        'text',    #File
        'text'     #png
      ))) |>
      dplyr::mutate(Verification = dplyr::case_when(
        tolower(Verification) %in% c("t", "true", "true postive") ~ 'T',
        tolower(Verification) %in% c("f", "false", "false postive") ~ 'F')) |>
      dplyr::select(c("Taxon", "T1", "Verification", "Score"))
  }

  meta <- readxl::read_xlsx(path = file, sheet = "Meta")

  params <- c('Min_conf', 'Overlap','Sensitivity', 'Hz', 'Sleep', 'Rec', 'Gain')
  for (param in params) if(!param %in% names(meta)) meta[[param]] <- NA

  data <- cbind(data, meta) |>
    ## format vars
    dplyr::mutate(
      Min_conf    = ifelse(!is.na(Min_conf),    as.numeric(Min_conf),    NA),
      Overlap     = ifelse(!is.na(Overlap),     as.numeric(Overlap),     NA),
      Sensitivity = ifelse(!is.na(Sensitivity), as.numeric(Sensitivity), NA),
      Hz          = ifelse(!is.na(Hz),          as.numeric(Hz),          NA),
      Gain        = ifelse(!is.na(Gain),        as.character(Gain),      NA),
      Sleep       = ifelse(!is.na(Sleep),       as.numeric(Sleep),       NA),
      Rec         = ifelse(!is.na(Rec),         as.numeric(Rec),         NA),
      Slist       = ifelse(!is.na(Slist),       as.character(Slist),     model))

  ## select taxa with at least one verified record
  data_subset <- dplyr::filter(data, Verification == 'T')
  taxa <- unique(data_subset[["Taxon"]])
  data <- dplyr::filter(data, Taxon %in% taxa)
  return(data)
}

#' Export plots
#'#' @inheritParams birdNET_process
#' @keywords internal
.export_plots <- function(
    df,
    path,
    overwrite = F,
    lang = 'de',
    model = c("BirdNET v2.4", "BirdNET v3.0", "Perch v2", "combined")) {

  model <- match.arg(model)

  Taxon <- unique(df[["Taxon"]])
  Location <- unique(df[["Location"]])
  Lat <- unique(df[["Lat"]])
  Lon <- unique(df[["Lon"]])
  T1 <- format(as.Date(min(df[["T1"]])), "%Y%m%d")
  T2 <- format(as.Date(max(df[["T1"]])), "%Y%m%d")

  plot_dir <- file.path(path, Taxon)
  dir.create(plot_dir, showWarnings = F)

  p1      <- birdNET_heatmap(db = df, taxon = Taxon, .location = Location, .lat = Lat, .lon = Lon, lang = lang, model = model)
  p1_name <- trimws(paste0(Taxon, '_', T1, '_', T2, '_', round(Lat,4), '_', round(Lon,4), '_heatmap.jpg'))
  if (isFALSE(overwrite) & !file.exists(file.path(plot_dir, p1_name))) {
    ggplot2::ggsave(plot     = p1,
                    device   = 'jpg',
                    width    = 1200,
                    height   = 800,
                    units    = 'px',
                    dpi      = 150,
                    filename = file.path(plot_dir, p1_name))
  }

  p2      <- birdNET_graph(db = df, taxon = Taxon, .location = Location, .lat = Lat, .lon = Lon, lang = lang, model = model)
  p2_name <- trimws(paste0(Taxon, '_', T1, '_', T2, '_', round(Lat,4), '_', round(Lon,4), '_graph.jpg'))
  if (isFALSE(overwrite) & !file.exists(file.path(plot_dir, p2_name))) {
    ggplot2::ggsave(
      plot     = p2,
      device   = 'jpg',
      width    = 1200,
      height   = 800,
      units    = 'px',
      dpi      = 150,
      filename = file.path(plot_dir, p2_name))
  }


  return(data.frame(p1 = file.path(plot_dir, p1_name),
                    p2 = file.path(plot_dir, p2_name)))
}

#' Auxiliary function:
#' Rename files created running BirdNET-Analyzer (GUI) with the correct prefix based on the selected model
#'
#' @description
#' BirdNET-Analyzer (GUI) outputs results as BirdNET.results.txt irrespective of the choosen classifier.
#' For compatability with MonitoR functions files are renamed accordingly.
#'
#' @keywords internal
#'
#' @param path path
#' @param out optional output folder
#' @param pattern pattern
#' @param replacement replacement
#' @param exclude folder to exclude
#'
#'
#'
.rename_BirdNET.results <- function(
    path,
    out = NULL,
    pattern = 'BirdNET.results.txt',
    replacement = 'Perch.results.txt',
    exclude = 'temp') {

  from <- NA


  files <- list.files(path = path, pattern = pattern, full.names = F, recursive = T)
  if (!is.null(exclude))  files <- files[!grepl(exclude, files)]

  df <- data.frame(from = files) |>
          dplyr::mutate(to = stringr::str_replace(from, pattern = pattern, replacement = replacement))

  if (is.null(out)) {
    invisible(file.rename(from = file.path(path, df[["from"]]), to = file.path(path, df[["to"]])))
  } else if (!is.null(out)) {
    invisible(file.copy(from = file.path(path, df[["from"]]), to = file.path(out, df[["to"]])))
  }
}

## NEU -------------------------------------------------------------------------
.birdnet_results_file <- function(wave_files, model) {
  suffix <- switch(model,
                   'BirdNET v2.4' = 'BirdNET.results.txt',
                   'BirdNET v3.0' = 'BirdNET.results.txt',
                   'Perch v2'     = 'Perch.results.txt')
  paste0(tools::file_path_sans_ext(wave_files), ".", suffix)
}

#' Load AI classifier using birdnetR
#'
#' @param model character. one of c('BirdNET v2.4', 'BirdNET v3.0', 'Perch v2')
#' @param language character. language (e.g. "de", "en")
#' @param type character. "acoustic" or "geo".
#'
.birdnet_load_model <- function(
    model     = c('BirdNET v2.4', 'BirdNET v3.0', 'Perch v2'),
    language  = 'de',
    type      = c('acoustic', 'geo')) {
  model <- match.arg(model)
  type <- match.arg(type)

  switch(model,
         'BirdNET v2.4' = birdnetR::birdnet_load(type = type, version = '2.4', language = language),
         'BirdNET v3.0' = birdnetR::birdnet_load(type = type, version = '3.0', language = language),
         'Perch v2'     = birdnetR::birdnet_load_perch())
}

.write_audacity_labels <- function(df, file, model) {
  ## create empty file in case of no results
  if (nrow(df) == 0) {
    file.create(file)
    return(invisible(file))
  }
  sp  <- split_species_names(df[["species_name"]], model = model)
  out <- data.frame(start = df$start,
                    end   = df$end,
                    name  = paste0(sp$scientific_name, ", ", sp$common_name),
                    score = df$confidence)
  readr::write_delim(out, file, delim = "\t", quote = "none", col_names = FALSE)
  invisible(file)
}
