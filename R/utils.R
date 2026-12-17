#' Rename photo and video files to YYYYMMDD_HHMMSS format
#'
#' @description
#' Retrieves timestamps from the file meta data (EXIF) and renames the files
#' accordingly. If `output_dir` is specified the files are copied, otherwise
#' they are renamed in place. Files without a timestamp, or whose new name
#' would overwrite an existing file, are skipped with a warning.
#'
#' @details
#' Timestamps are read from the EXIF tag `DateTimeOriginal` (`JPG`, `JPEG`,
#' `PNG`) or `CreateDate` (`MP4`, stored in UTC and converted to `tz`). For all
#' other extensions the file system time selected by `dtime` is used. If several
#' files share the same timestamp, a running number is appended to those files.
#'
#' @param input_dir Input folder.
#' @param output_dir Output folder. Created if necessary. `NULL` (default)
#'   renames in place.
#' @param recursive Logical. Search `input_dir` recursively?
#' @param pattern Character vector of file extensions (case-insensitive).
#' @param prefix Optional string prepended to the new file names.
#' @param dtime `"ctime"` or `"mtime"`. File system time used for extensions
#'   other than `JPG`, `JPEG`, `PNG` and `MP4`.
#' @param tz Time zone of the new file names. `""` is the local time zone.
#'
#' @return Invisibly, a data frame with the columns `from`, `to` and `success`.
#' @export
#'
#' @examples
#' \dontrun{
#' rename_photo2datetime("~/Fotos/2024-05", pattern = c("JPG", "MP4"), prefix = "cam1")
#' }
rename_photo2datetime <- function(input_dir,
                                  output_dir = NULL,
                                  recursive = TRUE,
                                  pattern = c("JPG", "JPEG", "PNG", "MP4"),
                                  prefix = NULL,
                                  dtime = c("ctime", "mtime"),
                                  tz = "") {
  dtime <- match.arg(dtime)

  regex <- paste0("\\.(", paste(pattern, collapse = "|"), ")$")
  message("Check for ", paste(pattern, collapse = "/"), " files in ", input_dir, " ...")
  files <- list.files(input_dir, pattern = regex, full.names = TRUE,
                      recursive = recursive, ignore.case = TRUE)
  if (length(files) == 0) {
    message("No files found")
    return(invisible(NULL))
  }

  ## Retrieve date & time ----
  message("retrieve timestamps ...")
  ext <- toupper(tools::file_ext(files))
  timestamp <- .POSIXct(rep(NA_real_, length(files)))

  read_exif_time <- function(idx, tag, tz_in) {
    raw <- exifr::read_exif(files[idx], tags = tag)[[tag]]
    if (is.null(raw)) raw <- rep(NA_character_, length(idx))
    as.POSIXct(raw, format = "%Y:%m:%d %H:%M:%S", tz = tz_in)
  }
  is_photo <- ext %in% c("JPG", "JPEG", "PNG")
  is_video <- ext == "MP4"
  is_other <- !(is_photo | is_video)
  if (any(is_photo)) timestamp[is_photo] <- read_exif_time(which(is_photo), "DateTimeOriginal", tz)
  ## CreateDate of videos is UTC; converted to `tz` below (was: hard-coded +2 h)
  if (any(is_video)) timestamp[is_video] <- read_exif_time(which(is_video), "CreateDate", "UTC")
  if (any(is_other)) {
    timestamp[is_other] <- as.POSIXct(file.info(files[is_other])[[dtime]], origin = "1970-01-01")
  }

  ## skip files without timestamp
  missing_ts <- is.na(timestamp)
  if (any(missing_ts)) {
    warning(sum(missing_ts), " file(s) without timestamp are skipped.")
    files     <- files[!missing_ts]
    timestamp <- timestamp[!missing_ts]
    if (length(files) == 0) return(invisible(NULL))
  }
  stamp <- format(timestamp, "%Y%m%d_%H%M%S", tz = tz)

  ## Create file names from timestamp ----
  is_dup <- stamp %in% stamp[duplicated(stamp)]
  if (any(is_dup)) stamp[is_dup] <- paste0(stamp[is_dup], "_", stats::ave(seq_along(stamp), stamp, FUN = seq_along)[is_dup])
  if (!is.null(prefix)) stamp <- paste0(prefix, "_", stamp)
  new_name <- paste0(stamp, ".", tools::file_ext(files))
  to <- file.path(if (is.null(output_dir)) dirname(files) else output_dir, new_name)

  ## never overwrite existing files
  clash <- file.exists(to) & normalizePath(to, mustWork = FALSE) != normalizePath(files)
  if (any(clash)) warning(sum(clash), " file(s) skipped: target file already exists.")
  todo <- !clash

  ## rename / copy ----
  message(if (is.null(output_dir)) "rename" else "copy", " files ...")
  success <- rep(FALSE, length(files))
  if (is.null(output_dir)) {
    success[todo] <- file.rename(from = files[todo], to = to[todo])
  } else {
    dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
    success[todo] <- file.copy(from = files[todo], to = to[todo])
  }
  invisible(data.frame(from = files, to = to, success = success))
}


#' Strip the device id prefix from file names
#' @description
#' Removes a device id used as prefix from file names that otherwise consist
#' only of a time stamp. The new name is the last part of the file name,
#' expected to be `YYYYMMDD_HHMMSS.<ext>`. Folders named `extracted` are
#' skipped.
#'
#' @details
#' Use with caution. Files whose name does not end in `YYYYMMDD_HHMMSS.<ext>`
#' are left untouched, and the function stops if two files would end up with
#' the same name. If unsure, set `.simulate = TRUE` to preview the changes.
#' Note, folders named 'extracted' are skipped!
#'
#' @param input_dir input folder
#' @param recursive Logical. Search `input_dir` recursively?
#' @param pattern Regular expression of the file names to process, defaults to
#'   `".WAV"`.
#' @param ignore.case Logical. Ignore case in `pattern`?
#' @param .simulate Logical. Only show the planned renaming?
#' @return Invisibly, a data frame with the columns `old` and `new`.
#' @examples
#' \dontrun{
#' strip_device_id("Path_to_Files", .simulate = TRUE)
#' }
#' @export
#'
strip_device_id <- function(input_dir, pattern = ".WAV", recursive = T, ignore.case = T, .simulate = F) {

  ## list files based on pattern
  wave_files <- list.files(input_dir, full.names = T, recursive = T, pattern = pattern, ignore.case = ignore.case)

  # Filter out any files from the folder "extracted"
  wave_files <- wave_files[!grepl("extracted/", wave_files)]

  ## prompt a warning if path is HOME
  if (normalizePath(input_dir) == normalizePath("~")) {
    message("You probably run strip_device_id() by mistake on the entire Home directory. ",
            "Check input_dir carefully\nCurrent directory set to: ", input_dir)
    if (!interactive()) stop("Processing skipped (non-interactive session)")
    answer <- tolower(trimws(readline("\nProceed now? [yes/no]: ")))
    if (answer == "no") {
      stop("Processing skipped")
    } else if (answer == "yes") {
      message("Processing continues\n")
    } else {
      stop(answer, " is not an expected answer. Quit")
    }
  }
  if (length(wave_files) == 0) {
    message("No files found")
    return(invisible(NULL))
  }

  ## Retrieve date & time: keep the last 'YYYYMMDD_HHMMSS.<ext>' of the file name
  old <- basename(wave_files)
  keep_n <- 15 + 1 + nchar(tools::file_ext(old))
  new <- substr(old, nchar(old) - keep_n + 1, nchar(old))
  valid <- grepl("^[0-9]{8}_[0-9]{6}\\.[^.]+$", new)
  if (any(!valid)) warning(sum(!valid), " file(s) do not end in YYYYMMDD_HHMMSS.<ext> and are skipped.")
  new[!valid] <- old[!valid]

  to      <- file.path(dirname(wave_files), new)
  changed <- old != new
  ## two files must never end up with the same name
  conflict <- changed & (duplicated(to) | duplicated(to, fromLast = TRUE) | file.exists(to))
  plan <- data.frame(old = old, new = new)[changed, , drop = FALSE]

  if (isTRUE(.simulate)) {
    cat("Preview of file renaming!\n")
    plan[["conflict"]] <- conflict[changed]
    print(plan, row.names = FALSE)
    return(invisible(plan))
  }
  if (any(conflict)) stop(sum(conflict), " file(s) would overwrite another file. Use .simulate = TRUE to inspect.")
  if (!any(changed)) {
    message("Files already named correctly!")
    return(invisible(plan))
  }
  file.rename(from = wave_files[changed], to = to[changed])
  invisible(plan)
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
    parts <- stringr::str_split_fixed(x, "_", n = 2)
    df <- data.frame(scientific_name = parts[, 1],
                     common_name = parts[, 2],
                     stringsAsFactors = FALSE)
  } else if (model == 'Perch v2') {
    slist <- read_birdnet_slist(.cached = TRUE, model = model)[, c("name_scientific", "name_de")]
    names(slist) <- c("scientific_name", "common_name")
    ## one row per name, otherwise the join could return more rows than `x`
    slist <- slist[!duplicated(slist[["scientific_name"]]), ]
    df <- dplyr::left_join(data.frame(scientific_name = x), slist, by = 'scientific_name')
  }
  return(df)
}

#' Split long wave files into 10 minute segments
#'
#' @description
#' Splits recordings longer than 10 minutes into segments of 10 minutes. The
#' segments are named after their start time (`YYYYMMDD_HHMMSS.WAV`), which is
#' derived from the **beginning of the original file name** (which therefore
#' must be `YYYYMMDD_HHMMSS...`), and are written to the folder of the original
#' file. For safety the segments are first written to a folder `TempDir` in
#' `path`, which is removed once all segments were copied successfully.
#'
#' @details
#' Recordings of 10 minutes or less are left untouched. The original file is
#' only replaced if a segment has exactly the same name; otherwise it is kept
#' next to the segments. Folders named `extracted` are skipped.
#'
#' @param path Directory to search (recursively).
#' @param pattern File format. Only `.wav` is supported.
#'
#' @return Invisibly, a character vector with the paths of the segments written.
#' @export
#'
#' @examples
#' \dontrun{
#' split_waves(system.file("extdata", "20211220_064253.wav", package = "MonitoR"))
#' }
split_waves <- function(path, pattern = c('.wav')) {
  pattern <- match.arg(pattern)
  seg_len <- 600

  ## get input files
  waves <- list.files(path = path,
                      pattern = paste0("\\", pattern, "$"),
                      ignore.case = TRUE,
                      recursive = TRUE,
                      full.names = TRUE)
  ## filter out any files from the folder "extracted"
  waves <- waves[!grepl("extracted/", waves)]

  ## check recording length from the file headers
  rec.length <- vapply(waves, function(wav) {
    audio <- tuneR::readWave(filename = wav, header = TRUE)
    audio$samples / audio$sample.rate
  }, numeric(1))

  long <- waves[rec.length > seg_len]
  if (length(long) == 0) {
    message('All ', length(waves), ' files at max ', seg_len, ' sec. Skip split waves.')
    return(invisible(character(0)))
  }
  message('* ', length(long), ' audio file(s) to process')

  ## create (clean) TempDir
  TempDir <- file.path(path, 'TempDir')
  unlink(TempDir, recursive = TRUE)
  dir.create(TempDir)

  out <- lapply(long, function(wav) {
    message('* Process ', basename(wav))
    sec <- rec.length[[wav]]

    ## segment borders (unique: last one may equal the duration)
    breaks <- unique(c(seq(from = 0, to = sec, by = seg_len), sec))

    ## start time of the recording from the file name
    t0 <- as.POSIXct(substr(basename(wav), 1, 15), format = "%Y%m%d_%H%M%S", tz = "UTC")
    if (is.na(t0)) {
      warning(basename(wav), ": file name does not start with YYYYMMDD_HHMMSS. Skipped.")
      return(character(0))
    }

    seg <- data.frame(from = utils::head(breaks, -1), to = breaks[-1])
    seg$new.name <- paste0(format(t0 + seg$from, "%Y%m%d_%H%M%S"), toupper(pattern))

    for (i in seq_len(nrow(seg))) {
      audio <- tuneR::readWave(filename = wav, from = seg$from[i], to = seg$to[i], units = "seconds")
      suppressWarnings(tuneR::writeWave(audio, filename = file.path(TempDir, seg$new.name[i])))
      rm(audio)
      gc(full = TRUE, verbose = FALSE)
    }

    ## copy from TempDir back to the folder of the original file
    target <- file.path(dirname(wav), seg$new.name)
    ok <- file.copy(from = file.path(TempDir, seg$new.name), to = target, overwrite = TRUE)
    if (!all(ok)) stop("Could not copy all segments of ", basename(wav), " from ", TempDir)
    target
  })

  unlink(TempDir, recursive = TRUE)
  invisible(unlist(out))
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

#' Filter Audacity label files by a species list
#'
#' @description
#' Keeps only the labels whose taxon is part of `slist` and **overwrites** the
#' label files (`BirdNET.labels.txt` / `Perch.labels.txt`) found below `path`.
#' A label is kept if it equals a German name of `slist` or starts with one
#' followed by a blank (e.g. a trailing score).
#'
#' @inheritParams birdNET_process model
#' @inheritParams birdNET_select
#' @return Invisibly, a list with the paths of the files processed.
#' @keywords internal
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
#'
#' @description
#' Reads the sheets `Records` and `Meta` of a workbook (12 or 13 columns in
#' `Records`), recodes the verification, adds the metadata and keeps taxa with
#' at least one verified true positive.
#'
#' @param file Path to the workbook.
#' @inheritParams birdNET_process model
#'
#' @return A data frame with `Taxon`, `T1`, `Verification` (`"T"`, `"F"` or
#'   `NA`), `Score` and the metadata columns.
#' @keywords internal
.read_results <- function(file, model) {

  Verification <- Taxon <- Slist <- Gain <- NULL

  n_cols <- length(readxl::read_xlsx(file, sheet = 'Records', n_max = 0))
  col_types <- c('text',    # Taxon
                 'text',    # Detector
                 'text',    # ID
                 'date',    # T1
                 'date',    # T2
                 'numeric', # Score
                 'text',    # Verification
                 'text',    # Correction
                 'text',    # Quality
                 'text',    # Comment
                 'date',    # T0
                 'text')    # File
  if (n_cols == 13) {
    col_types <- c(col_types, 'text')  # png
  } else if (n_cols != 12) {
    stop(basename(file), ": expected 12 or 13 columns in sheet 'Records', found ", n_cols)
  }

  data <- suppressWarnings(readxl::read_xlsx(path = file, sheet = 'Records', col_types = col_types)) |>
    ## 'postive' (sic) is kept as the workbooks contain the typo
    dplyr::mutate(Verification = dplyr::case_when(
      tolower(Verification) %in% c("t", "true", "true positive", "true postive")   ~ 'T',
      tolower(Verification) %in% c("f", "false", "false positive", "false postive") ~ 'F')) |>
    dplyr::select(c("Taxon", "T1", "Verification", "Score"))

  meta <- readxl::read_xlsx(path = file, sheet = "Meta")
  for (param in c('Min_conf', 'Overlap', 'Sensitivity', 'Hz', 'Sleep', 'Rec', 'Gain', 'Slist')) {
    if (!param %in% names(meta)) meta[[param]] <- NA
  }
  meta <- meta |>
    dplyr::mutate(
      dplyr::across(dplyr::all_of(c('Min_conf', 'Overlap', 'Sensitivity', 'Hz', 'Sleep', 'Rec')), as.numeric),
      Gain  = as.character(Gain),
      Slist = dplyr::coalesce(as.character(Slist), model))

  if (nrow(data) == 0) return(data)
  data <- cbind(data, meta)

  ## select taxa with at least one verified record
  taxa <- unique(data[["Taxon"]][data[["Verification"]] %in% 'T'])
  dplyr::filter(data, Taxon %in% taxa)
}

#' Export plots of a taxon
#'
#' @description
#' Saves a heatmap and an activity plot of one taxon as jpg to
#' `<path>/<Taxon>/`.
#'
#' @param df Data frame of the records of a **single** taxon (columns `Taxon`,
#'   `T1`, `Verification`, `Location`, `Lat`, `Lon`).
#' @param path Directory in which the taxon folder is created.
#' @param overwrite Logical. Re-create plots that already exist?
#' @param lang Language of the plots, `'de'` or `'en'`.
#' @inheritParams birdNET_process
#' @return A data frame with the columns `p1` (heatmap) and `p2` (activity
#'   plot) holding the file paths.
#' @keywords internal
.export_plots <- function(
    df,
    path,
    overwrite = F,
    lang = 'de',
    model = c("BirdNET v2.4", "BirdNET v3.0", "Perch v2", "combined")) {

  model <- match.arg(model)

  Taxon    <- unique(df[["Taxon"]])
  Location <- unique(df[["Location"]])
  Lat      <- unique(df[["Lat"]])
  Lon      <- unique(df[["Lon"]])
  T1 <- format(as.Date(min(df[["T1"]])), "%Y%m%d")
  T2 <- format(as.Date(max(df[["T1"]])), "%Y%m%d")

  plot_dir <- file.path(path, .safe_name(Taxon))
  dir.create(plot_dir, showWarnings = FALSE, recursive = TRUE)

  save_plot <- function(plot_fun, suffix) {
    file <- file.path(plot_dir, .safe_name(
      paste0(Taxon, '_', T1, '_', T2, '_', round(Lat, 4), '_', round(Lon, 4), '_', suffix, '.jpg')))
    if (isTRUE(overwrite) || !file.exists(file)) {
      p <- plot_fun(db = df, taxon = Taxon, .location = Location, .lat = Lat, .lon = Lon,
                    lang = lang, model = model)
      ggplot2::ggsave(plot = p, device = 'jpg', width = 1200, height = 800,
                      units = 'px', dpi = 150, filename = file)
    }
    file
  }

  data.frame(p1 = save_plot(birdNET_heatmap, "heatmap"),
             p2 = save_plot(birdNET_graph,   "graph"))
}

#' Rename results files written by the BirdNET-Analyzer GUI
#'
#' @description
#' BirdNET-Analyzer (GUI) outputs results as `BirdNET.results.txt` irrespective
#' of the chosen classifier. For compatibility with MonitoR functions the files
#' are renamed (or copied) accordingly.
#'
#' @param path Directory to search (recursively).
#' @param out Optional output folder. If given, files are copied (keeping the
#'   sub-folder structure) instead of renamed.
#' @param pattern Regular expression of the file names to rename.
#' @param replacement Replacement for `pattern`.
#' @param exclude Regular expression of paths to exclude. Defaults to `'temp'`,
#'   which matches anywhere in the relative path.
#'
#' @return Invisibly, a logical vector indicating success per file.
#' @keywords internal
.rename_BirdNET.results <- function(
    path,
    out = NULL,
    pattern = 'BirdNET.results.txt',
    replacement = 'Perch.results.txt',
    exclude = 'temp') {

  files <- list.files(path = path, pattern = pattern, full.names = FALSE, recursive = TRUE)
  if (!is.null(exclude)) files <- files[!grepl(exclude, files)]
  to <- sub(pattern, replacement, files)

  if (is.null(out)) {
    ok <- file.rename(from = file.path(path, files), to = file.path(path, to))
  } else {
    ## sub-folders of the targets must exist
    for (d in unique(dirname(file.path(out, to)))) dir.create(d, showWarnings = FALSE, recursive = TRUE)
    ok <- file.copy(from = file.path(path, files), to = file.path(out, to))
  }
  invisible(ok)
}

## Internal helpers --------------------------------------------------------------
#' Name of the results workbook of a model
#' @noRd
.birdnet_xlsx <- function(model) {
  switch(model,
         'BirdNET v2.4' = 'BirdNET.xlsx',
         'BirdNET v3.0' = 'BirdNET.xlsx',
         'Perch v2'     = 'Perch.xlsx',
         stop("No standard workbook name for model '", model, "'. Supply the xlsx file itself."))
}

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
#' Make a string safe to be used as file name
#' @noRd
.safe_name <- function(x) gsub("[/\\\\:*?\"<>|]", "_", trimws(x))
