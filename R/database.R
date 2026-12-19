#' Condense results by taxon for an entire PAM session
#'
#' @description
#' Summarises the records of one session (one `BirdNET.xlsx` / `Perch.xlsx`)
#' into one row per taxon: number of events, first/last detection, share of
#' verified true positives, confidence statistics, recording metadata and
#' (optionally) paths to exported plots.
#'
#' @param data_df Data frame as returned by `.read_results()` (columns `Taxon`,
#'   `T1`, `Verification`, `Score` plus the metadata columns).
#' @param archive Directory in which the plots are stored (one sub-folder per
#'   taxon). Only used if `.plot = TRUE`.
#' @param .plot Logical. Export a heatmap and an activity plot per taxon?
#' @param .overwrite Logical. Re-create plots that already exist?
#' @inheritParams birdNET_process
#'
#' @return A data frame with one row per taxon. If a metadata column is missing
#'   it is filled with `NA`; if it holds several distinct values only the first
#'   one is kept. Note: the column `Device ID` is returned as `Device.ID`
#'   (kept for compatibility with existing databases).
#' @importFrom stats sd
#' @keywords internal
#' @export
results_condense <- function(data_df, archive, .plot = TRUE, .overwrite = FALSE,
                             model = c("BirdNET v2.4", "BirdNET v3.0", "Perch v2", "combined")) {

  model <- match.arg(model)
  Taxon <- T1 <- Verification <- NULL

  ## optional metadata columns, in the order they are stored in the database
  meta_cols <- c("Location", "Lat", "Lon", "Duration", "Device", "Device ID", "Micro",
                 "Min_conf", "Overlap", "Sensitivity", "Slist", "Hz", "Gain", "Rec",
                 "Sleep", "Filter")
  first_or_na <- function(df, col) if (col %in% names(df)) unique(df[[col]])[1] else NA

  taxa <- unique(data_df[["Taxon"]])
  results <- lapply(taxa, function(taxon) {
    df <- data_df |>
      dplyr::filter(Taxon == taxon) |>
      dplyr::mutate(hh = lubridate::hour(T1),
                    dd = lubridate::as_date(T1))
    df_verified <- dplyr::filter(df, Verification %in% c("T", "F"))
    correct <- if (nrow(df_verified) > 0) sum(df_verified[["Verification"]] == "T") / nrow(df_verified) else NA_real_

    if (isTRUE(.plot)) {
      plots <- .export_plots(df = df, path = archive, overwrite = .overwrite, model = model)
    }
    plot_abs <- function(p) if (isTRUE(.plot)) tools::file_path_as_absolute(plots[[p]]) else "NA"
    plot_rel <- function(p) {
      if (isTRUE(.plot)) file.path(basename(dirname(plots[[p]])), basename(plots[[p]])) else "NA"
    }

    meta <- stats::setNames(lapply(meta_cols, first_or_na, df = df),
                            make.names(meta_cols))   # "Device ID" -> "Device.ID"

    as.data.frame(c(
      list(Taxon     = taxon,
           Events    = nrow(df),
           From      = min(df[["T1"]]),
           To        = max(df[["T1"]]),
           Score     = round(correct * 100, 1),
           N         = nrow(df_verified),
           Score_avg = round(mean(df[["Score"]], na.rm = TRUE), 2),
           Score_sd  = round(stats::sd(df[["Score"]], na.rm = TRUE), 2)),
      meta,
      ## the string 'NA' is kept on purpose (compatibility with existing databases)
      list(P1_pfad = plot_abs("p1"), P1_name = plot_rel("p1"),
           P2_pfad = plot_abs("p2"), P2_name = plot_rel("p2"))),
      stringsAsFactors = FALSE)
  })
  do.call("rbind", results)
}

#' Collect results
#'
#' @param path Directory containing the archived `BirdNET.xlsx` /
#'   `Perch.xlsx` files.
#' @param recursive Logical. Search `path` recursively? Defaults to `TRUE`.
#' @param pattern Regular expression of the file names to collect. Defaults to
#'   the workbook name of `model` (e.g. `"BirdNET\\.xlsx$"`).
#' @inheritParams birdNET_process
#'
#' @return A list of data frames, one per workbook found.
#' @keywords internal
#' @export
results_collect <- function(path, recursive = TRUE, pattern = NULL,
                            model = c("BirdNET v2.4", "BirdNET v3.0", "Perch v2", "combined")) {

  model <- match.arg(model)
  if (is.null(pattern)) {
    if (model == "combined") stop("Specify `pattern` for model = 'combined'.")
    pattern <- paste0(gsub(".", "\\.", .birdnet_xlsx(model), fixed = TRUE), "$")
  }

  ## detect files (ignore Excel lock files such as '~$BirdNET.xlsx')
  files <- list.files(path = path, pattern = pattern, recursive = recursive, full.names = TRUE)
  files <- files[!startsWith(basename(files), "~$")]
  ## read content
  lapply(files, .read_results, model)
}

#' Compile database of condensed results
#'
#' @description
#' Collects all workbooks below `path`:
#' Condenses them per taxon and appends the new records to a layer of a GeoPackage database.
#' The GeoPackage database and the layer are created if they do not exist yet.
#' Records already stored in the layer are not imported again.
#'
#' @inheritParams birdNET_process
#' @param db Path to the database file (.gpkg).
#' @param layer Name of the layer in `db`. Defaults to `'Condensed'`.
#' @param path Directory containing the archived `BirdNET.xlsx` /
#'   `Perch.xlsx` files.
#' @param archive Directory in which the plots are stored.
#' @param pattern Regular expression of the workbook file names. Defaults to
#'   the workbook of `model`.
#' @param recursive Logical. Search `path` recursively? Defaults to `TRUE`.
#' @param .overwrite Logical. Re-create plots that already exist?
#' @param .plot Logical. Export plots for each taxon?
#' @param by Optional character vector of columns that identify a record
#'   (e.g. `c("Taxon", "From", "To", "Location")`). Defaults to all columns
#'   shared by the new data and the layer. A small key is more robust against
#'   rounding / time-zone differences after the round trip through the
#'   GeoPackage.
#'
#' @return A data frame with the records that were not yet in the database
#'   (i.e. those imported). Rows without coordinates are written with an empty
#'   geometry.
#' @importFrom pbapply pblapply
#' @importFrom sf st_layers read_sf st_as_sf st_write st_drop_geometry
#' @export
#'
#' @examples
#' \dontrun{
#' out <- results_db(
#' db = "db.gpkg",
#' path = "path_to_files",
#' archive = "Path_to_archive",
#' model = "BirdNET v2.4")
#' }
results_db <- function(
    db,
    layer = 'Condensed',
    path,
    archive,
    recursive = TRUE,
    pattern = NULL,
    .plot = TRUE,
    .overwrite = FALSE,
    by = NULL,
    model = c("BirdNET v2.4", "BirdNET v3.0", "Perch v2", "combined")) {

  model <- match.arg(model)

  data_list <- results_collect(path, recursive, pattern, model)
  data_list <- pbapply::pblapply(
    data_list, results_condense,
    archive = archive, .plot = .plot, .overwrite = .overwrite, model = model)
  db_import <- do.call("rbind", data_list)

  if (is.null(db_import) || nrow(db_import) == 0) {
    warning("No records found to import")
    return(db_import)
  }

  ## drop records already stored in the database
  if (file.exists(db) && layer %in% sf::st_layers(db)$name) {
    db_data <- sf::st_drop_geometry(sf::read_sf(db, layer))
    if (is.null(by)) by <- intersect(names(db_import), names(db_data))
    db_import <- dplyr::anti_join(as.data.frame(db_import), as.data.frame(db_data), by = by)
  }

  if (nrow(db_import) == 0) {
    warning("No new records to import")
  } else {
    db_import_sf <- sf::st_as_sf(db_import, coords = c("Lon", "Lat"), crs = "EPSG:4326",
                                 na.fail = FALSE)
    ## append = TRUE creates the file / layer if necessary
    sf::st_write(db_import_sf, dsn = db, layer = layer, append = TRUE, quiet = TRUE)
  }
  db_import
}

#' Backup archived files to another directory
#'
#' @description
#' Copy all archived files (figures, wave files and database) to a remote location
#'
#' @details
#' To accomodate potentially slow connections or large datasets files are copied one by one,
#' excluding copies already present at the backup location
#'
#'
#' @param dir_from character. path to `Records` (source)
#' @param dir_to character. path to backup `Records` (backup)
#' @param gpkg_from character. Path to GeoPackage `pam_db.gpkg` (source)
#' @param gpkg_to character. Path to GeoPackage `pam_db.gpkg` (backup)
#' @importFrom dplyr mutate
#' @importFrom pbapply pblapply
#' @export
#'
results_backup <- function(dir_from, dir_to, gpkg_from, gpkg_to) {

  ## checks
  stopifnot(dir.exists(dir_from), dir.exists(dir_to), file.exists(gpkg_from))
  from <- to <- NA

  files_from <- list.files(normalizePath(dir_from), recursive = T, full.names = T)
  files_to   <- list.files(normalizePath(dir_to),   recursive = T, full.names = T)

  df <- data.frame(from = files_from[which(basename(files_from) %in% setdiff(basename(files_from), basename(files_to)))]) |>
    dplyr::mutate(to    = file.path(dir_to, basename(dirname(from)),  basename(from))) |>
    dplyr::mutate(dir   = dirname(to))

  invisible(sapply(unique(df[["dir"]]), function(path) {
    if (!dir.exists(path)) dir.create(path)
  }))

  message("Copy Geopackage:\n",
          "From: ", normalizePath(gpkg_from),
          "\nTo: ", normalizePath(gpkg_to))
  file.copy(from      = normalizePath(gpkg_from),
            to        = normalizePath(gpkg_to),
            overwrite = TRUE,
            copy.date = TRUE)

  if (nrow(df) > 0) {
    message("Copy ", nrow(df), " new records:\n",
            "From: ", normalizePath(dir_from),
            "\nTo: ", normalizePath(dir_to))
    out <- pbapply::pblapply(1:nrow(df), function(x) {
      file.copy(from      = df[["from"]][x],
                to        = df[["to"]][x],
                overwrite = FALSE,
                copy.date = TRUE)
    })
  }
}
