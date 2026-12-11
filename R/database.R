#' Condense results by taxon for an entire PAM session
#' @param data_df data frame
#' @param .plot boolean
#' @param archive archive
#' @param .overwrite boolean
#' @inheritParams birdNET_process
#' @importFrom stats sd
#' @keywords internal
#' @export
#'
results_condense <- function(data_df, archive, .plot = TRUE, .overwrite = FALSE, model = c("BirdNET v2.4", "Perch v2", "combined")) {

  model <- match.arg(model)

  Taxon <- T1 <- Verification <- sd

  taxa <- unique(data_df[["Taxon"]])
  results <- lapply(taxa, function(taxon) {
    df <- data_df |>
      dplyr::filter(Taxon == taxon) |>
      dplyr::mutate(hh = lubridate::hour(T1),
                    dd = lubridate::as_date(T1))
    df_verified <- dplyr::filter(df, Verification %in% c("T", "F"))
    correct   <- sum(df_verified[['Verification']] == 'T')/nrow(df_verified)

    if (isTRUE(.plot)) {
      plots <- .export_plots(df = df, path = archive, overwrite = .overwrite)
    }

    data <- data.frame(Taxon        = taxon,
                       Events       = nrow(df),
                       From         = min(df[['T1']]),
                       To           = max(df[['T1']]),
                       Score        = round(correct*100,1),
                       N            = nrow(df_verified),
                       Score_avg    = round(mean(df[["Score"]], na.rm = T),2),
                       Score_sd     = round(stats::sd(df[["Score"]], na.rm = T),2),
                       Location     = ifelse("Location" %in% names(df), unique(df[['Location']]), NA),
                       Lat          = ifelse("Lat" %in% names(df), unique(df[['Lat']]), NA),
                       Lon          = ifelse("Lon" %in% names(df), unique(df[['Lon']]), NA),
                       Duration     = ifelse("Duration" %in% names(df), unique(df[['Duration']]), NA),
                       Device       = ifelse("Device" %in% names(df), unique(df[['Device']]), NA),
                       `Device ID`  = ifelse("Device ID" %in% names(df), unique(df[['Device ID']]), NA),
                       Micro        = ifelse("Micro" %in% names(df), unique(df[['Micro']]), NA),
                       Min_conf     = ifelse("Min_conf" %in% names(df), unique(df[['Min_conf']]), NA),
                       Overlap      = ifelse("Overlap" %in% names(df), unique(df[['Overlap']]), NA),
                       Sensitivity  = ifelse("Sensitivity" %in% names(df), unique(df[['Sensitivity']]), NA),
                       Slist        = ifelse("Slist" %in% names(df), unique(df[['Slist']]), NA),
                       Hz           = ifelse("Hz" %in% names(df), unique(df[['Hz']]), NA),
                       Gain         = ifelse("Gain" %in% names(df), unique(df[['Gain']]), NA),
                       Rec          = ifelse("Rec" %in% names(df), unique(df[['Rec']]), NA),
                       Sleep        = ifelse("Sleep" %in% names(df), unique(df[['Sleep']]), NA),
                       Filter       = ifelse("Filter" %in% names(df), unique(df[['Filter']]), NA),
                       P1_pfad      = ifelse(isTRUE(.plot), tools::file_path_as_absolute(plots[['p1']]), 'NA'),
                       P1_name      = ifelse(isTRUE(.plot),
                                             file.path(basename(dirname(plots[['p1']])), basename(plots[['p1']])),
                                             'NA'),
                       P2_pfad      = ifelse(isTRUE(.plot), tools::file_path_as_absolute(plots[['p2']]), 'NA'),
                       P2_name      = ifelse(isTRUE(.plot),
                                             file.path( basename(dirname(plots[['p2']])), basename(plots[['p2']])),
                                             'NA')
    )
    return(data)
  })
  return(do.call('rbind', results))
}

#' Collect results
#'
#' @param path path to archived BirdNET.xlsx files
#' @param recursive recursive directory search, defaults to TRUE
#' @param pattern file pattern, defaults to 'BirdNET.results.txt'
#' @inheritParams birdNET_process
#' @keywords internal
#' @export
#'
results_collect <- function(path, recursive = TRUE, pattern = 'BirdNET.xlsx', model = c("BirdNET v2.4", "Perch v2", "combined")) {

  model <- match.arg(model)

  ## detect files
  files <- list.files(path = path, pattern = pattern, recursive = recursive, full.names = TRUE)
  ## read content
  data_list <- lapply(files, .read_results, model)
  return(data_list)
}

#' Compile database of condensed results
#'
#' @param db database file (.gpkg)
#' @param layer layer in .gpkg database
#' @param path path to archived `BirdNET.xlsx` or `Perch.xlsx` files (arg pattern)
#' @param archive archive
#' @param pattern file pattern, defaults to 'BirdNET.results.txt'
#' @param recursive recursive directory search, defaults to TRUE
#' @param .overwrite boolean
#' @param .plot boolean
#' @inheritParams birdNET_process
#' @importFrom pbapply pblapply
#' @importFrom sf st_layers
#' @importFrom sf read_sf
#' @importFrom sf st_as_sf
#' @export
#'
results_db <- function(
    db,
    layer = 'Condensed',
    path,
    archive,
    recursive = TRUE,
    pattern = 'BirdNET.xlsx',
    .plot = TRUE,
    .overwrite = FALSE,
    model = c("BirdNET v2.4", "Perch v2", "combined")) {

  model <- match.arg(model)

  data_list <- results_collect(path, recursive, pattern)
  data_list <- pbapply::pblapply(data_list, results_condense, archive = archive, .overwrite = .overwrite, model = model)

  db_import <- do.call("rbind", data_list)

  if (file.exists(db)) {
    if (layer %in% sf::st_layers(db)$name) {
      db_data <- sf::read_sf(db, layer)
      db_import <- dplyr::anti_join(as.data.frame(db_import),
                                    as.data.frame(db_data))
      if (nrow(db_import) == 0) {
        warning('No records to import')
      } else {
        db_import_sf <- sf::st_as_sf(db_import, coords = c("Lon", "Lat"), crs = "EPSG:4326")
        invisible(sf::st_write(db_import_sf,
                               dsn = db,
                               layer = 'Condensed',
                               layer_options = "OVERWRITE=FALSE",
                               append = TRUE))
      }
    } else {
      db_import_sf <- sf::st_as_sf(db_import, coords = c("Lon", "Lat"), crs = "EPSG:4326")
      invisible(sf::st_write(db_import_sf,
                             dsn = db,
                             layer = 'Condensed',
                             layer_options = "OVERWRITE=FALSE",
                             append = TRUE))
    }
  }
  return(db_import)
}
