#' Export birdnetR predictions as audacity label files (.txt)
#'
#' @description
#' Creates a text file with labels for use in Audacity matching --rtype 'audacity' when using [BirdNET-Analyzer](https://github.com/birdnet-team/BirdNET-Analyzer). Depending on the chosen classifier (\code{BirdNET v2.4}, \code{BirdNET v3.0} or \code{Perch v2}) output files are named as \code{BirdNET.results.txt} or \code{Perch.results.txt} respectively.
#'
#'
#' @param predictions list of data frames returned by \code{birdnetR}
#' @param wave_files path to wave files (.wav)
#' @inheritParams birdNET_process
#' @importFrom readr write_delim
#' @importFrom stringr str_replace
#' @importFrom tools file_ext
#' @importFrom stats na.omit
#' @export
#'
birdnet2audacity <- function(predictions, wave_files, model = c('BirdNET v2.4', 'BirdNET v3.0', 'Perch v2')) {
  model <- match.arg(model)
  if (is.data.frame(predictions)) predictions <- list(predictions)
  #stopifnot(length(predictions) == length(wave_files))
  files <- .birdnet_results_file(wave_files, model)
  invisible(Map(.write_audacity_labels, predictions, files, MoreArgs = list(model = model)))

}

#' Runs \code{birdnetR::predict.birdnet_model_acoustic} with custom settings
#'
#' @description
#' Runs \code{birdnetR::predict.birdnet_model_acoustic} with custom settings on audio file.
#'
#' @param audio Audio file(s) to process.
#' @param model One of \code{c('BirdNET v2.4', 'BirdNET v3.0', 'Perch v2')}
#' @param model.object Optional, model object (e.g. \code{birdnetR::birdnet_load} or \code{birdnetR::birdnet_load_perch}).
#' @param slist Optional. Character vector or list of species names to filter the predictions
#' @param language Character. defaults to \code{'de'}
#' @param batch_size Optional. An integer specifying the number of audio segments evaluated per inference call.
#' @param min_confidence Numeric value to set the minimum confidence threshold for predictions.
#' @param overlap Numeric value to set the overlap between consecutive segments.
#' @param sigmoid_sensitivity Numeric value that adjusts the sensitivity of the sigmoid function. Must be in the interval [0.5, 1.5]. defaults to \code{1.25}
#'
#' @param .gc boolean. Toggle garbage collection to take place
#'
#' @return An S3 object of class \code{birdnet_prediction_acoustic} and \code{birdnet_prediction} containing the prediction results
#' @importFrom birdnetR birdnet_load
#' @importFrom birdnetR birdnet_load_perch
#' @importFrom reticulate py_run_string
#' @seealso \code{\link[birdnetR]{birdnet_predict}}
#' @export
#'
birdNET_process <- function(
    audio,
    model = c('BirdNET v2.4', 'BirdNET v3.0', 'Perch v2'),
    model.object = NULL,
    slist = NULL,
    language = 'de',
    batch_size = 1,
    min_confidence = 0.7,
    overlap = 0,
    sigmoid_sensitivity = 1.25,
    .gc = T) {

  ### select model
  model <- match.arg(model)
  if (is.null(model.object)) model.object <- .birdnet_load_model(model, language)

  ## Predict species
  results <- birdnetR::birdnet_predict(
    model               = model.object,
    files               = tools::file_path_as_absolute(audio),
    min_confidence      = min_confidence,
    overlap             = overlap,
    sigmoid_sensitivity = sigmoid_sensitivity,
    top_k               = 1,
    species_list        = slist,
    batch_size          = batch_size)

  ## try to free memory
  if (isTRUE(.gc)) {
    gc(verbose = FALSE)
    reticulate::py_run_string("import gc; gc.collect()")
  }

  ## return results
  return(as.data.frame(results))

}

#' Write metadata of a recording project
#'
#' @description
#' Add metadata to recording summary. Including
#' (1) Recording location and parameters
#' (2) BirdNET analysis settings
#'
#' @param Lat latitude
#' @param Lon longitude
#' @param Location location name
#' @param Device recording device
#' @param Micro external microphone. default 'none'
#' @param Min_conf min_conf used in BirdNET-Analyzer
#' @param Overlap overlap used in BirdNET-Analyzer
#' @param Sensitivity sensitivity used in BirdNET-Analyzer
#' @param model path to slist used in BirdNET-Analyzer. default full model \code{'BirdNET_V2.4'}
#' @return data frame
#' @export
#'
meta <- function(
    Location = NA,
    Lat = NA,
    Lon = NA,
    Device = NA,
    Micro = NA,
    Min_conf = 0.7,
    Overlap = 0,
    Sensitivity = 1.25,
    model = c('BirdNET v2.4', 'BirdNET v3.0', 'Perch v2')) {

  model <- match.arg(model)

  # Device <- match.arg(Device)
  # Micro <- match.arg(Micro)

  data.frame(Location,
             Lat,
             Lon,
             From = NA,
             To = NA,
             Duration = NA,
             Device,
             Micro,
             Min_conf,
             Overlap,
             Sensitivity,
             Slist = model)

}


#' Read and subset species list from models
#'
#' @inheritParams birdNET_process
#' @param language language. defaults to 'de'
#' @param .cached logical
#' @export
#'
read_birdnet_slist <- function(
    model = c('BirdNET v2.4', 'BirdNET v3.0', 'Perch v2'),
    language = 'de',
    .cached = F) {

  model <- match.arg(model)
  # upgrading to birdnetR 1.0 [2026-05-29]
  if (isFALSE(.cached)) {
    ## read model
    if (model == 'BirdNET v2.4') {
      selected_model = birdnetR::birdnet_load(type = 'acoustic', version = '2.4', language = language)
    } else if (model == 'BirdNET v3.0') {
      selected_model = birdnetR::birdnet_load(type = 'acoustic', version = '3.0', language = language)
    } else if (model == 'Perch v2') {
      selected_model = birdnetR::birdnet_load_perch()
    }
    ## read labels
    slist <- birdnetR::birdnet_list_species(selected_model)

    if (model %in% c('BirdNET v2.4', 'BirdNET v3.0')) {
      ## format slist
      slist <- lapply(slist, function(name) {
        out <- stringr::str_split(name, "_")
        data.frame(
          name = name,
          name_scientific = out[[1]][1],
          name_de = out[[1]][2])
      })
      slist <- do.call("rbind", slist)
    } else if (model == 'Perch v2') {
      slist <- data.frame(
        name = slist,
        name_scientific = slist,
        name_de = NA)
    }
  } else if (isTRUE(.cached)) {
    if (model == 'BirdNET v2.4') {
      slist <- readr::read_delim(system.file("extdata/BirdNET_v2.4.txt", package = "MonitoR"),
                                 delim = " ",
                                 col_names = c('name', 'name_scientific', 'name_de'),
                                 show_col_types = F)
    } else if (model == 'BirdNET v3.0') {
        slist <- readr::read_delim(system.file("extdata/BirdNET_v3.0.txt", package = "MonitoR"),
                                   delim = " ",
                                   col_names = c('name', 'name_scientific', 'name_de'),
                                   show_col_types = F)
    } else if (model == 'Perch v2') {
      slist <- readr::read_delim(system.file("extdata/Perch_v2_slist.txt", package = "MonitoR"),
                                 delim = " ",
                                 col_names = c('name', 'name_scientific', 'name_de'),
                                 show_col_types = F)
    }

  }
  return(slist)
}

#' Write custom species list
#' @param sci_names character vector of scientific species names
#' @param filename name of text file (e.g. 'my_folder/custom_species_list.txt')
#' @param language language. defaults to 'de'
#' @export
#' @examples
#' \dontrun{
#' ## write pecies list to file
#' out <- write_birdnet_slist(c('Bubo bubo', 'Buteo buteo'), "custom_species_list.txt")
#' }
#'
#'
write_birdnet_slist <- function(
    sci_names = c('Bubo bubo', 'Buteo buteo'),
    filename = NULL,
    language = 'de') {

  name_scientific <- NA

  ## read labels from birdnet model
  slist <- read_birdnet_slist(language = language)

  ## filter based on sci_names
  slist_custom <- dplyr::filter(slist, name_scientific %in% sci_names)

  ## export list
  if (is.null(filename)) {
    warning('Export custom species list to: ', file.path(getwd(), "custom_species_list.txt"))
    filename <- "custom_species_list.txt"
  }
  ## check for names not resolved
  slist_error <- sci_names[!sci_names %in% slist[['name_scientific']]]

  if (length(slist_error) > 1) {
    out <- list(slist_custom = slist_custom, error = data.frame(name = slist_error), filename = filename)
  } else {
    out <- list(slist_custom = slist_custom, filename = filename)
  }
  utils::write.table(x = slist_custom[["name"]], file = filename, row.names = F, col.names = F, quote = F)
  return(out)
}

#' Filter BirdNET selection tables by species
#'
#' @description
#' Currently used to filter with respect to the [ornitho](ornitho.de) reference list. A small number of taxa do not match with BirdNET v3.0 ("Alpenbirkenzeisig", "Taigabirkenzeisig", "Polarbirkenzeisig","Pazifikpieper","Mongolenregenpfeifer","Graukopf-Purpurhuhn","Stejnegerschwarzkehlchen"). These are ignored!
#'
#' @param path path to results
#' @param slist path to custom species list
#' @inheritParams birdNET_process
#' @param .filter_labels boolean
#' @importFrom dplyr filter
#' @importFrom NocMigR2 reformat_xlsx
#' @export
#'
birdNET_select <- function(
    path = NULL,
    model = c('BirdNET v2.4', 'BirdNET v3.0', 'Perch v2'),
    slist = system.file("extdata/ornitho_de.txt", package = "MonitoR"),
    .filter_labels = TRUE) {

  Taxon <- NULL
  model <- match.arg(model)

  if (model %in%      c('BirdNET v2.4', 'BirdNET v3.0')) {
    xlsx <-           'BirdNET.xlsx'

  } else if (model == 'Perch v2') {
    xlsx <-           'Perch.xlsx'
  }

  ## 'BirdNET v2.4', 'BirdNET v3.0'
  mlist <- read_birdnet_slist(.cached = T, model = model)
  slist <- readr::read_delim(slist, delim = "_", col_names = c('name_scientific', 'name_de'), show_col_types = F)
  slist[['name']] <- paste0(slist[["name_scientific"]], '_', slist[["name_de"]])
  names_not_matched <- slist[["name_de"]][!slist[["name_de"]] %in% mlist[["name_de"]]]

  vec <- c( "Alpenbirkenzeisig", "Taigabirkenzeisig", "Polarbirkenzeisig",
            "Pazifikpieper", "Mongolenregenpfeifer",  "Graukopf-Purpurhuhn",
            "Stejnegerschwarzkehlchen")

  if (all.equal(names_not_matched, vec)) names_not_matched <- character()

  if (length(names_not_matched)) warning('Not all species names found in model', model)

  ## read and filter Records
  Records <- readxl::read_xlsx(file.path(path, xlsx))

  if (isTRUE(.filter_labels)) filter_audacity_labels(path, model, slist)

  before <- nrow(Records)
  Records <- dplyr::filter(Records, Taxon %in% slist[["name_de"]])
  after <- nrow(Records)
  message('Filtered Records: From ', before, ' to ', after)

  Meta <- readxl::read_xlsx(file.path(path, xlsx), sheet = 'Meta')
  out <- list(
    Records = Records,
    Meta = Meta)
  openxlsx::write.xlsx(x = out,
                       file = file.path(path, xlsx), overwrite = T)
  NocMigR2::reformat_xlsx(path = path)
  return(Records)
}

#' Split execution of \link{birdNET_process} in sets of wave files
#'
#' @inheritParams birdNET_process
#' @param wave_files audio files to process
#' @param skip.existing.results boolean
#' @param .gc integer, specifying how often gc() is executed to free up memory
#' @export
#'
run_birdnet <- function(
    wave_files,
    model = c('BirdNET v2.4', 'BirdNET v3.0', 'Perch v2'),
    slist = NULL,
    language = 'de',
    batch_size = 1,
    min_confidence = 0.7,
    overlap = 0,
    sigmoid_sensitivity = 1.25,
    skip.existing.results = FALSE,
    .gc = 5) {

  x <- NULL
  model <- match.arg(model)
  stopifnot(length(wave_files) > 0, all(file.exists(wave_files)))

  if (isTRUE(skip.existing.results)) {
    wave_files <- wave_files[!file.exists(.birdnet_results_file(wave_files, model))]
    if (!length(wave_files)) stop('All recordings analysed. Set skip.existing.results = FALSE to rerun')
  }

  ## load model once
  model_obj <- .birdnet_load_model(model, language)
  n <- length(wave_files)
  message("Start: ", format(Sys.time()), " | Model: ", model, " | Files: ", n)
  on.exit(message("Finish: ", format(Sys.time())), add = TRUE)

  # Create a progress bar
  pb <- utils::txtProgressBar(min = 0, max = n, style = 3)
  predictions <- lapply(seq_len(n), function(i) {
    cat(paste('Process ', basename(wave_files[[i]]), '-', i, 'out of', n,
              '[', format(Sys.time()), ']', "\n"))
    utils::setTxtProgressBar(pb, i)
    cat("\n")
    results <- birdNET_process(model = model,
                               model.object = model_obj,
                               audio = wave_files[[i]],
                               language = language,
                               slist = slist,
                               batch_size = batch_size,
                               min_confidence = min_confidence,
                               overlap = overlap,
                               sigmoid_sensitivity = sigmoid_sensitivity,
                               .gc = (i %% .gc == 0))
    ## export audacity labels
    birdnet2audacity(predictions = results,
                     wave_files = wave_files[[i]],
                     model = model)
    #utils::setTxtProgressBar(pb, i)
    return(results)

  })
  # Close the progress bar
  close(pb)
  ## free up disk space
  gc(verbose = FALSE)
  return(predictions)
}


