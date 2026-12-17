#' Daily and hourly activity plot of a taxon
#'
#' @description
#' Two side-by-side bar charts: events per day and events per hour, coloured by
#' verification status. The date axis spans the whole session, not just the
#' days on which the taxon was detected.
#'
#' @inheritParams birdNET_process model
#'
#' @param db Either a data frame with the records (columns `Taxon`, `T1`,
#'   `Verification`), or the path to a results workbook: a directory
#'   containing `BirdNET.xlsx` / `Perch.xlsx` (depending on `model`), or the
#'   path of an xlsx file itself (required for `model = "combined"`). If a
#'   path is given, location and coordinates are taken from the sheet `Meta`.
#' @param taxon Taxon name (matched against the column `Taxon`).
#'   or `"combined"`. Used to locate the workbook and in the plot caption.
#' @param lang Language of the labels, `"en"` or `"de"`.
#' @param .location Location name (optional, used in the caption).
#' @param .lat,.lon Latitude and longitude (optional, used in the caption).
#'
#' @return A `patchwork` object with two ggplot panels.
#' @import ggplot2
#' @importFrom lubridate hour as_date
#' @importFrom readxl read_xlsx
#' @importFrom tidyr complete
#' @importFrom egg theme_presentation
#' @importFrom patchwork plot_layout plot_annotation
#' @seealso [birdNET_heatmap()], [export_visuals()]
#' @export
#'
#' @examples
#' \dontrun{
#' birdNET_graph("Path_to_Files", taxon = "Rotkehlchen", model = "BirdNET v2.4")
#' }
birdNET_graph <- function(
    db,
    taxon,
    model = c("BirdNET v2.4", "BirdNET v3.0", "Perch v2", "combined"),
    lang = c("en", "de"),
    .location = NULL,
    .lat = NULL,
    .lon = NULL) {

  model <- match.arg(model)
  lang  <- match.arg(lang)
  lab   <- .visual_labels(lang)

  ## Silence R CMD CHECK notes for NSE column names
  dd <- hh <- Verification <- n <- NULL

  loaded <- .read_records(db, model)
  df <- loaded$records
  if (!is.null(loaded$meta)) {
    .location <- loaded$meta[["Location"]]; .lat <- loaded$meta[["Lat"]]; .lon <- loaded$meta[["Lon"]]
  }

  ## x limits of the whole session
  xmin.date <- lubridate::as_date(min(df$T1)); xmin.datetime <- min(df$T1)
  xmax.date <- lubridate::as_date(max(df$T1)); xmax.datetime <- max(df$T1)

  prep <- .prepare_taxon(df, taxon, lab)
  df   <- prep$df

  ## Plot A: events per day
  plot_day <- df |>
    dplyr::count(dd, Verification) |>
    tidyr::complete(dd = seq(xmin.date, xmax.date, by = "day"), Verification, fill = list(n = 0)) |>
    ggplot(aes(x = dd, y = n, fill = Verification)) +
    geom_col(col = "black", linewidth = 0.3) +
    scale_x_date(date_labels = "%d.%m",
                 expand = c(0, 0),
                 limits = c(xmin.date - 0.5, xmax.date + 0.5)) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.18))) +
    .fill_scale(lab) +
    labs(x = lab$date, y = lab$events) +
    egg::theme_presentation(base_size = 20) +
    theme(panel.grid      = element_blank(),
          plot.background = element_rect(fill = "white", colour = NA),
          axis.text.x     = element_text(angle = 90, hjust = 1, vjust = 0.5))

  ## Plot B: events per hour
  plot_hour <- df |>
    dplyr::count(hh, Verification) |>
    tidyr::complete(hh = 0:23, Verification, fill = list(n = 0)) |>
    ggplot(aes(x = hh, y = n, fill = Verification)) +
    geom_col(col = "black", linewidth = 0.3) +
    scale_x_continuous(breaks = seq(0, 23, by = 3), expand = c(0, 0)) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.18))) +
    .fill_scale(lab) +
    labs(x = lab$hour, y = "") +
    egg::theme_presentation(base_size = 20) +
    theme(panel.grid      = element_blank(),
          plot.background = element_rect(fill = "white", colour = NA))

  ## Combine with patchwork
  (plot_day + plot_hour) +
    patchwork::plot_layout(guides = "collect") +
    patchwork::plot_annotation(
      title    = taxon,
      subtitle = prep$subtitle,
      caption  = .visual_caption(df, model, .location, .lat, .lon, xmin.datetime, xmax.datetime),
      theme = theme(plot.title    = element_text(size = 18, face = "bold"),
                    plot.subtitle = element_text(size = 14, face = "italic"),
                    plot.caption  = element_text(size = 12)))
}

#' Heatmap of the detections of a taxon
#'
#' @description
#' Number of events per day (x) and hour (y). The date axis spans the whole
#' session.
#'
#' @inheritParams birdNET_graph
#'
#' @return A `ggplot` object.
#' @seealso [birdNET_graph()], [export_visuals()]
#' @export
#'
#' @examples
#' \dontrun{
#' birdNET_heatmap("Path_to_Files", taxon = "Rotkehlchen", lang = "de")
#' }
birdNET_heatmap <- function(
    db,
    taxon,
    model = c("BirdNET v2.4", "BirdNET v3.0", "Perch v2", "combined"),
    lang = c("en", "de"),
    .location = NULL,
    .lat = NULL,
    .lon = NULL) {

  dd <- hh <- n <- NULL

  model <- match.arg(model)
  lang  <- match.arg(lang)
  lab   <- .visual_labels(lang)

  loaded <- .read_records(db, model)
  df <- loaded$records
  if (!is.null(loaded$meta)) {
    .location <- loaded$meta[["Location"]]; .lat <- loaded$meta[["Lat"]]; .lon <- loaded$meta[["Lon"]]
  }

  ## x limits of the whole session
  xmin.date <- lubridate::as_date(min(df$T1)); xmin.datetime <- min(df$T1)
  xmax.date <- lubridate::as_date(max(df$T1)); xmax.datetime <- max(df$T1)

  prep <- .prepare_taxon(df, taxon, lab)
  df   <- prep$df

  heat_df <- df |>
    dplyr::count(dd, hh) |>
    tidyr::complete(
      dd   = seq(xmin.date, xmax.date, by = "day"),
      hh   = 0:23,
      fill = list(n = 0)) |>
    dplyr::mutate(n = dplyr::na_if(n, 0))

  ggplot(heat_df, aes(x = dd, y = hh, fill = n)) +
    geom_tile(color = "black", linewidth = 0.02) +
    geom_text(aes(label = ifelse(n > 0, n, "")), size = 3, na.rm = TRUE, colour = "black") +
    scale_x_date(date_labels = "%d.%m",
                 date_breaks = "1 day",
                 expand = c(0, 0),
                 limits = c(xmin.date - 0.5, xmax.date + 0.5)) +
    scale_y_reverse(breaks = 0:23, expand = c(0, 0)) +
    scale_fill_gradient(low = "#f7fcb9", high = "#41ab5d", na.value = "white",
                        guide = "none", name = NULL) +
    labs(x        = lab$date,
         y        = lab$hour,
         title    = taxon,
         subtitle = prep$subtitle,
         caption  = .visual_caption(df, model, .location, .lat, .lon, xmin.datetime, xmax.datetime)) +
    egg::theme_presentation(base_size = 14) +
    theme(panel.grid  = element_blank(),
          axis.text.x = element_text(angle = 90, hjust = 1, vjust = 0.5))
}


#' Export heatmaps and activity plots of all taxa

#' @description
#' Saves a heatmap and an activity plot (jpg) for every taxon of a workbook to
#' the folder `visuals` next to the workbook.
#'
#' @inheritParams birdNET_graph
#' @param path Directory containing `BirdNET.xlsx` / `Perch.xlsx`, or the xlsx
#'   file itself (required for `model = "combined"`).
#' @param only_verified Logical. Only export taxa with at least one verified
#'   (true or false) record?#'
#'
#' @return Invisibly, a list with the paths of the `heatmaps` and `graphs`
#'   written.
#'
#' @importFrom ggplot2 ggsave
#' @importFrom pbapply pblapply
#' @export
#' @examples
#' \dontrun{
#' export_visuals("Path_to_Files", model = "BirdNET v2.4", only_verified = TRUE)
#' }
export_visuals <- function(
    path,
    model = c("BirdNET v2.4", "BirdNET v3.0", "Perch v2", "combined"),
    only_verified = FALSE,
    lang = c("en", "de")) {

  model <- match.arg(model)
  lang <- match.arg(lang)

  ## load results ----
  loaded <- .read_records(path, model)
  db <- loaded$records
  .location <- loaded$meta[["Location"]]
  .lat      <- loaded$meta[["Lat"]]
  .lon      <- loaded$meta[["Lon"]]

  ## the output folder is created next to the workbook (also for model = "combined")
  plot_dir <- file.path(if (dir.exists(path)) path else dirname(path), "visuals")
  dir.create(plot_dir, showWarnings = FALSE, recursive = TRUE)

  taxa <- if (isTRUE(only_verified)) db[["Taxon"]][!is.na(db[["Verification"]])] else db[["Taxon"]]
  taxa <- sort(unique(taxa))

  save_plot <- function(x, plot_fun, type) {
    p <- plot_fun(db = db, taxon = x, model = model, lang = lang,
                  .location = .location, .lat = .lat, .lon = .lon)
    ggplot2::ggsave(plot = p, device = 'jpg', width = 1200, height = 800, units = 'px', dpi = 150,
                    filename = file.path(plot_dir, .safe_name(paste0(x, '_', type, '_', model, '.jpg'))))
  }

  heatmaps <- pbapply::pblapply(taxa, save_plot, plot_fun = birdNET_heatmap, type = "heatmap")
  graphs   <- pbapply::pblapply(taxa, save_plot, plot_fun = birdNET_graph,   type = "graph")
  invisible(list(heatmaps = unlist(heatmaps), graphs = unlist(graphs)))
}


## Internal helpers --------------------------------------------------------------

#' Read records (and metadata) of a workbook, or pass through a data frame
#'
#' @param db Data frame, directory with the model's workbook, or xlsx file.
#' @param model Model, see [birdNET_graph()].
#' @return A list with `records` and `meta` (`NULL` if `db` is a data frame).
#' @noRd
.read_records <- function(db, model) {
  if (is.data.frame(db)) return(list(records = db, meta = NULL))
  file <- if (dir.exists(db)) file.path(db, .birdnet_xlsx(model)) else db
  if (!file.exists(file)) stop("File not found: ", file)
  list(records = readxl::read_xlsx(file),
       meta    = readxl::read_xlsx(file, sheet = "Meta"))
}

#' Labels of the plots in English or German
#' @noRd
.visual_labels <- function(lang) {
  switch(lang,
         en = list(verified = "Verified", rejected = "Rejected", unverified = "Not verified",
                   legend = "Verification", date = "Date", events = "Events", hour = "Hour",
                   reliability = "Reliability", detections = "verified detections",
                   none = "no verified detections"),
         de = list(verified = "Verifiziert", rejected = "Falsifiziert", unverified = "nicht Verifiziert",
                   legend = "Verifizierung", date = "Datum", events = "Detektionen", hour = "Stunde",
                   reliability = "Trefferquote", detections = "verifizierte Detektionen",
                   none = "keine verifizierten Detektionen"))
}

#' Filter one taxon, add hour/day and recode the verification
#'
#' @param df Records.
#' @param taxon Taxon name.
#' @param lab Labels from `.visual_labels()`.
#' @return A list with the prepared data frame `df` and the plot `subtitle`.
#' @noRd
.prepare_taxon <- function(df, taxon, lab) {
  Taxon <- T1 <- Verification <- NULL

  df <- df |>
    dplyr::filter(Taxon == taxon) |>
    dplyr::mutate(
      hh = lubridate::hour(T1),
      dd = lubridate::as_date(T1),
      Verification = dplyr::case_when(
        tolower(as.character(Verification)) %in% c("t", "true")  ~ lab$verified,
        tolower(as.character(Verification)) %in% c("f", "false") ~ lab$rejected,
        tolower(as.character(Verification)) %in% "?"             ~ "?",
        .default = lab$unverified))
  if (nrow(df) == 0) stop("No records for taxon '", taxon, "'.")

  n_sample   <- sum(df$Verification %in% c(lab$verified, lab$rejected))
  n_rejected <- sum(df$Verification == lab$rejected)
  subtitle <- if (n_sample > 0) {
    paste0(lab$reliability, ": ", round(100 - 100 * n_rejected / n_sample, 1), "%",
           "  (n = ", n_sample, " ", lab$detections, ")")
  } else {
    lab$none
  }
  list(df = df, subtitle = subtitle)
}

#' Fill scale for the verification status
#' @noRd
.fill_scale <- function(lab) {
  values <- c("#4daf4a", "#e41a1c", "darkgray", "#377eb8")
  names(values) <- c(lab$verified, lab$rejected, "?", lab$unverified)
  scale_fill_manual(values = values, guide = guide_legend(title = lab$legend))
}

#' Caption: location, number of events, model and period
#' @noRd
.visual_caption <- function(df, model, location, lat, lon, from, to) {
  loc_line <- if (length(location) && !all(is.na(location))) {
    paste0(location[1], " | ", round(lat[1], 2), ", ", round(lon[1], 2))
  }
  paste(c(loc_line,
          paste0(nrow(df), " event(s)  (", model, ")"),
          paste(from, "-", to)),
        collapse = "\n")
}
