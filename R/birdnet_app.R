#' Run the PAM Analysis Shiny App
#'
#' Launches the PAM Analysis Shiny-App bundled with the MonitoR package.
#'
#' @param display Where to display the app. One of \code{"window"} (default),
#'   \code{"viewer"} (RStudio Viewer pane), or \code{"external"} (system
#'   browser).
#' @param port Port to run the app on. Defaults to a random available port.
#' @param ... Additional arguments passed to \code{\link[shiny]{runApp}}.
#'
#' @return Called for its side effect. Blocks the R session while the app runs.
#' @importFrom rstudioapi isAvailable viewer
#' @export
#'
#' @examples
#' \dontrun{
#' pam_app()                      # default: new window
#' pam_app(display = "viewer")    # RStudio Viewer pane
#' pam_app(display = "external")  # system browser
#' }
pam_app <- function(display = c("window", "viewer", "external"),
                        port = NULL, ...) {

  display <- match.arg(display)

  app_dir <- system.file("shiny/PAM", package = "MonitoR")
  if (!nzchar(app_dir)) {
    stop("Could not find the Shiny app directory in the MonitoR package.",
         call. = FALSE)
  }

  launcher <- switch(display,
                     window   = getOption("shiny.launch.browser", TRUE),
                     viewer   = if (requireNamespace("rstudioapi", quietly = TRUE) &&
                                    rstudioapi::isAvailable()) {
                       rstudioapi::viewer
                     } else {
                       message("RStudio not detected, falling back to 'window'.")
                       getOption("shiny.launch.browser", TRUE)
                     },
                     external = TRUE
  )

  shiny::runApp(
    appDir         = app_dir,
    launch.browser = launcher,
    port           = port,
    ...
  )
}

#' Run the NocMig Analysis Shiny App
#'
#' Launches the NocMig Analysis Shiny-App bundled with the MonitoR package.
#'
#' @param display Where to display the app. One of \code{"window"} (default),
#'   \code{"viewer"} (RStudio Viewer pane), or \code{"external"} (system
#'   browser).
#' @param port Port to run the app on. Defaults to a random available port.
#' @param ... Additional arguments passed to \code{\link[shiny]{runApp}}.
#'
#' @return Called for its side effect. Blocks the R session while the app runs.
#' @importFrom rstudioapi isAvailable viewer
#' @export
#'
#' @examples
#' \dontrun{
#' nocmig_app()                      # default: new window
#' nocmig_app(display = "viewer")    # RStudio Viewer pane
#' nocmig_app(display = "external")  # system browser
#' }
nocmig_app <- function(display = c("window", "viewer", "external"),
                    port = NULL, ...) {

  display <- match.arg(display)

  app_dir <- system.file("shiny/NocMig", package = "MonitoR")
  if (!nzchar(app_dir)) {
    stop("Could not find the Shiny app directory in the MonitoR package.",
         call. = FALSE)
  }

  launcher <- switch(display,
                     window   = getOption("shiny.launch.browser", TRUE),
                     viewer   = if (requireNamespace("rstudioapi", quietly = TRUE) &&
                                    rstudioapi::isAvailable()) {
                       rstudioapi::viewer
                     } else {
                       message("RStudio not detected, falling back to 'window'.")
                       getOption("shiny.launch.browser", TRUE)
                     },
                     external = TRUE
  )

  shiny::runApp(
    appDir         = app_dir,
    launch.browser = launcher,
    port           = port,
    ...
  )
}
