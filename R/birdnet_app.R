#' Run the PAM Analysis Shiny App
#'
#' Launches the PAM Analysis Shiny app bundled with the MonitoR package.
#'
#' @param display Where to display the app. One of `"window"` (default),
#'   `"viewer"` (RStudio Viewer pane), or `"external"` (system browser).
#'   `"viewer"` falls back to `"window"` outside of RStudio.
#' @param port Port to run the app on. Defaults to a random available port.
#' @param ... Additional arguments passed to [shiny::runApp()].
#'
#' @return Called for its side effect. Blocks the R session while the app runs.
#' @seealso [nocmig_app()]
#' @importFrom rstudioapi isAvailable viewer
#' @export
#'
#' @examples
#' \dontrun{
#' pam_app()                      # default: new window
#' pam_app(display = "viewer")    # RStudio Viewer pane
#' pam_app(display = "external")  # system browser
#' }
pam_app <- function(display = c("window", "viewer", "external"), port = NULL, ...) {
  .run_app("PAM", match.arg(display), port, ...)
}

#' Run the NocMig Analysis Shiny App
#'
#' Launches the NocMig Analysis Shiny app bundled with the MonitoR package.
#'
#' @inheritParams pam_app
#'
#' @return Called for its side effect. Blocks the R session while the app runs.
#' @seealso [pam_app()]
#' @importFrom rstudioapi isAvailable viewer
#' @export
#'
#' @examples
#' \dontrun{
#' nocmig_app()
#' nocmig_app(display = "viewer")
#' }
nocmig_app <- function(display = c("window", "viewer", "external"), port = NULL, ...) {
  .run_app("NocMig", match.arg(display), port, ...)
}

#' Launch a Shiny app shipped in `inst/shiny`
#'
#' @param app Name of the folder in `inst/shiny`.
#' @param display,port,... See [pam_app()].
#' @noRd
.run_app <- function(app, display, port = NULL, ...) {

  app_dir <- system.file("shiny", app, package = "MonitoR")
  if (!nzchar(app_dir)) {
    stop("Could not find the Shiny app directory '", app, "' in the MonitoR package.",
         call. = FALSE)
  }

  default_browser <- getOption("shiny.launch.browser", TRUE)
  launcher <- switch(
    display,
    window   = default_browser,
    viewer   = if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
      rstudioapi::viewer
    } else {
      message("RStudio not detected, falling back to 'window'.")
      default_browser
    },
    external = TRUE)

  shiny::runApp(appDir = app_dir, launch.browser = launcher, port = port, ...)
}
