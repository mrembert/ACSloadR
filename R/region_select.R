#' Launch the Geographic Region Select Shiny App
#'
#' This function launches an interactive Shiny application that allows users to
#' select geographic regions (counties, tracts, ZCTAs, etc.) on a map and exports
#' the selected regions as R code for use in data analysis.
#'
#' @return Called for its side effect of launching an interactive 'Shiny'
#'   application; invisibly returns the result of [shiny::runApp()].
#' @export
#'
#' @examples
#' if (interactive()) {
#'   region_select()
#' }
region_select <- function() {
  rlang::check_installed(
    c(
      "shiny", "bslib", "leaflet", "leaflet.extras",
      "tigris", "sf", "jsonlite", "geojsonsf"
    ),
    reason = "to launch the Geographic Region Selector."
  )

  # Find the directory where the app is installed
  appDir <- system.file("shiny", "region_select", package = "ACSloadR")

  if (appDir == "") {
    stop("Could not find the app directory. Try re-installing `ACSloadR`.", call. = FALSE)
  }

  old_opts <- options("tigris_use_cache")
  on.exit(options(old_opts), add = TRUE)

  # Launch the app
  shiny::runApp(appDir, display.mode = "normal")
}
