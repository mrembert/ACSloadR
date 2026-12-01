#' Launch the Census ACS Variable Explorer
#'
#' This function launches an interactive Shiny application to explore,
#' filter, and download Census ACS variables.
#'
#' @return Called for its side effect of launching an interactive 'Shiny'
#'   application; invisibly returns the result of [shiny::runApp()].
#' @export
#'
#' @examples
#' if (interactive()) {
#'   explore_census_data()
#' }
explore_census_data <- function() {
  rlang::check_installed(
    c("shiny", "DT", "collapsibleTree"),
    reason = "to launch the Census ACS Variable Explorer."
  )

  # Locate the app inside the installed package
  app_dir <- system.file("shiny", "census_explorer", package = "ACSloadR")

  # Error handling just in case the folder goes missing
  if (app_dir == "") {
    stop(
      "Could not find the 'census_explorer' app directory. Try re-installing `ACSloadR`.",
      call. = FALSE
    )
  }

  # Launch the app
  shiny::runApp(app_dir, display.mode = "normal")
}
