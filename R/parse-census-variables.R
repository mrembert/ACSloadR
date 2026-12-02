#' Load and Parse Census Variables
#'
#' @description Retrieves variables for a specific year and census dataset, then cleans
#' and expands the `label` column into hierarchical columns for easier filtering and analysis.
#'
#' @param year A numeric value specifying the vintage of the census dataset.
#' @param dataset A string specifying the dataset to load (e.g., `"acs5"`, `"acs1"`).
#' @param cache Logical; whether to cache downloaded Census variable metadata
#'   locally. Defaults to `TRUE`.
#'
#' @return A tibble of census variables with cleaned, level-separated labels.
#'
#' @importFrom rlang .data
#' @export
#'
#' @examples
#' \donttest{
#' if (nzchar(Sys.getenv("CENSUS_API_KEY"))) {
#'   # Fetch and parse variables for the 2021 ACS 5-year dataset
#'   parsed_vars <- parsed_variables(year = 2021, dataset = "acs5")
#' }
#' }
parsed_variables <- function(year, dataset, cache = TRUE) {
  if (missing(year) || is.null(year) || length(year) != 1L ||
      !is.numeric(year) || !is.finite(year) || year < 2005 || year %% 1 != 0) {
    stop("`year` must be a single whole number >= 2005.", call. = FALSE)
  }
  if (missing(dataset) || !is.character(dataset) || length(dataset) != 1L ||
      is.na(dataset) || !nzchar(trimws(dataset))) {
    stop("`dataset` must be a single non-empty character string.", call. = FALSE)
  }
  if (!is.logical(cache) || length(cache) != 1L || is.na(cache)) {
    stop("`cache` must be `TRUE` or `FALSE`.", call. = FALSE)
  }

  out <- tidycensus::load_variables(year = year, dataset = dataset, cache = cache) |>
    dplyr::mutate(
      table = stringr::str_remove(.data$name, "_.*"),
      year = year,
      dataset = dataset
    ) |>
    dplyr::rename("variable" = "name")

  parse_label_levels(out, label_col = "label", remove_measure = TRUE) |>
    dplyr::select(-"label_depth")
}
