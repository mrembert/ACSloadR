test_that("explore_census_data checks for required suggested packages", {
  testthat::with_mocked_bindings(
    check_installed = function(pkg, reason = NULL, ...) {
      stop("Missing suggested packages: ", paste(pkg, collapse = ", "), call. = FALSE)
    },
    .package = "rlang",
    {
      expect_error(
        explore_census_data(),
        "Missing suggested packages: shiny, DT, collapsibleTree"
      )
    }
  )
})

test_that("region_select checks for required suggested packages", {
  testthat::with_mocked_bindings(
    check_installed = function(pkg, reason = NULL, ...) {
      stop("Missing suggested packages: ", paste(pkg, collapse = ", "), call. = FALSE)
    },
    .package = "rlang",
    {
      expect_error(
        region_select(),
        "Missing suggested packages: shiny, bslib, leaflet"
      )
    }
  )
})
