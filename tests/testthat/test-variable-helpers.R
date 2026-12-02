test_that("parsed_variables validates arguments and defaults cache to TRUE", {
  expect_error(parsed_variables(1999, "acs5"), ">= 2005")
  expect_error(parsed_variables(2024, ""), "non-empty character string")
  expect_error(parsed_variables(2024, "acs5", cache = NA), "`cache` must be")

  seen_cache <- NULL
  testthat::with_mocked_bindings(
    load_variables = function(year, dataset, cache = FALSE) {
      seen_cache <<- cache
      data.frame(
        name = c("B01001_001", "B01001_002"),
        label = c("Estimate!!Total:", "Estimate!!Total:!!Male:"),
        concept = c("Sex by Age", "Sex by Age"),
        stringsAsFactors = FALSE
      )
    },
    .package = "tidycensus",
    {
      res <- parsed_variables(2024, "acs5")
      expect_true(seen_cache)
      expect_equal(res$variable, c("B01001_001", "B01001_002"))
      expect_equal(res$table, c("B01001", "B01001"))
      expect_equal(res$label_level_2, c(NA_character_, "Male"))
      expect_false("label_depth" %in% names(res))
    }
  )
})

test_that("get_2301_variables validates acs_year and acs_scope and parses hierarchy", {
  expect_error(get_2301_variables(2000, 1), ">= 2005")
  expect_error(get_2301_variables(2024, 10), "acs_scope")
  expect_error(get_2301_variables(2024, "acs3"), "acs_scope")

  seen_dataset <- NULL
  testthat::with_mocked_bindings(
    load_variables = function(year, dataset, cache = FALSE) {
      seen_dataset <<- dataset
      tibble::tibble(
        name = c(
          "S2301_C01_001",
          "S2301_C01_002",
          "S2301_C01_003",
          "S2301_C04_001"
        ),
        label = c(
          "Estimate!!Total!!Population 16 years and over",
          "Estimate!!Total!!AGE!!Population 16 years and over!!16 to 19 years",
          "Estimate!!Total!!AGE!!Population 16 years and over!!20 to 24 years",
          "Estimate!!Unemployment rate!!Population 16 years and over"
        ),
        concept = "Employment Status"
      )
    },
    .package = "tidycensus",
    {
      res <- get_2301_variables(2023, "acs1", verbose = FALSE)
      expect_equal(seen_dataset, "acs1/subject")
      expect_equal(nrow(res), 4L)
      expect_equal(res$Measure, c("Population", "Population", "Population", "Unemployment Rate"))
      expect_equal(res$Master_Variable[2], "S2301_C01_001")
      expect_equal(res$Parent_Variable[2], "S2301_C01_001")
    }
  )
})
