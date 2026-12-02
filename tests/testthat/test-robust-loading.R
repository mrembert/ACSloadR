test_that("load_acs_lmi_table issues warning and returns empty structure for missing tables", {
  # Mock load_variables to return an empty metadata frame
  testthat::with_mocked_bindings(
    load_variables = function(...) {
      data.frame(
        name = character(),
        label = character(),
        concept = character(),
        stringsAsFactors = FALSE
      )
    },
    code = {
      config <- list(tables = "C24080", dataset_type = "detailed")
      expect_warning(
        res <- ACSloadR:::load_acs_lmi_table(
          config = config,
          year = 2024,
          survey = "acs5",
          geography = "state"
        ),
        regexp = "ACS table\\(s\\) unavailable for 2024 acs5: C24080"
      )
      expect_s3_class(res, "tbl_df")
      expect_equal(nrow(res), 0)
    },
    .package = "tidycensus"
  )
})

test_that("parse_acs_topic returns empty tibble for NULL or empty raw data", {
  config <- list(parser = "employment")
  empty_raw <- tibble::tibble()
  res <- ACSloadR:::parse_acs_topic(empty_raw, parser = "employment", config = config)
  expect_s3_class(res, "tbl_df")
  expect_equal(nrow(res), 0)
})

test_that("print.acs_lmi_bundle displays warning badge for empty components", {
  empty_comp <- tibble::tibble()
  full_comp <- tibble::tibble(
    table = "B24081",
    universe = "Civilian population",
    value = 100
  )
  bundle <- ACSloadR:::new_acs_lmi_bundle(
    list(missing_part = empty_comp, valid_part = full_comp),
    topic = "Test Topic",
    year = 2024,
    survey = "acs5"
  )

  output <- capture.output(print(bundle))
  expect_true(any(grepl("missing_part: \\[WARNING: 0 rows - table unavailable\\]", output)))
  expect_true(any(grepl("valid_part: 1 rows", output)))
})

test_that("wizard topic catalog includes detailed and collapsed components", {
  cat <- acs_topic_catalog()
  expect_true("class_of_worker" %in% names(cat))
  expect_true("class_of_worker_collapsed" %in% cat$class_of_worker$components)
  expect_true("industry_collapsed" %in% cat$industry$components)
  expect_true("seniors" %in% cat$employment_detail$components)
})

test_that("get_acs_* validates arguments fail-fast before network calls", {
  called <- FALSE
  testthat::with_mocked_bindings(
    load_variables = function(...) {
      called <<- TRUE
      stop("Should not be called")
    },
    .package = "tidycensus",
    {
      expect_error(get_acs_age(1999, "acs5", "state"), ">= 2005")
      expect_error(get_acs_age(2024.5, "acs5", "state"), ">= 2005")
      expect_error(get_acs_age(2024, "acs5", ""), "non-empty character string")
      expect_error(
        get_acs_age(2024, "acs5", "state", variables = "B01001_001"),
        "managed by ACSloadR"
      )
    }
  )
  expect_false(called)
})

test_that("2020 acs1 warns once per getter call", {
  ACSloadR:::clear_acs_variable_cache()
  testthat::with_mocked_bindings(
    load_variables = function(...) {
      data.frame(
        name = character(),
        label = character(),
        concept = character(),
        stringsAsFactors = FALSE
      )
    },
    .package = "tidycensus",
    {
      w <- testthat::capture_warnings(
        get_acs_age(2020, "acs1", "state", state = "MA")
      )
      expect_equal(sum(grepl("2020 1-year ACS tables were not released", w)), 1L)
    }
  )
})

test_that("session metadata cache avoids repeated load_variables calls across components", {
  ACSloadR:::clear_acs_variable_cache()
  on.exit(ACSloadR:::clear_acs_variable_cache(), add = TRUE)

  calls <- 0L
  testthat::with_mocked_bindings(
    load_variables = function(...) {
      calls <<- calls + 1L
      data.frame(
        name = c("B01001_001", "B01001A_001"),
        label = c("Estimate!!Total:", "Estimate!!Total:"),
        concept = c("Sex by Age", "Sex by Age (White Alone)"),
        stringsAsFactors = FALSE
      )
    },
    get_acs = function(variables, ...) {
      tibble::tibble(
        GEOID = "25",
        NAME = "Massachusetts",
        variable = variables,
        estimate = rep(100, length(variables)),
        moe = rep(5, length(variables))
      )
    },
    .package = "tidycensus",
    {
      res <- suppressWarnings(
        get_acs_age(2024, "acs5", "state", state = "MA", cache_table = TRUE)
      )
      expect_equal(calls, 1L)
      expect_true(nrow(res$total_population) > 0)
      expect_true(nrow(res$race_ethnicity) > 0)

      suppressWarnings(
        get_acs_age(2024, "acs5", "state", state = "MA", cache_table = FALSE)
      )
      expect_equal(calls, 3L)
    }
  )
})

test_that("fatal Census API key or geography errors are not downgraded to warnings", {
  ACSloadR:::clear_acs_variable_cache()
  on.exit(ACSloadR:::clear_acs_variable_cache(), add = TRUE)

  testthat::with_mocked_bindings(
    load_variables = function(...) {
      data.frame(
        name = "S2301_C01_001",
        label = "Estimate!!Total!!Population 16 years and over",
        concept = "Employment Status",
        stringsAsFactors = FALSE
      )
    },
    get_acs = function(...) {
      stop("A Census API key is required for tidycensus requests.")
    },
    .package = "tidycensus",
    {
      expect_error(
        get_acs_employment(2024, "acs5", "state", state = "MA", cache_table = FALSE),
        "Census API key is required"
      )
    }
  )
})

test_that("get_acs_employment_detail includes seniors component", {
  ACSloadR:::clear_acs_variable_cache()
  on.exit(ACSloadR:::clear_acs_variable_cache(), add = TRUE)

  testthat::with_mocked_bindings(
    load_variables = function(...) {
      data.frame(
        name = c("B23025_001", "C23004_001"),
        label = c("Estimate!!Total:", "Estimate!!Total:"),
        concept = c("Employment Status", "Employment Status for Seniors"),
        stringsAsFactors = FALSE
      )
    },
    get_acs = function(variables, ...) {
      tibble::tibble(
        GEOID = "25",
        NAME = "Massachusetts",
        variable = variables,
        estimate = rep(100, length(variables)),
        moe = rep(5, length(variables))
      )
    },
    .package = "tidycensus",
    {
      res <- suppressWarnings(
        get_acs_employment_detail(2024, "acs5", "state", state = "MA", cache_table = FALSE)
      )
      expect_true("seniors" %in% names(res))
      expect_true(nrow(res$seniors) > 0)
    }
  )
})
