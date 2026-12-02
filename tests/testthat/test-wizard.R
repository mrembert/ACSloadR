test_that("topic catalog is well-formed and all getters exist in package", {
  catalog <- ACSloadR:::acs_topic_catalog()
  expect_type(catalog, "list")
  expect_true(length(catalog) >= 20)

  for (topic_id in names(catalog)) {
    topic <- catalog[[topic_id]]
    expect_true(nzchar(topic$title))
    expect_true(length(topic$category) >= 1)
    expect_true(all(nzchar(topic$category)))
    expect_true(nzchar(topic$getter))
    expect_true(length(topic$tables) >= 1)
    expect_true(length(topic$components) >= 1)

    # Verify that the getter function is exported by ACSloadR
    expect_true(
      exists(topic$getter, where = asNamespace("ACSloadR"), mode = "function"),
      info = paste("Getter function", topic$getter, "must exist in ACSloadR")
    )
  }
})

test_that("class_of_worker is properly indexed and produces valid code", {
  catalog <- ACSloadR:::acs_topic_catalog()
  expect_true("class_of_worker" %in% names(catalog))
  cow <- catalog$class_of_worker
  expect_equal(cow$getter, "get_acs_class_of_worker")
  expect_true("Industry, Occupation & Class of Worker" %in% cow$category)
  expect_true("Labor Force & Employment" %in% cow$category)

  script <- generate_acs_script(
    topic = "class_of_worker",
    year = 2024,
    survey = "acs5",
    geography = "county",
    state = "MA"
  )
  expect_match(script, "get_acs_class_of_worker")
  expect_match(script, "class_of_worker <- cow\\$class_of_worker")
  parsed <- parse(text = script)
  expect_true(length(parsed) > 0)
})

test_that("geography helper dictionaries are defined and populated", {
  common_geos <- ACSloadR:::common_acs_geographies()
  all_geos <- ACSloadR:::all_acs_geographies()

  expect_type(common_geos, "character")
  expect_type(all_geos, "character")
  expect_true(length(common_geos) >= 8)
  expect_true(length(all_geos) >= 25)
  expect_true("state" %in% names(common_geos))
  expect_true("county" %in% names(common_geos))
  expect_true("school district (unified)" %in% names(all_geos))
  expect_true("congressional district" %in% names(all_geos))
})

test_that("generate_acs_script produces parseable R code with correct parameters", {
  script <- generate_acs_script(
    topic = "employment_detail",
    year = 2024,
    survey = "acs5",
    geography = "county",
    state = "MA"
  )

  expect_type(script, "character")
  expect_match(script, "library\\(ACSloadR\\)")
  expect_match(script, "get_acs_employment_detail")
  expect_match(script, 'year = 2024')
  expect_match(script, 'survey = "acs5"')
  expect_match(script, 'geography = "county"')
  expect_match(script, 'state = "MA"')
  expect_match(script, "status <- emp_detail\\$status")
  expect_match(script, "age_sex <- emp_detail\\$age_sex")

  # Code should be syntactically valid R code
  parsed_expr <- parse(text = script)
  expect_true(length(parsed_expr) > 0)
})

test_that("generate_acs_script handles custom var_name and county filter", {
  script <- generate_acs_script(
    topic = "age",
    year = 2023,
    survey = "acs1",
    geography = "tract",
    state = "NV",
    county = "Clark",
    var_name = "my_custom_age"
  )

  expect_match(script, 'my_custom_age <- get_acs_age')
  expect_match(script, 'county = "Clark"')
  expect_match(script, 'total_population <- my_custom_age\\$total_population')

  parsed_expr <- parse(text = script)
  expect_true(length(parsed_expr) > 0)
})

test_that("generate_acs_script raises error for unknown topic", {
  expect_error(generate_acs_script(topic = "non_existent_topic"), "Unknown topic")
})

test_that("create_acs_script / acs_wizard writes file non-interactively when options given", {
  tmp_dir <- tempfile("wizard_test_")
  dir.create(tmp_dir)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  out_path <- create_acs_script(
    topic = "earnings",
    year = 2024,
    survey = "acs5",
    geography = "state",
    state = "MA",
    output_dir = tmp_dir,
    filename = "test_earnings.R"
  )

  expect_true(file.exists(out_path))
  content <- readLines(out_path)
  expect_true(any(grepl("get_acs_earnings", content)))
})

test_that("poverty topics expose a submenu and generate subtopic code", {
  poverty <- ACSloadR:::acs_topic_catalog()$poverty
  expect_equal(
    names(poverty$subtopics),
    c("individual", "unrelated_individuals", "families", "households", "ratios")
  )
  expect_true(all(vapply(poverty$subtopics, function(x) {
    exists(x$getter, where = asNamespace("ACSloadR"), mode = "function")
  }, logical(1))))

  script <- generate_acs_script(
    topic = poverty$subtopics$families,
    year = 2024,
    survey = "acs5",
    geography = "state",
    state = "MA"
  )
  expect_match(script, "get_acs_poverty_families")
  expect_match(script, "families <- poverty_families\\$families")
  expect_true(length(parse(text = script)) > 0)
})

test_that("create_acs_script defaults output_dir to tempdir() when NULL", {
  out_path <- create_acs_script(
    topic = "earnings",
    year = 2024,
    survey = "acs5",
    geography = "state",
    state = "MA",
    filename = "test_tempdir_default.R"
  )
  on.exit(unlink(out_path), add = TRUE)

  expect_true(file.exists(out_path))
  expect_equal(
    normalizePath(dirname(out_path), winslash = "/"),
    normalizePath(tempdir(), winslash = "/")
  )
})

test_that("every wizard catalog topic and subtopic matches its getter components and generates valid non-colliding code", {
  catalog <- ACSloadR:::acs_topic_catalog()
  all_specs <- list()
  for (id in names(catalog)) {
    item <- catalog[[id]]
    all_specs[[id]] <- item
    if (!is.null(item$subtopics)) {
      for (sub in item$subtopics) {
        all_specs[[sub$id]] <- sub
      }
    }
  }

  testthat::with_mocked_bindings(
    load_acs_lmi_table = function(config, ...) {
      table <- config$tables[[1]]
      data.frame(
        GEOID = "25", NAME = "Massachusetts", year = 2024L, survey = "acs5",
        table = table, variable = paste0(table, "_001"),
        concept = "Mock", label = "Estimate!!Total:",
        estimate = 100, moe = 5, stringsAsFactors = FALSE
      )
    },
    .package = "ACSloadR",
    code = {
      for (spec_id in names(all_specs)) {
        spec <- all_specs[[spec_id]]
        expect_false(
          spec$default_var %in% spec$components,
          info = paste("default_var collides with component in", spec_id)
        )

        getter_fn <- get(spec$getter, envir = asNamespace("ACSloadR"))
        geo <- if (!is.null(spec$supported_geographies)) spec$supported_geographies[[1]] else "state"
        bundle <- getter_fn(year = 2024, survey = "acs5", geography = geo)
        expect_equal(
          names(bundle),
          spec$components,
          info = paste("Component mismatch for", spec_id, "(", spec$getter, ")")
        )

        script <- generate_acs_script(topic = spec_id, year = 2024, survey = "acs5", geography = geo)
        expect_true(length(parse(text = script)) > 0, info = paste("Unparseable script for", spec_id))
        for (cmp in spec$components) {
          expect_match(script, paste0("\\b", cmp, " <- ", spec$default_var, "\\$", cmp, "\\b"))
        }
      }
    }
  )
})

test_that("generate_acs_script prevents var_name collision, sanitizes names, and escapes quotes", {
  expect_warning(
    script <- generate_acs_script(
      topic = "industry",
      year = 2024,
      survey = "acs5",
      geography = "county",
      state = "IA",
      county = "O'Brien",
      var_name = "industry"
    ),
    "matches a bundle component name"
  )
  expect_match(script, "industry_bundle <- get_acs_industry")
  expect_match(script, "industry <- industry_bundle\\$industry")
  expect_match(script, 'county = "O\'Brien"')
  expect_true(length(parse(text = script)) > 0)
})

test_that("generate_acs_script and acs_wizard resolve subtopic IDs and enforce geography constraints", {
  sub_script <- generate_acs_script(topic = "poverty_families", geography = "state", state = "MA")
  expect_match(sub_script, "get_acs_poverty_families")

  expect_error(
    generate_acs_script(topic = "national_detailed", geography = "state"),
    "only supports geography: us"
  )
  expect_error(
    acs_wizard(topic = "national_detailed", geography = "state", output_dir = tempdir(), filename = "bad.R"),
    "not supported"
  )
  expect_error(
    acs_wizard(topic = "non_existent_topic", output_dir = tempdir(), filename = "bad.R"),
    "Unknown topic"
  )
})

test_that("acs_wizard respects overwrite = FALSE when destination exists", {
  tmp_dir <- tempfile("wizard_ow_")
  dir.create(tmp_dir)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  out_path <- create_acs_script(
    topic = "earnings",
    output_dir = tmp_dir,
    filename = "existing.R"
  )
  expect_true(file.exists(out_path))
  expect_error(
    create_acs_script(
      topic = "earnings",
      output_dir = tmp_dir,
      filename = "existing.R",
      overwrite = FALSE
    ),
    "already exists"
  )
})

test_that("wizard keyword search is regex-safe and searches subtopics", {
  catalog <- ACSloadR:::acs_topic_catalog()
  expect_false(any(vapply(catalog, ACSloadR:::topic_matches_query, logical(1), query = "[unclosed")))
  expect_true(ACSloadR:::topic_matches_query(catalog$poverty, "B17017"))
  expect_true(ACSloadR:::topic_matches_query(catalog$poverty, "unrelated"))
})

test_that("all_acs_geographies has no duplicate CBSA entries and submenu includes All Poverty", {
  all_geos <- ACSloadR:::all_acs_geographies()
  expect_false("metropolitan statistical area/micropolitan statistical area" %in% names(all_geos))

  catalog <- ACSloadR:::acs_topic_catalog()
  testthat::with_mocked_bindings(
    menu = function(choices, ...) {
      expect_match(choices[[1]], "^All Poverty")
      1L
    },
    .package = "utils",
    code = {
      selected <- ACSloadR:::prompt_subtopic_selection(catalog$poverty)
      expect_equal(selected$getter, "get_acs_poverty")
    }
  )
})

