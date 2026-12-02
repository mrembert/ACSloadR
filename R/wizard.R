#' Resolve a Wizard Topic Specification
#'
#' Resolves either a top-level topic ID or a subtopic ID from `acs_topic_catalog()`.
#' @noRd
resolve_wizard_topic <- function(topic, catalog = acs_topic_catalog()) {
  if (!is.character(topic) || length(topic) != 1L || !nzchar(topic)) {
    return(NULL)
  }
  if (topic %in% names(catalog)) {
    return(catalog[[topic]])
  }
  for (parent in catalog) {
    if (!is.null(parent$subtopics)) {
      for (sub in parent$subtopics) {
        if (identical(sub$id, topic)) {
          sub$category <- parent$category
          sub$parent_id <- parent$id
          sub$parent_title <- parent$title
          return(sub)
        }
      }
    }
  }
  NULL
}

strip_user_quotes <- function(x) {
  x <- trimws(x)
  gsub("^(['\"])(.*)\\1$", "\\2", x)
}

#' Generate R Script for an ACS Topic
#'
#' Pure function to construct a well-commented, analysis-ready R script
#' for downloading and extracting a specific ACSloadR topic bundle.
#'
#' @param topic A topic specification list or topic identifier string (e.g., `"employment_detail"`).
#' @param year Integer or numeric ACS vintage year (e.g., 2024).
#' @param survey Survey type, either `"acs5"` or `"acs1"`.
#' @param geography Geography level (e.g., `"state"`, `"county"`, `"tract"`).
#' @param state Optional state abbreviation or FIPS (e.g., `"MA"`).
#' @param county Optional county name or FIPS code.
#' @param var_name Variable name for the returned bundle object. If `NULL`, uses a topic-specific default.
#'
#' @return A character string containing the generated R script.
#' @export
#'
#' @examples
#' script <- generate_acs_script(
#'   topic = "employment",
#'   geography = "county",
#'   state = "MA"
#' )
#' cat(script)
generate_acs_script <- function(topic,
                                year = 2024,
                                survey = c("acs5", "acs1"),
                                geography = "state",
                                state = NULL,
                                county = NULL,
                                var_name = NULL) {
  survey <- match.arg(survey)
  catalog <- acs_topic_catalog()

  if (is.character(topic)) {
    topic_info <- resolve_wizard_topic(topic, catalog)
    if (is.null(topic_info)) {
      stop(
        "Unknown topic '", topic, "'. Available topics: ",
        paste(names(catalog), collapse = ", "),
        call. = FALSE
      )
    }
  } else if (is.list(topic)) {
    topic_info <- topic
  } else {
    stop("`topic` must be a topic id string or topic metadata list.", call. = FALSE)
  }

  if (!is.numeric(year) || length(year) != 1L || is.na(year) || !is.finite(year) || year < 2005) {
    stop("`year` must be a single valid ACS vintage year (>= 2005).", call. = FALSE)
  }
  year <- as.integer(year)

  if (!is.character(geography) || length(geography) != 1L || !nzchar(trimws(geography))) {
    stop("`geography` must be a single non-empty character string.", call. = FALSE)
  }
  geography <- trimws(geography)

  if (!is.null(topic_info$supported_geographies) &&
      !geography %in% topic_info$supported_geographies) {
    stop(
      "Topic '", topic_info$id, "' only supports geography: ",
      paste(topic_info$supported_geographies, collapse = ", "),
      ".",
      call. = FALSE
    )
  }

  if (is.null(var_name) || !nzchar(trimws(var_name))) {
    var_name <- topic_info$default_var %||% paste0(topic_info$id, "_bundle")
  } else {
    var_name <- trimws(var_name)
  }

  valid_var_name <- make.names(var_name)
  if (!identical(valid_var_name, var_name)) {
    warning("Invalid `var_name` '", var_name, "' adjusted to '", valid_var_name, "'.", call. = FALSE)
    var_name <- valid_var_name
  }
  if (var_name %in% topic_info$components) {
    new_var_name <- paste0(var_name, "_bundle")
    warning(
      "`var_name` '", var_name, "' matches a bundle component name and would be overwritten on extraction; using '",
      new_var_name, "' instead.",
      call. = FALSE
    )
    var_name <- new_var_name
  }

  # Build function call arguments string safely
  call_args <- list()
  call_args$year <- as.character(year)
  call_args$survey <- deparse1(survey)
  call_args$geography <- deparse1(geography)

  if (!is.null(state) && length(state) == 1L && nzchar(trimws(as.character(state)))) {
    call_args$state <- deparse1(trimws(as.character(state)))
  }
  if (!is.null(county) && length(county) == 1L && nzchar(trimws(as.character(county)))) {
    call_args$county <- deparse1(trimws(as.character(county)))
  }

  call_args_str <- paste(
    names(call_args),
    "=",
    unname(call_args),
    collapse = ",\n  "
  )

  # Format components extraction code
  comp_lines <- if (length(topic_info$components) > 0) {
    paste0(
      vapply(topic_info$components, function(cmp) {
        paste0(cmp, " <- ", var_name, "$", cmp)
      }, character(1)),
      collapse = "\n"
    )
  } else {
    "# (No specific subcomponents defined)"
  }

  tables_str <- paste(topic_info$tables, collapse = ", ")
  timestamp <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")

  script <- paste0(
    "# =========================================================================\n",
    "# ACSloadR Script: ", topic_info$title, "\n",
    "# Generated: ", timestamp, "\n",
    "# Topic ID: ", topic_info$id, "\n",
    "# ACS Source Tables: ", tables_str, "\n",
    "# Universe: ", topic_info$universe, "\n",
    "# =========================================================================\n\n",
    "# 1. Load required libraries\n",
    "library(ACSloadR)\n",
    "library(dplyr)\n\n",
    "# 2. Census API Key Check\n",
    "# Ensure your Census API key is set. You can install it permanently with:\n",
    "# tidycensus::census_api_key(\"YOUR_KEY_HERE\", install = TRUE)\n",
    "if (Sys.getenv(\"CENSUS_API_KEY\") == \"\") {\n",
    "  message(\"Note: CENSUS_API_KEY environment variable is not set. Requests may be rate-limited.\")\n",
    "}\n\n",
    "# 3. Fetch topic data bundle\n",
    var_name, " <- ", topic_info$getter, "(\n  ",
    call_args_str, "\n",
    ")\n\n",
    "# 4. Inspect bundle metadata & summary\n",
    "print(", var_name, ")\n\n",
    "# 5. Extract bundle components into individual tibbles\n",
    "# Tip: Count tables include both published estimates and derived percentage\n",
    "# shares; filter `value_source == \"published\"` before summing `estimate`.\n",
    comp_lines, "\n"
  )

  script
}

#' Interactive ACSloadR Script Wizard & Topic Explorer
#'
#' Launches an interactive console assistant that guides you through exploring
#' available ACS topics, reviewing table coverage and returned data structures,
#' configuring download parameters (vintage, survey, geography), and creating
#' ready-to-run R scripts saved to a temporary scratchpad or project folder.
#'
#' @param topic Optional topic identifier (e.g. `"age"`, `"employment_detail"`) to bypass topic selection.
#' @param year Optional default vintage year.
#' @param survey Optional survey vintage (`"acs5"` or `"acs1"`).
#' @param geography Optional geography level.
#' @param state Optional state abbreviation.
#' @param output_dir Optional destination folder for non-interactive / direct script generation.
#' @param filename Optional destination file name.
#' @param county Optional county name or FIPS code.
#' @param var_name Optional variable name for the returned bundle object in the generated script.
#' @param overwrite Logical; whether to overwrite an existing destination file. Defaults to `!interactive()`.
#' @param open Logical; whether to open the generated script in an editor when interactive.
#' @param copy_to_clipboard Logical; whether to copy the generated script to the system clipboard when interactive.
#'
#' @return Invisibly returns the file path of the generated script.
#' @export
#'
#' @examples
#' if (interactive()) {
#'   acs_wizard()
#' }
#'
#' tmp_dir <- tempfile("acs_script_")
#' out <- create_acs_script(
#'   topic = "employment",
#'   geography = "county",
#'   state = "MA",
#'   output_dir = tmp_dir,
#'   filename = "employment_ma.R"
#' )
#' unlink(tmp_dir, recursive = TRUE)
acs_wizard <- function(topic = NULL,
                       year = 2024,
                       survey = c("acs5", "acs1"),
                       geography = "state",
                       state = NULL,
                       output_dir = NULL,
                       filename = NULL,
                       county = NULL,
                       var_name = NULL,
                       overwrite = !interactive(),
                       open = interactive() && is.null(output_dir) && is.null(filename),
                       copy_to_clipboard = interactive() && is.null(output_dir) && is.null(filename)) {
  is_prompting <- interactive() && (is.null(topic) || (is.null(output_dir) && is.null(filename)))

  if (!interactive() && is.null(topic)) {
    stop("`acs_wizard()` interactive mode requires an interactive R session. Provide arguments explicitly when non-interactive.", call. = FALSE)
  }

  catalog <- acs_topic_catalog()
  survey <- match.arg(survey)

  cli::cli_h1("ACSloadR Script Wizard & Topic Explorer")
  cli::cli_text("Explore Census ACS topics and generate ready-to-run R scripts.")
  cli::cli_rule()

  # Step 1 & 2: Topic Selection (if not pre-specified)
  selected_topic_info <- NULL

  if (!is.null(topic)) {
    resolved <- resolve_wizard_topic(topic, catalog)
    if (!is.null(resolved)) {
      selected_topic_info <- resolved
      if (is_prompting && !is.null(selected_topic_info$subtopics) &&
          is.null(selected_topic_info$parent_id)) {
        sub_choice <- prompt_subtopic_selection(selected_topic_info)
        selected_topic_info <- sub_choice
      }
    } else if (!is_prompting) {
      stop(
        "Unknown topic '", topic, "'. Available topics: ",
        paste(names(catalog), collapse = ", "),
        call. = FALSE
      )
    } else {
      cli::cli_alert_warning("Specified topic '{topic}' not found in catalog. Opening topic browser...")
    }
  }

  while (is.null(selected_topic_info)) {
    selected_topic_info <- prompt_topic_selection(catalog)
  }

  cli::cli_alert_success("Selected Topic: {.strong {selected_topic_info$title}}")
  cli::cli_text("{.field Tables}: {paste(selected_topic_info$tables, collapse = ', ')}")
  cli::cli_text("{.field Universe}: {selected_topic_info$universe}")
  cli::cli_text("{.field Components}: {paste(selected_topic_info$components, collapse = ', ')}")
  if (!is.null(selected_topic_info$caveat)) {
    cli::cli_alert_info("{selected_topic_info$caveat}")
  }
  cli::cli_rule()

  # Step 3: Query Parameter Prompts (if interactive)
  params <- prompt_query_parameters(
    year = year,
    survey = survey,
    geography = geography,
    state = state,
    county = county,
    allowed_geographies = selected_topic_info$supported_geographies,
    prompt = is_prompting
  )

  if (!is.null(selected_topic_info$caveat) && params$survey == "acs5") {
    cli::cli_alert_warning("Reminder for survey '{params$survey}': {selected_topic_info$caveat}")
  }

  # Step 4: Destination Selection
  dest <- prompt_destination(
    topic_id = selected_topic_info$id,
    year = params$year,
    output_dir = output_dir,
    filename = filename,
    prompt = is_prompting
  )

  if (file.exists(dest$path) && !isTRUE(dest$is_temp) && !isTRUE(overwrite)) {
    if (is_prompting) {
      ow_idx <- utils::menu(
        c(paste0("Overwrite existing file (", dest$path, ")"), "Cancel"),
        title = "Destination file already exists:"
      )
      if (ow_idx != 1L) {
        stop("Wizard cancelled by user.", call. = FALSE)
      }
    } else {
      stop(
        "Destination file already exists: ", dest$path,
        ". Set `overwrite = TRUE` to replace it.",
        call. = FALSE
      )
    }
  }

  # Step 5: Generate Script
  script_content <- generate_acs_script(
    topic = selected_topic_info,
    year = params$year,
    survey = params$survey,
    geography = params$geography,
    state = params$state,
    county = params$county,
    var_name = var_name %||% selected_topic_info$default_var
  )

  # Write script to target path
  dir.create(dirname(dest$path), recursive = TRUE, showWarnings = FALSE)
  writeLines(script_content, con = dest$path)

  cli::cli_rule()
  cli::cli_alert_success("Created R script: {.file {dest$path}}")

  # Clipboard integration (only when interactive and explicitly enabled)
  if (interactive() && isTRUE(copy_to_clipboard) &&
      requireNamespace("clipr", quietly = TRUE) && clipr::clipr_available()) {
    tryCatch({
      clipr::write_clip(script_content)
      cli::cli_alert_info("Code copied to system clipboard.")
    }, error = function(e) NULL)
  }

  # Open in editor if interactive and requested
  if (interactive() && isTRUE(open)) {
    tryCatch({
      utils::file.edit(dest$path)
    }, error = function(e) {
      cli::cli_alert_info("Open file with: file.edit(\"{dest$path}\")")
    })
  }

  # Display script preview
  cli::cli_h2("Generated Code Preview")
  cli::cli_code(script_content, language = "r")

  invisible(dest$path)
}

#' @rdname acs_wizard
#' @export
create_acs_script <- acs_wizard

# -----------------------------------------------------------------------------
# Geography Definitions
# -----------------------------------------------------------------------------

common_acs_geographies <- function() {
  c(
    "state" = "State",
    "county" = "County",
    "tract" = "Census Tract",
    "block group" = "Census Block Group",
    "place" = "Place / City / Town",
    "cbsa" = "Metropolitan / Micropolitan Statistical Area (CBSA)",
    "zcta" = "ZIP Code Tabulation Area (ZCTA)",
    "public use microdata area" = "Public Use Microdata Area (PUMA)",
    "us" = "United States (National)"
  )
}

all_acs_geographies <- function() {
  c(
    "us" = "United States (National)",
    "region" = "Census Region (Northeast, Midwest, South, West)",
    "division" = "Census Division (9 regional divisions)",
    "state" = "State",
    "county" = "County",
    "county subdivision" = "County Subdivision / Minor Civil Division (MCD)",
    "tract" = "Census Tract",
    "block group" = "Census Block Group",
    "place" = "Place / Incorporated City / Town / CDP",
    "cbsa" = "Metropolitan / Micropolitan Statistical Area (CBSA)",
    "combined statistical area" = "Combined Statistical Area (CSA)",
    "zcta" = "ZIP Code Tabulation Area (ZCTA)",
    "public use microdata area" = "Public Use Microdata Area (PUMA)",
    "congressional district" = "Congressional District (Current)",
    "state legislative district (upper chamber)" = "State Legislative District (Upper / Senate)",
    "state legislative district (lower chamber)" = "State Legislative District (Lower / House)",
    "school district (unified)" = "School District (Unified)",
    "school district (elementary)" = "School District (Elementary)",
    "school district (secondary)" = "School District (Secondary)",
    "urban area" = "Urban Area",
    "principal city" = "Principal City",
    "new england city and town area" = "New England City and Town Area (NECTA)",
    "combined new england city and town area" = "Combined NECTA",
    "necta division" = "NECTA Division",
    "american indian area/alaska native area/hawaiian home land" = "American Indian / Alaska Native / Hawaiian Home Land",
    "alaska native regional corporation" = "Alaska Native Regional Corporation",
    "voting district" = "Voting District"
  )
}

# -----------------------------------------------------------------------------
# Internal Prompt Helpers
# -----------------------------------------------------------------------------

topic_matches_query <- function(item, query) {
  q <- tolower(query)
  fields <- c(
    item$title, item$description, item$tables,
    item$universe, item$category, item$components
  )
  if (!is.null(item$subtopics)) {
    for (sub in item$subtopics) {
      fields <- c(fields, sub$title, sub$description, sub$tables, sub$universe, sub$components)
    }
  }
  fields <- fields[!is.na(fields) & nzchar(fields)]
  any(grepl(q, tolower(fields), fixed = TRUE))
}

confirm_topic_selection <- function(chosen) {
  if (is.null(chosen)) return(NULL)

  cli::cli_h3(chosen$title)
  cli::cli_text("{.emph {chosen$description}}")
  cli::cli_text("{.field Tables}: {paste(chosen$tables, collapse = ', ')}")
  cli::cli_text("{.field Universe}: {chosen$universe}")
  cli::cli_text("{.field Components}: {paste(chosen$components, collapse = ', ')}")
  if (!is.null(chosen$caveat)) {
    cli::cli_alert_info("{chosen$caveat}")
  }

  confirm_choices <- c("Use this topic", "Select a different topic")
  c_idx <- utils::menu(confirm_choices, title = "Proceed with this topic?")
  if (c_idx == 1L) chosen else NULL
}

prompt_subtopic_selection <- function(topic) {
  if (is.null(topic$subtopics)) return(topic)

  subtopics <- topic$subtopics
  subtopic_titles <- vapply(
    subtopics,
    function(x) paste0(x$title, " [Tables: ", paste(x$tables, collapse = ", "), "]"),
    character(1)
  )
  all_label <- paste0(
    "All ", topic$title, " (all ", length(topic$components),
    " components) [Tables: ", paste(topic$tables, collapse = ", "), "]"
  )
  choices <- c(all_label, subtopic_titles, "[Back to Topics]")
  idx <- utils::menu(
    choices,
    title = paste0("Select a subtopic for ", topic$title, ":")
  )
  if (idx == 0L || idx == length(choices)) return(NULL)
  if (idx == 1L) return(topic)

  selected <- subtopics[[idx - 1L]]
  selected$category <- topic$category
  selected$parent_id <- topic$id
  selected$parent_title <- topic$title
  selected
}

prompt_topic_selection <- function(catalog) {
  categories <- unique(unlist(lapply(catalog, function(x) x$category)))

  cli::cli_h2("Step 1: Choose a Topic Category")
  cat_choices <- c(categories, "Search all topics by keyword", "[Exit Wizard]")
  cat_idx <- utils::menu(cat_choices, title = "Select a category to browse:")

  if (cat_idx == 0L || cat_idx == length(cat_choices)) {
    stop("Wizard cancelled by user.", call. = FALSE)
  }

  # Handle keyword search
  if (cat_idx == length(categories) + 1L) {
    query <- readline(prompt = "Enter search keyword (e.g. 'income', 'commute', 'S2301', 'class of worker', 'race'): ")
    query <- strip_user_quotes(query)
    if (!nzchar(query)) return(NULL)

    matches <- catalog[vapply(catalog, topic_matches_query, logical(1), query = query)]

    if (length(matches) == 0L) {
      cli::cli_alert_warning("No topics found matching '{query}'.")
      return(NULL)
    }

    cli::cli_h2(paste0("Search Results for '", query, "':"))
    topic_titles <- vapply(matches, function(x) paste0(x$title, " (", paste(x$tables, collapse = ", "), ")"), character(1))
    topic_choices <- c(topic_titles, "[Back to Categories]")
    top_idx <- utils::menu(topic_choices, title = "Select a topic:")

    if (top_idx == 0L || top_idx == length(topic_choices)) {
      return(NULL)
    }
    chosen <- prompt_subtopic_selection(matches[[top_idx]])
    return(confirm_topic_selection(chosen))
  }

  # Category browsing
  selected_cat <- categories[cat_idx]
  cat_topics <- catalog[vapply(catalog, function(x) selected_cat %in% x$category, logical(1))]

  cli::cli_h2(paste0("Topics in '", selected_cat, "'"))
  topic_titles <- vapply(cat_topics, function(x) {
    paste0(x$title, " [Tables: ", paste(x$tables, collapse = ", "), "]")
  }, character(1))

  topic_choices <- c(topic_titles, "[Back to Categories]")
  top_idx <- utils::menu(topic_choices, title = "Select a topic:")

  if (top_idx == 0L || top_idx == length(topic_choices)) {
    return(NULL)
  }

  chosen <- prompt_subtopic_selection(cat_topics[[top_idx]])
  confirm_topic_selection(chosen)
}

prompt_geography_selection <- function(default_geography = "state") {
  common_geos <- common_acs_geographies()
  all_geos <- all_acs_geographies()

  while (TRUE) {
    geo_choices <- c(
      unname(common_geos),
      "[Browse full list of accepted Census geographies...]",
      "[Enter custom geography string...]"
    )

    geo_idx <- utils::menu(geo_choices, title = "Select Geography Level (Common):")
    if (geo_idx == 0L) {
      return(default_geography)
    }

    if (geo_idx <= length(common_geos)) {
      return(names(common_geos)[geo_idx])
    }

    # Full list option
    if (geo_idx == length(common_geos) + 1L) {
      all_choices <- c(
        unname(all_geos),
        "[Back to common geographies]"
      )
      all_idx <- utils::menu(all_choices, title = "Select from full list of Census geographies:")
      if (all_idx > 0L && all_idx <= length(all_geos)) {
        return(names(all_geos)[all_idx])
      }
      # If 0 or [Back...], loop back to common list
      next
    }

    # Custom string option
    if (geo_idx == length(common_geos) + 2L) {
      custom_in <- readline(prompt = "Enter custom geography name (e.g. 'county subdivision', 'public use microdata area'): ")
      custom_trimmed <- strip_user_quotes(custom_in)
      if (nzchar(custom_trimmed)) {
        return(custom_trimmed)
      }
      next
    }
  }
}

prompt_query_parameters <- function(year = 2024,
                                    survey = "acs5",
                                    geography = "state",
                                    state = NULL,
                                    county = NULL,
                                    allowed_geographies = NULL,
                                    prompt = interactive()) {
  if (!isTRUE(prompt)) {
    if (!is.null(allowed_geographies) && !geography %in% allowed_geographies) {
      stop(
        "Geography '", geography, "' is not supported for this topic. Allowed: ",
        paste(allowed_geographies, collapse = ", "),
        call. = FALSE
      )
    }
    return(list(
      year = year,
      survey = survey,
      geography = geography,
      state = state,
      county = county
    ))
  }

  cli::cli_h2("Step 2: Configure Download Parameters")

  # Year prompt
  year_input <- readline(prompt = paste0("ACS Vintage Year [default: ", year, "]: "))
  year_trimmed <- strip_user_quotes(year_input)
  year_val <- year
  if (nzchar(year_trimmed)) {
    parsed_year <- suppressWarnings(as.integer(year_trimmed))
    max_year <- as.integer(format(Sys.Date(), "%Y")) + 1L
    if (is.na(parsed_year) || parsed_year < 2005L || parsed_year > max_year) {
      cli::cli_alert_warning("Invalid year '{year_trimmed}'. Using default {year}.")
    } else {
      year_val <- parsed_year
    }
  }

  # Survey prompt
  survey_choices <- c(
    "acs5 (5-Year Estimates - Recommended for all geographies)",
    "acs1 (1-Year Estimates - Areas with pop 65,000+)"
  )
  survey_idx <- utils::menu(survey_choices, title = "Select Survey Dataset:")
  survey_val <- if (survey_idx == 0L) survey else if (survey_idx == 2L) "acs1" else "acs5"

  if (year_val == 2020L && survey_val == "acs1") {
    cli::cli_alert_warning("Standard 2020 1-year ACS tables were not released due to COVID-19; consider acs5 or a different year.")
  }

  # Geography prompt (enforce topic restrictions if applicable)
  if (!is.null(allowed_geographies) && length(allowed_geographies) == 1L) {
    geo_val <- allowed_geographies[[1L]]
    cli::cli_alert_info("Geography fixed to '{geo_val}' for this topic.")
  } else {
    geo_val <- prompt_geography_selection(default_geography = geography)
    if (survey_val == "acs1" && geo_val %in% c("tract", "block group", "zcta")) {
      cli::cli_alert_warning("ACS 1-year ('acs1') is not published for '{geo_val}'.")
      fix_idx <- utils::menu(
        c("Switch survey to acs5 (recommended)", "Keep acs1 anyway"),
        title = "Resolve survey/geography mismatch:"
      )
      if (fix_idx == 1L) {
        survey_val <- "acs5"
      }
    }
  }

  # State filter prompt (only for geographies that support state filtering)
  state_val <- state
  county_val <- county
  no_state_geos <- c("us", "region", "division", "urban area")
  if (geo_val %in% no_state_geos) {
    state_val <- NULL
    county_val <- NULL
  } else {
    if (geo_val == "zcta" && year_val >= 2020L) {
      cli::cli_alert_info("Note: tidycensus does not support `state` filtering for 2020+ ZCTAs; press Enter to leave blank.")
    }
    default_state_txt <- if (!is.null(state) && nzchar(state)) paste0(" [default: ", state, "]") else " (e.g., MA, NV, or press enter for none)"
    state_input <- readline(prompt = paste0("State filter", default_state_txt, ": "))
    state_trimmed <- strip_user_quotes(state_input)
    if (nzchar(state_trimmed)) {
      state_val <- toupper(state_trimmed)
    }
    if (geo_val %in% c("tract", "block group") && (is.null(state_val) || !nzchar(state_val))) {
      cli::cli_alert_warning("`tidycensus::get_acs()` requires a `state` when downloading '{geo_val}' data.")
    }

    if (geo_val %in% c("county", "county subdivision", "tract", "block group")) {
      default_county_txt <- if (!is.null(county) && nzchar(county)) paste0(" [default: ", county, "]") else " (e.g., Suffolk, or press enter for all)"
      county_input <- readline(prompt = paste0("County filter", default_county_txt, ": "))
      county_trimmed <- strip_user_quotes(county_input)
      if (nzchar(county_trimmed)) {
        county_val <- county_trimmed
      }
    }
  }

  list(
    year = year_val,
    survey = survey_val,
    geography = geo_val,
    state = state_val,
    county = county_val
  )
}

prompt_destination <- function(topic_id,
                               year,
                               output_dir = NULL,
                               filename = NULL,
                               prompt = interactive()) {
  default_fname <- paste0("get_", topic_id, "_", year, ".R")

  if (!isTRUE(prompt) || (!is.null(output_dir) && !is.null(filename))) {
    target_dir <- output_dir %||% tempdir()
    target_fname <- filename %||% default_fname
    dir.create(target_dir, recursive = TRUE, showWarnings = FALSE)
    return(list(
      is_temp = is.null(output_dir),
      path = file.path(target_dir, target_fname)
    ))
  }

  cli::cli_h2("Step 3: Choose Output Destination")

  if (!is.null(output_dir)) {
    selected_dir <- output_dir
    dir.create(selected_dir, recursive = TRUE, showWarnings = FALSE)
  } else {
    dest_options <- c(
      "Temporary scratchpad file (Quick copy & paste)",
      "Save file to current project directory"
    )
    dest_choice <- utils::menu(dest_options, title = "Where would you like to create the script?")

    if (dest_choice == 0L) {
      stop("Wizard cancelled by user.", call. = FALSE)
    }

    if (dest_choice == 1L) {
      tmp <- tempfile(pattern = paste0("acs_", topic_id, "_"), fileext = ".R")
      return(list(is_temp = TRUE, path = tmp))
    }

    # Discover existing directories in current working directory
    all_entries <- list.dirs(path = ".", full.names = FALSE, recursive = FALSE)
    # Filter out hidden or build directories
    candidate_dirs <- all_entries[!grepl("^(\\.|renv|revdep)", all_entries)]

    dir_choices <- c(
      "Project Root (./)",
      candidate_dirs,
      "Create a new folder..."
    )

    dir_idx <- utils::menu(dir_choices, title = "Select destination folder:")
    if (dir_idx == 0L) {
      stop("Wizard cancelled by user.", call. = FALSE)
    } else if (dir_idx == 1L) {
      selected_dir <- "."
    } else if (dir_idx == length(dir_choices)) {
      new_folder <- readline(prompt = "Enter new folder path (e.g. 'scripts/acs' or 'analysis'): ")
      selected_dir <- strip_user_quotes(new_folder)
      if (!nzchar(selected_dir)) selected_dir <- "."
      dir.create(selected_dir, recursive = TRUE, showWarnings = FALSE)
    } else {
      selected_dir <- dir_choices[dir_idx]
    }
  }

  # Filename prompt (respect pre-supplied filename if given)
  if (!is.null(filename) && nzchar(trimws(filename))) {
    final_fname <- trimws(filename)
  } else {
    fname_input <- readline(prompt = paste0("Filename [default: ", default_fname, "]: "))
    fname_trimmed <- strip_user_quotes(fname_input)
    final_fname <- if (nzchar(fname_trimmed)) {
      if (!grepl("\\.[Rr]$", fname_trimmed)) paste0(fname_trimmed, ".R") else fname_trimmed
    } else {
      default_fname
    }
  }

  final_path <- file.path(selected_dir, final_fname)
  list(is_temp = FALSE, path = final_path)
}
