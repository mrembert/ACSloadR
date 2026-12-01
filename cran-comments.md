## R CMD check results

0 errors | 0 warnings | 1 note

* This is a new release.

## Test environments

* Local Ubuntu 24.04 (R 4.3.3)
* GitHub Actions: ubuntu-latest (R release, devel, oldrel-1), macOS-latest (R release), windows-latest (R release)

## Notes

* Examples and tests that query the U.S. Census Bureau API via `tidycensus` are wrapped in `\donttest{}` and guarded by `if (nzchar(Sys.getenv("CENSUS_API_KEY")))` (or `skip_on_cran()` in tests) because they require a Census API key and network access and may exceed CRAN runtime limits.
* Interactive Shiny applications (`explore_census_data()`, `region_select()`) and console wizard prompts (`acs_wizard()`) are guarded by `if (interactive())` in examples and check for suggested packages at runtime via `rlang::check_installed()`.
