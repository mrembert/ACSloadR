# ACSloadR 0.5.0

* Initial CRAN submission release.
* Added topic-specific ACS helpers covering age and sex, employment status and detailed cross-tabulations, work experience, family employment, occupation, industry, class of worker, earnings, household/family/individual income, income inequality, poverty, school enrollment, educational attainment, field of degree, commuting, place of work, and migration.
* Added `acs_wizard()` / `create_acs_script()` and `generate_acs_script()` to browse ACS topics and generate ready-to-run R scripts.
* Added optional interactive Shiny applications via `explore_census_data()` and `region_select()`.
* Moved Shiny-only dependencies to `Suggests`, defaulted non-interactive script output to `tempdir()`, and updated documentation and examples for CRAN compliance.
