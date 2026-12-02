#' Poverty subtopic metadata for the interactive wizard.
#'
#' @return A named list of poverty subtopic specifications.
#' @keywords internal
#' @noRd

acs_poverty_subtopic_catalog <- function() {
  list(
    individual = list(
      id = "poverty_individual",
      title = "Poverty of Individuals",
      getter = "get_acs_poverty_individual",
      tables = c("B17001", "B17003", "B17004", "B17005", "B17020", "B17025"),
      universe = "Individuals and population for whom poverty status is determined",
      components = c("individual"),
      description = "Poverty status by age, sex, education, work experience, age, and nativity.",
      default_var = "poverty_individual"
    ),
    unrelated_individuals = list(
      id = "poverty_unrelated_individuals",
      title = "Poverty of Unrelated Individuals",
      getter = "get_acs_poverty_unrelated_individuals",
      tables = c("B17007", "B17008", "B17009", "B17021"),
      universe = "Unrelated individuals and people by living arrangement",
      components = c("unrelated_individuals"),
      description = "Poverty status, work experience, living arrangement, and aggregate income deficit for unrelated individuals.",
      default_var = "poverty_unrelated"
    ),
    families = list(
      id = "poverty_families",
      title = "Poverty of Families",
      getter = "get_acs_poverty_families",
      tables = c("B17006", "B17010-B17016", "B17018-B17019", "B17023"),
      universe = "Families for whom poverty status is determined",
      components = c("families"),
      description = "Family poverty by children, family type, size, workers, income sources, education, tenure, and work experience.",
      default_var = "poverty_families"
    ),
    households = list(
      id = "poverty_households",
      title = "Poverty of Households and Housing Units",
      getter = "get_acs_poverty_households",
      tables = c("B17017", "B17101"),
      universe = "Households and people in housing units for whom poverty status is determined",
      components = c("households"),
      description = "Poverty by household type, householder age, and people in housing units.",
      default_var = "poverty_households"
    ),
    ratios = list(
      id = "poverty_ratios",
      title = "Income-to-Poverty Ratios and Deficits",
      getter = "get_acs_poverty_ratios",
      tables = c("B17002", "B17022", "B17024", "B17026"),
      universe = "People and families for whom income-to-poverty ratios are determined",
      components = c("ratios"),
      description = "Income-to-poverty ratio distributions for people and families.",
      default_var = "poverty_ratios"
    )
  )
}

#' ACS Topic Catalog for Interactive Explorer and Code Generator
#'
#' Provides metadata about available ACSloadR topic helpers, including categories,
#' underlying Census tables, universes, returned bundle components, and getter names.
#'
#' @return A named list of topic specifications.
#' @keywords internal
#' @noRd

acs_topic_catalog <- function() {
  list(
    # --- Demographics ---
    age = list(
      id = "age",
      category = c("Demographics"),
      title = "Age and Sex",
      getter = "get_acs_age",
      tables = c("B01001", "B01001A-I"),
      universe = "Total population / Race & Hispanic origin groups",
      components = c("total_population", "race_ethnicity"),
      description = "Total population and race/ethnicity detailed age and sex distributions.",
      default_var = "age_data"
    ),

    # --- Labor Force & Employment ---
    employment = list(
      id = "employment",
      category = c("Labor Force & Employment"),
      title = "Employment Status Summary (Subject S2301)",
      getter = "get_acs_employment",
      tables = c("S2301"),
      universe = "Population 16 years and over",
      components = c("employment"),
      description = "Published population, labor-force participation, employment-population ratio, and unemployment rates.",
      default_var = "employment_bundle"
    ),
    employment_detail = list(
      id = "employment_detail",
      category = c("Labor Force & Employment"),
      title = "Detailed Employment Status & Cross-tabs",
      getter = "get_acs_employment_detail",
      tables = c("B23025", "B23001", "B23002A-I / C23002A-I", "B23006", "B23024", "C23004"),
      universe = "Population 16 years and over",
      components = c("status", "age_sex", "race_ethnicity", "education", "poverty_disability", "seniors"),
      description = "Detailed civilian employment/unemployment, age/sex, race/ethnicity, education, poverty/disability, and senior (65+) breakdowns.",
      default_var = "emp_detail"
    ),
    work_experience = list(
      id = "work_experience",
      category = c("Labor Force & Employment"),
      title = "Work Intensity, Hours & Full-Time Status",
      getter = "get_acs_work_experience",
      tables = c("B23022", "B23026", "B23027", "B23018", "B23020", "B23013"),
      universe = "Population 16 to 64 years",
      components = c("hours_weeks", "full_time_by_age", "hours_summary"),
      description = "Usual hours worked per week by weeks worked, full-time/part-time status, mean hours, and median age of workers.",
      default_var = "work_exp"
    ),
    family_employment = list(
      id = "family_employment",
      category = c("Labor Force & Employment"),
      title = "Family & Parental Employment",
      getter = "get_acs_family_employment",
      tables = c("B23008", "B23003", "B23007", "B23009", "B23010"),
      universe = "Own children under 18 years / Families",
      components = c("children_parent_status", "females_with_children", "family_type_status", "family_workers"),
      description = "Parental employment for children under 18, mothers in the labor force, family work intensity, and family workers.",
      default_var = "fam_emp"
    ),

    # --- Industry, Occupation & Class of Worker ---
    occupation = list(
      id = "occupation",
      category = c("Industry, Occupation & Class of Worker", "Labor Force & Employment"),
      title = "Occupation Summary (Subject S2401 & Race)",
      getter = "get_acs_occupation",
      tables = c("S2401", "B24010A-I / C24010A-I"),
      universe = "Civilian employed population 16 years and over",
      components = c("occupation", "race_ethnicity"),
      description = "Standard broad occupational categories by sex and race/ethnicity companion tables.",
      caveat = "S2401 and B24010A-I/C24010A-I use different occupation hierarchies; acs5 uses collapsed C24010A-I tables.",
      default_var = "occupation_bundle"
    ),
    occupation_detailed = list(
      id = "occupation_detailed",
      category = c("Industry, Occupation & Class of Worker"),
      title = "Detailed Occupation & Earnings",
      getter = "get_acs_occupation_detailed",
      tables = c("B24010 / C24010", "B24020 / C24020", "B24011 / C24011", "B24012 / C24012", "B24021 / C24021", "B24022 / C24022"),
      universe = "Civilian employed population 16 years and over",
      components = c(
        "occupation", "occupation_collapsed",
        "occupation_full_time", "occupation_full_time_collapsed",
        "earnings", "earnings_collapsed",
        "earnings_full_time", "earnings_full_time_collapsed"
      ),
      description = "Detailed occupation counts, full-time/year-round counts, and median earnings by occupation and sex (detailed B-tables and collapsed C-tables).",
      caveat = "Detailed B-series occupation tables may be unavailable for smaller geographies; collapsed C-series components are included.",
      default_var = "occ_detail"
    ),
    industry = list(
      id = "industry",
      category = c("Industry, Occupation & Class of Worker"),
      title = "Industry & Earnings",
      getter = "get_acs_industry",
      tables = c("B24030 / C24030", "B24040 / C24040", "B24031 / C24031", "B24032 / C24032", "B24041 / C24041", "B24042 / C24042", "B24050 / C24050", "B24070 / C24070"),
      universe = "Civilian employed population 16 years and over",
      components = c(
        "industry", "industry_collapsed",
        "industry_full_time", "industry_full_time_collapsed",
        "earnings", "earnings_collapsed",
        "earnings_full_time", "earnings_full_time_collapsed",
        "industry_by_occupation", "industry_by_occupation_collapsed",
        "industry_by_class", "industry_by_class_collapsed"
      ),
      description = "Industry employment counts, full-time counts, median earnings, industry-by-occupation matrix, and class of worker (detailed B-tables and collapsed C-tables).",
      caveat = "Detailed B-series industry tables may be unavailable for smaller geographies; collapsed C-series components are included.",
      default_var = "industry_bundle"
    ),
    class_of_worker = list(
      id = "class_of_worker",
      category = c("Industry, Occupation & Class of Worker", "Labor Force & Employment"),
      title = "Class of Worker & Earnings (Private, Non-profit, Government, Self-employed)",
      getter = "get_acs_class_of_worker",
      tables = c("B24080 / C24080", "B24090 / C24090", "B24081 / C24081", "B24082 / C24082", "B24091 / C24091", "B24092 / C24092", "B24060 / C24060"),
      universe = "Civilian employed population 16 years and over",
      components = c(
        "class_of_worker", "class_of_worker_collapsed",
        "class_of_worker_full_time", "class_of_worker_full_time_collapsed",
        "earnings", "earnings_collapsed",
        "earnings_full_time", "earnings_full_time_collapsed",
        "class_by_occupation", "class_by_occupation_collapsed"
      ),
      description = "Private for-profit, non-profit, local/state/federal government, and self-employed worker counts, full-time breakdowns, and earnings (detailed B-tables and collapsed C-tables).",
      caveat = "Detailed B-series class-of-worker tables may be unavailable for smaller geographies; collapsed C-series components are included.",
      default_var = "cow"
    ),
    national_detailed = list(
      id = "national_detailed",
      category = c("Industry, Occupation & Class of Worker"),
      title = "National 500+ Detailed Occupation & Industry (US only)",
      getter = "get_acs_national_detailed",
      tables = c("B24114-B24116", "B24121-B24126", "B24134-B24136"),
      universe = "Civilian employed population 16 years and over (US level)",
      components = c("detailed_occupation", "detailed_industry"),
      description = "Over 500 detailed occupation and industry line items available at the national level.",
      supported_geographies = c("us"),
      caveat = "Tables B24114-B24136 are only published at the US national level (geography = 'us').",
      default_var = "nat_detail"
    ),

    # --- Income, Earnings & Inequality ---
    earnings = list(
      id = "earnings",
      category = c("Income, Earnings & Inequality"),
      title = "Median Earnings by Educational Attainment",
      getter = "get_acs_earnings",
      tables = c("B20004"),
      universe = "Population 25 years and over with earnings",
      components = c("earnings"),
      description = "Median earnings in the past 12 months by educational attainment and sex.",
      default_var = "earnings_bundle"
    ),
    household_income = list(
      id = "household_income",
      category = c("Income, Earnings & Inequality"),
      title = "Household Income Distributions & Medians",
      getter = "get_acs_household_income",
      tables = c("B19001 / C19001", "B19001A-I / C19001A-I", "B19013", "B19013A-I", "B19019", "B19037", "B19049"),
      universe = "Households",
      components = c(
        "income_brackets", "race_ethnicity_brackets",
        "median_income", "median_race_ethnicity",
        "median_by_size", "by_age"
      ),
      description = "Household income brackets, medians, medians by household size, by age of householder, and race/ethnicity companions.",
      default_var = "hh_income"
    ),
    family_income = list(
      id = "family_income",
      category = c("Income, Earnings & Inequality"),
      title = "Family & Nonfamily Income",
      getter = "get_acs_family_income",
      tables = c("B19101 / C19101", "B19101A-I / C19101A-I", "B19113", "B19113A-I", "B19119", "B19121", "B19125", "B19126", "B19131 / C19131", "B19201 / C19201", "B19202", "B19202A-I", "B19215"),
      universe = "Families / Nonfamily households",
      components = c(
        "family_brackets", "family_race_brackets",
        "family_medians", "family_race_medians",
        "family_children", "nonfamily_brackets",
        "nonfamily_medians", "nonfamily_race_medians"
      ),
      description = "Family and nonfamily income brackets, medians by family size/workers/children, and race/ethnicity companions.",
      default_var = "fam_income"
    ),
    income_types = list(
      id = "income_types",
      category = c("Income, Earnings & Inequality"),
      title = "Income Types & Composition",
      getter = "get_acs_income_types",
      tables = c("B19051-B19060", "B19061-B19067", "B19069-B19070"),
      universe = "Households",
      components = c("household_counts", "aggregate_dollars"),
      description = "Household receipt of wage/salary, self-employment, interest/dividends, Social Security, SSI, public assistance, and SNAP.",
      default_var = "inc_types"
    ),
    income_inequality = list(
      id = "income_inequality",
      category = c("Income, Earnings & Inequality"),
      title = "Income Inequality & Distribution",
      getter = "get_acs_income_inequality",
      tables = c("B19080-B19083", "B19301", "B19301A-I", "B19313", "B19313A-I"),
      universe = "Households / Total population",
      components = c(
        "gini_index", "quintile_limits", "quintile_means", "quintile_shares",
        "per_capita_income", "per_capita_race", "aggregate_income", "aggregate_race"
      ),
      description = "Gini index of income inequality, household income quintile limits, shares of aggregate income, and per capita income.",
      default_var = "inequality"
    ),
    individual_income = list(
      id = "individual_income",
      category = c("Income, Earnings & Inequality"),
      title = "Individual Income & Earnings",
      getter = "get_acs_individual_income",
      tables = c("B20001", "B20002", "B20003", "B20005 / C20005", "B20005A-I / C20005A-I", "B20017", "B20017A-I", "B20018", "B19325", "B19326"),
      universe = "Population 15 years and over",
      components = c(
        "earnings_brackets", "earnings_median", "earnings_aggregate",
        "earnings_work_exp", "earnings_work_exp_race",
        "earnings_median_work_exp", "earnings_median_work_exp_race",
        "earnings_full_time", "income_brackets", "income_median"
      ),
      description = "Individual income and earnings distributions, medians by sex, work experience (full-time/year-round), and race/ethnicity.",
      default_var = "ind_income"
    ),

    poverty = list(
      id = "poverty",
      category = c("Income, Earnings & Inequality"),
      title = "Poverty Status, Ratios & Family Characteristics",
      getter = "get_acs_poverty",
      tables = c("B17001-B17026", "B17101"),
      universe = "People, individuals, families, and households for whom poverty status is determined",
      components = c("individual", "unrelated_individuals", "families", "households", "ratios"),
      description = "Poverty status and income-to-poverty ratios by individual, unrelated-individual, family, household, housing, age, sex, education, work experience, and nativity characteristics.",
      default_var = "poverty",
      subtopics = acs_poverty_subtopic_catalog()
    ),
    # --- Education ---
    school_enrollment = list(
      id = "school_enrollment",
      category = c("Education"),
      title = "School Enrollment & Level",
      getter = "get_acs_school_enrollment",
      tables = c("B14001", "B14002 / C14002", "B14003 / C14003", "B14004", "B14005 / C14005", "B14006", "B14007 / C14007", "B14007A-I / C14007A-I"),
      universe = "Population 3 years and over",
      components = c(
        "enrollment_level", "enrollment_detailed", "enrollment_detailed_race",
        "enrollment_type", "enrollment_age", "college_enrollment_age",
        "youth_enrollment_employment", "poverty_enrollment"
      ),
      description = "Enrollment by level (nursery through graduate), public vs. private school, youth enrollment & employment, and poverty.",
      default_var = "enrollment"
    ),
    educational_attainment = list(
      id = "educational_attainment",
      category = c("Education"),
      title = "Educational Attainment",
      getter = "get_acs_educational_attainment",
      tables = c("B15001", "B15002 / C15002", "B15002A-I / C15002A-I", "B15003 / C15003"),
      universe = "Population 18/25 years and over",
      components = c("attainment_age_sex", "attainment_sex", "attainment_race", "attainment_detailed"),
      description = "Detailed 24-category educational attainment, attainment by age and sex, and race/ethnicity companions.",
      default_var = "attainment"
    ),
    field_of_degree = list(
      id = "field_of_degree",
      category = c("Education"),
      title = "Undergraduate Field of Degree & Earnings",
      getter = "get_acs_field_of_degree",
      tables = c("B15010 / C15010", "B15011", "B15012", "B15013", "B15014"),
      universe = "Civilian employed / Bachelor's degree holders 25 years and over",
      components = c("field_broad", "field_detailed", "field_total_reported", "earnings_by_sex", "earnings_by_age"),
      description = "Undergraduate majors (STEM, Business, Education, Humanities, etc.), median earnings by field, and age/sex cross-tabs.",
      default_var = "field_degree"
    ),

    # --- Commuting & Migration ---
    commuting = list(
      id = "commuting",
      category = c("Commuting & Migration"),
      title = "Means of Transportation to Work",
      getter = "get_acs_commuting",
      tables = c("B08301"),
      universe = "Workers 16 years and over",
      components = c("commuting"),
      description = "Means of transportation to work (car, public transit, walk, bicycle, work from home, etc.).",
      default_var = "commuting_bundle"
    ),
    commuting_travel_time = list(
      id = "commuting_travel_time",
      category = c("Commuting & Migration"),
      title = "Commute Travel Time & Departure Time",
      getter = "get_acs_commuting_travel_time",
      tables = c("B08302", "B08303", "B08602", "B08603", "B08011", "B08012", "B08412", "B08013", "B08131", "B08132 / C08132", "B08134 / C08134", "B08135", "B08136 / C08136", "B08532 / C08532", "B08534 / C08534", "B08536 / C08536"),
      universe = "Workers 16 years and over who did not work from home",
      components = c(
        "travel_time_residence", "travel_time_workplace",
        "departure_time_residence", "arrival_time_workplace",
        "departure_time_sex", "travel_time_sex_residence", "travel_time_sex_workplace",
        "travel_time_mode_residence", "travel_time_mode_workplace",
        "departure_time_mode_residence", "arrival_time_mode_workplace",
        "aggregate_travel_time_mode_residence", "aggregate_travel_time_mode_workplace",
        "aggregate_travel_time_total", "aggregate_travel_time_county",
        "aggregate_travel_time_by_travel_time"
      ),
      description = "Travel time to work brackets, aggregate travel time, travel time by transit mode, and departure/arrival time to work.",
      default_var = "travel_time"
    ),
    place_of_work = list(
      id = "place_of_work",
      category = c("Commuting & Migration"),
      title = "Place of Work Geography",
      getter = "get_acs_place_of_work",
      tables = c("B08007", "B08008", "B08009", "B08016 / C08016", "B08017", "B08018", "B08604"),
      universe = "Workers 16 years and over",
      components = c(
        "place_of_work_county", "place_of_work_place", "place_of_work_mcd",
        "place_of_work_msa", "place_of_work_micro", "place_of_work_nonmetro",
        "workplace_worker_pop"
      ),
      description = "Work in state/county/place/MCD of residence vs. outside, MSA/micropolitan commuting flow, and workplace worker population.",
      caveat = "Table B08009 (Minor Civil Divisions) is only published in 12 selected states (CT, ME, MA, MI, NH, NJ, NY, PA, RI, VT, WI, MN).",
      default_var = "place_work"
    ),
    commuting_characteristics = list(
      id = "commuting_characteristics",
      category = c("Commuting & Migration"),
      title = "Commuting Characteristics by Demographics",
      getter = "get_acs_commuting_characteristics",
      tables = c("B08101 / C08101", "B08103", "B08105A-I", "B08119 / C08119", "B08121", "B08122 / C08122", "B08124 / C08124", "B08126 / C08126", "B08128 / C08128", "B08141 / C08141", "B08501 / C08501", "B08503", "B08505A-I", "B08519 / C08519", "B08521", "B08522 / C08522", "B08524 / C08524", "B08526 / C08526", "B08528 / C08528", "B08541 / C08541"),
      universe = "Workers 16 years and over",
      components = c(
        "commuting_age_residence", "commuting_age_workplace",
        "commuting_median_age_residence", "commuting_median_age_workplace",
        "commuting_race_residence", "commuting_race_workplace",
        "commuting_earnings_residence", "commuting_earnings_workplace",
        "commuting_median_earnings_residence", "commuting_median_earnings_workplace",
        "commuting_poverty_residence", "commuting_poverty_workplace",
        "commuting_occupation_residence", "commuting_occupation_workplace",
        "commuting_industry_residence", "commuting_industry_workplace",
        "commuting_class_residence", "commuting_class_workplace",
        "commuting_vehicles_residence", "commuting_vehicles_workplace"
      ),
      description = "Transportation mode crossed by age, race, earnings, poverty, occupation, industry, class of worker, and vehicle availability (residence and workplace).",
      default_var = "commute_char"
    ),
    migration_current = list(
      id = "migration_current",
      category = c("Commuting & Migration"),
      title = "Geographical Mobility (Current Residence)",
      getter = "get_acs_migration_current",
      tables = c("B07001 / C07001", "B07002", "B07003", "B07004A-I", "B07007", "B07008 / C07008", "B07009", "B07010", "B07011", "B07012", "B07013", "B07101", "B07201 / C07201", "B07202", "B07203", "B07204 / C07204"),
      universe = "Population 1 year and over",
      components = c(
        "migration_age", "migration_median_age", "migration_sex", "migration_race",
        "migration_citizenship", "migration_marital", "migration_education",
        "migration_income", "migration_median_income", "migration_poverty",
        "migration_tenure", "migration_region", "migration_msa",
        "migration_micro", "migration_nonmetro", "migration_place"
      ),
      description = "Same house, moved within same county, moved from different county/state/abroad by age, race, education, income, and housing tenure.",
      default_var = "mig_current"
    ),
    migration_prior = list(
      id = "migration_prior",
      category = c("Commuting & Migration"),
      title = "Geographical Mobility (Residence 1 Year Ago)",
      getter = "get_acs_migration_prior",
      tables = c("B07401 / C07401", "B07402", "B07403", "B07404A-I", "B07407", "B07408", "B07409", "B07410", "B07411", "B07412", "B07413"),
      universe = "Population 1 year and over in the US 1 year ago",
      components = c(
        "migration_age", "migration_median_age", "migration_sex", "migration_race",
        "migration_citizenship", "migration_marital", "migration_education",
        "migration_income", "migration_median_income", "migration_poverty",
        "migration_tenure"
      ),
      description = "Out-migration characteristics categorized by location of residence 1 year ago.",
      default_var = "mig_prior"
    )
  )
}
