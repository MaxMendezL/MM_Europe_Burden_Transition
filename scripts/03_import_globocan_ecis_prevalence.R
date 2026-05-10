# The Shifting burden of MM in Europe
# 03. GLOBOCAN / ECIS import and setup
# ------------------------------------------------------------

source("scripts/01_project_setup.R")

# ------------------------------------------------------------
# GLOBOCAN 2022
# ------------------------------------------------------------

parse_globocan_file <- function(path, sex_label, outcome = c("incidence", "mortality")) {
  outcome <- match.arg(outcome)
  
  if (!file.exists(path)) {
    stop("GLOBOCAN file not found: ", path, call. = FALSE)
  }
  
  raw <- readr::read_csv(path, show_col_types = FALSE) %>%
    janitor::clean_names()
  
  iso3_raw <- pick_first_existing(raw, c("alpha_3_code", "iso3", "code"), basename(path))
  country_raw <- pick_first_existing(raw, c("label", "country", "name"), basename(path))
  count_raw <- pick_first_existing(raw, c("number_10", "number", "cases", "deaths"), basename(path))
  asr_raw <- pick_first_existing(raw, c("asr_world", "asr", "age_standardized_rate"), basename(path))
  
  ui_low_raw <- if (length(intersect(c("x95_percent_ui_low", "ui_low", "lower_95_ui"), names(raw))) > 0) {
    pick_first_existing(raw, c("x95_percent_ui_low", "ui_low", "lower_95_ui"), basename(path))
  } else {
    rep(NA_real_, nrow(raw))
  }
  
  ui_high_raw <- if (length(intersect(c("x95_percent_ui_high", "ui_high", "upper_95_ui"), names(raw))) > 0) {
    pick_first_existing(raw, c("x95_percent_ui_high", "ui_high", "upper_95_ui"), basename(path))
  } else {
    rep(NA_real_, nrow(raw))
  }
  
  crude_rate_raw <- if ("crude_rate" %in% names(raw)) raw$crude_rate else rep(NA_real_, nrow(raw))
  cumulative_risk_raw <- if ("cumulative_risk" %in% names(raw)) raw$cumulative_risk else rep(NA_real_, nrow(raw))
  
  out <- tibble::tibble(
    iso3 = stringr::str_to_upper(as.character(iso3_raw)),
    country_raw = standardise_country_names(country_raw),
    sex = sex_label,
    count = safe_numeric(count_raw),
    ui_low = safe_numeric(ui_low_raw),
    ui_high = safe_numeric(ui_high_raw),
    asr = safe_numeric(asr_raw),
    crude_rate = safe_numeric(crude_rate_raw),
    cumulative_risk = safe_numeric(cumulative_risk_raw)
  ) %>%
    dplyr::left_join(country_dictionary, by = "iso3") %>%
    dplyr::mutate(country = dplyr::coalesce(country, country_raw)) %>%
    dplyr::filter(iso3 %in% country_dictionary$iso3) %>%
    dplyr::select(
      iso3, country, region, sex,
      count, ui_low, ui_high, asr, crude_rate, cumulative_risk
    )
  
  if (outcome == "incidence") {
    out <- out %>%
      dplyr::rename(
        incidence_cases = count,
        incidence_ui_low = ui_low,
        incidence_ui_high = ui_high,
        incidence_asr = asr,
        incidence_crude_rate = crude_rate,
        incidence_cumulative_risk = cumulative_risk
      )
  }
  
  if (outcome == "mortality") {
    out <- out %>%
      dplyr::rename(
        mortality_deaths = count,
        mortality_ui_low = ui_low,
        mortality_ui_high = ui_high,
        mortality_asr = asr,
        mortality_crude_rate = crude_rate,
        mortality_cumulative_risk = cumulative_risk
      )
  }
  
  out
}

# ------------------------------------------------------------
# Locate GLOBOCAN files
# ------------------------------------------------------------

path_inc_both <- find_first_file(c(
  here::here("data_raw", "globocan", "dataset-inc-both-sexes-in-2022-multiple-myeloma.csv")
))

path_mort_both <- find_first_file(c(
  here::here("data_raw", "globocan", "dataset-mort-both-sexes-in-2022-multiple-myeloma.csv")
))

path_inc_male <- find_first_file(c(
  here::here("data_raw", "globocan", "dataset-inc-male-in-2022-multiple-myeloma.csv"),
  here::here("data_raw", "globocan", "dataset-inc-males-in-2022-multiple-myeloma.csv")
))

path_inc_female <- find_first_file(c(
  here::here("data_raw", "globocan", "dataset-inc-female-in-2022-multiple-myeloma.csv"),
  here::here("data_raw", "globocan", "dataset-inc-females-in-2022-multiple-myeloma.csv")
))

path_mort_male <- find_first_file(c(
  here::here("data_raw", "globocan", "dataset-mort-male-in-2022-multiple-myeloma.csv"),
  here::here("data_raw", "globocan", "dataset-mort-males-in-2022-multiple-myeloma.csv")
))

path_mort_female <- find_first_file(c(
  here::here("data_raw", "globocan", "dataset-mort-female-in-2022-multiple-myeloma.csv"),
  here::here("data_raw", "globocan", "dataset-mort-females-in-2022-multiple-myeloma.csv")
))

# ------------------------------------------------------------
# Log selected GLOBOCAN files
# ------------------------------------------------------------

globocan_file_log <- tibble::tibble(
  source = "GLOBOCAN 2022",
  dataset = c(
    "incidence_both",
    "mortality_both",
    "incidence_male",
    "incidence_female",
    "mortality_male",
    "mortality_female"
  ),
  path = c(
    path_inc_both,
    path_mort_both,
    path_inc_male,
    path_inc_female,
    path_mort_male,
    path_mort_female
  ),
  file_exists = file.exists(path)
)

print(globocan_file_log)

if (any(!globocan_file_log$file_exists)) {
  stop(
    "One or more required GLOBOCAN files are missing: ",
    paste(globocan_file_log$dataset[!globocan_file_log$file_exists], collapse = ", "),
    call. = FALSE
  )
}

# ------------------------------------------------------------
# Parse GLOBOCAN files
# ------------------------------------------------------------

globocan_incidence <- dplyr::bind_rows(
  parse_globocan_file(path_inc_both, sex_label = "Both", outcome = "incidence"),
  parse_globocan_file(path_inc_male, sex_label = "Male", outcome = "incidence"),
  parse_globocan_file(path_inc_female, sex_label = "Female", outcome = "incidence")
)

globocan_mortality <- dplyr::bind_rows(
  parse_globocan_file(path_mort_both, sex_label = "Both", outcome = "mortality"),
  parse_globocan_file(path_mort_male, sex_label = "Male", outcome = "mortality"),
  parse_globocan_file(path_mort_female, sex_label = "Female", outcome = "mortality")
)

assert_unique_keys(globocan_incidence, c("iso3", "sex"), "GLOBOCAN incidence")
assert_unique_keys(globocan_mortality, c("iso3", "sex"), "GLOBOCAN mortality")

# ------------------------------------------------------------
# Combine GLOBOCAN incidence and mortality
# ------------------------------------------------------------

globocan_2022 <- globocan_incidence %>%
  dplyr::full_join(
    globocan_mortality,
    by = c("iso3", "country", "region", "sex")
  ) %>%
  dplyr::mutate(
    year = 2022L,
    source = "GLOBOCAN 2022",
    has_incidence = !is.na(incidence_asr),
    has_mortality = !is.na(mortality_asr),
    globocan_mortality_incidence_ratio = dplyr::if_else(
      !is.na(incidence_asr) & incidence_asr > 0,
      mortality_asr / incidence_asr,
      NA_real_
    )
  ) %>%
  dplyr::arrange(region, country, sex)

globocan_missing_pairs <- globocan_2022 %>%
  dplyr::filter(!has_incidence | !has_mortality) %>%
  dplyr::select(
    iso3, country, region, sex,
    has_incidence, has_mortality
  )

if (nrow(globocan_missing_pairs) > 0) {
  warning(
    "Some GLOBOCAN country-sex rows are missing incidence or mortality values. ",
    "See outputs/tables/globocan_missing_incidence_mortality_pairs.csv",
    call. = FALSE
  )
}

# ------------------------------------------------------------
# ECIS 2020 prevalence
# ------------------------------------------------------------

ecis_root <- dplyr::case_when(
  fs::dir_exists(here::here("data_raw", "ecis")) ~ here::here("data_raw", "ecis"),
  fs::dir_exists(here::here("data_raw", "ECIS")) ~ here::here("data_raw", "ECIS"),
  TRUE ~ NA_character_
)

if (is.na(ecis_root)) {
  stop("No ECIS directory found. Expected either data_raw/ecis/ or data_raw/ECIS/.", call. = FALSE)
}

ecis_candidates <- fs::dir_ls(
  path = ecis_root,
  recurse = TRUE,
  type = "file",
  regexp = "\\.csv$"
)

ecis_candidates <- ecis_candidates[
  stringr::str_detect(
    basename(ecis_candidates),
    stringr::regex(
      "prevalence.*country|prevalence_estimates_by_country_summary_table",
      ignore_case = TRUE
    )
  )
]

if (length(ecis_candidates) == 0) {
  stop("No ECIS prevalence CSV found inside data_raw/ecis/ or data_raw/ECIS/.", call. = FALSE)
}

summary_candidates <- ecis_candidates[
  stringr::str_detect(
    basename(ecis_candidates),
    stringr::regex("summary_table", ignore_case = TRUE)
  )
]

path_ecis <- if (length(summary_candidates) > 0) {
  summary_candidates[[1]]
} else {
  ecis_candidates[[1]]
}

# ------------------------------------------------------------
# Log selected ECIS file
# ------------------------------------------------------------

ecis_file_log <- tibble::tibble(
  source = "ECIS 2020 prevalence",
  dataset = "prevalence_2020",
  path = path_ecis,
  file_exists = file.exists(path_ecis)
)

print(ecis_file_log)

if (!file.exists(path_ecis)) {
  stop("Selected ECIS prevalence file does not exist: ", path_ecis, call. = FALSE)
}

# ------------------------------------------------------------
# Parse ECIS file
# ------------------------------------------------------------

ecis_raw <- readr::read_csv(
  path_ecis,
  skip = 2,
  show_col_types = FALSE
) %>%
  janitor::clean_names()

ecis_country_raw <- pick_first_existing(ecis_raw, c("country", "label"), "ECIS raw")

ecis_cases_raw <- pick_first_existing(
  ecis_raw,
  c("cumulative_number_of_prevalent_cases", "prevalent_cases"),
  "ECIS raw"
)

ecis_prev_raw <- pick_first_existing(
  ecis_raw,
  c("cumulative_proportion_of_prevalent_cases_per_100_000", "prevalence_per_100000"),
  "ECIS raw"
)

ecis_prev_asr_raw <- pick_first_existing(
  ecis_raw,
  c(
    "age_standardized_cumulative_proportion_of_prevalent_cases_per_100_000",
    "prevalence_per_100000_age_standardised",
    "prevalence_asr"
  ),
  "ECIS raw"
)

ecis_population_raw <- if ("population" %in% names(ecis_raw)) {
  ecis_raw$population
} else {
  rep(NA_real_, nrow(ecis_raw))
}

ecis_prevalence_2020 <- tibble::tibble(
  country = standardise_country_names(ecis_country_raw),
  prevalence_cases = safe_numeric(ecis_cases_raw),
  prevalence_per_100000 = safe_numeric(ecis_prev_raw),
  prevalence_asr = safe_numeric(ecis_prev_asr_raw),
  population = safe_numeric(ecis_population_raw)
) %>%
  dplyr::left_join(country_dictionary, by = "country") %>%
  dplyr::filter(!is.na(iso3)) %>%
  dplyr::mutate(
    year = 2020L,
    sex = "Both",
    source = "ECIS 2020"
  ) %>%
  dplyr::select(
    iso3, country, region, sex, year,
    prevalence_cases, prevalence_per_100000,
    prevalence_asr, population, source
  ) %>%
  dplyr::arrange(region, country)

# ------------------------------------------------------------
# Checks!!!
# ------------------------------------------------------------


if (nrow(globocan_2022) == 0) {
  stop("globocan_2022 has 0 rows", call. = FALSE)
}

if (nrow(ecis_prevalence_2020) == 0) {
  stop("ecis_prevalence_2020 has 0 rows", call. = FALSE)
}

external_source_provenance <- dplyr::bind_rows(
  globocan_file_log %>%
    dplyr::mutate(
      year = 2022L,
      purpose = "External-source concordance for incidence and mortality"
    ),
  ecis_file_log %>%
    dplyr::mutate(
      year = 2020L,
      purpose = "External-source concordance for prevalence"
    )
)

# ------------------------------------------------------------
# Save datasets and tables
# ------------------------------------------------------------

readr::write_csv(
  globocan_2022,
  here::here("data_clean", "globocan_2022_mm_europe.csv")
)

readr::write_csv(
  ecis_prevalence_2020,
  here::here("data_clean", "ecis_prevalence_2020_mm_europe.csv")
)

readr::write_csv(
  globocan_2022 %>%
    dplyr::group_by(sex) %>%
    dplyr::summarise(
      n_country_sex_rows = dplyr::n(),
      n_with_incidence = sum(has_incidence, na.rm = TRUE),
      n_with_mortality = sum(has_mortality, na.rm = TRUE),
      n_complete_incidence_mortality = sum(has_incidence & has_mortality, na.rm = TRUE),
      .groups = "drop"
    ),
  here::here("outputs", "tables", "globocan_country_coverage.csv")
)

readr::write_csv(
  globocan_missing_pairs,
  here::here("outputs", "tables", "globocan_missing_incidence_mortality_pairs.csv")
)

readr::write_csv(
  ecis_prevalence_2020 %>%
    dplyr::summarise(
      source = dplyr::first(source),
      n_countries = dplyr::n(),
      n_with_prevalence_cases = sum(!is.na(prevalence_cases)),
      n_with_prevalence_per_100000 = sum(!is.na(prevalence_per_100000)),
      n_with_prevalence_asr = sum(!is.na(prevalence_asr)),
      n_with_population = sum(!is.na(population))
    ),
  here::here("outputs", "tables", "ecis_country_coverage.csv")
)

readr::write_csv(
  external_source_provenance,
  here::here("outputs", "tables", "external_source_provenance.csv")
)

message("Saved cleaned GLOBOCAN 2022 and ECIS prevalence 2020 datasets.")
message("Saved external-source provenance and coverage audit tables.")
