# ============================================================
# Multiple myeloma burden in Europe
# Script 03 of 07: import and clean GLOBOCAN 2022 and ECIS prevalence
#
# Expected GLOBOCAN inputs:
#   data_raw/globocan/dataset-inc-both-sexes-in-2022-multiple-myeloma.csv
#   data_raw/globocan/dataset-mort-both-sexes-in-2022-multiple-myeloma.csv
#   data_raw/globocan/dataset-inc-male-in-2022-multiple-myeloma.csv
#   data_raw/globocan/dataset-inc-female-in-2022-multiple-myeloma.csv
#   data_raw/globocan/dataset-mort-male-in-2022-multiple-myeloma.csv
#   data_raw/globocan/dataset-mort-female-in-2022-multiple-myeloma.csv
#
# Expected ECIS prevalence input:
#   A prevalence-by-country CSV inside data_raw/ecis/ or data_raw/ECIS/
#
# Main outputs:
#   data_clean/globocan_2022_mm_europe.csv
#   data_clean/ecis_prevalence_2020_mm_europe.csv
# ============================================================

source("scripts/01_project_setup.R")

parse_globocan_file <- function(path, sex_label, outcome = c("incidence", "mortality")) {
  outcome <- match.arg(outcome)
  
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
  
  crude_rate_raw <- if ("crude_rate" %in% names(raw)) raw$crude_rate else NA_real_
  cumulative_risk_raw <- if ("cumulative_risk" %in% names(raw)) raw$cumulative_risk else NA_real_
  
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
    dplyr::select(iso3, country, region, sex, count, ui_low, ui_high, asr, crude_rate, cumulative_risk)
  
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

globocan_2022 <- globocan_incidence %>%
  dplyr::inner_join(globocan_mortality, by = c("iso3", "country", "region", "sex")) %>%
  dplyr::mutate(year = 2022L, source = "GLOBOCAN 2022") %>%
  dplyr::arrange(region, country, sex)

# ---------------------------
# ECIS prevalence
# ---------------------------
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
    regex("prevalence.*country|prevalence_estimates_by_country_summary_table", ignore_case = TRUE)
  )
]

if (length(ecis_candidates) == 0) {
  stop("No ECIS prevalence CSV found inside data_raw/ecis/ or data_raw/ECIS/.", call. = FALSE)
}

summary_candidates <- ecis_candidates[
  stringr::str_detect(basename(ecis_candidates), regex("summary_table", ignore_case = TRUE))
]

path_ecis <- if (length(summary_candidates) > 0) summary_candidates[[1]] else ecis_candidates[[1]]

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
ecis_population_raw <- if ("population" %in% names(ecis_raw)) ecis_raw$population else NA_real_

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

readr::write_csv(globocan_2022, here::here("data_clean", "globocan_2022_mm_europe.csv"))
readr::write_csv(ecis_prevalence_2020, here::here("data_clean", "ecis_prevalence_2020_mm_europe.csv"))

readr::write_csv(
  globocan_2022 %>% dplyr::count(sex, name = "n_country_sex_rows"),
  here::here("outputs", "tables", "globocan_country_coverage.csv")
)

readr::write_csv(
  ecis_prevalence_2020 %>% dplyr::count(source, name = "n_countries"),
  here::here("outputs", "tables", "ecis_country_coverage.csv")
)

message("Saved cleaned GLOBOCAN 2022 and ECIS prevalence 2020 datasets.")