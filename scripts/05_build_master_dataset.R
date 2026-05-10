# The Shifting burden of MM in Europe
# 05. Build main analysis dataset
# ------------------------------------------------------------

source("scripts/01_project_setup.R")

# ------------------------------------------------------------
# 1) Input paths
# ------------------------------------------------------------
path_gbd_master <- here::here("data_clean", "gbd_master_mm_europe_2000_2022.csv")
path_globocan   <- here::here("data_clean", "globocan_2022_mm_europe.csv")
path_ecis       <- here::here("data_clean", "ecis_prevalence_2020_mm_europe.csv")

if (!file.exists(path_gbd_master)) {
  stop("Run script 02_import_gbd.R first.", call. = FALSE)
}

if (!file.exists(path_globocan)) {
  stop("Run script 03_import_globocan_ecis_prevalence.R first.", call. = FALSE)
}

if (!file.exists(path_ecis)) {
  stop("Run script 03_import_globocan_ecis_prevalence.R first.", call. = FALSE)
}

# ------------------------------------------------------------
# 2) Read cleaned inputs
# ------------------------------------------------------------
gbd_master <- readr::read_csv(path_gbd_master, show_col_types = FALSE) %>%
  janitor::clean_names()

globocan_2022 <- readr::read_csv(path_globocan, show_col_types = FALSE) %>%
  janitor::clean_names()

ecis_prevalence_2020 <- readr::read_csv(path_ecis, show_col_types = FALSE) %>%
  janitor::clean_names()

message("Rows in gbd_master: ", nrow(gbd_master))
message("Rows in globocan_2022: ", nrow(globocan_2022))
message("Rows in ecis_prevalence_2020: ", nrow(ecis_prevalence_2020))

# ------------------------------------------------------------
# 3) Basic input checks
# ------------------------------------------------------------
assert_unique_keys(
  data = gbd_master,
  keys = c("iso3", "sex", "year"),
  data_name = "GBD master"
)

assert_unique_keys(
  data = globocan_2022,
  keys = c("iso3", "sex"),
  data_name = "GLOBOCAN 2022"
)

assert_unique_keys(
  data = ecis_prevalence_2020,
  keys = c("iso3", "sex", "year"),
  data_name = "ECIS prevalence 2020"
)

required_gbd_cols <- c(
  "iso3", "country", "region", "sex", "year",
  "incidence_rate", "prevalence_rate", "deaths_rate",
  "dalys_rate", "yll_rate", "yld_rate",
  "fatal_to_chronic_ratio", "yld_share_dalys", "yll_share_dalys"
)

missing_gbd_cols <- setdiff(required_gbd_cols, names(gbd_master))

if (length(missing_gbd_cols) > 0) {
  stop(
    "GBD master is missing required columns: ",
    paste(missing_gbd_cols, collapse = ", "),
    call. = FALSE
  )
}

# ------------------------------------------------------------
# 4) 2022 same-year GBD + GLOBOCAN concordance datasets
# ------------------------------------------------------------
gbd_both_2022 <- gbd_master %>%
  dplyr::filter(year == 2022, sex == "Both")

globocan_both_2022 <- globocan_2022 %>%
  dplyr::filter(year == 2022, sex == "Both")

globocan_columns_to_keep <- intersect(
  c(
    "iso3",
    "sex",
    "incidence_cases",
    "incidence_asr",
    "mortality_deaths",
    "mortality_asr",
    "has_incidence",
    "has_mortality",
    "globocan_mortality_incidence_ratio"
  ),
  names(globocan_2022)
)

comparison_2022_both <- gbd_both_2022 %>%
  dplyr::left_join(
    globocan_both_2022 %>%
      dplyr::select(dplyr::all_of(setdiff(globocan_columns_to_keep, "sex"))),
    by = "iso3"
  ) %>%
  dplyr::mutate(
    has_gbd_2022 = TRUE,
    has_globocan_2022 = !is.na(incidence_asr) | !is.na(mortality_asr),
    concordance_source_pair = "GBD 2022 + GLOBOCAN 2022"
  ) %>%
  dplyr::arrange(region, country)

comparison_2022_sex <- gbd_master %>%
  dplyr::filter(year == 2022, sex %in% c("Male", "Female")) %>%
  dplyr::left_join(
    globocan_2022 %>%
      dplyr::filter(year == 2022, sex %in% c("Male", "Female")) %>%
      dplyr::select(dplyr::all_of(globocan_columns_to_keep)),
    by = c("iso3", "sex")
  ) %>%
  dplyr::mutate(
    has_gbd_2022 = TRUE,
    has_globocan_2022 = !is.na(incidence_asr) | !is.na(mortality_asr),
    concordance_source_pair = "GBD 2022 + GLOBOCAN 2022"
  ) %>%
  dplyr::arrange(region, country, sex)

# ------------------------------------------------------------
# 5) 2020 prevalence concordance: GBD + ECIS
# ------------------------------------------------------------
gbd_both_2020 <- gbd_master %>%
  dplyr::filter(year == 2020, sex == "Both")

comparison_2020_prevalence_concordance <- gbd_both_2020 %>%
  dplyr::left_join(
    ecis_prevalence_2020 %>%
      dplyr::select(
        iso3,
        ecis_prevalence_cases = prevalence_cases,
        ecis_prevalence_per_100000 = prevalence_per_100000,
        ecis_prevalence_asr = prevalence_asr,
        ecis_population = population,
        ecis_source = source
      ),
    by = "iso3"
  ) %>%
  dplyr::mutate(
    has_gbd_2020 = TRUE,
    has_ecis_2020 = !is.na(ecis_prevalence_cases) |
      !is.na(ecis_prevalence_per_100000) |
      !is.na(ecis_prevalence_asr),
    concordance_source_pair = "GBD 2020 + ECIS 2020"
  ) %>%
  dplyr::arrange(region, country)

# ------------------------------------------------------------
# 6) Source coverage audit
# ------------------------------------------------------------
coverage_audit <- country_dictionary %>%
  dplyr::mutate(
    in_gbd_2022_both = iso3 %in% unique(gbd_both_2022$iso3),
    in_globocan_2022_both = iso3 %in% unique(globocan_both_2022$iso3),
    in_gbd_2020_both = iso3 %in% unique(gbd_both_2020$iso3),
    in_ecis_2020 = iso3 %in% unique(ecis_prevalence_2020$iso3),
    in_gbd_globocan_2022 = in_gbd_2022_both & in_globocan_2022_both,
    in_gbd_ecis_2020 = in_gbd_2020_both & in_ecis_2020,
    all_external_sources_available = in_gbd_globocan_2022 & in_gbd_ecis_2020
  ) %>%
  dplyr::arrange(region, country)

source_coverage_summary <- coverage_audit %>%
  dplyr::summarise(
    n_countries_dictionary = dplyr::n(),
    n_in_gbd_2022_both = sum(in_gbd_2022_both, na.rm = TRUE),
    n_in_globocan_2022_both = sum(in_globocan_2022_both, na.rm = TRUE),
    n_in_gbd_globocan_2022 = sum(in_gbd_globocan_2022, na.rm = TRUE),
    n_in_gbd_2020_both = sum(in_gbd_2020_both, na.rm = TRUE),
    n_in_ecis_2020 = sum(in_ecis_2020, na.rm = TRUE),
    n_in_gbd_ecis_2020 = sum(in_gbd_ecis_2020, na.rm = TRUE),
    n_all_external_sources_available = sum(all_external_sources_available, na.rm = TRUE)
  )

source_coverage_by_region <- coverage_audit %>%
  dplyr::group_by(region) %>%
  dplyr::summarise(
    n_countries = dplyr::n(),
    n_in_gbd_2022_both = sum(in_gbd_2022_both, na.rm = TRUE),
    n_in_globocan_2022_both = sum(in_globocan_2022_both, na.rm = TRUE),
    n_in_gbd_globocan_2022 = sum(in_gbd_globocan_2022, na.rm = TRUE),
    n_in_ecis_2020 = sum(in_ecis_2020, na.rm = TRUE),
    n_in_gbd_ecis_2020 = sum(in_gbd_ecis_2020, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  dplyr::arrange(region)

# ------------------------------------------------------------
# 7) Main analysis master
# Do NOT filter to source intersections here.
# Keep source availability as metadata only.
# ------------------------------------------------------------
analysis_master <- gbd_master %>%
  dplyr::left_join(
    coverage_audit %>%
      dplyr::select(
        iso3,
        in_gbd_2022_both,
        in_globocan_2022_both,
        in_gbd_2020_both,
        in_ecis_2020,
        in_gbd_globocan_2022,
        in_gbd_ecis_2020,
        all_external_sources_available
      ),
    by = "iso3"
  )

# ------------------------------------------------------------
# 8) Optional health-expenditure / country ranking covariates
# ------------------------------------------------------------
optional_health_exp_path <- here::here("data_clean", "world_bank_country_rankings.csv")

if (file.exists(optional_health_exp_path)) {
  health_exp_covariates <- readr::read_csv(optional_health_exp_path, show_col_types = FALSE) %>%
    janitor::clean_names()
  
  drop_if_present <- intersect(c("country", "region", "sex"), names(health_exp_covariates))
  
  if (length(drop_if_present) > 0) {
    health_exp_covariates <- health_exp_covariates %>%
      dplyr::select(-dplyr::all_of(drop_if_present))
  }
  
  assert_unique_keys(
    data = health_exp_covariates,
    keys = c("iso3", "year"),
    data_name = "Health expenditure covariates"
  )
  
  comparison_2022_both <- comparison_2022_both %>%
    dplyr::left_join(health_exp_covariates, by = c("iso3", "year"))
  
  comparison_2020_prevalence_concordance <- comparison_2020_prevalence_concordance %>%
    dplyr::left_join(health_exp_covariates, by = c("iso3", "year"))
  
  analysis_master <- analysis_master %>%
    dplyr::left_join(health_exp_covariates, by = c("iso3", "year"))
  
  message("Optional health-expenditure / country-ranking file detected and joined.")
} else {
  message("No optional health-expenditure / country-ranking file detected.")
}

# ------------------------------------------------------------
# 9) Sanity checks
# ------------------------------------------------------------
message("Rows in analysis_master before writing: ", nrow(analysis_master))
message("Rows in comparison_2022_both before writing: ", nrow(comparison_2022_both))
message("Rows in comparison_2020_prevalence_concordance before writing: ", nrow(comparison_2020_prevalence_concordance))

if (nrow(analysis_master) == 0) {
  stop("analysis_master has 0 rows before writing.", call. = FALSE)
}

stopifnot(any(analysis_master$sex == "Both"))
stopifnot(any(analysis_master$year == 2000))
stopifnot(any(analysis_master$year == 2022))

assert_unique_keys(
  data = analysis_master,
  keys = c("iso3", "sex", "year"),
  data_name = "analysis_master"
)

assert_unique_keys(
  data = comparison_2022_both,
  keys = c("iso3"),
  data_name = "comparison_2022_both"
)

assert_unique_keys(
  data = comparison_2022_sex,
  keys = c("iso3", "sex"),
  data_name = "comparison_2022_sex"
)

assert_unique_keys(
  data = comparison_2020_prevalence_concordance,
  keys = c("iso3"),
  data_name = "comparison_2020_prevalence_concordance"
)

# ------------------------------------------------------------
# 10) Write outputs
# ------------------------------------------------------------
readr::write_csv(
  analysis_master,
  here::here("data_clean", "analysis_master_mm_europe_2000_2022.csv")
)

readr::write_csv(
  comparison_2022_both,
  here::here("data_clean", "comparison_2022_both_mm_sources.csv")
)

readr::write_csv(
  comparison_2022_sex,
  here::here("data_clean", "comparison_2022_sex_mm_sources.csv")
)

readr::write_csv(
  comparison_2020_prevalence_concordance,
  here::here("data_clean", "comparison_2020_prevalence_concordance.csv")
)

readr::write_csv(
  coverage_audit,
  here::here("outputs", "tables", "source_country_coverage.csv")
)

readr::write_csv(
  source_coverage_summary,
  here::here("outputs", "tables", "source_country_coverage_summary.csv")
)

readr::write_csv(
  source_coverage_by_region,
  here::here("outputs", "tables", "source_country_coverage_by_region.csv")
)

message("Saved analysis-ready master dataset and external-source concordance datasets.")
message("Saved source coverage audit tables.")