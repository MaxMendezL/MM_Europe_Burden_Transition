# The Shifting burden of MM in Europe
# 05. Main Dataset
# ============================================================

source("scripts/01_project_setup.R")

path_gbd_master <- here::here("data_clean", "gbd_master_mm_europe_2000_2022.csv")
path_globocan   <- here::here("data_clean", "globocan_2022_mm_europe.csv")
path_ecis       <- here::here("data_clean", "ecis_prevalence_2020_mm_europe.csv")

if (!file.exists(path_gbd_master)) stop("Run script 02_import_gbd.R first.", call. = FALSE)
if (!file.exists(path_globocan)) stop("Run script 03_import_globocan_ecis_prevalence.R first.", call. = FALSE)
if (!file.exists(path_ecis)) stop("Run script 03_import_globocan_ecis_prevalence.R first.", call. = FALSE)

gbd_master <- readr::read_csv(path_gbd_master, show_col_types = FALSE)
globocan_2022 <- readr::read_csv(path_globocan, show_col_types = FALSE)
ecis_prevalence_2020 <- readr::read_csv(path_ecis, show_col_types = FALSE)

message("Rows in gbd_master: ", nrow(gbd_master))
message("Rows in globocan_2022: ", nrow(globocan_2022))
message("Rows in ecis_prevalence_2020: ", nrow(ecis_prevalence_2020))

# ------------------------------------------------------------
# 2022 same-year GBD + GLOBOCAN
# ------------------------------------------------------------
gbd_both_2022 <- gbd_master %>%
  dplyr::filter(year == 2022, sex == "Both")

globocan_both_2022 <- globocan_2022 %>%
  dplyr::filter(year == 2022, sex == "Both")

comparison_2022_both <- gbd_both_2022 %>%
  dplyr::left_join(
    globocan_both_2022 %>%
      dplyr::select(
        iso3,
        incidence_cases,
        incidence_asr,
        mortality_deaths,
        mortality_asr
      ),
    by = "iso3"
  ) %>%
  dplyr::arrange(region, country)

comparison_2022_sex <- gbd_master %>%
  dplyr::filter(year == 2022, sex %in% c("Male", "Female")) %>%
  dplyr::left_join(
    globocan_2022 %>%
      dplyr::filter(year == 2022, sex %in% c("Male", "Female")) %>%
      dplyr::select(
        iso3, sex,
        incidence_cases,
        incidence_asr,
        mortality_deaths,
        mortality_asr
      ),
    by = c("iso3", "sex")
  ) %>%
  dplyr::arrange(region, country, sex)

# ------------------------------------------------------------
# 2020 prevalence validation: GBD + ECIS
# ------------------------------------------------------------
gbd_both_2020 <- gbd_master %>%
  dplyr::filter(year == 2020, sex == "Both")

comparison_2020_prevalence_validation <- gbd_both_2020 %>%
  dplyr::left_join(
    ecis_prevalence_2020 %>%
      dplyr::select(
        iso3,
        prevalence_cases,
        prevalence_per_100000,
        prevalence_asr,
        population
      ),
    by = "iso3"
  ) %>%
  dplyr::arrange(region, country)

# ------------------------------------------------------------
# Coverage audit
# ------------------------------------------------------------
coverage_audit <- country_dictionary %>%
  dplyr::mutate(
    in_gbd_2022_both = iso3 %in% unique(gbd_both_2022$iso3),
    in_globocan_2022_both = iso3 %in% unique(globocan_both_2022$iso3),
    in_gbd_2020_both = iso3 %in% unique(gbd_both_2020$iso3),
    in_ecis_2020 = iso3 %in% unique(ecis_prevalence_2020$iso3),
    in_gbd_globocan_2022 = in_gbd_2022_both & in_globocan_2022_both,
    in_gbd_ecis_2020 = in_gbd_2020_both & in_ecis_2020
  ) %>%
  dplyr::arrange(region, country)

# ------------------------------------------------------------
# Main analysis master
# Do NOT filter to source intersections here.
# Keep validation availability as metadata columns only.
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
        in_gbd_ecis_2020
      ),
    by = "iso3"
  )

# ------------------------------------------------------------
# Optional GDP / country ranking covariates
# ------------------------------------------------------------
optional_gdp_path <- here::here("data_clean", "world_bank_country_rankings.csv")

if (file.exists(optional_gdp_path)) {
  gdp_covariates <- readr::read_csv(optional_gdp_path, show_col_types = FALSE) %>%
    janitor::clean_names()
  
  drop_if_present <- intersect(c("country", "region", "sex"), names(gdp_covariates))
  
  if (length(drop_if_present) > 0) {
    gdp_covariates <- gdp_covariates %>%
      dplyr::select(-dplyr::all_of(drop_if_present))
  }
  
  assert_unique_keys(
    data = gdp_covariates,
    keys = c("iso3", "year"),
    data_name = "GDP covariates"
  )
  
  comparison_2022_both <- comparison_2022_both %>%
    dplyr::left_join(gdp_covariates, by = c("iso3", "year"))
  
  comparison_2020_prevalence_validation <- comparison_2020_prevalence_validation %>%
    dplyr::left_join(gdp_covariates, by = c("iso3", "year"))
  
  analysis_master <- analysis_master %>%
    dplyr::left_join(gdp_covariates, by = c("iso3", "year"))
  
  message("Optional GDP / country ranking file detected and joined.")
}

# ------------------------------------------------------------
# Sanity checks
# ------------------------------------------------------------
message("Rows in analysis_master before writing: ", nrow(analysis_master))
message("Rows in comparison_2022_both before writing: ", nrow(comparison_2022_both))
message("Rows in comparison_2020_prevalence_validation before writing: ", nrow(comparison_2020_prevalence_validation))

if (nrow(analysis_master) == 0) {
  stop("analysis_master has 0 rows before writing.", call. = FALSE)
}

stopifnot(any(analysis_master$sex == "Both"))
stopifnot(any(analysis_master$year == 2000))
stopifnot(any(analysis_master$year == 2022))

# ------------------------------------------------------------
# Write outputs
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
  comparison_2020_prevalence_validation,
  here::here("data_clean", "comparison_2020_prevalence_validation.csv")
)

readr::write_csv(
  coverage_audit,
  here::here("outputs", "tables", "source_country_coverage.csv")
)

message("Saved analysis-ready master datasets and split validation datasets.")