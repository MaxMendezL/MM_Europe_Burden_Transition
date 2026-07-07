# The shifting burden of multiple myeloma in Europe
# 05. Build main analysis dataset

source("scripts/01_project_setup.R")

### Input paths

path_gbd_master <- here::here("data_clean", "gbd_master_mm_europe_2000_2022.csv")
path_globocan <- here::here("data_clean", "globocan_2022_mm_europe.csv")
path_ecis <- here::here("data_clean", "ecis_prevalence_2020_mm_europe.csv")
path_wb <- here::here("data_clean", "world_bank_country_rankings.csv")

if (!file.exists(path_gbd_master)) {
  stop("Run script 02_import_gbd.R first. Missing: ", path_gbd_master, call. = FALSE)
}

if (!file.exists(path_globocan)) {
  stop("Run script 03_import_globocan_ecis_prevalence.R first. Missing: ", path_globocan, call. = FALSE)
}

if (!file.exists(path_ecis)) {
  stop("Run script 03_import_globocan_ecis_prevalence.R first. Missing: ", path_ecis, call. = FALSE)
}

### Read cleaned inputs

gbd_master <- readr::read_csv(path_gbd_master, show_col_types = FALSE) %>%
  janitor::clean_names() %>%
  ensure_yll_yld_ratio_aliases()

globocan_2022 <- readr::read_csv(path_globocan, show_col_types = FALSE) %>%
  janitor::clean_names()

ecis_prevalence_2020 <- readr::read_csv(path_ecis, show_col_types = FALSE) %>%
  janitor::clean_names()

message("Rows in gbd_master: ", nrow(gbd_master))
message("Rows in globocan_2022: ", nrow(globocan_2022))
message("Rows in ecis_prevalence_2020: ", nrow(ecis_prevalence_2020))

### Basic input checks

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
  "yll_yld_ratio",
  "yld_share_dalys", "yll_share_dalys"
)

missing_gbd_cols <- setdiff(required_gbd_cols, names(gbd_master))

if (length(missing_gbd_cols) > 0) {
  stop(
    "GBD master is missing required columns: ",
    paste(missing_gbd_cols, collapse = ", "),
    call. = FALSE
  )
}

### 2022 GBD and GLOBOCAN concordance datasets

gbd_both_2022 <- gbd_master %>%
  dplyr::filter(year == 2022, sex == "Both")

globocan_both_2022 <- globocan_2022 %>%
  dplyr::filter(year == 2022, sex == "Both")

globocan_columns_to_keep <- intersect(
  c(
    "iso3",
    "sex",
    "incidence_cases",
    "incidence_ui_low",
    "incidence_ui_high",
    "incidence_asr",
    "incidence_crude_rate",
    "incidence_cumulative_risk",
    "mortality_deaths",
    "mortality_ui_low",
    "mortality_ui_high",
    "mortality_asr",
    "mortality_crude_rate",
    "mortality_cumulative_risk",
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
  ensure_yll_yld_ratio_aliases() %>%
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
  ensure_yll_yld_ratio_aliases() %>%
  dplyr::arrange(region, country, sex)

### 2020 GBD and ECIS prevalence concordance dataset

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
  ensure_yll_yld_ratio_aliases() %>%
  dplyr::arrange(region, country)

### Source coverage audit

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

### Main analysis master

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
  ) %>%
  ensure_yll_yld_ratio_aliases()

### Optional World Bank context variables

if (file.exists(path_wb)) {
  wb_covariates <- readr::read_csv(path_wb, show_col_types = FALSE) %>%
    janitor::clean_names()
  
  assert_unique_keys(
    data = wb_covariates,
    keys = c("iso3", "year"),
    data_name = "World Bank context covariates"
  )
  
  drop_if_present <- intersect(c("country", "region", "sex"), names(wb_covariates))
  
  if (length(drop_if_present) > 0) {
    wb_covariates <- wb_covariates %>%
      dplyr::select(-dplyr::all_of(drop_if_present))
  }
  
  analysis_master <- analysis_master %>%
    dplyr::left_join(wb_covariates, by = c("iso3", "year"))
  
  comparison_2022_both <- comparison_2022_both %>%
    dplyr::left_join(wb_covariates, by = c("iso3", "year"))
  
  comparison_2022_sex <- comparison_2022_sex %>%
    dplyr::left_join(wb_covariates, by = c("iso3", "year"))
  
  comparison_2020_prevalence_concordance <- comparison_2020_prevalence_concordance %>%
    dplyr::left_join(wb_covariates, by = c("iso3", "year"))
  
  has_wb_context <- TRUE
  message("World Bank context variables joined.")
  
} else {
  wb_covariates <- tibble::tibble()
  has_wb_context <- FALSE
  message("No World Bank context file detected.")
}

### Table 1 and Supplementary Table S1

gbd_primary_coverage <- country_dictionary %>%
  dplyr::select(country, iso3, region) %>%
  dplyr::left_join(
    gbd_master %>%
      dplyr::filter(sex == "Both") %>%
      dplyr::group_by(iso3) %>%
      dplyr::summarise(
        gbd_first_year = min(year, na.rm = TRUE),
        gbd_last_year = max(year, na.rm = TRUE),
        gbd_n_years = dplyr::n_distinct(year),
        gbd_complete_2000_2022 =
          gbd_first_year == 2000 &
          gbd_last_year == 2022 &
          gbd_n_years == 23,
        included_in_primary_gbd_analysis = gbd_complete_2000_2022,
        .groups = "drop"
      ),
    by = "iso3"
  ) %>%
  dplyr::mutate(
    gbd_first_year = dplyr::if_else(is.na(gbd_first_year), NA_integer_, as.integer(gbd_first_year)),
    gbd_last_year = dplyr::if_else(is.na(gbd_last_year), NA_integer_, as.integer(gbd_last_year)),
    gbd_n_years = dplyr::if_else(is.na(gbd_n_years), 0L, as.integer(gbd_n_years)),
    gbd_complete_2000_2022 = dplyr::if_else(is.na(gbd_complete_2000_2022), FALSE, gbd_complete_2000_2022),
    included_in_primary_gbd_analysis = dplyr::if_else(
      is.na(included_in_primary_gbd_analysis),
      FALSE,
      included_in_primary_gbd_analysis
    )
  )

globocan_for_s1 <- globocan_2022 %>%
  dplyr::group_by(iso3) %>%
  dplyr::summarise(
    globocan_2022_available = any(sex == "Both" & has_incidence & has_mortality, na.rm = TRUE),
    globocan_incidence_2022_available = any(sex == "Both" & has_incidence, na.rm = TRUE),
    globocan_mortality_2022_available = any(sex == "Both" & has_mortality, na.rm = TRUE),
    .groups = "drop"
  )

ecis_for_s1 <- ecis_prevalence_2020 %>%
  dplyr::group_by(iso3) %>%
  dplyr::summarise(
    ecis_prevalence_2020_available = any(!is.na(prevalence_asr) | !is.na(prevalence_cases), na.rm = TRUE),
    ecis_prevalence_asr_2020_available = any(!is.na(prevalence_asr), na.rm = TRUE),
    .groups = "drop"
  )

path_ecis_hist_coverage <- dplyr::case_when(
  file.exists(here::here("outputs", "tables", "ecis_historical_country_coverage.csv")) ~
    here::here("outputs", "tables", "ecis_historical_country_coverage.csv"),
  file.exists(here::here("outputs", "tables", "table_s0_ecis_historical_country_coverage.csv")) ~
    here::here("outputs", "tables", "table_s0_ecis_historical_country_coverage.csv"),
  TRUE ~ NA_character_
)

ecis_hist_for_s1 <- if (!is.na(path_ecis_hist_coverage) && file.exists(path_ecis_hist_coverage)) {
  readr::read_csv(path_ecis_hist_coverage, show_col_types = FALSE) %>%
    janitor::clean_names() %>%
    dplyr::select(
      iso3,
      dplyr::any_of(c(
        "ecis_historical_large_available",
        "ecis_historical_large_first_year",
        "ecis_historical_large_last_year",
        "ecis_age_specific_available",
        "ecis_age_specific_first_year",
        "ecis_age_specific_last_year"
      ))
    )
} else {
  tibble::tibble(
    iso3 = character(),
    ecis_historical_large_available = logical(),
    ecis_historical_large_first_year = integer(),
    ecis_historical_large_last_year = integer(),
    ecis_age_specific_available = logical(),
    ecis_age_specific_first_year = integer(),
    ecis_age_specific_last_year = integer()
  )
}

wb_for_s1 <- if (has_wb_context) {
  wb_covariates %>%
    dplyr::group_by(iso3) %>%
    dplyr::summarise(
      health_exp_available = any(!is.na(health_exp_pc), na.rm = TRUE),
      health_exp_complete_2000_2022 =
        dplyr::n_distinct(year[year %in% 2000:2022]) == 23 &&
        all(!is.na(health_exp_pc[year %in% 2000:2022])),
      gdp_available = if ("gdp_pc_ppp_constant" %in% names(wb_covariates)) {
        any(!is.na(gdp_pc_ppp_constant), na.rm = TRUE)
      } else {
        FALSE
      },
      gdp_complete_2000_2022 = if ("gdp_pc_ppp_constant" %in% names(wb_covariates)) {
        dplyr::n_distinct(year[year %in% 2000:2022]) == 23 &&
          all(!is.na(gdp_pc_ppp_constant[year %in% 2000:2022]))
      } else {
        FALSE
      },
      health_exp_pc_2022 = if ("health_exp_pc" %in% names(wb_covariates)) {
        health_exp_pc[year == 2022][1]
      } else {
        NA_real_
      },
      gdp_pc_ppp_constant_2022 = if ("gdp_pc_ppp_constant" %in% names(wb_covariates)) {
        gdp_pc_ppp_constant[year == 2022][1]
      } else {
        NA_real_
      },
      .groups = "drop"
    )
} else {
  tibble::tibble(
    iso3 = character(),
    health_exp_available = logical(),
    health_exp_complete_2000_2022 = logical(),
    gdp_available = logical(),
    gdp_complete_2000_2022 = logical(),
    health_exp_pc_2022 = numeric(),
    gdp_pc_ppp_constant_2022 = numeric()
  )
}

table_s1_country_inclusion_source_availability <- gbd_primary_coverage %>%
  dplyr::left_join(globocan_for_s1, by = "iso3") %>%
  dplyr::left_join(ecis_for_s1, by = "iso3") %>%
  dplyr::left_join(ecis_hist_for_s1, by = "iso3") %>%
  dplyr::left_join(wb_for_s1, by = "iso3") %>%
  dplyr::mutate(
    dplyr::across(where(is.logical), ~ dplyr::if_else(is.na(.x), FALSE, .x)),
    notes = dplyr::case_when(
      iso3 == "ROU" & !included_in_primary_gbd_analysis ~
        "Included in prespecified country framework but not in primary GBD analysis because complete estimates were unavailable in the downloaded primary dataset",
      !included_in_primary_gbd_analysis ~
        "Not included in primary GBD analysis because complete estimates were unavailable in the downloaded primary dataset",
      TRUE ~ NA_character_
    )
  ) %>%
  dplyr::arrange(region, country)

table_1_country_source_availability <- table_s1_country_inclusion_source_availability %>%
  dplyr::filter(included_in_primary_gbd_analysis) %>%
  dplyr::select(
    country,
    iso3,
    region,
    included_in_primary_gbd_analysis,
    globocan_2022_available,
    ecis_prevalence_2020_available,
    ecis_historical_large_available,
    health_exp_complete_2000_2022,
    gdp_complete_2000_2022,
    health_exp_pc_2022,
    gdp_pc_ppp_constant_2022
  ) %>%
  dplyr::arrange(region, country)

table_s1_out <- table_s1_country_inclusion_source_availability %>%
  logical_to_yes_no()

table_1_out <- table_1_country_source_availability %>%
  logical_to_yes_no()

### Sanity checks

message("Rows in analysis_master before writing: ", nrow(analysis_master))
message("Rows in comparison_2022_both before writing: ", nrow(comparison_2022_both))
message("Rows in comparison_2022_sex before writing: ", nrow(comparison_2022_sex))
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

### Analysis source summary

primary_country_count <- analysis_master %>%
  dplyr::filter(sex == "Both") %>%
  dplyr::summarise(n = dplyr::n_distinct(iso3)) %>%
  dplyr::pull(n)

analysis_source_summary <- tibble::tibble(
  item = c(
    "Rows in analysis master",
    "Countries in primary both-sex analysis",
    "Countries in prespecified country framework",
    "Countries with GBD 2022 both-sex estimates",
    "Countries with GLOBOCAN 2022 both-sex estimates",
    "Countries with ECIS 2020 prevalence estimates",
    "World Bank context joined",
    "Years in primary analysis",
    "Canonical burden-composition metric"
  ),
  value = c(
    as.character(nrow(analysis_master)),
    as.character(primary_country_count),
    as.character(dplyr::n_distinct(country_dictionary$iso3)),
    as.character(sum(coverage_audit$in_gbd_2022_both, na.rm = TRUE)),
    as.character(sum(coverage_audit$in_globocan_2022_both, na.rm = TRUE)),
    as.character(sum(coverage_audit$in_ecis_2020, na.rm = TRUE)),
    ifelse(has_wb_context, "Yes", "No"),
    paste0(min(analysis_master$year, na.rm = TRUE), "-", max(analysis_master$year, na.rm = TRUE)),
    "yll_yld_ratio"
  )
)

### Write outputs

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

write_table(
  coverage_audit,
  "source_country_coverage.csv"
)

write_table(
  source_coverage_summary,
  "source_country_coverage_summary.csv"
)

write_table(
  source_coverage_by_region,
  "source_country_coverage_by_region.csv"
)

write_table(
  table_1_out,
  "table_1_country_source_availability.csv"
)

write_table(
  table_s1_out,
  "table_s1_country_inclusion_source_availability.csv"
)

write_table(
  analysis_source_summary,
  "analysis_source_summary.csv"
)

write_run_log(
  script_name = "05_build_master_dataset.R",
  notes = c(
    paste0("Rows in analysis_master: ", nrow(analysis_master)),
    paste0("Countries in primary both-sex analysis: ", primary_country_count),
    paste0("World Bank context joined: ", ifelse(has_wb_context, "Yes", "No")),
    "Table 1 and Supplementary Table S1 source-availability files created.",
    "No table_s0 outputs are created by this script."
  )
)

message("Saved analysis-ready master dataset and external-source concordance datasets.")
message("Saved Table 1 and Supplementary Table S1 source-availability files.")