# The shifting burden of multiple myeloma in Europe
# 03. GLOBOCAN and ECIS import

source("scripts/01_project_setup.R")


### Helpers
find_optional_file <- function(candidates) {
  existing <- candidates[file.exists(candidates)]
  
  if (length(existing) == 0) {
    return(NA_character_)
  }
  
  existing[[1]]
}

parse_globocan_file <- function(path, sex_label, outcome = c("incidence", "mortality")) {
  outcome <- match.arg(outcome)
  
  if (is.na(path) || !file.exists(path)) {
    stop("GLOBOCAN file not found: ", path, call. = FALSE)
  }
  
  raw <- readr::read_csv(path, show_col_types = FALSE) %>%
    janitor::clean_names()
  
  iso3_raw <- pick_first_existing(
    raw,
    c("alpha_3_code", "iso3", "code"),
    basename(path) )
  
  country_raw <- pick_first_existing(
    raw,
    c("label", "country", "name"),
    basename(path))
  
  count_raw <- pick_first_existing(
    raw,
    c("number_10", "number", "cases", "deaths"),
    basename(path))
  
  asr_raw <- pick_first_existing(
    raw,
    c("asr_world", "asr", "age_standardized_rate"),
    basename(path))
  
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
  
  crude_rate_raw <- if ("crude_rate" %in% names(raw)) {
    raw$crude_rate
  } else {
    rep(NA_real_, nrow(raw))
  }
  
  cumulative_risk_raw <- if ("cumulative_risk" %in% names(raw)) {
    raw$cumulative_risk
  } else {
    rep(NA_real_, nrow(raw))
  }
  
  out <- tibble::tibble(
    iso3 = stringr::str_to_upper(as.character(iso3_raw)),
    country_raw = standardise_country_names(country_raw),
    sex = sex_label,
    count = safe_numeric(count_raw),
    ui_low = safe_numeric(ui_low_raw),
    ui_high = safe_numeric(ui_high_raw),
    asr = safe_numeric(asr_raw),
    crude_rate = safe_numeric(crude_rate_raw),
    cumulative_risk = safe_numeric(cumulative_risk_raw),
    source_file = basename(path)) %>%
    
    dplyr::left_join(country_dictionary %>%dplyr::select(country, iso3, region),by = "iso3") %>%
    dplyr::mutate(country = dplyr::coalesce(country, country_raw),in_project_dictionary = iso3 %in% country_dictionary$iso3) %>%
    dplyr::filter(in_project_dictionary) %>%
    dplyr::select(iso3, country, region, sex, count, ui_low, ui_high, asr, crude_rate, cumulative_risk, source_file)
  
  if (outcome == "incidence") {
    out <- out %>%
      dplyr::rename(
        incidence_cases = count,
        incidence_ui_low = ui_low,
        incidence_ui_high = ui_high,
        incidence_asr = asr,
        incidence_crude_rate = crude_rate,
        incidence_cumulative_risk = cumulative_risk,
        incidence_source_file = source_file)
  }
  
  if (outcome == "mortality") {
    out <- out %>%
      dplyr::rename(
        mortality_deaths = count,
        mortality_ui_low = ui_low,
        mortality_ui_high = ui_high,
        mortality_asr = asr,
        mortality_crude_rate = crude_rate,
        mortality_cumulative_risk = cumulative_risk,
        mortality_source_file = source_file)
  }
  
  out
}


### Locate GLOBOCAN files
path_inc_both <- find_first_file(c(
  here::here("data_raw", "globocan", "dataset-inc-both-sexes-in-2022-multiple-myeloma.csv"),
  here::here("data_raw", "dataset-inc-both-sexes-in-2022-multiple-myeloma.csv")
))

path_mort_both <- find_first_file(c(
  here::here("data_raw", "globocan", "dataset-mort-both-sexes-in-2022-multiple-myeloma.csv"),
  here::here("data_raw", "dataset-mort-both-sexes-in-2022-multiple-myeloma.csv")
))

path_inc_male <- find_optional_file(c(
  here::here("data_raw", "globocan", "dataset-inc-male-in-2022-multiple-myeloma.csv"),
  here::here("data_raw", "globocan", "dataset-inc-males-in-2022-multiple-myeloma.csv"),
  here::here("data_raw", "dataset-inc-male-in-2022-multiple-myeloma.csv"),
  here::here("data_raw", "dataset-inc-males-in-2022-multiple-myeloma.csv")
))

path_inc_female <- find_optional_file(c(
  here::here("data_raw", "globocan", "dataset-inc-female-in-2022-multiple-myeloma.csv"),
  here::here("data_raw", "globocan", "dataset-inc-females-in-2022-multiple-myeloma.csv"),
  here::here("data_raw", "dataset-inc-female-in-2022-multiple-myeloma.csv"),
  here::here("data_raw", "dataset-inc-females-in-2022-multiple-myeloma.csv")
))

path_mort_male <- find_optional_file(c(
  here::here("data_raw", "globocan", "dataset-mort-male-in-2022-multiple-myeloma.csv"),
  here::here("data_raw", "globocan", "dataset-mort-males-in-2022-multiple-myeloma.csv"),
  here::here("data_raw", "dataset-mort-male-in-2022-multiple-myeloma.csv"),
  here::here("data_raw", "dataset-mort-males-in-2022-multiple-myeloma.csv")
))

path_mort_female <- find_optional_file(c(
  here::here("data_raw", "globocan", "dataset-mort-female-in-2022-multiple-myeloma.csv"),
  here::here("data_raw", "globocan", "dataset-mort-females-in-2022-multiple-myeloma.csv"),
  here::here("data_raw", "dataset-mort-female-in-2022-multiple-myeloma.csv"),
  here::here("data_raw", "dataset-mort-females-in-2022-multiple-myeloma.csv")
))

globocan_file_log <- tibble::tibble(
  source = "GLOBOCAN 2022",
  dataset = c("incidence_both","mortality_both","incidence_male","incidence_female","mortality_male","mortality_female"),
  sex = c("Both", "Both", "Male", "Female", "Male", "Female"),
  outcome = c("incidence", "mortality", "incidence", "incidence", "mortality", "mortality"),
  path = c( path_inc_both,path_mort_both,path_inc_male,path_inc_female,path_mort_male,path_mort_female)) %>%
  dplyr::mutate(file_exists = !is.na(path) & file.exists(path),required_for_primary_concordance = sex == "Both")

if (any(globocan_file_log$required_for_primary_concordance & !globocan_file_log$file_exists)) {
  stop(
    "Required both-sex GLOBOCAN files are missing: ",
    paste(globocan_file_log$dataset[globocan_file_log$required_for_primary_concordance & !globocan_file_log$file_exists],collapse = ", "),
    call. = FALSE)
}


### Parse GLOBOCAN files
globocan_incidence_specs <- globocan_file_log %>% dplyr::filter(outcome == "incidence", file_exists) %>%  dplyr::select(sex, path)
globocan_mortality_specs <- globocan_file_log %>% dplyr::filter(outcome == "mortality", file_exists) %>% dplyr::select(sex, path)
globocan_incidence <- purrr::map2_dfr(globocan_incidence_specs$path, globocan_incidence_specs$sex, ~ parse_globocan_file(.x, sex_label = .y, outcome = "incidence"))
globocan_mortality <- purrr::map2_dfr(globocan_mortality_specs$path, globocan_mortality_specs$sex, ~ parse_globocan_file(.x, sex_label = .y, outcome = "mortality"))

assert_unique_keys(globocan_incidence, c("iso3", "sex"),"GLOBOCAN incidence")

assert_unique_keys(globocan_mortality, c("iso3", "sex"), "GLOBOCAN mortality")

globocan_2022 <- globocan_incidence %>%
  dplyr::full_join(globocan_mortality, by = c("iso3", "country", "region", "sex")) %>%
  dplyr::mutate(year = 2022L, source = "GLOBOCAN 2022", has_incidence = !is.na(incidence_asr), has_mortality = !is.na(mortality_asr),
    globocan_mortality_incidence_ratio = dplyr::if_else( !is.na(incidence_asr) & incidence_asr > 0, mortality_asr / incidence_asr, NA_real_)) %>%
  dplyr::arrange(region, country, sex)

assert_unique_keys(globocan_2022,c("iso3", "sex"),"GLOBOCAN combined")

globocan_missing_pairs <- globocan_2022 %>% dplyr::filter(!has_incidence | !has_mortality) %>% dplyr::select(iso3, country, region, sex,has_incidence, has_mortality)

globocan_coverage <- globocan_2022 %>%
  dplyr::group_by(sex) %>%
  dplyr::summarise( n_country_sex_rows = dplyr::n(), n_with_incidence = sum(has_incidence, na.rm = TRUE), n_with_mortality = sum(has_mortality, na.rm = TRUE),
    n_complete_incidence_mortality = sum(has_incidence & has_mortality, na.rm = TRUE), .groups = "drop") %>%
  dplyr::arrange(sex)

globocan_country_coverage <- country_dictionary %>%
  dplyr::select(country, iso3, region) %>%
  dplyr::left_join(
    globocan_2022 %>% dplyr::group_by(country, iso3, region) %>%
      dplyr::summarise( 
        globocan_sexes_available = paste(sort(unique(sex)), collapse = "; "), 
        globocan_has_incidence = any(has_incidence, na.rm = TRUE),
        globocan_has_mortality = any(has_mortality, na.rm = TRUE), 
        globocan_has_both = any(sex == "Both" & has_incidence & has_mortality, na.rm = TRUE),
        .groups = "drop"), by = c("country", "iso3", "region") ) %>%
  dplyr::mutate(
    globocan_available = !is.na(globocan_sexes_available),
    globocan_has_incidence = dplyr::if_else(is.na(globocan_has_incidence), FALSE, globocan_has_incidence),
    globocan_has_mortality = dplyr::if_else(is.na(globocan_has_mortality), FALSE, globocan_has_mortality),
    globocan_has_both = dplyr::if_else(is.na(globocan_has_both), FALSE, globocan_has_both)) %>%
  dplyr::arrange(region, country)


### ECIS 2020 prevalence
ecis_roots <- here::here("data_raw", c("ecis", "ECIS"))
ecis_roots <- ecis_roots[fs::dir_exists(ecis_roots)]
ecis_candidates <- unlist(lapply(ecis_roots, function(root)
  as.character(fs::dir_ls(root, recurse = TRUE, type = "file", regexp = "\\.csv$"))), use.names = FALSE)

ecis_candidates <- ecis_candidates[
  stringr::str_detect(basename(ecis_candidates),stringr::regex("prevalence.*country|prevalence_estimates_by_country_summary_table",
      ignore_case = TRUE) )]

if (length(ecis_candidates) == 0) {
  stop("No ECIS prevalence CSV found inside data_raw/ecis/ or data_raw/ECIS/.", call. = FALSE)
}

ecis_explicit <- Sys.getenv("MM_ECIS_FILE", source_metadata$ecis$file)
path_ecis <- select_input_file(ecis_candidates, explicit = ecis_explicit, label = "ECIS prevalence export")
check_source_metadata(source_metadata, "ecis")
record_input(path_ecis, "ECIS prevalence", source_metadata$ecis[setdiff(names(source_metadata$ecis), "file")])

ecis_file_log <- tibble::tibble(source = "ECIS 2020 prevalence", dataset = "prevalence_2020", path = path_ecis, file_exists = file.exists(path_ecis))

if (!file.exists(path_ecis)) {
  stop("Selected ECIS prevalence file does not exist: ", path_ecis, call. = FALSE)
}

source(here::here("R", "raw_source_reconciliation.R"))
ecis_raw <- read_ecis_summary(path_ecis)

ecis_country_raw <- pick_first_existing(ecis_raw,c("country", "label"),"ECIS raw")

ecis_mapping_audit <- audit_country_mapping(as.character(ecis_country_raw),
  standardise_country_names(ecis_country_raw), country_dictionary)
write_table(ecis_mapping_audit, "ecis_country_mapping_audit.csv")
if (any(!ecis_mapping_audit$retained_in_national_comparison))
  warning("Some ECIS country labels were excluded. See ecis_country_mapping_audit.csv for the original labels.", call. = FALSE)

ecis_cases_raw <- pick_first_existing(ecis_raw,c("cumulative_number_of_prevalent_cases", "prevalent_cases"),"ECIS raw")

ecis_prev_raw <- pick_first_existing(ecis_raw,
  c("cumulative_proportion_of_prevalent_cases_per_100_000", "prevalence_per_100000"),"ECIS raw")

ecis_prev_asr_raw <- pick_first_existing( ecis_raw,
  c("age_standardized_cumulative_proportion_of_prevalent_cases_per_100_000",
    "prevalence_per_100000_age_standardised",
    "prevalence_asr"),"ECIS raw")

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
  population = safe_numeric(ecis_population_raw)) %>%
  dplyr::left_join(country_dictionary %>% dplyr::select(country, iso3, region),by = "country" ) %>%
  dplyr::filter(!is.na(iso3)) %>%
  dplyr::mutate(year = 2020L,sex = "Both",source = "ECIS 2020") %>%
  dplyr::select(iso3, country, region, sex, year, prevalence_cases, prevalence_per_100000, prevalence_asr,population,source) %>%
  dplyr::arrange(region, country)

uk_result <- aggregate_ecis_uk(ecis_raw, ecis_prevalence_2020, country_dictionary)
ecis_prevalence_2020 <- uk_result$data %>% dplyr::arrange(region, country)
write_table(uk_result$components, "ecis_uk_constituent_source_rows.csv")
ecis_mapping_audit$included_in_uk_count_aggregate <-
  ecis_mapping_audit$original_country %in% uk_result$components$country &
  "GBR" %in% ecis_prevalence_2020$iso3
included <- ecis_mapping_audit$included_in_uk_count_aggregate
ecis_mapping_audit$mapping_status[included] <-
  "Cases and populations included in UK aggregate; national age-standardised rate unavailable"
write_table(ecis_mapping_audit, "ecis_country_mapping_audit.csv")


ecis_prevalence_2020 <- ecis_prevalence_2020 %>% dplyr::mutate(
  prevalence_per_100000_reported = dplyr::if_else(iso3 == "GBR", NA_real_, prevalence_per_100000),
  crude_rate_recalculated = 1e5 * prevalence_cases / population,
  crude_rate_difference = crude_rate_recalculated - prevalence_per_100000_reported,
  crude_rate_outside_rounding = !is.na(crude_rate_difference) &
    abs(crude_rate_difference) > 0.05 + 0.5 * 1e5 / population,
  prevalence_per_100000 = dplyr::if_else(!is.na(crude_rate_recalculated),
    crude_rate_recalculated, prevalence_per_100000))
write_table(ecis_prevalence_2020 %>% dplyr::select(iso3, country, prevalence_cases, population,
  prevalence_per_100000_reported, crude_rate_recalculated, crude_rate_difference,
  crude_rate_outside_rounding), "ecis_crude_rate_reconciliation.csv")

if (nrow(ecis_prevalence_2020) == 0) {
  stop("ecis_prevalence_2020 has 0 rows", call. = FALSE)
}

assert_unique_keys(ecis_prevalence_2020,c("iso3", "sex", "year"),"ECIS prevalence 2020")

ecis_coverage <- ecis_prevalence_2020 %>%
  dplyr::summarise(
    source = dplyr::first(source),
    n_countries = dplyr::n(),
    n_with_prevalence_cases = sum(!is.na(prevalence_cases)),
    n_with_prevalence_per_100000 = sum(!is.na(prevalence_per_100000)),
    n_with_prevalence_asr = sum(!is.na(prevalence_asr)),
    n_with_population = sum(!is.na(population)) )

ecis_country_coverage <- country_dictionary %>%
  dplyr::select(country, iso3, region) %>%
  dplyr::left_join(
    ecis_prevalence_2020 %>%
      dplyr::transmute(
        country,
        iso3,
        region,
        ecis_prevalence_available = TRUE,
        ecis_has_prevalence_cases = !is.na(prevalence_cases),
        ecis_has_prevalence_per_100000 = !is.na(prevalence_per_100000),
        ecis_has_prevalence_asr = !is.na(prevalence_asr),
        ecis_has_population = !is.na(population) ),
    by = c("country", "iso3", "region") ) %>%
  dplyr::mutate(
    ecis_prevalence_available = dplyr::if_else(is.na(ecis_prevalence_available), FALSE, ecis_prevalence_available),
    ecis_has_prevalence_cases = dplyr::if_else(is.na(ecis_has_prevalence_cases), FALSE, ecis_has_prevalence_cases),
    ecis_has_prevalence_per_100000 = dplyr::if_else(is.na(ecis_has_prevalence_per_100000), FALSE, ecis_has_prevalence_per_100000),
    ecis_has_prevalence_asr = dplyr::if_else(is.na(ecis_has_prevalence_asr), FALSE, ecis_has_prevalence_asr),
    ecis_has_population = dplyr::if_else(is.na(ecis_has_population), FALSE, ecis_has_population) ) %>%
  dplyr::arrange(region, country)


### External-source coverage
external_source_provenance <- dplyr::bind_rows(
  globocan_file_log %>% 
    dplyr::mutate( year = 2022L, purpose = "External-source concordance for incidence and mortality"),
  ecis_file_log %>%
    dplyr::mutate( year = 2020L,sex = "Both",outcome = "prevalence", purpose = "External-source concordance for prevalence") %>%
    dplyr::select(source,dataset,sex, outcome, path,file_exists,dplyr::everything()))

external_source_coverage_by_country <- country_dictionary %>%
  dplyr::select(country, iso3, region) %>%
  dplyr::left_join(
    globocan_country_coverage %>%
      dplyr::select(iso3, globocan_available, globocan_has_incidence, globocan_has_mortality, globocan_has_both ), by = "iso3") %>%
  dplyr::left_join(
    ecis_country_coverage %>%
      dplyr::select( iso3,ecis_prevalence_available, ecis_has_prevalence_asr, ecis_has_population),by = "iso3") %>%
  dplyr::mutate(
    dplyr::across(
      c(
        globocan_available,
        globocan_has_incidence,
        globocan_has_mortality,
        globocan_has_both,
        ecis_prevalence_available,
        ecis_has_prevalence_asr,
        ecis_has_population),
      ~ dplyr::if_else(is.na(.x), FALSE, .x) )  ) %>%
  dplyr::arrange(region, country)

external_source_summary <- tibble::tibble(
  item = c(
    "GLOBOCAN countries",
    "GLOBOCAN country-sex rows",
    "GLOBOCAN countries with both-sex incidence and mortality",
    "ECIS prevalence countries",
    "ECIS countries with age-standardised prevalence"),
  value = c(
    as.character(dplyr::n_distinct(globocan_2022$iso3)),
    as.character(nrow(globocan_2022)),
    as.character(sum(external_source_coverage_by_country$globocan_has_both, na.rm = TRUE)),
    as.character(sum(external_source_coverage_by_country$ecis_prevalence_available, na.rm = TRUE)),
    as.character(sum(external_source_coverage_by_country$ecis_has_prevalence_asr, na.rm = TRUE))) )


### Save
readr::write_csv(globocan_2022,here::here("data_clean", "globocan_2022_mm_europe.csv"))
readr::write_csv(ecis_prevalence_2020,here::here("data_clean", "ecis_prevalence_2020_mm_europe.csv"))
write_table(globocan_file_log,"globocan_file_log.csv")
write_table(globocan_coverage,"globocan_coverage.csv")
write_table(globocan_country_coverage,"globocan_country_coverage.csv")
write_table(globocan_missing_pairs,"globocan_missing_incidence_mortality_pairs.csv")
write_table(ecis_file_log,"ecis_file_log.csv")
write_table(ecis_coverage,"ecis_coverage.csv")
write_table(ecis_country_coverage,"ecis_country_coverage.csv")
write_table(external_source_provenance,"external_source_provenance.csv")
write_table(external_source_coverage_by_country,"external_source_coverage_by_country.csv")
write_table(external_source_summary,"external_source_summary.csv")
write_run_log(script_name = "03_import_globocan_ecis_prevalence.R",
  notes = c(
    paste0("GLOBOCAN country-sex rows: ", nrow(globocan_2022)),
    paste0("GLOBOCAN countries with both-sex incidence and mortality: ", sum(external_source_coverage_by_country$globocan_has_both, na.rm = TRUE)),
    paste0("ECIS prevalence countries: ", nrow(ecis_prevalence_2020)),
    paste0("ECIS countries with age-standardised prevalence: ", sum(external_source_coverage_by_country$ecis_has_prevalence_asr, na.rm = TRUE))) )

message("Saved cleaned GLOBOCAN 2022 and ECIS prevalence 2020 datasets.")
message("Saved external-source provenance and coverage tables.")
