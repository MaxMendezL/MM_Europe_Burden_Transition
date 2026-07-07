# The shifting burden of multiple myeloma in Europe
# 02. GBD data import

source("scripts/01_project_setup.R")

### Input

path_gbd <- find_first_file(c(
  here::here("data_raw", "gbd", "Dataset_complete.csv"),
  here::here("data_raw", "Dataset_complete.csv")
))

gbd_raw <- readr::read_csv(path_gbd, show_col_types = FALSE) %>%
  janitor::clean_names()

message("Using GBD file: ", path_gbd)
message("GBD raw rows: ", nrow(gbd_raw))
message("GBD raw columns: ", paste(names(gbd_raw), collapse = ", "))

### Harmonise raw GBD export

gbd_long_all <- tibble::tibble(
  country_raw = pick_first_existing(
    gbd_raw,
    c("location_name", "country", "location", "label"),
    "GBD raw"
  ),
  sex_raw = pick_first_existing(
    gbd_raw,
    c("sex_name", "sex"),
    "GBD raw"
  ),
  age_group_raw = pick_first_existing(
    gbd_raw,
    c("age_name", "age_group", "age"),
    "GBD raw"
  ),
  year = as.integer(
    pick_first_existing(
      gbd_raw,
      c("year", "year_id"),
      "GBD raw"
    )
  ),
  cause_raw = pick_first_existing(
    gbd_raw,
    c("cause_name", "cause"),
    "GBD raw"
  ),
  measure_raw = pick_first_existing(
    gbd_raw,
    c("measure_name", "measure"),
    "GBD raw"
  ),
  metric_raw = pick_first_existing(
    gbd_raw,
    c("metric_name", "metric"),
    "GBD raw"
  ),
  value = safe_numeric(
    pick_first_existing(
      gbd_raw,
      c("val", "value"),
      "GBD raw"
    )
  ),
  lower = if ("lower" %in% names(gbd_raw)) safe_numeric(gbd_raw$lower) else NA_real_,
  upper = if ("upper" %in% names(gbd_raw)) safe_numeric(gbd_raw$upper) else NA_real_
) %>%
  dplyr::mutate(
    country = standardise_country_names(country_raw),
    sex = standardise_sex(sex_raw),
    age_group = standardise_age_group(age_group_raw),
    cause = dplyr::case_when(
      cause_raw %in% c("Multiple myeloma", "Myeloma") ~ "Multiple myeloma",
      cause_raw %in% c("Chronic myeloid leukemia", "Chronic myeloid leukaemia") ~
        "Chronic myeloid leukemia",
      cause_raw == "Pancreatic cancer" ~ "Pancreatic cancer",
      TRUE ~ as.character(cause_raw)
    ),
    measure = standardise_measure(measure_raw),
    metric = standardise_metric(metric_raw)
  )

### Source audit before applying project-country filter

gbd_location_audit <- gbd_long_all %>%
  dplyr::filter(
    cause == "Multiple myeloma",
    age_group == "Age-standardized",
    year >= 2000,
    year <= 2022
  ) %>%
  dplyr::distinct(country, country_raw) %>%
  dplyr::left_join(
    country_dictionary %>%
      dplyr::select(country, iso3, region),
    by = "country"
  ) %>%
  dplyr::mutate(
    in_project_dictionary = !is.na(iso3)
  ) %>%
  dplyr::arrange(dplyr::desc(in_project_dictionary), country)

gbd_project_country_audit <- country_dictionary %>%
  dplyr::select(country, iso3, region) %>%
  dplyr::left_join(
    gbd_long_all %>%
      dplyr::filter(
        cause == "Multiple myeloma",
        age_group == "Age-standardized",
        year >= 2000,
        year <= 2022
      ) %>%
      dplyr::distinct(country) %>%
      dplyr::mutate(gbd_available = TRUE),
    by = "country"
  ) %>%
  dplyr::mutate(
    gbd_available = dplyr::if_else(
      is.na(gbd_available),
      FALSE,
      gbd_available
    )
  ) %>%
  dplyr::arrange(region, country)

### Primary GBD dataset

gbd_long <- gbd_long_all %>%
  dplyr::left_join(country_dictionary, by = "country") %>%
  dplyr::filter(
    !is.na(iso3),
    cause == "Multiple myeloma",
    sex %in% c("Both", "Male", "Female"),
    age_group == "Age-standardized",
    year >= 2000,
    year <= 2022,
    measure %in% c("incidence", "prevalence", "deaths", "dalys", "yll", "yld"),
    metric %in% c("rate", "number")
  ) %>%
  dplyr::select(
    iso3, country, region, sex, age_group, year,
    measure, metric, value, lower, upper
  ) %>%
  dplyr::arrange(country, sex, year, measure, metric)

message("Rows in cleaned GBD long file: ", nrow(gbd_long))
message("Countries kept: ", dplyr::n_distinct(gbd_long$iso3))
message("Sexes kept: ", paste(sort(unique(gbd_long$sex)), collapse = " | "))
message("Age groups kept: ", paste(sort(unique(gbd_long$age_group)), collapse = " | "))
message("Measures kept: ", paste(sort(unique(gbd_long$measure)), collapse = " | "))
message("Metrics kept: ", paste(sort(unique(gbd_long$metric)), collapse = " | "))

assert_unique_keys(
  data = gbd_long,
  keys = c("iso3", "sex", "year", "measure", "metric"),
  data_name = "GBD long"
)

assert_year_range(
  data = gbd_long,
  year_col = "year",
  min_year = 2000,
  max_year = 2022,
  data_name = "GBD long"
)

### Availability tables

gbd_measure_availability <- gbd_long %>%
  dplyr::count(measure, metric, sex, name = "n_rows") %>%
  dplyr::arrange(measure, metric, sex)

gbd_country_measure_availability <- gbd_long %>%
  dplyr::count(country, iso3, region, sex, measure, metric, name = "n_rows") %>%
  dplyr::arrange(region, country, sex, measure, metric)

### Pivot to wide format

gbd_wide <- gbd_long %>%
  dplyr::mutate(
    measure = clean_measure_names_for_wide(measure),
    variable = paste0(measure, "_", metric)
  ) %>%
  dplyr::select(
    iso3, country, region, sex, year,
    variable, value, lower, upper
  ) %>%
  tidyr::pivot_wider(
    names_from = variable,
    values_from = c(value, lower, upper),
    names_glue = "{variable}_{.value}"
  ) %>%
  dplyr::rename_with(
    .fn = ~ stringr::str_replace(.x, "_value$", ""),
    .cols = dplyr::ends_with("_value")
  ) %>%
  dplyr::arrange(country, sex, year)

required_rate_cols <- c(
  "incidence_rate",
  "prevalence_rate",
  "deaths_rate",
  "dalys_rate",
  "yll_rate",
  "yld_rate"
)

required_rate_ui_cols <- paste0(
  rep(required_rate_cols, each = 2),
  c("_lower", "_upper")
)

required_cols <- c(required_rate_cols, required_rate_ui_cols)
missing_required_cols <- setdiff(required_cols, names(gbd_wide))

if (length(missing_required_cols) > 0) {
  warning(
    "The following expected GBD rate columns are missing and will be created as NA: ",
    paste(missing_required_cols, collapse = ", "),
    call. = FALSE
  )
}

for (nm in missing_required_cols) {
  gbd_wide[[nm]] <- NA_real_
}

optional_number_cols <- c(
  "incidence_number",
  "prevalence_number",
  "deaths_number",
  "dalys_number",
  "yll_number",
  "yld_number"
)

optional_number_ui_cols <- paste0(
  rep(optional_number_cols, each = 2),
  c("_lower", "_upper")
)

optional_cols <- c(optional_number_cols, optional_number_ui_cols)
missing_optional_cols <- setdiff(optional_cols, names(gbd_wide))

for (nm in missing_optional_cols) {
  gbd_wide[[nm]] <- NA_real_
}

number_metrics_available <- any(!is.na(gbd_wide$yll_number)) ||
  any(!is.na(gbd_wide$yld_number)) ||
  any(!is.na(gbd_wide$deaths_number))

### Derived variables

gbd_master <- gbd_wide %>%
  add_burden_composition_metrics() %>%
  dplyr::mutate(
    mortality_incidence_ratio = dplyr::if_else(
      !is.na(incidence_rate) & incidence_rate > 0,
      deaths_rate / incidence_rate,
      NA_real_
    ),
    mortality_incidence_ratio_lower = dplyr::if_else(
      !is.na(deaths_rate_lower) &
        !is.na(incidence_rate_upper) &
        incidence_rate_upper > 0,
      deaths_rate_lower / incidence_rate_upper,
      NA_real_
    ),
    mortality_incidence_ratio_upper = dplyr::if_else(
      !is.na(deaths_rate_upper) &
        !is.na(incidence_rate_lower) &
        incidence_rate_lower > 0,
      deaths_rate_upper / incidence_rate_lower,
      NA_real_
    ),
    treatment_era = dplyr::case_when(
      year >= 2000 & year <= 2004 ~ "2000-2004",
      year >= 2005 & year <= 2015 ~ "2005-2015",
      year >= 2016 & year <= 2022 ~ "2016-2022",
      TRUE ~ NA_character_
    )
  ) %>%
  ensure_yll_yld_ratio_aliases() %>%
  dplyr::arrange(country, sex, year)

if (!number_metrics_available) {
  message("GBD number estimates were not available in this export.")
}

assert_unique_keys(
  data = gbd_master,
  keys = c("iso3", "sex", "year"),
  data_name = "GBD master"
)

### Coverage summary

gbd_country_sex_year_coverage <- gbd_master %>%
  dplyr::group_by(country, iso3, region, sex) %>%
  dplyr::summarise(
    min_year = min(year, na.rm = TRUE),
    max_year = max(year, na.rm = TRUE),
    n_years = dplyr::n_distinct(year),
    complete_2000_2022 = n_years == 23 & min_year == 2000 & max_year == 2022,
    .groups = "drop"
  ) %>%
  dplyr::arrange(region, country, sex)

gbd_country_coverage <- gbd_country_sex_year_coverage %>%
  dplyr::group_by(country, iso3, region) %>%
  dplyr::summarise(
    sexes_available = paste(sort(unique(sex)), collapse = "; "),
    min_year = min(min_year, na.rm = TRUE),
    max_year = max(max_year, na.rm = TRUE),
    all_sex_strata_complete = all(complete_2000_2022),
    .groups = "drop"
  ) %>%
  dplyr::right_join(
    country_dictionary %>%
      dplyr::select(country, iso3, region),
    by = c("country", "iso3", "region")
  ) %>%
  dplyr::mutate(
    gbd_available = !is.na(sexes_available),
    all_sex_strata_complete = dplyr::if_else(
      is.na(all_sex_strata_complete),
      FALSE,
      all_sex_strata_complete
    ),
    notes = dplyr::case_when(
      !gbd_available ~ "No complete GBD estimates in downloaded primary dataset",
      TRUE ~ NA_character_
    )
  ) %>%
  dplyr::arrange(region, country)

### Derived-ratio uncertainty note

gbd_uncertainty_note <- tibble::tibble(
  variable = c(
    "yll_yld_ratio",
    "yld_share_dalys",
    "yll_share_dalys",
    "mortality_incidence_ratio"
  ),
  point_estimate = c(
    "yll_rate / yld_rate",
    "yld_rate / dalys_rate",
    "yll_rate / dalys_rate",
    "deaths_rate / incidence_rate"
  ),
  lower_approximation = c(
    "yll_rate_lower / yld_rate_upper",
    "yld_rate_lower / dalys_rate_upper",
    "yll_rate_lower / dalys_rate_upper",
    "deaths_rate_lower / incidence_rate_upper"
  ),
  upper_approximation = c(
    "yll_rate_upper / yld_rate_lower",
    "yld_rate_upper / dalys_rate_lower",
    "yll_rate_upper / dalys_rate_lower",
    "deaths_rate_upper / incidence_rate_lower"
  ),
  caveat = "Approximate uncertainty range derived from GBD lower and upper bounds. Draw-level uncertainty propagation would be preferable if GBD draws are available."
)

### Source summary

gbd_source_summary <- tibble::tibble(
  item = c(
    "Input file",
    "Raw rows",
    "Rows after primary GBD filter",
    "Countries in project dictionary",
    "Countries with GBD estimates",
    "Countries without GBD estimates",
    "Sex strata",
    "Years",
    "Measures",
    "Metrics",
    "Number metrics available"
  ),
  value = c(
    path_gbd,
    as.character(nrow(gbd_raw)),
    as.character(nrow(gbd_long)),
    as.character(dplyr::n_distinct(country_dictionary$iso3)),
    as.character(sum(gbd_country_coverage$gbd_available, na.rm = TRUE)),
    paste(gbd_country_coverage$country[!gbd_country_coverage$gbd_available], collapse = "; "),
    paste(sort(unique(gbd_long$sex)), collapse = "; "),
    paste0(min(gbd_long$year, na.rm = TRUE), "-", max(gbd_long$year, na.rm = TRUE)),
    paste(sort(unique(gbd_long$measure)), collapse = "; "),
    paste(sort(unique(gbd_long$metric)), collapse = "; "),
    ifelse(number_metrics_available, "Yes", "No")
  )
)

### Save

readr::write_csv(
  gbd_long,
  here::here("data_clean", "gbd_long_mm_europe_2000_2022.csv")
)

readr::write_csv(
  gbd_master,
  here::here("data_clean", "gbd_master_mm_europe_2000_2022.csv")
)

write_table(
  gbd_measure_availability,
  "gbd_measure_availability.csv"
)

write_table(
  gbd_country_measure_availability,
  "gbd_country_measure_availability.csv"
)

write_table(
  gbd_country_sex_year_coverage,
  "gbd_country_sex_year_coverage.csv"
)

write_table(
  gbd_country_coverage,
  "gbd_country_coverage.csv"
)

write_table(
  gbd_location_audit,
  "gbd_location_audit.csv"
)

write_table(
  gbd_project_country_audit,
  "gbd_project_country_audit.csv"
)

write_table(
  gbd_uncertainty_note,
  "gbd_derived_uncertainty_note.csv"
)

write_table(
  gbd_source_summary,
  "gbd_source_summary.csv"
)

write_run_log(
  script_name = "02_import_gbd.R",
  notes = c(
    paste0("Input file: ", path_gbd),
    paste0("Rows after primary GBD filter: ", nrow(gbd_long)),
    paste0("Countries with GBD estimates: ", sum(gbd_country_coverage$gbd_available, na.rm = TRUE)),
    paste0("GBD number metrics available: ", ifelse(number_metrics_available, "Yes", "No")),
    "yll_yld_ratio is the canonical burden-composition ratio; fatal_to_chronic_ratio is kept only as a legacy alias."
  )
)

message("Saved cleaned GBD long and master datasets.")
message("GBD countries with estimates: ", sum(gbd_country_coverage$gbd_available, na.rm = TRUE))
message("GBD number metrics available: ", ifelse(number_metrics_available, "Yes", "No"))