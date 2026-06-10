# ============================================================
# The shifting burden of multiple myeloma in Europe
# 04b. Build GBD comparator cancer dataset
# ============================================================

source("scripts/01_project_setup.R")

# ============================================================
# 1) Input
# ============================================================
# Preferred input is Dataset_complete.csv because it contains:
# - Multiple myeloma
# - Chronic myeloid leukemia
# - Pancreatic cancer
# - Age-standardised rates
# - Both sexes, male, female
# - 2000-2022
#
# Older all-age comparator exports are accepted as fallback only.

path_gbd_controls_raw <- find_first_file(c(
  here::here("data_raw", "gbd", "Dataset_complete.csv"),
  here::here("data_raw", "Dataset_complete.csv"),
  here::here("data_raw", "gbd", "gbd_controls_full.csv"),
  here::here("data_raw", "gbd", "GBD_controls_full.csv"),
  here::here("data_raw", "gbd", "IHME-GBD_controls.csv"),
  here::here("data_raw", "gbd", "IHME-GBD_2023_controls.csv"),
  here::here("data_raw", "gbd", "gbd_controls_master_europe_2000_2022.csv")
))

gbd_raw <- readr::read_csv(path_gbd_controls_raw, show_col_types = FALSE) %>%
  janitor::clean_names()

message("Using comparator GBD file: ", path_gbd_controls_raw)
message("Rows in raw comparator file: ", nrow(gbd_raw))
message("Columns in raw comparator file: ", paste(names(gbd_raw), collapse = ", "))

# ============================================================
# 2) Harmonise raw export
# ============================================================

gbd_controls_all <- tibble::tibble(
  country_raw   = pick_first_existing(gbd_raw, c("location_name", "country", "location", "label"), "GBD controls raw"),
  sex_raw       = pick_first_existing(gbd_raw, c("sex_name", "sex"), "GBD controls raw"),
  age_group_raw = pick_first_existing(gbd_raw, c("age_name", "age_group", "age"), "GBD controls raw"),
  year          = as.integer(pick_first_existing(gbd_raw, c("year", "year_id"), "GBD controls raw")),
  cause_raw     = pick_first_existing(gbd_raw, c("cause_name", "cause"), "GBD controls raw"),
  measure_raw   = pick_first_existing(gbd_raw, c("measure_name", "measure"), "GBD controls raw"),
  metric_raw    = pick_first_existing(gbd_raw, c("metric_name", "metric"), "GBD controls raw"),
  value         = safe_numeric(pick_first_existing(gbd_raw, c("val", "value"), "GBD controls raw")),
  lower         = if ("lower" %in% names(gbd_raw)) safe_numeric(gbd_raw$lower) else NA_real_,
  upper         = if ("upper" %in% names(gbd_raw)) safe_numeric(gbd_raw$upper) else NA_real_
) %>%
  dplyr::mutate(
    country = standardise_country_names(country_raw),
    sex = standardise_sex(sex_raw),
    age_group = standardise_age_group(age_group_raw),
    measure = standardise_measure(measure_raw),
    metric = standardise_metric(metric_raw),
    cause = dplyr::case_when(
      cause_raw %in% c("Multiple myeloma", "Myeloma") ~ "Multiple myeloma",
      cause_raw %in% c("Chronic myeloid leukemia", "Chronic myeloid leukaemia", "CML") ~
        "Chronic myeloid leukemia",
      cause_raw %in% c("Pancreatic cancer", "Pancreas cancer", "Cancer of pancreas") ~
        "Pancreatic cancer",
      TRUE ~ as.character(cause_raw)
    )
  ) %>%
  dplyr::left_join(
    country_dictionary %>% dplyr::select(country, iso3, region),
    by = "country"
  ) %>%
  dplyr::filter(
    !is.na(iso3),
    year >= 2000,
    year <= 2022,
    cause %in% c(
      "Multiple myeloma",
      "Chronic myeloid leukemia",
      "Pancreatic cancer"
    ),
    measure %in% c("incidence", "prevalence", "deaths", "dalys", "yll", "yld"),
    metric %in% c("rate", "number")
  ) %>%
  dplyr::select(
    cause,
    iso3, country, region, sex, age_group, year,
    measure, metric, value, lower, upper
  ) %>%
  dplyr::arrange(cause, country, sex, age_group, year, measure, metric)

if (nrow(gbd_controls_all) == 0) {
  stop("GBD controls file has 0 usable rows after initial harmonisation.", call. = FALSE)
}

message("Rows after initial harmonisation: ", nrow(gbd_controls_all))
message("Causes found: ", paste(sort(unique(gbd_controls_all$cause)), collapse = " | "))
message("Sexes found: ", paste(sort(unique(gbd_controls_all$sex)), collapse = " | "))
message("Age groups found: ", paste(sort(unique(gbd_controls_all$age_group)), collapse = " | "))
message("Metrics found: ", paste(sort(unique(gbd_controls_all$metric)), collapse = " | "))

# ============================================================
# 3) Choose comparator analysis stratum
# ============================================================
# Prefer age-standardised, both-sex rates.
# If not available, fall back to all-age, both-sex estimates.

has_age_standardized <- gbd_controls_all %>%
  dplyr::filter(
    sex == "Both",
    age_group == "Age-standardized",
    metric == "rate"
  ) %>%
  dplyr::summarise(n = dplyr::n()) %>%
  dplyr::pull(n) > 0

if (has_age_standardized) {
  comparator_age_group <- "Age-standardized"
  comparator_primary_metric <- "rate"
  comparator_data_type <- "Age-standardised rates, both sexes"
  comparator_use <- "Construct-validity comparator analysis aligned with the primary age-standardised GBD framework"
} else {
  comparator_age_group <- "All ages"
  comparator_primary_metric <- "rate"
  comparator_data_type <- "All-age rates, both sexes"
  comparator_use <- "Supplementary context only; not directly comparable with the primary age-standardised analysis"
  
  warning(
    "No age-standardised comparator rows found. Falling back to all-age both-sex rates.",
    call. = FALSE
  )
}

gbd_controls_long <- gbd_controls_all %>%
  dplyr::filter(
    sex == "Both",
    age_group == comparator_age_group,
    metric %in% c("rate", "number")
  ) %>%
  dplyr::arrange(cause, country, year, measure, metric)

if (nrow(gbd_controls_long) == 0) {
  stop("GBD controls long file has 0 rows after comparator stratum filtering.", call. = FALSE)
}

assert_unique_keys(
  data = gbd_controls_long,
  keys = c("cause", "iso3", "sex", "age_group", "year", "measure", "metric"),
  data_name = "GBD controls long"
)

message("Comparator age group used: ", comparator_age_group)
message("Rows in final comparator long file: ", nrow(gbd_controls_long))

# ============================================================
# 4) Availability and coverage
# ============================================================

controls_measure_availability <- gbd_controls_long %>%
  dplyr::count(cause, measure, metric, sex, age_group, name = "n_rows") %>%
  dplyr::arrange(cause, measure, metric, sex, age_group)

controls_coverage <- gbd_controls_long %>%
  dplyr::group_by(cause, country, iso3, region, sex, age_group) %>%
  dplyr::summarise(
    min_year = min(year, na.rm = TRUE),
    max_year = max(year, na.rm = TRUE),
    n_years = dplyr::n_distinct(year),
    n_rows = dplyr::n(),
    .groups = "drop"
  ) %>%
  dplyr::arrange(cause, region, country)

controls_coverage_summary <- controls_coverage %>%
  dplyr::group_by(cause, age_group) %>%
  dplyr::summarise(
    n_countries = dplyr::n_distinct(iso3),
    min_year_overall = min(min_year, na.rm = TRUE),
    max_year_overall = max(max_year, na.rm = TRUE),
    n_country_series_with_23_years = sum(n_years == 23, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  dplyr::arrange(cause)

# ============================================================
# 5) Pivot to wide
# ============================================================

gbd_controls_wide <- gbd_controls_long %>%
  dplyr::mutate(
    measure = clean_measure_names_for_wide(measure),
    variable = paste0(measure, "_", metric)
  ) %>%
  dplyr::select(
    cause, iso3, country, region, sex, age_group, year,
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
  dplyr::arrange(cause, country, year)

expected_point_cols <- c(
  "incidence_number", "incidence_rate",
  "prevalence_number", "prevalence_rate",
  "deaths_number", "deaths_rate",
  "dalys_number", "dalys_rate",
  "yll_number", "yll_rate",
  "yld_number", "yld_rate"
)

expected_ui_cols <- paste0(
  rep(expected_point_cols, each = 2),
  c("_lower", "_upper")
)

expected_cols <- c(expected_point_cols, expected_ui_cols)
missing_cols <- setdiff(expected_cols, names(gbd_controls_wide))

if (length(missing_cols) > 0) {
  warning(
    "The following expected GBD controls columns are missing and will be created as NA: ",
    paste(missing_cols, collapse = ", "),
    call. = FALSE
  )
}

for (nm in missing_cols) {
  gbd_controls_wide[[nm]] <- NA_real_
}

# ============================================================
# 6) Derived metrics
# ============================================================

gbd_controls_master <- gbd_controls_wide %>%
  add_burden_composition_metrics() %>%
  dplyr::mutate(
    mortality_incidence_ratio = dplyr::if_else(
      !is.na(incidence_rate) & incidence_rate > 0,
      deaths_rate / incidence_rate,
      NA_real_
    ),
    mortality_incidence_ratio_lower = dplyr::if_else(
      !is.na(deaths_rate_lower) & !is.na(incidence_rate_upper) & incidence_rate_upper > 0,
      deaths_rate_lower / incidence_rate_upper,
      NA_real_
    ),
    mortality_incidence_ratio_upper = dplyr::if_else(
      !is.na(deaths_rate_upper) & !is.na(incidence_rate_lower) & incidence_rate_lower > 0,
      deaths_rate_upper / incidence_rate_lower,
      NA_real_
    ),
    comparator_data_type = comparator_data_type,
    comparator_use = comparator_use
  ) %>%
  dplyr::arrange(cause, country, year)

assert_unique_keys(
  data = gbd_controls_master,
  keys = c("cause", "iso3", "sex", "age_group", "year"),
  data_name = "GBD controls master"
)

message("Rows in controls master: ", nrow(gbd_controls_master))

# ============================================================
# 7) Comparator summary for manuscript/supplement
# ============================================================

comparator_summary_2000_2022 <- gbd_controls_master %>%
  dplyr::filter(year %in% c(2000, 2022)) %>%
  dplyr::group_by(cause, year) %>%
  dplyr::summarise(
    n_countries = dplyr::n_distinct(iso3),
    yll_rate = mean(yll_rate, na.rm = TRUE),
    yld_rate = mean(yld_rate, na.rm = TRUE),
    dalys_rate = mean(dalys_rate, na.rm = TRUE),
    yll_yld_ratio_mean_country = mean(yll_yld_ratio, na.rm = TRUE),
    yll_yld_ratio_aggregate = mean(yll_rate, na.rm = TRUE) / mean(yld_rate, na.rm = TRUE),
    yld_share_dalys = mean(yld_share_dalys, na.rm = TRUE),
    yll_share_dalys = mean(yll_share_dalys, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  tidyr::pivot_wider(
    names_from = year,
    values_from = c(
      n_countries,
      yll_rate,
      yld_rate,
      dalys_rate,
      yll_yld_ratio_mean_country,
      yll_yld_ratio_aggregate,
      yld_share_dalys,
      yll_share_dalys
    ),
    names_glue = "{.value}_{year}"
  ) %>%
  dplyr::mutate(
    yll_yld_ratio_absolute_change =
      yll_yld_ratio_mean_country_2022 - yll_yld_ratio_mean_country_2000,
    yll_yld_ratio_percent_change =
      100 * yll_yld_ratio_absolute_change / yll_yld_ratio_mean_country_2000,
    yld_share_dalys_absolute_change =
      yld_share_dalys_2022 - yld_share_dalys_2000
  ) %>%
  dplyr::arrange(cause)

# ============================================================
# 8) Source notes
# ============================================================

gbd_controls_file_log <- tibble::tibble(
  source = "GBD comparator export",
  dataset = "multiple_myeloma_cml_pancreatic_cancer",
  path = path_gbd_controls_raw,
  file_exists = file.exists(path_gbd_controls_raw),
  comparator_age_group = comparator_age_group,
  comparator_data_type = comparator_data_type,
  purpose = comparator_use
)

gbd_controls_uncertainty_note <- tibble::tibble(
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
  caveat = "Approximate uncertainty range derived from GBD lower and upper bounds. Draw-level uncertainty propagation would be preferable if GBD draws are available.",
  comparator_data_caveat = comparator_use
)

# ============================================================
# 9) Save
# ============================================================

readr::write_csv(
  gbd_controls_long,
  here::here("data_clean", "gbd_controls_long_europe_2000_2022.csv")
)

readr::write_csv(
  gbd_controls_master,
  here::here("data_clean", "gbd_controls_master_europe_2000_2022.csv")
)

write_table(
  gbd_controls_file_log,
  "gbd_controls_file_log.csv"
)

write_table(
  controls_measure_availability,
  "gbd_controls_measure_availability.csv"
)

write_table(
  controls_coverage,
  "gbd_controls_country_year_coverage.csv"
)

write_table(
  controls_coverage_summary,
  "gbd_controls_coverage_summary.csv"
)

write_table(
  comparator_summary_2000_2022,
  "table_s_comparator_cancer_summary_2000_2022.csv"
)

write_table(
  gbd_controls_uncertainty_note,
  "gbd_controls_derived_uncertainty_note.csv"
)

write_run_log(
  script_name = "04b_build_gbd_controls_master.R",
  notes = c(
    paste0("Input file: ", path_gbd_controls_raw),
    paste0("Comparator age group used: ", comparator_age_group),
    paste0("Comparator data type: ", comparator_data_type),
    paste0("Rows in controls master: ", nrow(gbd_controls_master))
  )
)

message("Saved comparator GBD long and master datasets.")
message("Comparator age group used: ", comparator_age_group)
message("Comparator data type: ", comparator_data_type)