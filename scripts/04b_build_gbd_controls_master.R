# ============================================================
# The Shifting burden of MM in Europe
# 04b. Build GBD controls master:
# Multiple myeloma vs CML vs pancreatic cancer
# ============================================================
#
# Important:
# This comparator export is BOTH SEXES and ALL AGES.
# Therefore, comparator results are crude/all-age context only and should
# not be presented as directly comparable to the primary age-standardised
# multiple myeloma analysis unless an age-standardised comparator export
# is used.
# ============================================================

source("scripts/01_project_setup.R")

# ------------------------------------------------------------
# 1) Input
# ------------------------------------------------------------
path_gbd_controls_raw <- find_first_file(c(
  here::here("data_raw", "gbd", "gbd_controls_full.csv"),
  here::here("data_raw", "gbd", "GBD_controls_full.csv"),
  here::here("data_raw", "gbd", "IHME-GBD_controls.csv"),
  here::here("data_raw", "gbd", "IHME-GBD_2023_controls.csv"),
  here::here("data_raw", "gbd", "gbd_controls_master_europe_2000_2022.csv") # raw file wrongly named as master
))

if (!file.exists(path_gbd_controls_raw)) {
  stop("Control-disease GBD file not found.", call. = FALSE)
}

gbd_controls_file_log <- tibble::tibble(
  source = "GBD controls export",
  dataset = "multiple_myeloma_cml_pancreatic_cancer",
  path = path_gbd_controls_raw,
  file_exists = file.exists(path_gbd_controls_raw),
  purpose = "Supplementary comparator context; all ages and both sexes"
)

print(gbd_controls_file_log)

gbd_raw <- readr::read_csv(path_gbd_controls_raw, show_col_types = FALSE) %>%
  janitor::clean_names()

message("Using control-disease GBD file: ", path_gbd_controls_raw)
message("Rows in raw controls file: ", nrow(gbd_raw))
message("Columns in raw controls file: ", paste(names(gbd_raw), collapse = ", "))

# ------------------------------------------------------------
# 2) Harmonise raw export
# This comparator file is ALL AGES and BOTH SEXES only.
# ------------------------------------------------------------
gbd_controls_long <- tibble::tibble(
  country_raw   = pick_first_existing(gbd_raw, c("location_name", "country", "location", "label"), "GBD controls raw"),
  sex_raw       = pick_first_existing(gbd_raw, c("sex_name", "sex"), "GBD controls raw"),
  age_group_raw = pick_first_existing(gbd_raw, c("age_name", "age_group", "age"), "GBD controls raw"),
  year          = as.integer(pick_first_existing(gbd_raw, c("year", "year_id"), "GBD controls raw")),
  cause_raw     = pick_first_existing(gbd_raw, c("cause_name", "cause"), "GBD controls raw"),
  measure_raw   = pick_first_existing(gbd_raw, c("measure_name", "measure"), "GBD controls raw"),
  metric_raw    = pick_first_existing(gbd_raw, c("metric_name", "metric"), "GBD controls raw"),
  value         = safe_numeric(pick_first_existing(gbd_raw, c("val", "value"), "GBD controls raw")),
  upper         = if ("upper" %in% names(gbd_raw)) safe_numeric(gbd_raw$upper) else NA_real_,
  lower         = if ("lower" %in% names(gbd_raw)) safe_numeric(gbd_raw$lower) else NA_real_
) %>%
  dplyr::mutate(
    country   = standardise_country_names(country_raw),
    sex       = standardise_sex(sex_raw),
    age_group = standardise_age_group(age_group_raw),
    measure   = standardise_measure(measure_raw),
    metric    = standardise_metric(metric_raw),
    cause     = dplyr::case_when(
      cause_raw %in% c("Multiple myeloma", "Myeloma") ~ "Multiple myeloma",
      cause_raw %in% c("Chronic myeloid leukemia", "Chronic myeloid leukaemia", "CML") ~ "Chronic myeloid leukemia",
      cause_raw %in% c("Pancreatic cancer", "Pancreas cancer", "Cancer of pancreas") ~ "Pancreatic cancer",
      TRUE ~ cause_raw
    )
  ) %>%
  dplyr::left_join(country_dictionary, by = "country") %>%
  dplyr::filter(
    !is.na(iso3),                  # drops aggregates such as European Union / Nordic Region
    sex == "Both",
    age_group == "All ages",
    year >= 2000,
    year <= 2022,
    cause %in% c(
      "Multiple myeloma",
      "Chronic myeloid leukemia",
      "Pancreatic cancer"
    ),
    measure %in% c("incidence", "prevalence", "deaths", "dalys", "yll", "yld"),
    metric %in% c("number", "rate")
  ) %>%
  dplyr::select(
    cause,
    iso3, country, region, sex, age_group, year,
    measure, metric, value, lower, upper
  ) %>%
  dplyr::arrange(cause, country, year, measure, metric)

message("Rows in harmonised long controls file: ", nrow(gbd_controls_long))
message("Causes kept: ", paste(sort(unique(gbd_controls_long$cause)), collapse = " | "))
message("Age groups kept: ", paste(sort(unique(gbd_controls_long$age_group)), collapse = " | "))
message("Sexes kept: ", paste(sort(unique(gbd_controls_long$sex)), collapse = " | "))
message("Metrics kept: ", paste(sort(unique(gbd_controls_long$metric)), collapse = " | "))
message("Measures kept: ", paste(sort(unique(gbd_controls_long$measure)), collapse = " | "))

if (nrow(gbd_controls_long) == 0) {
  stop("GBD controls long file has 0 rows after filtering.", call. = FALSE)
}

assert_unique_keys(
  data = gbd_controls_long,
  keys = c("cause", "iso3", "sex", "age_group", "year", "measure", "metric"),
  data_name = "GBD controls long"
)

# ------------------------------------------------------------
# 3) Availability summary
# ------------------------------------------------------------
controls_measure_availability <- gbd_controls_long %>%
  dplyr::count(cause, measure, metric, sex, age_group, name = "n_rows") %>%
  dplyr::arrange(cause, measure, metric, sex, age_group)

# ------------------------------------------------------------
# 4) Pivot to wide
# Keep point estimates and GBD uncertainty intervals
# ------------------------------------------------------------
gbd_controls_wide <- gbd_controls_long %>%
  dplyr::mutate(variable = paste0(measure, "_", metric)) %>%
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

# ------------------------------------------------------------
# 5) Expected columns
# ------------------------------------------------------------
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

# ------------------------------------------------------------
# 6) Derived variables
# Important:
# - Point estimates are primary.
# - Lower/upper bounds for ratios are approximate because they are
#   derived from published GBD lower/upper intervals, not draw-level data.
# ------------------------------------------------------------
gbd_controls_master <- gbd_controls_wide %>%
  dplyr::mutate(
    fatal_to_chronic_ratio = dplyr::if_else(
      !is.na(yld_rate) & yld_rate > 0,
      yll_rate / yld_rate,
      NA_real_
    ),
    fatal_to_chronic_ratio_lower = dplyr::if_else(
      !is.na(yll_rate_lower) & !is.na(yld_rate_upper) & yld_rate_upper > 0,
      yll_rate_lower / yld_rate_upper,
      NA_real_
    ),
    fatal_to_chronic_ratio_upper = dplyr::if_else(
      !is.na(yll_rate_upper) & !is.na(yld_rate_lower) & yld_rate_lower > 0,
      yll_rate_upper / yld_rate_lower,
      NA_real_
    ),
    
    yld_share_dalys = dplyr::if_else(
      !is.na(dalys_rate) & dalys_rate > 0,
      yld_rate / dalys_rate,
      NA_real_
    ),
    yld_share_dalys_lower = dplyr::if_else(
      !is.na(yld_rate_lower) & !is.na(dalys_rate_upper) & dalys_rate_upper > 0,
      yld_rate_lower / dalys_rate_upper,
      NA_real_
    ),
    yld_share_dalys_upper = dplyr::if_else(
      !is.na(yld_rate_upper) & !is.na(dalys_rate_lower) & dalys_rate_lower > 0,
      yld_rate_upper / dalys_rate_lower,
      NA_real_
    ),
    
    yll_share_dalys = dplyr::if_else(
      !is.na(dalys_rate) & dalys_rate > 0,
      yll_rate / dalys_rate,
      NA_real_
    ),
    yll_share_dalys_lower = dplyr::if_else(
      !is.na(yll_rate_lower) & !is.na(dalys_rate_upper) & dalys_rate_upper > 0,
      yll_rate_lower / dalys_rate_upper,
      NA_real_
    ),
    yll_share_dalys_upper = dplyr::if_else(
      !is.na(yll_rate_upper) & !is.na(dalys_rate_lower) & dalys_rate_lower > 0,
      yll_rate_upper / dalys_rate_lower,
      NA_real_
    ),
    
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
    
    comparator_data_type = "All ages, both sexes; not age-standardised",
    comparator_use = "Supplementary context only unless age-standardised comparator export is used"
  ) %>%
  dplyr::arrange(cause, country, year)

message("Rows in controls master: ", nrow(gbd_controls_master))

# ------------------------------------------------------------
# 7) Coverage summary
# ------------------------------------------------------------
controls_coverage <- gbd_controls_master %>%
  dplyr::group_by(cause, country, iso3, region, sex, age_group) %>%
  dplyr::summarise(
    min_year = min(year, na.rm = TRUE),
    max_year = max(year, na.rm = TRUE),
    n_years  = dplyr::n_distinct(year),
    n_rows = dplyr::n(),
    .groups = "drop"
  ) %>%
  dplyr::arrange(cause, region, country)

controls_coverage_summary <- controls_coverage %>%
  dplyr::group_by(cause) %>%
  dplyr::summarise(
    n_countries = dplyr::n_distinct(iso3),
    min_year_overall = min(min_year, na.rm = TRUE),
    max_year_overall = max(max_year, na.rm = TRUE),
    n_country_series_with_23_years = sum(n_years == 23, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  dplyr::arrange(cause)

# ------------------------------------------------------------
# 8) Derived uncertainty note
# ------------------------------------------------------------
gbd_controls_uncertainty_note <- tibble::tibble(
  variable = c(
    "fatal_to_chronic_ratio",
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
  caveat = "Approximate uncertainty range derived from GBD published lower and upper bounds. Draw-level uncertainty propagation would be preferable if GBD draws are available.",
  comparator_data_caveat = "This comparator export uses all-age, both-sex estimates and is not directly comparable with the primary age-standardised multiple myeloma analysis."
)

# ------------------------------------------------------------
# 9) Save
# ------------------------------------------------------------
readr::write_csv(
  gbd_controls_long,
  here::here("data_clean", "gbd_controls_long_europe_2000_2022.csv")
)

readr::write_csv(
  gbd_controls_master,
  here::here("data_clean", "gbd_controls_master_europe_2000_2022.csv")
)

readr::write_csv(
  gbd_controls_file_log,
  here::here("outputs", "tables", "gbd_controls_file_log.csv")
)

readr::write_csv(
  controls_measure_availability,
  here::here("outputs", "tables", "gbd_controls_measure_availability.csv")
)

readr::write_csv(
  controls_coverage,
  here::here("outputs", "tables", "gbd_controls_country_year_coverage.csv")
)

readr::write_csv(
  controls_coverage_summary,
  here::here("outputs", "tables", "gbd_controls_coverage_summary.csv")
)

readr::write_csv(
  gbd_controls_uncertainty_note,
  here::here("outputs", "tables", "gbd_controls_derived_uncertainty_note.csv")
)

message("Saved control-disease GBD long and master datasets.")
message("Saved control-disease coverage, provenance, and uncertainty-note tables.")
