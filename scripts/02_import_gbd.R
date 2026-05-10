# The shifting burden of multiple myeloma in Europe
# 02. GBD data import and setup
# ------------------------------------------------------------

source("scripts/01_project_setup.R")

# ------------------------------------------------------------
# Input
# ------------------------------------------------------------
path_gbd <- here::here("data_raw", "gbd", "Dataset_complete.csv")

if (!file.exists(path_gbd)) {
  stop("Dataset_complete.csv not found in data_raw/gbd/", call. = FALSE)
}

gbd_raw <- readr::read_csv(path_gbd, show_col_types = FALSE) %>%
  janitor::clean_names()

message("Using GBD file: ", path_gbd)
message("GBD raw rows: ", nrow(gbd_raw))
message("GBD raw columns: ", paste(names(gbd_raw), collapse = ", "))

# ------------------------------------------------------------
# Harmonise raw export
# Final workflow: age-standardized, rate-only, multiple myeloma only
# ------------------------------------------------------------
gbd_long <- tibble::tibble(
  country_raw   = pick_first_existing(gbd_raw, c("location_name", "country", "location", "label"), "GBD raw"),
  sex_raw       = pick_first_existing(gbd_raw, c("sex_name", "sex"), "GBD raw"),
  age_group_raw = pick_first_existing(gbd_raw, c("age_name", "age_group", "age"), "GBD raw"),
  year          = as.integer(pick_first_existing(gbd_raw, c("year", "year_id"), "GBD raw")),
  cause_raw     = pick_first_existing(gbd_raw, c("cause_name", "cause"), "GBD raw"),
  measure_raw   = pick_first_existing(gbd_raw, c("measure_name", "measure"), "GBD raw"),
  metric_raw    = pick_first_existing(gbd_raw, c("metric_name", "metric"), "GBD raw"),
  value         = safe_numeric(pick_first_existing(gbd_raw, c("val", "value"), "GBD raw")),
  lower         = if ("lower" %in% names(gbd_raw)) safe_numeric(gbd_raw$lower) else NA_real_,
  upper         = if ("upper" %in% names(gbd_raw)) safe_numeric(gbd_raw$upper) else NA_real_
) %>%
  dplyr::mutate(
    country   = standardise_country_names(country_raw),
    sex       = standardise_sex(sex_raw),
    age_group = standardise_age_group(age_group_raw),
    cause     = dplyr::case_when(
      cause_raw %in% c("Multiple myeloma", "Myeloma") ~ "Multiple myeloma",
      TRUE ~ cause_raw
    ),
    measure   = standardise_measure(measure_raw),
    metric    = standardise_metric(metric_raw)
  ) %>%
  dplyr::left_join(country_dictionary, by = "country") %>%
  dplyr::filter(
    !is.na(iso3),
    cause == "Multiple myeloma",
    sex %in% c("Both", "Male", "Female"),
    age_group == "Age-standardized",
    year >= 2000,
    year <= 2022,
    measure %in% c("incidence", "prevalence", "deaths", "dalys", "yll", "yld"),
    metric == "rate"
  ) %>%
  dplyr::select(
    iso3, country, region, sex, age_group, year,
    measure, metric, value, lower, upper
  ) %>%
  dplyr::arrange(country, sex, year, measure, metric)

message("Rows in cleaned GBD long file: ", nrow(gbd_long))
message("Unique sexes kept: ", paste(sort(unique(gbd_long$sex)), collapse = " | "))
message("Unique age groups kept: ", paste(sort(unique(gbd_long$age_group)), collapse = " | "))
message("Unique measures kept: ", paste(sort(unique(gbd_long$measure)), collapse = " | "))
message("Unique metrics kept: ", paste(sort(unique(gbd_long$metric)), collapse = " | "))

assert_unique_keys(
  data = gbd_long,
  keys = c("iso3", "sex", "year", "measure", "metric"),
  data_name = "GBD long"
)

# ------------------------------------------------------------
# Availability summary
# ------------------------------------------------------------
gbd_measure_availability <- gbd_long %>%
  dplyr::count(measure, metric, sex, name = "n_rows") %>%
  dplyr::arrange(measure, metric, sex)

# ------------------------------------------------------------
# Pivot to wide, keep point estimates and GBD uncertainty intervals
# ------------------------------------------------------------
gbd_wide <- gbd_long %>%
  dplyr::mutate(variable = paste0(measure, "_", metric)) %>%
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

# ------------------------------------------------------------
# Expected rate columns
# ------------------------------------------------------------
expected_point_cols <- c(
  "incidence_rate",
  "prevalence_rate",
  "deaths_rate",
  "dalys_rate",
  "yll_rate",
  "yld_rate"
)

expected_ui_cols <- paste0(
  rep(expected_point_cols, each = 2),
  c("_lower", "_upper")
)

expected_cols <- c(expected_point_cols, expected_ui_cols)

missing_cols <- setdiff(expected_cols, names(gbd_wide))

if (length(missing_cols) > 0) {
  warning(
    "The following expected GBD columns are missing and will be created as NA: ",
    paste(missing_cols, collapse = ", "),
    call. = FALSE
  )
}

for (nm in missing_cols) {
  gbd_wide[[nm]] <- NA_real_
}

# ------------------------------------------------------------
# Derived variables
# ------------------------------------------------------------
gbd_master <- gbd_wide %>%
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
    treatment_era = dplyr::case_when(
      year >= 2000 & year <= 2004 ~ "2000-2004",
      year >= 2005 & year <= 2015 ~ "2005-2015",
      year >= 2016 & year <= 2022 ~ "2016-2022",
      TRUE ~ NA_character_
    )
  ) %>%
  dplyr::arrange(country, sex, year)

# ------------------------------------------------------------
# Coverage summary
# ------------------------------------------------------------
gbd_country_sex_year_coverage <- gbd_master %>%
  dplyr::group_by(country, iso3, region, sex) %>%
  dplyr::summarise(
    min_year = min(year, na.rm = TRUE),
    max_year = max(year, na.rm = TRUE),
    n_years  = dplyr::n_distinct(year),
    .groups = "drop"
  ) %>%
  dplyr::arrange(region, country, sex)

# ------------------------------------------------------------
# Uncertainty note for derived ratios
# ------------------------------------------------------------
gbd_uncertainty_note <- tibble::tibble(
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
  caveat = "Approximate uncertainty range derived from GBD published lower and upper bounds. Draw-level uncertainty propagation would be preferable if GBD draws are available."
)

# ------------------------------------------------------------
# Save
# ------------------------------------------------------------
readr::write_csv(
  gbd_long,
  here::here("data_clean", "gbd_long_mm_europe_2000_2022.csv")
)

readr::write_csv(
  gbd_master,
  here::here("data_clean", "gbd_master_mm_europe_2000_2022.csv")
)

readr::write_csv(
  gbd_measure_availability,
  here::here("outputs", "tables", "gbd_measure_availability.csv")
)

readr::write_csv(
  gbd_country_sex_year_coverage,
  here::here("outputs", "tables", "gbd_country_sex_year_coverage.csv")
)

readr::write_csv(
  gbd_uncertainty_note,
  here::here("outputs", "tables", "gbd_derived_uncertainty_note.csv")
)

message("Saved cleaned GBD long and master datasets with GBD uncertainty bounds.")
