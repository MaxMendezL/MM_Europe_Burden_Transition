# ============================================================
# The Shifting burden of MM in Europe
# 04b. Build GBD controls master:
# Multiple myeloma vs CML vs pancreatic cancer
# ============================================================

source("scripts/01_project_setup.R")

# ------------------------------------------------------------
# Input
# ------------------------------------------------------------
path_gbd_controls_raw <- find_first_file(c(
  here::here("data_raw", "gbd", "gbd_controls_full.csv"),
  here::here("data_raw", "gbd", "GBD_controls_full.csv"),
  here::here("data_raw", "gbd", "IHME-GBD_controls.csv"),
  here::here("data_raw", "gbd", "IHME-GBD_2023_controls.csv"),
  here::here("data_raw", "gbd", "gbd_controls_master_europe_2000_2022.csv") # raw file wrongly named as master
))

gbd_raw <- readr::read_csv(path_gbd_controls_raw, show_col_types = FALSE) %>%
  janitor::clean_names()

message("Using control-disease GBD file: ", path_gbd_controls_raw)
message("Rows in raw controls file: ", nrow(gbd_raw))
message("Columns in raw controls file: ", paste(names(gbd_raw), collapse = ", "))

# ------------------------------------------------------------
# Harmonise raw export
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
    !is.na(iso3),                  # drops aggregates like European Union, Nordic Region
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

assert_unique_keys(
  data = gbd_controls_long,
  keys = c("cause", "iso3", "sex", "year", "measure", "metric"),
  data_name = "GBD controls long"
)

# ------------------------------------------------------------
# Pivot to wide
# ------------------------------------------------------------
gbd_controls_wide <- gbd_controls_long %>%
  dplyr::mutate(variable = paste0(measure, "_", metric)) %>%
  dplyr::select(cause, iso3, country, region, sex, age_group, year, variable, value) %>%
  tidyr::pivot_wider(
    names_from = variable,
    values_from = value
  ) %>%
  dplyr::arrange(cause, country, year)

expected_cols <- c(
  "incidence_number", "incidence_rate",
  "prevalence_number", "prevalence_rate",
  "deaths_number", "deaths_rate",
  "dalys_number", "dalys_rate",
  "yll_number", "yll_rate",
  "yld_number", "yld_rate"
)

missing_cols <- setdiff(expected_cols, names(gbd_controls_wide))
for (nm in missing_cols) {
  gbd_controls_wide[[nm]] <- NA_real_
}

# ------------------------------------------------------------
# Derived variables
# ------------------------------------------------------------
gbd_controls_master <- gbd_controls_wide %>%
  dplyr::mutate(
    fatal_to_chronic_ratio = dplyr::if_else(
      !is.na(yld_rate) & yld_rate > 0,
      yll_rate / yld_rate,
      NA_real_
    ),
    yld_share_dalys = dplyr::if_else(
      !is.na(dalys_rate) & dalys_rate > 0,
      yld_rate / dalys_rate,
      NA_real_
    ),
    yll_share_dalys = dplyr::if_else(
      !is.na(dalys_rate) & dalys_rate > 0,
      yll_rate / dalys_rate,
      NA_real_
    ),
    mortality_incidence_ratio = dplyr::if_else(
      !is.na(incidence_rate) & incidence_rate > 0,
      deaths_rate / incidence_rate,
      NA_real_
    )
  ) %>%
  dplyr::arrange(cause, country, year)

message("Rows in controls master: ", nrow(gbd_controls_master))

# ------------------------------------------------------------
# Coverage summary
# ------------------------------------------------------------
controls_coverage <- gbd_controls_master %>%
  dplyr::group_by(cause, country, iso3, region, sex, age_group) %>%
  dplyr::summarise(
    min_year = min(year, na.rm = TRUE),
    max_year = max(year, na.rm = TRUE),
    n_years  = dplyr::n_distinct(year),
    .groups = "drop"
  ) %>%
  dplyr::arrange(cause, region, country)

# ------------------------------------------------------------
# Save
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
  controls_coverage,
  here::here("outputs", "tables", "gbd_controls_country_year_coverage.csv")
)

message("Saved control-disease GBD long and master datasets.")
