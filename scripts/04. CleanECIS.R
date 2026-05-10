# The Shifting burden of MM in Europe
# 04. Clean ECIS historical dataset
# ------------------------------------------------------------

source("scripts/01_project_setup.R")

# ------------------------------------------------------------
# 1) Packages
# ------------------------------------------------------------
required_packages <- c(
  "readr", "dplyr", "tidyr", "stringr",
  "janitor", "ggplot2", "here", "fs"
)

to_install <- required_packages[!required_packages %in% installed.packages()[, "Package"]]
if (length(to_install) > 0) install.packages(to_install)

invisible(lapply(required_packages, library, character.only = TRUE))

# ------------------------------------------------------------
# 2) Paths and output folders
# ------------------------------------------------------------
ecis_root <- dplyr::case_when(
  fs::dir_exists(here::here("data_raw", "ecis")) ~ here::here("data_raw", "ecis"),
  fs::dir_exists(here::here("data_raw", "ECIS")) ~ here::here("data_raw", "ECIS"),
  TRUE ~ NA_character_
)

if (is.na(ecis_root)) {
  stop("No ECIS directory found. Expected data_raw/ecis/ or data_raw/ECIS/.", call. = FALSE)
}

path_ecis <- dplyr::case_when(
  file.exists(file.path(ecis_root, "ecis_historical_data.csv")) ~ file.path(ecis_root, "ecis_historical_data.csv"),
  TRUE ~ NA_character_
)

if (is.na(path_ecis) || !file.exists(path_ecis)) {
  stop("ECIS historical file not found. Expected ecis_historical_data.csv inside: ", ecis_root, call. = FALSE)
}

fs::dir_create(here::here("data_clean"))
fs::dir_create(here::here("outputs", "tables"))
fs::dir_create(here::here("outputs", "figures"))
fs::dir_create(here::here("outputs", "ecis"))

ecis_historical_file_log <- tibble::tibble(
  source = "ECIS historical trends",
  dataset = "historical_incidence_mortality",
  path = path_ecis,
  file_exists = file.exists(path_ecis),
  purpose = "External-source context for historical registry-based incidence and mortality trends"
)

print(ecis_historical_file_log)

# ------------------------------------------------------------
# 3) Read raw ECIS file
# ------------------------------------------------------------
ecis_raw <- readr::read_csv(
  file = path_ecis,
  col_types = readr::cols(.default = readr::col_character()),
  show_col_types = FALSE,
  progress = TRUE
) %>%
  janitor::clean_names()

message("Raw rows: ", nrow(ecis_raw))
message("Raw columns: ", ncol(ecis_raw))

# ------------------------------------------------------------
# 4) Clean
# ------------------------------------------------------------
expected_cols <- c(
  "study", "indicator", "registry", "country", "sex",
  "cancer_entity_label", "geo_code", "year", "age_min",
  "age_max", "cases", "population"
)

missing_cols <- setdiff(expected_cols, names(ecis_raw))

if (length(missing_cols) > 0) {
  stop("Missing expected ECIS columns: ", paste(missing_cols, collapse = ", "), call. = FALSE)
}

ecis_clean <- ecis_raw %>%
  dplyr::select(dplyr::all_of(expected_cols)) %>%
  dplyr::mutate(
    dplyr::across(
      dplyr::everything(),
      ~ dplyr::na_if(.x, "NA")
    )
  ) %>%
  dplyr::mutate(
    dplyr::across(
      c(study, indicator, registry, country, sex, cancer_entity_label, geo_code),
      ~ stringr::str_trim(.x)
    ),
    country_original = country,
    country = standardise_country_names(country)
  ) %>%
  dplyr::filter(
    dplyr::if_any(dplyr::everything(), ~ !is.na(.x) & .x != "")
  ) %>%
  dplyr::mutate(
    year = suppressWarnings(as.integer(year)),
    age_min = suppressWarnings(as.integer(age_min)),
    age_max = suppressWarnings(as.integer(age_max)),
    cases = suppressWarnings(as.numeric(cases)),
    population = suppressWarnings(as.numeric(population))
  )

# ------------------------------------------------------------
# 5) Keep only multiple myeloma + incidence/mortality + male/female
# ------------------------------------------------------------
ecis_mm_all_labels <- ecis_clean %>%
  dplyr::filter(
    !is.na(cancer_entity_label),
    stringr::str_detect(
      cancer_entity_label,
      stringr::regex("^multiple myeloma$", ignore_case = TRUE)
    ),
    !is.na(indicator),
    indicator %in% c("Incidence", "Mortality"),
    !is.na(sex),
    sex %in% c("Male", "Female"),
    !is.na(country),
    !is.na(year),
    !is.na(cases),
    !is.na(population)
  )

message("Rows after MM filter before aggregate-label removal: ", nrow(ecis_mm_all_labels))
message("Countries/labels before aggregate-label removal: ", dplyr::n_distinct(ecis_mm_all_labels$country))
message("Registries before aggregate-label removal: ", dplyr::n_distinct(ecis_mm_all_labels$registry))

# ------------------------------------------------------------
# 6) Remove regional aggregate/repeated labels
# ------------------------------------------------------------
non_country_labels <- c(
  "Central Europe",
  "Eastern Europe",
  "EU-27",
  "European pool of registries",
  "Northern Europe",
  "Southern Europe",
  "Western Europe",
  "UK and Ireland"
)

ecis_excluded_aggregate_labels <- ecis_mm_all_labels %>%
  dplyr::filter(country %in% non_country_labels) %>%
  dplyr::count(country, indicator, sex, name = "n_rows") %>%
  dplyr::arrange(country, indicator, sex)

ecis_mm <- ecis_mm_all_labels %>%
  dplyr::filter(!country %in% non_country_labels)

message("Rows after aggregate-label removal: ", nrow(ecis_mm))
message("Countries after aggregate-label removal: ", dplyr::n_distinct(ecis_mm$country))
message("Registries after aggregate-label removal: ", dplyr::n_distinct(ecis_mm$registry))
message("Year range: ", min(ecis_mm$year, na.rm = TRUE), " to ", max(ecis_mm$year, na.rm = TRUE))

# ------------------------------------------------------------
# 7) Country coverage
# ------------------------------------------------------------
country_coverage <- ecis_mm %>%
  dplyr::group_by(country, indicator, sex) %>%
  dplyr::summarise(
    min_year = min(year, na.rm = TRUE),
    max_year = max(year, na.rm = TRUE),
    n_years = dplyr::n_distinct(year),
    n_rows = dplyr::n(),
    n_registries = dplyr::n_distinct(registry),
    .groups = "drop"
  ) %>%
  dplyr::arrange(country, indicator, sex)

# ------------------------------------------------------------
# 8) Selected country group for contextual figure
# ------------------------------------------------------------
selected_countries <- c(
  "Austria", "Belgium",
  "Denmark", "Finland",
  "Germany", "Italy",
  "Spain", "Switzerland"
)

available_selected <- selected_countries[selected_countries %in% unique(ecis_mm$country)]
missing_selected <- setdiff(selected_countries, available_selected)

if (length(available_selected) == 0) {
  stop("None of the selected countries were found in the ECIS file.", call. = FALSE)
}

message("Selected countries available: ", paste(available_selected, collapse = ", "))

if (length(missing_selected) > 0) {
  warning(
    "Selected countries not found in ECIS historical file: ",
    paste(missing_selected, collapse = ", "),
    call. = FALSE
  )
}

ecis_mm_selected <- ecis_mm %>%
  dplyr::filter(country %in% available_selected)

selected_country_coverage <- ecis_mm_selected %>%
  dplyr::group_by(country, indicator, sex) %>%
  dplyr::summarise(
    min_year = min(year, na.rm = TRUE),
    max_year = max(year, na.rm = TRUE),
    n_years = dplyr::n_distinct(year),
    n_rows = dplyr::n(),
    n_registries = dplyr::n_distinct(registry),
    .groups = "drop"
  ) %>%
  dplyr::arrange(country, indicator, sex)

# ------------------------------------------------------------
# 9) Aggregate to both sexes combined by country-year-indicator
# Rate: unadjusted per 100,000 based on summed cases/population.
# ------------------------------------------------------------
ecis_mm_selected_both <- ecis_mm_selected %>%
  dplyr::group_by(country, year, indicator) %>%
  dplyr::summarise(
    cases = sum(cases, na.rm = TRUE),
    population = sum(population, na.rm = TRUE),
    unadjusted_rate_per_100000 = dplyr::if_else(
      population > 0,
      cases / population * 100000,
      NA_real_
    ),
    n_registries = dplyr::n_distinct(registry),
    .groups = "drop"
  ) %>%
  dplyr::mutate(
    sex = "Both",
    source = "ECIS historical registry data",
    rate_type = "Crude/unadjusted rate based on summed male and female cases and population"
  ) %>%
  dplyr::arrange(country, year, indicator)

# ------------------------------------------------------------
# 10) Save cleaned datasets and tables
# ------------------------------------------------------------
readr::write_csv(
  ecis_mm,
  here::here("data_clean", "ecis_mm_historical_long.csv")
)

readr::write_csv(
  ecis_mm_selected_both,
  here::here("data_clean", "ecis_mm_selected_countries_bothsex_long.csv")
)

readr::write_csv(
  ecis_historical_file_log,
  here::here("outputs", "tables", "ecis_historical_file_log.csv")
)

readr::write_csv(
  country_coverage,
  here::here("outputs", "tables", "ecis_mm_country_coverage.csv")
)

readr::write_csv(
  selected_country_coverage,
  here::here("outputs", "tables", "ecis_mm_selected_country_coverage.csv")
)

readr::write_csv(
  ecis_excluded_aggregate_labels,
  here::here("outputs", "tables", "ecis_excluded_aggregate_labels.csv")
)

# ------------------------------------------------------------
# 11) Plot contextual ECIS figure
# ------------------------------------------------------------
plot_data <- ecis_mm_selected_both %>%
  dplyr::filter(year >= 1990) %>%
  dplyr::mutate(
    indicator = factor(indicator, levels = c("Incidence", "Mortality")),
    country = factor(country, levels = available_selected)
  )

p_ecis_selected <- ggplot2::ggplot(
  plot_data,
  ggplot2::aes(
    x = year,
    y = unadjusted_rate_per_100000,
    linetype = indicator
  )
) +
  ggplot2::geom_line(linewidth = 0.6, na.rm = TRUE) +
  ggplot2::scale_linetype_manual(
    values = c(
      "Incidence" = "solid",
      "Mortality" = "dotted"
    )
  ) +
  ggplot2::scale_y_continuous(
    breaks = seq(0, 14, by = 3),
    expand = c(0, 0)
  ) +
  ggplot2::coord_cartesian(ylim = c(0, 14)) +
  ggplot2::facet_wrap(~ country, scales = "fixed", ncol = 2) +
  ggplot2::labs(
    title = NULL,
    subtitle = NULL,
    x = "Year",
    y = "Crude rate per 100,000",
    linetype = NULL
  ) +
  theme_mm(base_size = 10) +
  ggplot2::theme(
    legend.position = "top",
    strip.text = ggplot2::element_text(face = "bold"),
    panel.grid.minor = ggplot2::element_blank()
  )

p_ecis_selected

save_plot_pdf(
  plot = p_ecis_selected,
  filename = "supplementary_figure_ecis_selected_country_trends.pdf",
  width = 8,
  height = 10
)

# ------------------------------------------------------------
# 12) Reproducibility section
# ------------------------------------------------------------
summary_lines <- c(
  paste0("Input file: ", path_ecis),
  paste0("Raw rows: ", nrow(ecis_raw)),
  paste0("Rows after cleaning and MM filter before aggregate-label removal: ", nrow(ecis_mm_all_labels)),
  paste0("Rows after aggregate-label removal: ", nrow(ecis_mm)),
  paste0("Countries in MM dataset after aggregate-label removal: ", dplyr::n_distinct(ecis_mm$country)),
  paste0("Registries in MM dataset after aggregate-label removal: ", dplyr::n_distinct(ecis_mm$registry)),
  paste0("Year range in MM dataset: ", min(ecis_mm$year, na.rm = TRUE), " to ", max(ecis_mm$year, na.rm = TRUE)),
  paste0("Selected countries requested: ", paste(selected_countries, collapse = ", ")),
  paste0("Selected countries included: ", paste(available_selected, collapse = ", ")),
  paste0("Selected countries missing: ", ifelse(length(missing_selected) == 0, "None", paste(missing_selected, collapse = ", "))),
  paste0("Rows in selected-country analysis dataset: ", nrow(ecis_mm_selected_both)),
  "Important note: ECIS selected-country rates are crude/unadjusted and used only for external historical context, not as primary estimates."
)

writeLines(
  summary_lines,
  con = here::here("outputs", "ecis", "ecis_mm_selected_country_figure_summary.txt")
)

message("\nDone.")
message("Created files:")
message("- data_clean/ecis_mm_historical_long.csv")
message("- data_clean/ecis_mm_selected_countries_bothsex_long.csv")
message("- outputs/tables/ecis_historical_file_log.csv")
message("- outputs/tables/ecis_mm_country_coverage.csv")
message("- outputs/tables/ecis_mm_selected_country_coverage.csv")
message("- outputs/tables/ecis_excluded_aggregate_labels.csv")
message("- outputs/figures/supplementary_figure_ecis_selected_country_trends.pdf")
message("- outputs/ecis/ecis_mm_selected_country_figure_summary.txt")