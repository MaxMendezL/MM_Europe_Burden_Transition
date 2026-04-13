# ============================================================
# ECIS_multiple_myeloma_selected_countries_figure.R
# Purpose:
#   Reproducible end-to-end workflow to create the ECIS figure
#   for historical multiple myeloma incidence and mortality
#   trends in selected European countries.
#
# Output:
#   1) Clean long-format multiple myeloma ECIS dataset
#   2) Both-sex country-year analysis dataset
#   3) Publication figure:
#      figure_ecis_selected_country_trends.png
#
# Notes:
#   - Uses raw ECIS historical data file
#   - Keeps only incidence and mortality
#   - Uses crude rates per 100,000 based on ECIS cases/population
#   - Figure is intended as registry-based validation/sensitivity
#     support for the main GBD-based manuscript
# ============================================================

#rm(list = ls())

# ------------------------------------------------------------
# 1) Packages
# ------------------------------------------------------------
required_packages <- c(
  "readr",
  "dplyr",
  "tidyr",
  "stringr",
  "janitor",
  "ggplot2",
  "here",
  "fs"
)

to_install <- required_packages[!required_packages %in% installed.packages()[, "Package"]]
if (length(to_install) > 0) install.packages(to_install)

invisible(lapply(required_packages, library, character.only = TRUE))

# Use explicit namespaces for stability in shared code
select    <- dplyr::select
filter    <- dplyr::filter
mutate    <- dplyr::mutate
arrange   <- dplyr::arrange
summarise <- dplyr::summarise
count     <- dplyr::count

# ------------------------------------------------------------
# 2) Paths and output folders
# ------------------------------------------------------------
path_ecis <- here("data_raw", "ECIS", "ecis_historical_data.csv")

if (!file.exists(path_ecis)) {
  stop("ECIS file not found at: ", path_ecis)
}

fs::dir_create(here("data_clean"))
fs::dir_create(here("outputs", "tables"))
fs::dir_create(here("outputs", "figures"))
fs::dir_create(here("outputs", "ecis"))

# ------------------------------------------------------------
# 3) Read raw ECIS file
# ------------------------------------------------------------
message("Reading raw ECIS historical data...")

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
# 4) Keep expected columns and clean basic structure
# ------------------------------------------------------------
expected_cols <- c(
  "study",
  "indicator",
  "registry",
  "country",
  "sex",
  "cancer_entity_label",
  "geo_code",
  "year",
  "age_min",
  "age_max",
  "cases",
  "population"
)

missing_cols <- setdiff(expected_cols, names(ecis_raw))
if (length(missing_cols) > 0) {
  stop("Missing expected columns: ", paste(missing_cols, collapse = ", "))
}

ecis_clean <- ecis_raw %>%
  dplyr::select(dplyr::all_of(expected_cols)) %>%
  dplyr::mutate(dplyr::across(everything(), ~ na_if(.x, "NA"))) %>%
  dplyr::mutate(
    dplyr::across(
      c(study, indicator, registry, country, sex, cancer_entity_label, geo_code),
      ~ stringr::str_trim(.x)
    )
  ) %>%
  dplyr::filter(
    dplyr::if_any(everything(), ~ !is.na(.x) & .x != "")
  ) %>%
  dplyr::mutate(
    year       = suppressWarnings(as.integer(year)),
    age_min    = suppressWarnings(as.integer(age_min)),
    age_max    = suppressWarnings(as.integer(age_max)),
    cases      = suppressWarnings(as.numeric(cases)),
    population = suppressWarnings(as.numeric(population))
  )

# ------------------------------------------------------------
# 5) Filter to multiple myeloma + incidence/mortality + sex
# ------------------------------------------------------------
ecis_mm <- ecis_clean %>%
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

message("Rows after MM filter: ", nrow(ecis_mm))
message("Countries after MM filter: ", dplyr::n_distinct(ecis_mm$country))
message("Registries after MM filter: ", dplyr::n_distinct(ecis_mm$registry))
message("Year range: ", min(ecis_mm$year, na.rm = TRUE), " to ", max(ecis_mm$year, na.rm = TRUE))

# ------------------------------------------------------------
# 6) Remove obvious supra-country aggregates if present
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

ecis_mm <- ecis_mm %>%
  dplyr::filter(!country %in% non_country_labels)

# ------------------------------------------------------------
# 7) Country coverage audit
# ------------------------------------------------------------
country_coverage <- ecis_mm %>%
  dplyr::group_by(country, indicator, sex) %>%
  dplyr::summarise(
    min_year = min(year, na.rm = TRUE),
    max_year = max(year, na.rm = TRUE),
    n_years  = dplyr::n_distinct(year),
    n_rows   = dplyr::n(),
    .groups  = "drop"
  ) %>%
  dplyr::arrange(country, indicator, sex)

readr::write_csv(
  country_coverage,
  here("outputs", "tables", "ecis_mm_country_coverage.csv")
)

# ------------------------------------------------------------
# 8) Selected flagship countries
# ------------------------------------------------------------
selected_countries <- c(
  "Austria",
  "Denmark",
  "Finland",
  "Norway",
  "Spain",
  "Sweden",
  "United Kingdom"
)

available_selected <- selected_countries[selected_countries %in% unique(ecis_mm$country)]

if (length(available_selected) == 0) {
  stop("None of the selected countries were found in the ECIS file.")
}

message("Selected countries available: ", paste(available_selected, collapse = ", "))

ecis_mm_selected <- ecis_mm %>%
  dplyr::filter(country %in% available_selected)

# ------------------------------------------------------------
# 9) Aggregate to both sexes combined by country-year-indicator
# ------------------------------------------------------------
# This produces the exact analysis dataset used in the figure.
# Rate is crude rate per 100,000 based on summed cases/population.
ecis_mm_selected_both <- ecis_mm_selected %>%
  dplyr::group_by(country, year, indicator) %>%
  dplyr::summarise(
    cases = sum(cases, na.rm = TRUE),
    population = sum(population, na.rm = TRUE),
    crude_rate_per_100000 = dplyr::if_else(
      population > 0,
      cases / population * 100000,
      NA_real_
    ),
    n_registries = dplyr::n_distinct(registry),
    .groups = "drop"
  ) %>%
  dplyr::arrange(country, year, indicator)

# ------------------------------------------------------------
# 10) Save cleaned analysis datasets
# ------------------------------------------------------------
readr::write_csv(
  ecis_mm,
  here("data_clean", "ecis_mm_historical_long.csv")
)

readr::write_csv(
  ecis_mm_selected_both,
  here("data_clean", "ecis_mm_selected_countries_bothsex_long.csv")
)

# ------------------------------------------------------------
# 11) Plot figure
# ------------------------------------------------------------
plot_data <- ecis_mm_selected_both %>%
  dplyr::mutate(
    indicator = factor(indicator, levels = c("Incidence", "Mortality"))
  )

p_ecis_selected <- ggplot2::ggplot(
  plot_data,
  ggplot2::aes(x = year, y = crude_rate_per_100000, linetype = indicator)
) +
  ggplot2::geom_line(linewidth = 0.9, na.rm = TRUE) +
  ggplot2::facet_wrap(~ country, scales = "free_y", ncol = 3) +
  ggplot2::labs(
    title = "Registry-based multiple myeloma trends in selected European countries",
    subtitle = "ECIS historical data; crude rates per 100,000; both sexes combined",
    x = "Year",
    y = "Crude rate per 100,000",
    linetype = NULL
  ) +
  ggplot2::theme_minimal(base_size = 12) +
  ggplot2::theme(
    legend.position = "top",
    plot.title = ggplot2::element_text(face = "bold"),
    strip.text = ggplot2::element_text(face = "bold"),
    panel.grid.minor = ggplot2::element_blank()
  )

save_plot_pdf(
  plot = p_ecis_selected,
  filename = "figure_ecis_selected_country_trends.pdf",
  width = 11,
  height = 8
)

# ------------------------------------------------------------
# 12) Reproducibility summary
# ------------------------------------------------------------
summary_lines <- c(
  paste0("Input file: ", path_ecis),
  paste0("Raw rows: ", nrow(ecis_raw)),
  paste0("Rows after cleaning and MM filter: ", nrow(ecis_mm)),
  paste0("Countries in MM dataset: ", dplyr::n_distinct(ecis_mm$country)),
  paste0("Registries in MM dataset: ", dplyr::n_distinct(ecis_mm$registry)),
  paste0("Year range in MM dataset: ", min(ecis_mm$year, na.rm = TRUE), " to ", max(ecis_mm$year, na.rm = TRUE)),
  paste0("Selected countries included: ", paste(available_selected, collapse = ", ")),
  paste0("Rows in selected-country analysis dataset: ", nrow(ecis_mm_selected_both))
)

writeLines(
  summary_lines,
  con = here("outputs", "ecis", "ecis_mm_selected_country_figure_summary.txt")
)

message("\nDone.")
message("Created files:")
message("- data_clean/ecis_mm_historical_long.csv")
message("- data_clean/ecis_mm_selected_countries_bothsex_long.csv")
message("- outputs/tables/ecis_mm_country_coverage.csv")
message("- outputs/figures/figure_ecis_selected_country_trends.png")
message("- outputs/ecis/ecis_mm_selected_country_figure_summary.txt")
