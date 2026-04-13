
# ============================================================
# Multiple myeloma burden in Europe
# Script 01 of 06: project setup, folders, helper functions,
# and country / region dictionary
#
# Run this script once from the project root, or let the other
# numbered scripts source it automatically.
# ============================================================

options(stringsAsFactors = FALSE, scipen = 999)

required_packages <- c(
  "tidyverse",
  "here",
  "janitor",
  "fs",
  "writexl",
  "ggrepel",
  "patchwork",
  "lme4",
  "lmerTest",
  "broom.mixed",
  "segmented",
  "scales"
)

install_if_missing <- function(packages) {
  missing_packages <- packages[!packages %in% rownames(installed.packages())]
  if (length(missing_packages) > 0) {
    install.packages(missing_packages, dependencies = TRUE)
  }
}

load_project_packages <- function(packages) {
  suppressPackageStartupMessages(
    invisible(lapply(packages, library, character.only = TRUE))
  )
}

install_if_missing(required_packages)
load_project_packages(required_packages)

make_project_dirs <- function() {
  dirs <- c(
    here::here("data_raw"),
    here::here("data_raw", "gbd"),
    here::here("data_raw", "globocan"),
    here::here("data_raw", "ecis"),
    here::here("data_clean"),
    here::here("outputs"),
    here::here("outputs", "figures"),
    here::here("outputs", "tables"),
    here::here("outputs", "logs")
  )
  purrr::walk(dirs, fs::dir_create)
  invisible(dirs)
}

safe_numeric <- function(x) {
  readr::parse_number(
    as.character(x),
    locale = readr::locale(grouping_mark = ",", decimal_mark = ".")
  )
}

standardise_country_names <- function(x) {
  x_std <- stringr::str_squish(as.character(x))

  dplyr::case_when(
    x_std %in% c("Czechia") ~ "Czech Republic",
    x_std %in% c("Republic of Moldova") ~ "Moldova",
    x_std %in% c("The Republic of Moldova") ~ "Moldova",
    x_std %in% c("North Macedonia (Republic of)") ~ "North Macedonia",
    x_std %in% c("The former Yugoslav Republic of Macedonia") ~ "North Macedonia",
    x_std %in% c("United Kingdom of Great Britain and Northern Ireland") ~ "United Kingdom",
    x_std %in% c("UK") ~ "United Kingdom",
    x_std %in% c("Bosnia and Herz.") ~ "Bosnia and Herzegovina",
    x_std %in% c("Russian Federation") ~ "Russia",
    TRUE ~ x_std
  )
}

standardise_sex <- function(x) {
  x_std <- stringr::str_to_lower(stringr::str_squish(as.character(x)))

  dplyr::case_when(
    x_std %in% c("both", "both sexes", "all", "all sexes") ~ "Both",
    x_std %in% c("male", "males", "men") ~ "Male",
    x_std %in% c("female", "females", "women") ~ "Female",
    TRUE ~ NA_character_
  )
}

standardise_age_group <- function(x) {
  x_std <- stringr::str_to_lower(stringr::str_squish(as.character(x)))

  dplyr::case_when(
    x_std %in% c("age-standardized", "age standardized", "age-standardised", "age standardised") ~
      "Age-standardized",
    TRUE ~ as.character(x)
  )
}

find_first_file <- function(candidates) {
  existing <- candidates[file.exists(candidates)]
  if (length(existing) == 0) {
    stop(
      "None of the expected input files were found.\nChecked:\n",
      paste(candidates, collapse = "\n"),
      call. = FALSE
    )
  }
  existing[[1]]
}

pick_first_existing <- function(df, choices, object_name = "data frame") {
  found <- choices[choices %in% names(df)]
  if (length(found) == 0) {
    stop(
      "None of the expected columns were found in ", object_name, ".\nExpected one of: ",
      paste(choices, collapse = ", "),
      call. = FALSE
    )
  }
  df[[found[[1]]]]
}

assert_unique_keys <- function(data, keys, data_name = "dataset") {
  duplicate_rows <- data %>%
    dplyr::group_by(dplyr::across(dplyr::all_of(keys))) %>%
    dplyr::summarise(n = dplyr::n(), .groups = "drop") %>%
    dplyr::filter(n > 1)

  if (nrow(duplicate_rows) > 0) {
    readr::write_csv(
      duplicate_rows,
      here::here("outputs", "logs", paste0(gsub(" ", "_", tolower(data_name)), "_duplicate_keys.csv"))
    )
    stop(
      "Duplicate keys detected in ", data_name,
      ". See outputs/logs for the duplicate key audit.",
      call. = FALSE
    )
  }

  invisible(TRUE)
}

country_dictionary <- tibble::tribble(
  ~country,                  ~iso3, ~region,
  "Albania",                 "ALB", "Southern Europe",
  "Austria",                 "AUT", "Western Europe",
  "Belgium",                 "BEL", "Western Europe",
  "Bosnia and Herzegovina",  "BIH", "Southern Europe",
  "Bulgaria",                "BGR", "Eastern Europe",
  "Croatia",                 "HRV", "Southern Europe",
  "Cyprus",                  "CYP", "Southern Europe",
  "Czech Republic",          "CZE", "Eastern Europe",
  "Denmark",                 "DNK", "Northern Europe",
  "Estonia",                 "EST", "Northern Europe",
  "Finland",                 "FIN", "Northern Europe",
  "France",                  "FRA", "Western Europe",
  "Germany",                 "DEU", "Western Europe",
  "Greece",                  "GRC", "Southern Europe",
  "Hungary",                 "HUN", "Eastern Europe",
  "Iceland",                 "ISL", "Northern Europe",
  "Ireland",                 "IRL", "Northern Europe",
  "Italy",                   "ITA", "Southern Europe",
  "Latvia",                  "LVA", "Northern Europe",
  "Lithuania",               "LTU", "Northern Europe",
  "Luxembourg",              "LUX", "Western Europe",
  "Malta",                   "MLT", "Southern Europe",
  "Montenegro",              "MNE", "Southern Europe",
  "Netherlands",             "NLD", "Western Europe",
  "North Macedonia",         "MKD", "Southern Europe",
  "Norway",                  "NOR", "Northern Europe",
  "Poland",                  "POL", "Eastern Europe",
  "Portugal",                "PRT", "Southern Europe",
  "Romania",                 "ROU", "Eastern Europe",
  "Serbia",                  "SRB", "Southern Europe",
  "Slovakia",                "SVK", "Eastern Europe",
  "Slovenia",                "SVN", "Southern Europe",
  "Spain",                   "ESP", "Southern Europe",
  "Sweden",                  "SWE", "Northern Europe",
  "Switzerland",             "CHE", "Western Europe",
  "United Kingdom",          "GBR", "Northern Europe",
  "Belarus",                 "BLR", "Eastern Europe",
  "Moldova",                 "MDA", "Eastern Europe",
  "Ukraine",                 "UKR", "Eastern Europe"
) %>%
  dplyr::mutate(country = standardise_country_names(country))

make_project_dirs()

readr::write_csv(
  country_dictionary,
  here::here("data_clean", "country_dictionary.csv")
)


save_plot_pdf <- function(plot, filename, width, height) {
  ggplot2::ggsave(
    filename = here::here("outputs", "figures", filename),
    plot = plot,
    device = grDevices::cairo_pdf,
    width = width,
    height = height,
    units = "in",
    bg = "white"
  )
}

save_plot_png <- function(plot, filename, width, height, dpi = 320) {
  ggplot2::ggsave(
    filename = here::here("outputs", "figures", filename),
    plot = plot,
    width = width,
    height = height,
    units = "in",
    dpi = dpi,
    bg = "white"
  )
}



message("Project setup complete: packages loaded, folders created, dictionary written.")
