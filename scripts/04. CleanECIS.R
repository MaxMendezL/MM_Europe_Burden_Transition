# ============================================================
# The shifting burden of multiple myeloma in Europe
# 04. Clean ECIS historical data
# ============================================================

source("scripts/01_project_setup.R")

# ============================================================
# 1) Paths
# ============================================================

ecis_root <- dplyr::case_when(
  fs::dir_exists(here::here("data_raw", "ecis")) ~ here::here("data_raw", "ecis"),
  fs::dir_exists(here::here("data_raw", "ECIS")) ~ here::here("data_raw", "ECIS"),
  TRUE ~ NA_character_
)

path_ecis_large <- if (!is.na(ecis_root)) {
  dplyr::case_when(
    file.exists(file.path(ecis_root, "ecis_historical_data.csv")) ~
      file.path(ecis_root, "ecis_historical_data.csv"),
    TRUE ~ NA_character_
  )
} else {
  NA_character_
}

path_ecis_age_dir <- here::here("data_raw", "ecis_age_specific_trends")

ecis_age_files <- if (fs::dir_exists(path_ecis_age_dir)) {
  list.files(
    path_ecis_age_dir,
    pattern = "ECIS.*Incidence_mortality trends by age.*\\.csv$",
    full.names = TRUE
  )
} else {
  character()
}

if (
  (is.na(path_ecis_large) || !file.exists(path_ecis_large)) &&
  length(ecis_age_files) == 0
) {
  stop(
    "No ECIS historical input found. Expected either ecis_historical_data.csv in data_raw/ecis/ or country ECIS age-specific files in data_raw/ecis_age_specific_trends/.",
    call. = FALSE
  )
}

selected_countries <- c(
  "Austria", "Belgium",
  "Denmark", "Finland",
  "Germany", "Italy",
  "Spain", "Switzerland"
)

# Additional countries available from the uploaded country-specific ECIS files.
selected_age_countries <- c(
  "Austria", "Belgium", "Denmark", "Finland",
  "France", "Germany", "Italy", "Netherlands",
  "Poland", "Spain", "Switzerland", "United Kingdom"
)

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

ecis_file_log <- tibble::tibble(
  source = c(
    "ECIS historical trends",
    "ECIS age-specific country files"
  ),
  dataset = c(
    "historical_incidence_mortality_large_file",
    "historical_incidence_mortality_by_age_country_files"
  ),
  path = c(
    dplyr::if_else(is.na(path_ecis_large), NA_character_, path_ecis_large),
    path_ecis_age_dir
  ),
  file_exists = c(
    !is.na(path_ecis_large) && file.exists(path_ecis_large),
    length(ecis_age_files) > 0
  ),
  n_files = c(
    dplyr::if_else(!is.na(path_ecis_large) && file.exists(path_ecis_large), 1L, 0L),
    length(ecis_age_files)
  ),
  purpose = c(
    "External historical context for registry-based crude incidence and mortality trends",
    "External temporal triangulation using age-specific registry-based incidence and mortality trends"
  )
)

write_table(
  ecis_file_log,
  "ecis_historical_file_log.csv"
)

# ============================================================
# 2) Large ECIS historical file
# ============================================================

if (!is.na(path_ecis_large) && file.exists(path_ecis_large)) {
  
  message("Using ECIS historical file: ", path_ecis_large)
  
  ecis_raw <- readr::read_csv(
    file = path_ecis_large,
    col_types = readr::cols(.default = readr::col_character()),
    show_col_types = FALSE,
    progress = TRUE
  ) %>%
    janitor::clean_names()
  
  expected_cols <- c(
    "study", "indicator", "registry", "country", "sex",
    "cancer_entity_label", "geo_code", "year", "age_min",
    "age_max", "cases", "population"
  )
  
  assert_has_cols(
    ecis_raw,
    expected_cols,
    data_name = "ECIS historical raw"
  )
  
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
        ~ stringr::str_squish(.x)
      ),
      country_original = country,
      country = standardise_country_names(country),
      year = suppressWarnings(as.integer(year)),
      age_min = suppressWarnings(as.integer(age_min)),
      age_max = suppressWarnings(as.integer(age_max)),
      cases = safe_numeric(cases),
      population = safe_numeric(population)
    ) %>%
    dplyr::filter(
      dplyr::if_any(dplyr::everything(), ~ !is.na(.x) & .x != "")
    )
  
  ecis_mm_all_labels <- ecis_clean %>%
    dplyr::filter(
      !is.na(cancer_entity_label),
      stringr::str_detect(
        cancer_entity_label,
        stringr::regex("^multiple myeloma$", ignore_case = TRUE)
      ),
      indicator %in% c("Incidence", "Mortality"),
      sex %in% c("Male", "Female"),
      !is.na(country),
      !is.na(year),
      !is.na(cases),
      !is.na(population)
    )
  
  ecis_excluded_aggregate_labels <- ecis_mm_all_labels %>%
    dplyr::filter(country %in% non_country_labels) %>%
    dplyr::count(country, indicator, sex, name = "n_rows") %>%
    dplyr::arrange(country, indicator, sex)
  
  ecis_mm <- ecis_mm_all_labels %>%
    dplyr::filter(!country %in% non_country_labels)
  
  ecis_mm_country_coverage <- ecis_mm %>%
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
  
  available_selected <- selected_countries[selected_countries %in% unique(ecis_mm$country)]
  missing_selected <- setdiff(selected_countries, available_selected)
  
  if (length(available_selected) == 0) {
    warning(
      "None of the selected countries were found in the large ECIS historical file.",
      call. = FALSE
    )
  }
  
  ecis_mm_selected <- ecis_mm %>%
    dplyr::filter(country %in% available_selected)
  
  ecis_mm_selected_country_coverage <- ecis_mm_selected %>%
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
  
  # Crude both-sex rates by summing male and female cases and populations.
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
      rate_type = "Crude rate based on summed male and female cases and population"
    ) %>%
    dplyr::arrange(country, year, indicator)
  
  ecis_directionality_selected <- ecis_mm_selected_both %>%
    dplyr::filter(year >= 1990, indicator %in% c("Incidence", "Mortality")) %>%
    dplyr::group_by(country, indicator) %>%
    dplyr::summarise(
      n_years = dplyr::n_distinct(year),
      first_year = min(year, na.rm = TRUE),
      last_year = max(year, na.rm = TRUE),
      first_rate = unadjusted_rate_per_100000[which.min(year)],
      last_rate = unadjusted_rate_per_100000[which.max(year)],
      absolute_change = last_rate - first_rate,
      percent_change = 100 * absolute_change / first_rate,
      slope_per_year = tryCatch({
        fit <- stats::lm(unadjusted_rate_per_100000 ~ year, data = dplyr::cur_data())
        unname(stats::coef(fit)["year"])
      }, error = function(e) NA_real_),
      .groups = "drop"
    ) %>%
    tidyr::pivot_wider(
      names_from = indicator,
      values_from = c(
        n_years,
        first_year,
        last_year,
        first_rate,
        last_rate,
        absolute_change,
        percent_change,
        slope_per_year
      )
    ) %>%
    dplyr::mutate(
      incidence_mortality_slope_difference =
        slope_per_year_Incidence - slope_per_year_Mortality,
      pattern = dplyr::case_when(
        slope_per_year_Incidence > 0 & slope_per_year_Mortality <= 0 ~
          "Incidence rose while mortality was flat or declining",
        slope_per_year_Incidence > slope_per_year_Mortality ~
          "Incidence rose faster than mortality",
        TRUE ~ "Other pattern"
      )
    ) %>%
    dplyr::arrange(country)
  
  plot_selected <- ecis_mm_selected_both %>%
    dplyr::filter(year >= 1990) %>%
    dplyr::mutate(
      indicator = factor(indicator, levels = c("Incidence", "Mortality")),
      country = factor(country, levels = available_selected)
    )
  
  p_ecis_selected <- ggplot2::ggplot(
    plot_selected,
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
  
  readr::write_csv(
    ecis_mm,
    here::here("data_clean", "ecis_mm_historical_long.csv")
  )
  
  readr::write_csv(
    ecis_mm_selected_both,
    here::here("data_clean", "ecis_mm_selected_countries_bothsex_long.csv")
  )
  
  write_table(
    ecis_mm_country_coverage,
    "ecis_mm_country_coverage.csv"
  )
  
  write_table(
    ecis_mm_selected_country_coverage,
    "ecis_mm_selected_country_coverage.csv"
  )
  
  write_table(
    ecis_excluded_aggregate_labels,
    "ecis_excluded_aggregate_labels.csv"
  )
  
  write_table(
    ecis_directionality_selected,
    "table_s_ecis_selected_country_directionality.csv"
  )
  
  save_plot_pdf(
    plot = p_ecis_selected,
    filename = "figure_s10_ecis_selected_country_trends.pdf",
    width = 8,
    height = 10
  )
  
  summary_lines <- c(
    paste0("Input file: ", path_ecis_large),
    paste0("Raw rows: ", nrow(ecis_raw)),
    paste0("Rows after MM filter before aggregate-label removal: ", nrow(ecis_mm_all_labels)),
    paste0("Rows after aggregate-label removal: ", nrow(ecis_mm)),
    paste0("Countries after aggregate-label removal: ", dplyr::n_distinct(ecis_mm$country)),
    paste0("Registries after aggregate-label removal: ", dplyr::n_distinct(ecis_mm$registry)),
    paste0("Year range: ", min(ecis_mm$year, na.rm = TRUE), " to ", max(ecis_mm$year, na.rm = TRUE)),
    paste0("Selected countries requested: ", paste(selected_countries, collapse = ", ")),
    paste0("Selected countries included: ", paste(available_selected, collapse = ", ")),
    paste0("Selected countries missing: ", ifelse(length(missing_selected) == 0, "None", paste(missing_selected, collapse = ", "))),
    paste0("Rows in selected-country dataset: ", nrow(ecis_mm_selected_both)),
    "Note: selected-country rates are crude and used only as external historical context."
  )
  
  writeLines(
    summary_lines,
    con = here::here("outputs", "ecis", "ecis_mm_selected_country_figure_summary.txt")
  )
}

# ============================================================
# 3) ECIS country age-specific files
# ============================================================

read_ecis_age_file <- function(path) {
  
  country <- basename(path) %>%
    stringr::str_remove("_ECIS.*$") %>%
    stringr::str_replace_all("UnitedKingdom", "United Kingdom") %>%
    standardise_country_names()
  
  raw <- readr::read_delim(
    path,
    delim = ";",
    col_types = readr::cols(.default = readr::col_character()),
    show_col_types = FALSE,
    locale = readr::locale(encoding = "UTF-8")
  ) %>%
    janitor::clean_names()
  
  if (!all(c("indicator", "registry", "cancer", "age", "sex", "year") %in% names(raw))) {
    warning("Skipping ECIS age file with unexpected structure: ", basename(path), call. = FALSE)
    return(tibble::tibble())
  }
  
  rate_col <- dplyr::case_when(
    "age_specific_rate" %in% names(raw) ~ "age_specific_rate",
    "age_specific_rate_per_100_000" %in% names(raw) ~ "age_specific_rate_per_100_000",
    TRUE ~ NA_character_
  )
  
  if (is.na(rate_col)) {
    warning("Skipping ECIS age file without age-specific rate column: ", basename(path), call. = FALSE)
    return(tibble::tibble())
  }
  
  raw %>%
    dplyr::filter(indicator %in% c("Incidence", "Mortality")) %>%
    dplyr::mutate(
      country = country,
      year = suppressWarnings(as.integer(year)),
      age_specific_rate = safe_numeric(.data[[rate_col]]),
      registry = as.character(registry),
      age = as.character(age),
      sex = as.character(sex),
      indicator = as.character(indicator),
      cancer = as.character(cancer)
    ) %>%
    dplyr::filter(
      cancer == "Multiple myeloma",
      sex == "Both sexes",
      !is.na(year),
      !is.na(age_specific_rate)
    ) %>%
    dplyr::select(
      country,
      registry,
      indicator,
      cancer,
      age,
      sex,
      year,
      age_specific_rate
    )
}

if (length(ecis_age_files) > 0) {
  
  message("ECIS age-specific files found: ", length(ecis_age_files))
  
  ecis_age_long <- purrr::map_dfr(ecis_age_files, read_ecis_age_file) %>%
    dplyr::mutate(
      age_group_broad = dplyr::case_when(
        age %in% c("60-85+", "60-89") ~ "60+",
        age %in% c("90-95+") ~ "90+",
        TRUE ~ age
      )
    )
  
  if (nrow(ecis_age_long) > 0) {
    
    ecis_age_coverage <- ecis_age_long %>%
      dplyr::group_by(country) %>%
      dplyr::summarise(
        n_registries = dplyr::n_distinct(registry),
        first_year = min(year, na.rm = TRUE),
        last_year = max(year, na.rm = TRUE),
        age_groups = paste(sort(unique(age)), collapse = "; "),
        indicators = paste(sort(unique(indicator)), collapse = "; "),
        n_rows = dplyr::n(),
        .groups = "drop"
      ) %>%
      dplyr::arrange(country)
    
    # Descriptive registry mean. Registry populations are not available in these exports.
    ecis_age_country_mean <- ecis_age_long %>%
      dplyr::group_by(country, indicator, age_group_broad, year) %>%
      dplyr::summarise(
        age_specific_rate = mean(age_specific_rate, na.rm = TRUE),
        n_registries = dplyr::n_distinct(registry),
        .groups = "drop"
      )
    
    ecis_age_60plus <- ecis_age_country_mean %>%
      dplyr::filter(
        age_group_broad == "60+",
        year >= 2000,
        country %in% selected_age_countries
      )
    
    ecis_age_60plus_directionality <- ecis_age_60plus %>%
      dplyr::group_by(country, indicator) %>%
      dplyr::summarise(
        n_years = dplyr::n_distinct(year),
        first_year = min(year, na.rm = TRUE),
        last_year = max(year, na.rm = TRUE),
        first_rate = age_specific_rate[which.min(year)],
        last_rate = age_specific_rate[which.max(year)],
        absolute_change = last_rate - first_rate,
        percent_change = 100 * absolute_change / first_rate,
        slope_per_year = tryCatch({
          fit <- stats::lm(age_specific_rate ~ year, data = dplyr::cur_data())
          unname(stats::coef(fit)["year"])
        }, error = function(e) NA_real_),
        .groups = "drop"
      ) %>%
      tidyr::pivot_wider(
        names_from = indicator,
        values_from = c(
          n_years,
          first_year,
          last_year,
          first_rate,
          last_rate,
          absolute_change,
          percent_change,
          slope_per_year
        )
      ) %>%
      dplyr::mutate(
        incidence_mortality_slope_difference =
          slope_per_year_Incidence - slope_per_year_Mortality,
        pattern = dplyr::case_when(
          slope_per_year_Incidence > 0 & slope_per_year_Mortality <= 0 ~
            "Incidence rose while mortality was flat or declining",
          slope_per_year_Incidence > slope_per_year_Mortality ~
            "Incidence rose faster than mortality",
          TRUE ~ "Other pattern"
        )
      ) %>%
      dplyr::arrange(country)
    
    plot_age_60plus <- ecis_age_60plus %>%
      dplyr::mutate(
        indicator = factor(indicator, levels = c("Incidence", "Mortality")),
        country = factor(country, levels = selected_age_countries)
      )
    
    p_ecis_age_60plus <- ggplot2::ggplot(
      plot_age_60plus,
      ggplot2::aes(
        x = year,
        y = age_specific_rate,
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
      ggplot2::facet_wrap(~ country, scales = "free_y", ncol = 3) +
      ggplot2::labs(
        x = "Year",
        y = "Age-specific rate per 100,000, age 60+",
        linetype = NULL
      ) +
      theme_mm(base_size = 9) +
      ggplot2::theme(
        legend.position = "top",
        strip.text = ggplot2::element_text(face = "bold")
      )
    
    readr::write_csv(
      ecis_age_long,
      here::here("data_clean", "ecis_age_specific_registry_long.csv")
    )
    
    readr::write_csv(
      ecis_age_country_mean,
      here::here("data_clean", "ecis_age_specific_country_mean.csv")
    )
    
    write_table(
      ecis_age_coverage,
      "table_s_ecis_age_specific_coverage.csv"
    )
    
    write_table(
      ecis_age_60plus_directionality,
      "table_s_ecis_age_60plus_directionality.csv"
    )
    
    save_plot_pdf(
      p_ecis_age_60plus,
      "figure_s10b_ecis_age_specific_60plus_trends.pdf",
      width = 8.5,
      height = 8
    )
  }
}

# ============================================================
# 4) Source coverage for Supplementary Table S0
# ============================================================

ecis_historical_country_coverage <- country_dictionary %>%
  dplyr::select(country, iso3, region) %>%
  dplyr::left_join(
    if (exists("ecis_mm_country_coverage")) {
      ecis_mm_country_coverage %>%
        dplyr::group_by(country) %>%
        dplyr::summarise(
          ecis_historical_large_available = TRUE,
          ecis_historical_large_first_year = min(min_year, na.rm = TRUE),
          ecis_historical_large_last_year = max(max_year, na.rm = TRUE),
          ecis_historical_large_registries = max(n_registries, na.rm = TRUE),
          .groups = "drop"
        )
    } else {
      tibble::tibble(
        country = character(),
        ecis_historical_large_available = logical(),
        ecis_historical_large_first_year = integer(),
        ecis_historical_large_last_year = integer(),
        ecis_historical_large_registries = integer()
      )
    },
    by = "country"
  ) %>%
  dplyr::left_join(
    if (exists("ecis_age_coverage")) {
      ecis_age_coverage %>%
        dplyr::transmute(
          country,
          ecis_age_specific_available = TRUE,
          ecis_age_specific_first_year = first_year,
          ecis_age_specific_last_year = last_year,
          ecis_age_specific_registries = n_registries
        )
    } else {
      tibble::tibble(
        country = character(),
        ecis_age_specific_available = logical(),
        ecis_age_specific_first_year = integer(),
        ecis_age_specific_last_year = integer(),
        ecis_age_specific_registries = integer()
      )
    },
    by = "country"
  ) %>%
  dplyr::mutate(
    ecis_historical_large_available = dplyr::if_else(
      is.na(ecis_historical_large_available),
      FALSE,
      ecis_historical_large_available
    ),
    ecis_age_specific_available = dplyr::if_else(
      is.na(ecis_age_specific_available),
      FALSE,
      ecis_age_specific_available
    )
  ) %>%
  dplyr::arrange(region, country)

write_table(
  ecis_historical_country_coverage,
  "table_s0_ecis_historical_country_coverage.csv"
)

write_run_log(
  script_name = "04_clean_ecis_historical.R",
  notes = c(
    paste0("Large ECIS historical file available: ", !is.na(path_ecis_large) && file.exists(path_ecis_large)),
    paste0("Country age-specific ECIS files found: ", length(ecis_age_files)),
    "Large-file selected-country rates are crude and used only as external historical context.",
    "Age-specific country files are registry-level and used only as descriptive temporal triangulation."
  )
)

message("ECIS historical cleaning complete.")