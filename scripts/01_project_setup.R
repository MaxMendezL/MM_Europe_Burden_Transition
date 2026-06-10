# ============================================================
# The shifting burden of multiple myeloma in Europe
# 01. Project setup
# ============================================================

options(stringsAsFactors = FALSE, scipen = 999)

# ============================================================
# 1) Packages
# ============================================================

required_packages <- c(
  "tidyverse",
  "here",
  "janitor",
  "fs",
  "writexl",
  "readxl",
  "ggrepel",
  "patchwork",
  "lme4",
  "lmerTest",
  "broom.mixed",
  "segmented",
  "scales",
  "DT",
  "glue"
)

install_if_missing <- function(packages) {
  missing_packages <- packages[!packages %in% rownames(installed.packages())]
  
  if (length(missing_packages) > 0) {
    message("Installing missing packages: ", paste(missing_packages, collapse = ", "))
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

# ============================================================
# 2) Project folders
# ============================================================

make_project_dirs <- function() {
  dirs <- c(
    here::here("data_raw"),
    here::here("data_raw", "gbd"),
    here::here("data_raw", "globocan"),
    here::here("data_raw", "ecis"),
    here::here("data_raw", "ecis_age_specific_trends"),
    here::here("data_raw", "world_bank"),
    here::here("data_clean"),
    here::here("outputs"),
    here::here("outputs", "figures"),
    here::here("outputs", "tables"),
    here::here("outputs", "logs")
  )
  
  purrr::walk(dirs, fs::dir_create)
  invisible(dirs)
}

make_project_dirs()

# ============================================================
# 3) General helper functions
# ============================================================

safe_numeric <- function(x) {
  x_chr <- as.character(x)
  x_chr <- stringr::str_squish(x_chr)
  x_chr[x_chr %in% c("", "-", "NA", "N/A", "na", "n/a", ".")] <- NA_character_
  
  readr::parse_number(
    x_chr,
    locale = readr::locale(grouping_mark = ",", decimal_mark = ".")
  )
}

safe_percent <- function(x) {
  safe_numeric(x) / 100
}

safe_weighted_mean <- function(x, w) {
  ok <- !is.na(x) & !is.na(w) & w > 0
  
  if (!any(ok)) {
    return(NA_real_)
  }
  
  stats::weighted.mean(x[ok], w[ok])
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

assert_has_cols <- function(data, cols, data_name = "dataset") {
  missing_cols <- setdiff(cols, names(data))
  
  if (length(missing_cols) > 0) {
    stop(
      data_name, " is missing required columns: ",
      paste(missing_cols, collapse = ", "),
      call. = FALSE
    )
  }
  
  invisible(TRUE)
}

assert_unique_keys <- function(data, keys, data_name = "dataset") {
  assert_has_cols(data, keys, data_name)
  
  duplicate_rows <- data %>%
    dplyr::group_by(dplyr::across(dplyr::all_of(keys))) %>%
    dplyr::summarise(n = dplyr::n(), .groups = "drop") %>%
    dplyr::filter(n > 1)
  
  if (nrow(duplicate_rows) > 0) {
    out_file <- here::here(
      "outputs",
      "logs",
      paste0(gsub(" ", "_", tolower(data_name)), "_duplicate_keys.csv")
    )
    
    readr::write_csv(duplicate_rows, out_file)
    
    stop(
      "Duplicate keys detected in ", data_name,
      ". See: ", out_file,
      call. = FALSE
    )
  }
  
  invisible(TRUE)
}

assert_year_range <- function(data, year_col = "year", min_year = 2000, max_year = 2022, data_name = "dataset") {
  assert_has_cols(data, year_col, data_name)
  
  observed_years <- sort(unique(data[[year_col]]))
  missing_years <- setdiff(min_year:max_year, observed_years)
  
  if (length(missing_years) > 0) {
    warning(
      data_name, " is missing years: ",
      paste(missing_years, collapse = ", "),
      call. = FALSE
    )
  }
  
  invisible(TRUE)
}

logical_to_yes_no <- function(df) {
  df %>%
    dplyr::mutate(
      dplyr::across(where(is.logical), ~ dplyr::if_else(.x, "Yes", "No"))
    )
}

write_run_log <- function(script_name, notes = NULL) {
  fs::dir_create(here::here("outputs", "logs"))
  
  log_file <- here::here(
    "outputs",
    "logs",
    paste0(
      stringr::str_remove_all(script_name, "\\.R$"),
      "_run_log.txt"
    )
  )
  
  sink(log_file)
  cat("Script:", script_name, "\n")
  cat("Run time:", as.character(Sys.time()), "\n")
  cat("Working directory:", getwd(), "\n\n")
  
  if (!is.null(notes)) {
    cat("Notes:\n")
    cat(paste0("- ", notes, collapse = "\n"))
    cat("\n\n")
  }
  
  cat("Session info:\n")
  print(utils::sessionInfo())
  sink()
  
  invisible(log_file)
}

# ============================================================
# 4) Standardisation helpers
# ============================================================

standardise_country_names <- function(x) {
  x_std <- stringr::str_squish(as.character(x))
  
  dplyr::case_when(
    x_std %in% c("Czechia") ~ "Czech Republic",
    x_std %in% c("Republic of Moldova", "The Republic of Moldova") ~ "Moldova",
    x_std %in% c("North Macedonia (Republic of)", "The former Yugoslav Republic of Macedonia") ~ "North Macedonia",
    x_std %in% c("United Kingdom of Great Britain and Northern Ireland", "UK", "UnitedKingdom") ~ "United Kingdom",
    x_std %in% c("Bosnia and Herz.", "Bosnia-Herzegovina") ~ "Bosnia and Herzegovina",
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
  x_raw <- as.character(x)
  x_std <- stringr::str_to_lower(stringr::str_squish(x_raw))
  
  dplyr::case_when(
    stringr::str_detect(x_std, "age-standard") ~ "Age-standardized",
    x_std %in% c("all ages", "all age", "all") ~ "All ages",
    TRUE ~ stringr::str_squish(x_raw)
  )
}

standardise_measure <- function(x) {
  x_std <- stringr::str_to_lower(stringr::str_squish(as.character(x)))
  
  dplyr::case_when(
    x_std == "incidence" ~ "incidence",
    x_std == "prevalence" ~ "prevalence",
    x_std == "deaths" ~ "deaths",
    stringr::str_detect(x_std, "^dalys") ~ "dalys",
    stringr::str_detect(x_std, "^ylls") ~ "yll",
    stringr::str_detect(x_std, "^ylds") ~ "yld",
    stringr::str_detect(x_std, "disability-adjusted") ~ "dalys",
    stringr::str_detect(x_std, "years of life lost") ~ "yll",
    stringr::str_detect(x_std, "years lived with disability") ~ "yld",
    TRUE ~ NA_character_
  )
}

standardise_metric <- function(x) {
  x_std <- stringr::str_to_lower(stringr::str_squish(as.character(x)))
  
  dplyr::case_when(
    x_std == "number" ~ "number",
    x_std == "rate" ~ "rate",
    x_std == "percent" ~ "percent",
    TRUE ~ NA_character_
  )
}

clean_measure_names_for_wide <- function(x) {
  dplyr::case_when(
    x == "dalys" ~ "dalys",
    x == "deaths" ~ "deaths",
    x == "incidence" ~ "incidence",
    x == "prevalence" ~ "prevalence",
    x == "yll" ~ "yll",
    x == "yld" ~ "yld",
    TRUE ~ x
  )
}

# ============================================================
# 5) Country dictionary
# ============================================================

country_dictionary <- tibble::tribble(
  ~country,                  ~iso3, ~region,
  "Albania",                 "ALB", "Southern Europe",
  "Austria",                 "AUT", "Western Europe",
  "Belarus",                 "BLR", "Eastern Europe",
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
  "Moldova",                 "MDA", "Eastern Europe",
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
  "Ukraine",                 "UKR", "Eastern Europe",
  "United Kingdom",          "GBR", "Northern Europe"
) %>%
  dplyr::mutate(
    country = standardise_country_names(country),
    region = factor(
      region,
      levels = c(
        "Eastern Europe",
        "Northern Europe",
        "Southern Europe",
        "Western Europe"
      )
    )
  )

excluded_locations <- tibble::tribble(
  ~country,      ~iso3, ~reason,
  "Andorra",    "AND", "Microstate not included in predefined analysis set",
  "Monaco",     "MCO", "Microstate not included in predefined analysis set",
  "San Marino", "SMR", "Microstate not included in predefined analysis set"
)

readr::write_csv(
  country_dictionary,
  here::here("data_clean", "country_dictionary.csv")
)

readr::write_csv(
  excluded_locations,
  here::here("data_clean", "excluded_locations.csv")
)

# ============================================================
# 6) Derived burden metrics
# ============================================================

add_burden_composition_metrics <- function(df) {
  df %>%
    dplyr::mutate(
      yll_yld_ratio = dplyr::if_else(
        !is.na(yll_rate) & !is.na(yld_rate) & yld_rate > 0,
        yll_rate / yld_rate,
        NA_real_
      ),
      yld_share_dalys = dplyr::if_else(
        !is.na(yld_rate) & !is.na(dalys_rate) & dalys_rate > 0,
        yld_rate / dalys_rate,
        NA_real_
      ),
      yll_share_dalys = dplyr::if_else(
        !is.na(yll_rate) & !is.na(dalys_rate) & dalys_rate > 0,
        yll_rate / dalys_rate,
        NA_real_
      ),
      yll_yld_ratio_lower = dplyr::if_else(
        !is.na(yll_rate_lower) & !is.na(yld_rate_upper) & yld_rate_upper > 0,
        yll_rate_lower / yld_rate_upper,
        NA_real_
      ),
      yll_yld_ratio_upper = dplyr::if_else(
        !is.na(yll_rate_upper) & !is.na(yld_rate_lower) & yld_rate_lower > 0,
        yll_rate_upper / yld_rate_lower,
        NA_real_
      ),
      fatal_to_chronic_ratio = yll_yld_ratio,
      fatal_to_chronic_ratio_lower = yll_yld_ratio_lower,
      fatal_to_chronic_ratio_upper = yll_yld_ratio_upper
    )
}

simulate_ratio_ui <- function(yll_mean, yll_lower, yll_upper,
                              yld_mean, yld_lower, yld_upper,
                              n = 10000,
                              seed = 1) {
  set.seed(seed)
  
  values <- c(yll_mean, yll_lower, yll_upper, yld_mean, yld_lower, yld_upper)
  
  if (
    any(is.na(values)) ||
    yll_mean <= 0 ||
    yld_mean <= 0 ||
    yll_lower <= 0 ||
    yld_lower <= 0
  ) {
    return(
      tibble::tibble(
        ratio_mean = NA_real_,
        ratio_lower = NA_real_,
        ratio_upper = NA_real_
      )
    )
  }
  
  yll_sdlog <- (log(yll_upper) - log(yll_lower)) / (2 * 1.96)
  yld_sdlog <- (log(yld_upper) - log(yld_lower)) / (2 * 1.96)
  
  yll_draws <- stats::rlnorm(n, meanlog = log(yll_mean), sdlog = yll_sdlog)
  yld_draws <- stats::rlnorm(n, meanlog = log(yld_mean), sdlog = yld_sdlog)
  
  ratio_draws <- yll_draws / yld_draws
  
  tibble::tibble(
    ratio_mean = mean(ratio_draws, na.rm = TRUE),
    ratio_lower = as.numeric(stats::quantile(ratio_draws, 0.025, na.rm = TRUE)),
    ratio_upper = as.numeric(stats::quantile(ratio_draws, 0.975, na.rm = TRUE))
  )
}

# ============================================================
# 7) Figure style
# ============================================================

theme_mm_editorial <- function(base_size = 10, base_family = "sans") {
  ggplot2::theme_minimal(base_size = base_size, base_family = base_family) +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(linewidth = 0.25, colour = "grey88"),
      panel.border = ggplot2::element_blank(),
      axis.line = ggplot2::element_line(linewidth = 0.25, colour = "grey35"),
      axis.title = ggplot2::element_text(colour = "grey20", size = base_size),
      axis.text = ggplot2::element_text(colour = "grey25", size = base_size - 1),
      plot.title = ggplot2::element_blank(),
      plot.subtitle = ggplot2::element_blank(),
      strip.text = ggplot2::element_text(face = "bold", colour = "grey15", size = base_size),
      legend.position = "top",
      legend.title = ggplot2::element_text(face = "bold", size = base_size - 1),
      legend.text = ggplot2::element_text(size = base_size - 1),
      plot.margin = ggplot2::margin(6, 6, 6, 6)
    )
}

theme_mm <- theme_mm_editorial

region_cols <- c(
  "Eastern Europe"  = "#8C2D04",
  "Northern Europe" = "#2C7FB8",
  "Southern Europe" = "#F28E2B",
  "Western Europe"  = "#3B7A57"
)

burden_cols <- c(
  "Years of life lost" = "#2B4C7E",
  "Years of life lost (YLL)" = "#2B4C7E",
  "YLL" = "#2B4C7E",
  "Years lived with disability" = "#D9822B",
  "Years lived with disability (YLD)" = "#D9822B",
  "YLD" = "#D9822B"
)

disease_cols <- c(
  "Chronic myeloid leukemia" = "#6A5ACD",
  "Chronic myeloid leukaemia" = "#6A5ACD",
  "CML" = "#6A5ACD",
  "Multiple myeloma" = "#2A9D8F",
  "MM" = "#2A9D8F",
  "Pancreatic cancer" = "#E76F51",
  "PC" = "#E76F51"
)

expenditure_cols <- c(
  "Lower expenditure tertile"  = "#D55E00",
  "Middle expenditure tertile" = "#CC79A7",
  "Higher expenditure tertile" = "#0072B2",
  "Low expenditure (1st tertile)" = "#D55E00",
  "Middle expenditure (2nd tertile)" = "#CC79A7",
  "High expenditure (3rd tertile)" = "#0072B2"
)

scale_colour_region <- function(...) {
  ggplot2::scale_colour_manual(values = region_cols, ...)
}

scale_fill_region <- function(...) {
  ggplot2::scale_fill_manual(values = region_cols, ...)
}

scale_colour_burden <- function(...) {
  ggplot2::scale_colour_manual(values = burden_cols, ...)
}

scale_colour_disease <- function(...) {
  ggplot2::scale_colour_manual(values = disease_cols, ...)
}

scale_fill_disease <- function(...) {
  ggplot2::scale_fill_manual(values = disease_cols, ...)
}

scale_colour_expenditure <- function(...) {
  ggplot2::scale_colour_manual(values = expenditure_cols, ...)
}

scale_fill_expenditure <- function(...) {
  ggplot2::scale_fill_manual(values = expenditure_cols, ...)
}

scale_fill_change_map <- function(...) {
  ggplot2::scale_fill_gradient2(
    low = "#08306B",
    mid = "#F7F7F7",
    high = "#B2182B",
    midpoint = 0,
    ...
  )
}

# ============================================================
# 8) Export helpers
# ============================================================

save_lancet_pdf <- function(plot, filename, width = 7.5, height = 5.5,
                            path = here::here("outputs", "figures")) {
  fs::dir_create(path)
  
  ggplot2::ggsave(
    filename = file.path(path, filename),
    plot = plot,
    width = width,
    height = height,
    units = "in",
    device = grDevices::cairo_pdf,
    bg = "white"
  )
}

save_lancet_png <- function(plot, filename, width = 7.5, height = 5.5,
                            dpi = 320, path = here::here("outputs", "figures")) {
  fs::dir_create(path)
  
  ggplot2::ggsave(
    filename = file.path(path, filename),
    plot = plot,
    width = width,
    height = height,
    units = "in",
    dpi = dpi,
    bg = "white"
  )
}

save_plot_pdf <- save_lancet_pdf
save_plot_png <- save_lancet_png

write_table <- function(data, filename, path = here::here("outputs", "tables")) {
  fs::dir_create(path)
  readr::write_csv(data, file.path(path, filename))
  invisible(file.path(path, filename))
}

# ============================================================
# 9) Figure style notes
# ============================================================

mm_figure_style_notes <- tibble::tribble(
  ~Element, ~Decision,
  "Panel labels", "Use lowercase a, b, c, d in final artwork.",
  "Graph titles", "Avoid titles inside final graph panels; use panel labels and figure legends.",
  "Graph borders", "Avoid box outlines around graphs in final submission artwork.",
  "Font", "Use consistent 10-point-equivalent text; legends should be 10-point, single spaced.",
  "Resolution", "Export raster figures at 300 dpi or higher; vector PDF/SVG preferred for editable artwork.",
  "Colour system", "Use this style guide for regions, burden components, diseases, expenditure groups, and maps.",
  "Manual polish", "Allowed for typography, spacing, labels, and alignment only; data layers must remain unchanged."
)

write_table(
  mm_figure_style_notes,
  "table_s_figure_style_notes.csv"
)

write_run_log(
  script_name = "01_project_setup.R",
  notes = c(
    "Project folders created.",
    "Country dictionary written.",
    "Plot theme, palettes, burden-composition helpers, and export helpers loaded."
  )
)

message("Project setup complete.")