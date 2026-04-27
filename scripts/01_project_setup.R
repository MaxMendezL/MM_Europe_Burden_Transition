# The Shifting burden of MM in Europe
# 01. Project setup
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
  "scales",
  "DT"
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
    x_std %in% c("Republic of Moldova", "The Republic of Moldova") ~ "Moldova",
    x_std %in% c("North Macedonia (Republic of)", "The former Yugoslav Republic of Macedonia") ~ "North Macedonia",
    x_std %in% c("United Kingdom of Great Britain and Northern Ireland", "UK") ~ "United Kingdom",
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
    stringr::str_detect(x_std, "age-standard") ~ "Age-standardized",
    x_std %in% c("all ages", "all age", "all") ~ "All ages",
    TRUE ~ as.character(x)
  )
}

standardise_measure <- function(x) {
  x_std <- stringr::str_squish(as.character(x))
  
  dplyr::case_when(
    x_std == "Incidence" ~ "incidence",
    x_std == "Prevalence" ~ "prevalence",
    x_std == "Deaths" ~ "deaths",
    stringr::str_detect(x_std, "^DALYs") ~ "dalys",
    stringr::str_detect(x_std, "^YLLs") ~ "yll",
    stringr::str_detect(x_std, "^YLDs") ~ "yld",
    TRUE ~ NA_character_
  )
}

standardise_metric <- function(x) {
  x_std <- stringr::str_squish(as.character(x))
  
  dplyr::case_when(
    x_std == "Number" ~ "number",
    x_std == "Rate" ~ "rate",
    x_std == "Percent" ~ "percent",
    TRUE ~ NA_character_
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

logical_to_yes_no <- function(df) {
  df %>%
    dplyr::mutate(
      dplyr::across(where(is.logical), ~ dplyr::if_else(.x, "Yes", "No"))
    )
}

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
  dplyr::mutate(country = standardise_country_names(country))

make_project_dirs()

readr::write_csv(
  country_dictionary,
  here::here("data_clean", "country_dictionary.csv")
)



# ============================================================
# MM Europe figure style guide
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
      plot.title = ggplot2::element_text(face = "bold", colour = "grey10", size = base_size + 1),
      plot.subtitle = ggplot2::element_text(colour = "grey35", size = base_size),
      strip.text = ggplot2::element_text(face = "bold", colour = "grey15", size = base_size),
      legend.position = "top",
      legend.title = ggplot2::element_text(face = "bold", size = base_size - 1),
      legend.text = ggplot2::element_text(size = base_size - 1),
      plot.margin = ggplot2::margin(6, 6, 6, 6)
    )
}

# Backward-compatible alias for older scripts
theme_mm <- theme_mm_editorial

# ----------------------------
# Unified editorial palettes
# ----------------------------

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

# Change map: negative = larger decline / shift away from fatal burden; positive = worsening
map_change_cols <- c(
  "#08306B", "#2171B5", "#6BAED6", "#F7F7F7", "#FDD49E", "#EF6548", "#B2182B"
)

# ----------------------------
# Common scales
# ----------------------------

scale_colour_region <- function(...) ggplot2::scale_colour_manual(values = region_cols, ...)
scale_fill_region <- function(...) ggplot2::scale_fill_manual(values = region_cols, ...)

scale_colour_burden <- function(...) ggplot2::scale_colour_manual(values = burden_cols, ...)
scale_colour_disease <- function(...) ggplot2::scale_colour_manual(values = disease_cols, ...)
scale_fill_disease <- function(...) ggplot2::scale_fill_manual(values = disease_cols, ...)

scale_colour_expenditure <- function(...) ggplot2::scale_colour_manual(values = expenditure_cols, ...)
scale_fill_expenditure <- function(...) ggplot2::scale_fill_manual(values = expenditure_cols, ...)

scale_fill_change_map <- function(...) {
  ggplot2::scale_fill_gradient2(
    low = "#08306B",
    mid = "#F7F7F7",
    high = "#B2182B",
    midpoint = 0,
    ...
  )
}

# ----------------------------
# Lancet-oriented export helpers
# ----------------------------

save_lancet_pdf <- function(plot, filename, width = 7.5, height = 5.5, path = here::here("outputs", "figures")) {
  fs::dir_create(path)
  ggplot2::ggsave(
    filename = file.path(path, filename),
    plot = plot,
    width = width,
    height = height,
    units = "in",
    device = cairo_pdf
  )
}

save_lancet_png <- function(plot, filename, width = 7.5, height = 5.5, dpi = 300, path = here::here("outputs", "figures")) {
  fs::dir_create(path)
  ggplot2::ggsave(
    filename = file.path(path, filename),
    plot = plot,
    width = width,
    height = height,
    units = "in",
    dpi = dpi
  )
}

# ----------------------------
# Figure style notes
# ----------------------------

mm_figure_style_notes <- tibble::tribble(
  ~Element, ~Decision,
  "Panel labels", "Use lowercase a, b, c, d in final Lancet-style artwork.",
  "Graph titles", "Avoid titles inside final graph panels; use panel labels and figure legends.",
  "Graph borders", "Avoid box outlines around graphs in final submission artwork.",
  "Font", "Use consistent 10-point-equivalent text; legends should be 10-point, single spaced.",
  "Resolution", "Export raster figures at ≥300 dpi and width ≥107 mm; vector PDF/SVG preferred for editable artwork.",
  "Colour system", "Use this style guide for regions, burden components, diseases, expenditure groups, and maps.",
  "Manual polish", "Allowed for typography, spacing, labels, and alignment only; data layers must remain unchanged."
)



# ============================================================
# Plot saving helpers
# ============================================================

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
