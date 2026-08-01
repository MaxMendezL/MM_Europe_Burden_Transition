# The shifting burden of multiple myeloma in Europe
# 04c. World Bank context variables
#
# Primary economic exposure:
#   SH.XPD.CHEX.PP.CD  = Current health expenditure per capita, PPP
#
# Sensitivity exposures:
#   SH.XPD.CHEX.PC.CD  = Current health expenditure per capita, current US$
#   NY.GDP.PCAP.PP.KD  = GDP per capita, PPP, constant international $
#
# Population:
#   SP.POP.TOTL        = Total population

# 1. Observed World Bank values are never overwritten.
# 2. Montenegro and Ukraine imputations are retained only in a separate nominal-expenditure sensitivity variable.
# 3. PPP-adjusted health expenditure is the primary cross-country exposure.

source("scripts/01_project_setup.R")

# -------------
# Helpers
# # -------------

find_world_bank_file <- function(patterns) {
  search_dirs <- c(
    here::here("data_raw", "world_bank"),
    here::here("data_raw", "World Bank"),
    here::here("data_raw")
  )
  
  existing_dirs <- search_dirs[fs::dir_exists(search_dirs)]
  
  if (length(existing_dirs) == 0) {
    return(NA_character_)
  }
  
  candidates <- purrr::map(
    existing_dirs,
    ~ fs::dir_ls(.x, recurse = TRUE, type = "file")
  ) %>%
    purrr::list_c() %>%
    as.character()
  
  if (length(candidates) == 0) {
    return(NA_character_)
  }
  
  hits <- candidates[
    purrr::map_lgl(
      basename(candidates),
      ~ any(
        stringr::str_detect(
          .x,
          stringr::regex(
            paste(patterns, collapse = "|"),
            ignore_case = TRUE
          )
        )
      )
    )
  ]
  
  # Exclude World Bank metadata files.
  hits <- hits[
    !stringr::str_detect(
      basename(hits),
      stringr::regex(
        "^Metadata_|Metadata_Country|Metadata_Indicator",
        ignore_case = TRUE
      )
    )
  ]
  
  if (length(hits) == 0) {
    return(NA_character_)
  }
  
  # Prefer an extracted API CSV over a ZIP archive.
  csv_hits <- hits[
    stringr::str_detect(
      basename(hits),
      stringr::regex("^API_.*\\.csv$", ignore_case = TRUE)
    )
  ]
  
  zip_hits <- hits[
    stringr::str_detect(
      basename(hits),
      stringr::regex("^API_.*\\.zip$", ignore_case = TRUE)
    )
  ]
  
  if (length(csv_hits) > 0) {
    # Prefer the shallowest path if duplicate extracted files exist.
    csv_depth <- stringr::str_count(csv_hits, fixed(.Platform$file.sep))
    return(csv_hits[[which.min(csv_depth)]])
  }
  
  if (length(zip_hits) > 0) {
    zip_depth <- stringr::str_count(zip_hits, fixed(.Platform$file.sep))
    return(zip_hits[[which.min(zip_depth)]])
  }
  
  hits[[1]]
}


read_world_bank_csv <- function(path) {
  if (is.na(path) || !file.exists(path)) {
    stop(
      "World Bank input file not found: ",
      path,
      call. = FALSE
    )
  }
  
  if (stringr::str_detect(path, "\\.zip$")) {
    zip_files <- utils::unzip(path, list = TRUE)
    
    csv_inside <- zip_files$Name[
      stringr::str_detect(
        zip_files$Name,
        stringr::regex("\\.csv$", ignore_case = TRUE)
      ) &
        !stringr::str_detect(
          zip_files$Name,
          stringr::regex("Metadata", ignore_case = TRUE)
        )
    ]
    
    if (length(csv_inside) == 0) {
      stop(
        "No non-metadata indicator CSV found inside ZIP file: ",
        path,
        call. = FALSE
      )
    }
    
    readr::read_csv(
      unz(path, csv_inside[[1]]),
      skip = 4,
      show_col_types = FALSE
    )
  } else {
    readr::read_csv(
      path,
      skip = 4,
      show_col_types = FALSE
    )
  }
}


clean_world_bank_indicator <- function(path, value_name) {
  raw <- read_world_bank_csv(path) %>%
    janitor::clean_names()
  
  required_id_columns <- c("country_name", "country_code")
  
  missing_id_columns <- setdiff(required_id_columns, names(raw))
  
  if (length(missing_id_columns) > 0) {
    stop(
      "World Bank file is missing required columns: ",
      paste(missing_id_columns, collapse = ", "),
      "\nFile: ",
      path,
      call. = FALSE
    )
  }
  
  year_lookup <- tibble::tibble(
    year = 2000:2022,
    col_plain = as.character(year),
    col_x = paste0("x", year)
  ) %>%
    dplyr::mutate(
      source_col = dplyr::case_when(
        col_plain %in% names(raw) ~ col_plain,
        col_x %in% names(raw) ~ col_x,
        TRUE ~ NA_character_
      )
    ) %>%
    dplyr::filter(!is.na(source_col))
  
  if (nrow(year_lookup) == 0) {
    stop(
      "No year columns 2000-2022 found in World Bank file: ",
      path,
      "\nAvailable columns:\n",
      paste(names(raw), collapse = ", "),
      call. = FALSE
    )
  }
  
  raw %>%
    dplyr::select(
      country_name,
      country_code,
      dplyr::all_of(year_lookup$source_col)
    ) %>%
    tidyr::pivot_longer(
      cols = dplyr::all_of(year_lookup$source_col),
      names_to = "year_col",
      values_to = value_name
    ) %>%
    dplyr::mutate(
      year = as.integer(
        stringr::str_remove(year_col, "^x")
      )
    ) %>%
    dplyr::filter(year %in% 2000:2022) %>%
    dplyr::transmute(
      iso3 = stringr::str_to_upper(
        as.character(country_code)
      ),
      country_raw = as.character(country_name),
      year = year,
      "{value_name}" := safe_numeric(.data[[value_name]])
    )
}


add_population_ridit <- function(data, exposure, output_name) {
  exposure <- rlang::ensym(exposure)
  
  ranked <- data %>%
    dplyr::filter(
      !is.na(!!exposure),
      !is.na(population_wb),
      population_wb > 0
    ) %>%
    dplyr::arrange(
      year,
      !!exposure,
      iso3
    ) %>%
    dplyr::group_by(year) %>%
    dplyr::mutate(
      population_share =
        population_wb / sum(population_wb, na.rm = TRUE),
      cumulative_population =
        cumsum(population_share),
      "{output_name}" :=
        cumulative_population - population_share / 2
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(
      iso3,
      year,
      dplyr::all_of(output_name)
    )
  
  data %>%
    dplyr::left_join(
      ranked,
      by = c("iso3", "year")
    )
}


# # -------------
# Input files
## -------------

path_health_exp_ppp <- find_world_bank_file(c(
  "API_SH\\.XPD\\.CHEX\\.PP\\.CD",
  "SH_XPD_CHEX_PP_CD",
  "SH\\.XPD\\.CHEX\\.PP\\.CD"
))

path_health_exp_nominal <- find_world_bank_file(c(
  "API_SH\\.XPD\\.CHEX\\.PC\\.CD",
  "SH_XPD_CHEX_PC_CD",
  "SH\\.XPD\\.CHEX\\.PC\\.CD"
))

path_gdp_ppp <- find_world_bank_file(c(
  "API_NY\\.GDP\\.PCAP\\.PP\\.KD",
  "NY_GDP_PCAP_PP_KD",
  "NY\\.GDP\\.PCAP\\.PP\\.KD"
))

path_population <- find_world_bank_file(c(
  "API_SP\\.POP\\.TOTL",
  "SP_POP_TOTL",
  "SP\\.POP\\.TOTL"
))


if (
  is.na(path_health_exp_ppp) ||
  !file.exists(path_health_exp_ppp)
) {
  stop(
    paste0(
      "World Bank PPP-adjusted health expenditure file not found. ",
      "Expected indicator SH.XPD.CHEX.PP.CD as CSV or ZIP."
    ),
    call. = FALSE
  )
}

if (
  is.na(path_health_exp_nominal) ||
  !file.exists(path_health_exp_nominal)
) {
  warning(
    paste0(
      "Nominal health expenditure file SH.XPD.CHEX.PC.CD was not found. ",
      "The primary PPP-adjusted analysis can proceed, but the nominal-US-dollar ",
      "sensitivity analysis will not be available."
    ),
    call. = FALSE
  )
}

if (
  is.na(path_population) ||
  !file.exists(path_population)
) {
  stop(
    paste0(
      "World Bank population file not found. ",
      "Expected indicator SP.POP.TOTL as CSV or ZIP. ",
      "Population is required for weighted analyses."
    ),
    call. = FALSE
  )
}


wb_file_log <- tibble::tibble(
  source = "World Bank",
  dataset = c(
    "current_health_expenditure_per_capita_ppp",
    "current_health_expenditure_per_capita_nominal",
    "gdp_per_capita_ppp_constant",
    "population_total"
  ),
  indicator = c(
    "SH.XPD.CHEX.PP.CD",
    "SH.XPD.CHEX.PC.CD",
    "NY.GDP.PCAP.PP.KD",
    "SP.POP.TOTL"
  ),
  path = c(
    path_health_exp_ppp,
    path_health_exp_nominal,
    path_gdp_ppp,
    path_population
  ),
  file_exists = c(
    !is.na(path_health_exp_ppp) &&
      file.exists(path_health_exp_ppp),
    !is.na(path_health_exp_nominal) &&
      file.exists(path_health_exp_nominal),
    !is.na(path_gdp_ppp) &&
      file.exists(path_gdp_ppp),
    !is.na(path_population) &&
      file.exists(path_population)
  ),
  purpose = c(
    "Primary cross-country health-system resource indicator",
    "Nominal-US-dollar sensitivity analysis",
    "Economic-context sensitivity analysis",
    "Population weighting and population-based ridit ranking"
  )
)

write_table(
  wb_file_log,
  "world_bank_file_log.csv"
)

message(
  "PPP-adjusted health expenditure file: ",
  path_health_exp_ppp
)

message(
  "Nominal health expenditure file: ",
  ifelse(
    is.na(path_health_exp_nominal),
    "not found",
    path_health_exp_nominal
  )
)

message(
  "GDP per capita PPP file: ",
  ifelse(
    is.na(path_gdp_ppp),
    "not found",
    path_gdp_ppp
  )
)

message(
  "Population file: ",
  path_population
)


## -------------
# Read indicators
## -------------

health_ppp_long <- clean_world_bank_indicator(
  path = path_health_exp_ppp,
  value_name = "health_exp_pc_ppp_observed"
)


health_nominal_long <- if (
  !is.na(path_health_exp_nominal) &&
  file.exists(path_health_exp_nominal)
) {
  clean_world_bank_indicator(
    path = path_health_exp_nominal,
    value_name = "health_exp_pc_nominal_observed"
  )
} else {
  tibble::tibble(
    iso3 = character(),
    country_raw = character(),
    year = integer(),
    health_exp_pc_nominal_observed = numeric()
  )
}


gdp_long <- if (
  !is.na(path_gdp_ppp) &&
  file.exists(path_gdp_ppp)
) {
  clean_world_bank_indicator(
    path = path_gdp_ppp,
    value_name = "gdp_pc_ppp_constant"
  )
} else {
  tibble::tibble(
    iso3 = character(),
    country_raw = character(),
    year = integer(),
    gdp_pc_ppp_constant = numeric()
  )
}


population_long <- clean_world_bank_indicator(
  path = path_population,
  value_name = "population_wb"
)


## -------------
# Build project-country panel
## -------------

country_year_panel <- tidyr::expand_grid(
  country_dictionary %>%
    dplyr::select(
      country,
      iso3,
      region
    ),
  year = 2000:2022
)


wb_context <- country_year_panel %>%
  dplyr::left_join(
    health_ppp_long %>%
      dplyr::select(
        iso3,
        year,
        health_exp_pc_ppp_observed
      ),
    by = c("iso3", "year")
  ) %>%
  dplyr::left_join(
    health_nominal_long %>%
      dplyr::select(
        iso3,
        year,
        health_exp_pc_nominal_observed
      ),
    by = c("iso3", "year")
  ) %>%
  dplyr::left_join(
    gdp_long %>%
      dplyr::select(
        iso3,
        year,
        gdp_pc_ppp_constant
      ),
    by = c("iso3", "year")
  ) %>%
  dplyr::left_join(
    population_long %>%
      dplyr::select(
        iso3,
        year,
        population_wb
      ),
    by = c("iso3", "year")
  ) %>%
  dplyr::mutate(
    health_exp_pc_ppp_source = dplyr::if_else(
      !is.na(health_exp_pc_ppp_observed),
      "World Bank observed",
      NA_character_
    ),
    
    health_exp_pc_nominal_source = dplyr::if_else(
      !is.na(health_exp_pc_nominal_observed),
      "World Bank observed",
      NA_character_
    ),
    
    gdp_pc_ppp_source = dplyr::if_else(
      !is.na(gdp_pc_ppp_constant),
      "World Bank observed",
      NA_character_
    ),
    
    population_source = dplyr::if_else(
      !is.na(population_wb),
      "World Bank observed",
      NA_character_
    )
  )


## -------------
# Sensitivity-only health-expenditure imputations
## -------------

# Observed values remain untouched.
# Sensitivity variables begin as exact copies of observed values.

wb_context <- wb_context %>%
  dplyr::mutate(
    health_exp_pc_ppp_sensitivity =
      health_exp_pc_ppp_observed,
    
    health_exp_pc_nominal_sensitivity =
      health_exp_pc_nominal_observed,
    
    health_exp_ppp_imputed = FALSE,
    health_exp_nominal_imputed = FALSE,
    
    health_exp_ppp_imputation_method =
      NA_character_,
    
    health_exp_nominal_imputation_method =
      NA_character_
  )


imputation_log <- tibble::tibble(
  iso3 = character(),
  country = character(),
  variable = character(),
  years = character(),
  method = character(),
  source = character(),
  n_country_years = integer(),
  analysis_role = character()
)


# -----------------------------------------------------------------------------
# Montenegro 2000-2010
# Nominal current-US-dollar expenditure only.
# Linear back-extrapolation from observed 2011-2015 values.
# Sensitivity analysis only.
# -----------------------------------------------------------------------------

mne_known_nominal <- wb_context %>%
  dplyr::filter(
    iso3 == "MNE",
    year >= 2011,
    year <= 2015,
    !is.na(health_exp_pc_nominal_observed)
  )


if (nrow(mne_known_nominal) >= 2) {
  mne_fit_nominal <- stats::lm(
    health_exp_pc_nominal_observed ~ year,
    data = mne_known_nominal
  )
  
  mne_pred_nominal <- tibble::tibble(
    iso3 = "MNE",
    year = 2000:2010
  ) %>%
    dplyr::mutate(
      health_exp_pc_nominal_imputed = pmax(
        as.numeric(
          stats::predict(
            mne_fit_nominal,
            newdata = dplyr::select(., year)
          )
        ),
        0
      )
    )
  
  wb_context <- wb_context %>%
    dplyr::left_join(
      mne_pred_nominal,
      by = c("iso3", "year")
    ) %>%
    dplyr::mutate(
      mne_nominal_imputation_applied =
        iso3 == "MNE" &
        year %in% 2000:2010 &
        is.na(health_exp_pc_nominal_observed) &
        !is.na(health_exp_pc_nominal_imputed),
      
      health_exp_pc_nominal_sensitivity =
        dplyr::if_else(
          mne_nominal_imputation_applied,
          health_exp_pc_nominal_imputed,
          health_exp_pc_nominal_sensitivity
        ),
      
      health_exp_nominal_imputed =
        health_exp_nominal_imputed |
        mne_nominal_imputation_applied,
      
      health_exp_nominal_imputation_method =
        dplyr::if_else(
          mne_nominal_imputation_applied,
          paste0(
            "Linear back-extrapolation from observed ",
            "2011-2015 nominal World Bank values"
          ),
          health_exp_nominal_imputation_method
        )
    )
  
  n_mne_imputed <- sum(
    wb_context$mne_nominal_imputation_applied,
    na.rm = TRUE
  )
  
  wb_context <- wb_context %>%
    dplyr::select(
      -health_exp_pc_nominal_imputed,
      -mne_nominal_imputation_applied
    )
  
  if (n_mne_imputed > 0) {
    imputation_log <- dplyr::bind_rows(
      imputation_log,
      tibble::tibble(
        iso3 = "MNE",
        country = "Montenegro",
        variable = "health_exp_pc_nominal_sensitivity",
        years = "2000-2010",
        method = "Linear back-extrapolation",
        source = "Observed World Bank values, 2011-2015",
        n_country_years = as.integer(n_mne_imputed),
        analysis_role = "Sensitivity analysis only"
      )
    )
  }
}


# -----------------------------------------------------------------------------
# Ukraine 2022
# Nominal current-US-dollar expenditure only.
# Last observation carried forward from 2021.
# Sensitivity analysis only.
# -----------------------------------------------------------------------------

ukr_2021_nominal <- wb_context %>%
  dplyr::filter(
    iso3 == "UKR",
    year == 2021
  ) %>%
  dplyr::pull(
    health_exp_pc_nominal_observed
  )


ukr_2022_nominal_missing <- wb_context %>%
  dplyr::filter(
    iso3 == "UKR",
    year == 2022,
    is.na(health_exp_pc_nominal_observed)
  ) %>%
  nrow() == 1


if (
  length(ukr_2021_nominal) == 1 &&
  !is.na(ukr_2021_nominal) &&
  ukr_2022_nominal_missing
) {
  wb_context <- wb_context %>%
    dplyr::mutate(
      ukr_nominal_imputation_applied =
        iso3 == "UKR" &
        year == 2022 &
        is.na(health_exp_pc_nominal_observed),
      
      health_exp_pc_nominal_sensitivity =
        dplyr::if_else(
          ukr_nominal_imputation_applied,
          ukr_2021_nominal,
          health_exp_pc_nominal_sensitivity
        ),
      
      health_exp_nominal_imputed =
        health_exp_nominal_imputed |
        ukr_nominal_imputation_applied,
      
      health_exp_nominal_imputation_method =
        dplyr::if_else(
          ukr_nominal_imputation_applied,
          paste0(
            "Last observation carried forward from the observed ",
            "2021 nominal World Bank value"
          ),
          health_exp_nominal_imputation_method
        )
    )
  
  n_ukr_imputed <- sum(
    wb_context$ukr_nominal_imputation_applied,
    na.rm = TRUE
  )
  
  wb_context <- wb_context %>%
    dplyr::select(
      -ukr_nominal_imputation_applied
    )
  
  if (n_ukr_imputed > 0) {
    imputation_log <- dplyr::bind_rows(
      imputation_log,
      tibble::tibble(
        iso3 = "UKR",
        country = "Ukraine",
        variable = "health_exp_pc_nominal_sensitivity",
        years = "2022",
        method = "Last observation carried forward",
        source = "Observed World Bank value, 2021",
        n_country_years = as.integer(n_ukr_imputed),
        analysis_role = "Sensitivity analysis only"
      )
    )
  }
}


## -------------
# Ranking and transformed variables
## -------------

wb_ranked <- wb_context %>%
  dplyr::group_by(year) %>%
  dplyr::mutate(
    # Equal-country ranks are descriptive and are not conventional
    # population-weighted SII ridit ranks.
    health_exp_ppp_equal_country_rank =
      rank_fractional(
        health_exp_pc_ppp_observed
      ),
    
    health_exp_nominal_equal_country_rank =
      rank_fractional(
        health_exp_pc_nominal_observed
      ),
    
    gdp_equal_country_rank =
      rank_fractional(
        gdp_pc_ppp_constant
      ),
    
    health_exp_ppp_tertile =
      dplyr::case_when(
        is.na(health_exp_ppp_equal_country_rank) ~
          NA_character_,
        health_exp_ppp_equal_country_rank <= 1 / 3 ~
          "Lower expenditure tertile",
        health_exp_ppp_equal_country_rank <= 2 / 3 ~
          "Middle expenditure tertile",
        TRUE ~
          "Higher expenditure tertile"
      ),
    
    health_exp_nominal_tertile =
      dplyr::case_when(
        is.na(health_exp_nominal_equal_country_rank) ~
          NA_character_,
        health_exp_nominal_equal_country_rank <= 1 / 3 ~
          "Lower expenditure tertile",
        health_exp_nominal_equal_country_rank <= 2 / 3 ~
          "Middle expenditure tertile",
        TRUE ~
          "Higher expenditure tertile"
      ),
    
    gdp_tertile =
      dplyr::case_when(
        is.na(gdp_equal_country_rank) ~
          NA_character_,
        gdp_equal_country_rank <= 1 / 3 ~
          "Lower GDP tertile",
        gdp_equal_country_rank <= 2 / 3 ~
          "Middle GDP tertile",
        TRUE ~
          "Higher GDP tertile"
      ),
    
    log_health_exp_pc_ppp =
      dplyr::if_else(
        !is.na(health_exp_pc_ppp_observed) &
          health_exp_pc_ppp_observed > 0,
        log(health_exp_pc_ppp_observed),
        NA_real_
      ),
    
    log_health_exp_pc_nominal =
      dplyr::if_else(
        !is.na(health_exp_pc_nominal_observed) &
          health_exp_pc_nominal_observed > 0,
        log(health_exp_pc_nominal_observed),
        NA_real_
      )
  ) %>%
  dplyr::ungroup() %>%
  add_population_ridit(
    exposure = health_exp_pc_ppp_observed,
    output_name = "health_exp_ppp_population_ridit"
  ) %>%
  dplyr::select(
    iso3,
    country,
    region,
    year,
    
    health_exp_pc_ppp_observed,
    health_exp_pc_ppp_source,
    health_exp_pc_ppp_sensitivity,
    health_exp_ppp_imputed,
    health_exp_ppp_imputation_method,
    log_health_exp_pc_ppp,
    health_exp_ppp_equal_country_rank,
    health_exp_ppp_population_ridit,
    health_exp_ppp_tertile,
    
    health_exp_pc_nominal_observed,
    health_exp_pc_nominal_source,
    health_exp_pc_nominal_sensitivity,
    health_exp_nominal_imputed,
    health_exp_nominal_imputation_method,
    log_health_exp_pc_nominal,
    health_exp_nominal_equal_country_rank,
    health_exp_nominal_tertile,
    
    gdp_pc_ppp_constant,
    gdp_pc_ppp_source,
    gdp_equal_country_rank,
    gdp_tertile,
    
    population_wb,
    population_source
  ) %>%
  dplyr::arrange(
    region,
    country,
    year
  )


assert_unique_keys(
  data = wb_ranked,
  keys = c("iso3", "year"),
  data_name = "World Bank country-year context panel"
)


## -------------
# Internal validation checks
## -------------

# Sensitivity variables must equal observed values wherever observations exist.
ppp_observed_rows <- !is.na(
  wb_ranked$health_exp_pc_ppp_observed
)

nominal_observed_rows <- !is.na(
  wb_ranked$health_exp_pc_nominal_observed
)


stopifnot(
  isTRUE(
    all.equal(
      wb_ranked$health_exp_pc_ppp_sensitivity[
        ppp_observed_rows
      ],
      wb_ranked$health_exp_pc_ppp_observed[
        ppp_observed_rows
      ],
      check.attributes = FALSE
    )
  )
)


stopifnot(
  isTRUE(
    all.equal(
      wb_ranked$health_exp_pc_nominal_sensitivity[
        nominal_observed_rows
      ],
      wb_ranked$health_exp_pc_nominal_observed[
        nominal_observed_rows
      ],
      check.attributes = FALSE
    )
  )
)


stopifnot(
  !all(is.na(wb_ranked$population_wb))
)


if (
  any(
    wb_ranked$health_exp_ppp_imputed,
    na.rm = TRUE
  )
) {
  warning(
    paste0(
      "PPP-adjusted health expenditure contains imputed rows. ",
      "This script does not currently define any PPP imputation; ",
      "review the source data and code."
    ),
    call. = FALSE
  )
}


## -------------
# Coverage and processing tables
## -------------

wb_coverage_by_country <- wb_ranked %>%
  dplyr::group_by(
    country,
    iso3,
    region
  ) %>%
  dplyr::summarise(
    n_years = dplyr::n_distinct(year),
    
    n_health_exp_ppp_missing =
      sum(
        is.na(health_exp_pc_ppp_observed)
      ),
    
    n_health_exp_nominal_missing =
      sum(
        is.na(health_exp_pc_nominal_observed)
      ),
    
    n_health_exp_ppp_imputed =
      sum(
        health_exp_ppp_imputed,
        na.rm = TRUE
      ),
    
    n_health_exp_nominal_imputed =
      sum(
        health_exp_nominal_imputed,
        na.rm = TRUE
      ),
    
    n_gdp_missing =
      sum(
        is.na(gdp_pc_ppp_constant)
      ),
    
    n_population_missing =
      sum(
        is.na(population_wb)
      ),
    
    health_exp_ppp_complete =
      n_health_exp_ppp_missing == 0,
    
    health_exp_nominal_complete =
      n_health_exp_nominal_missing == 0,
    
    gdp_complete =
      n_gdp_missing == 0,
    
    population_complete =
      n_population_missing == 0,
    
    health_exp_ppp_sources =
      paste(
        sort(
          unique(
            stats::na.omit(
              health_exp_pc_ppp_source
            )
          )
        ),
        collapse = "; "
      ),
    
    health_exp_nominal_sources =
      paste(
        sort(
          unique(
            stats::na.omit(
              health_exp_pc_nominal_source
            )
          )
        ),
        collapse = "; "
      ),
    
    .groups = "drop"
  ) %>%
  dplyr::arrange(
    region,
    country
  )


remaining_health_exp_missing <- wb_ranked %>%
  dplyr::filter(
    is.na(health_exp_pc_ppp_observed) |
      is.na(health_exp_pc_nominal_observed)
  ) %>%
  dplyr::transmute(
    country,
    iso3,
    region,
    year,
    
    ppp_missing =
      is.na(health_exp_pc_ppp_observed),
    
    nominal_missing =
      is.na(health_exp_pc_nominal_observed),
    
    nominal_available_after_sensitivity_imputation =
      !is.na(health_exp_pc_nominal_sensitivity)
  ) %>%
  dplyr::arrange(
    region,
    country,
    year
  )


wb_coverage_summary <- tibble::tibble(
  item = c(
    "Countries in project dictionary",
    "Countries with complete PPP health expenditure, 2000-2022",
    "Countries with complete nominal health expenditure, 2000-2022",
    "Countries with complete GDP per capita PPP, 2000-2022",
    "Countries with complete population, 2000-2022",
    "PPP health expenditure file",
    "Nominal health expenditure file",
    "GDP per capita PPP file",
    "Population file",
    "Sensitivity-only health expenditure imputation rows"
  ),
  
  value = c(
    as.character(
      dplyr::n_distinct(wb_ranked$iso3)
    ),
    
    as.character(
      sum(
        wb_coverage_by_country$health_exp_ppp_complete,
        na.rm = TRUE
      )
    ),
    
    as.character(
      sum(
        wb_coverage_by_country$health_exp_nominal_complete,
        na.rm = TRUE
      )
    ),
    
    as.character(
      sum(
        wb_coverage_by_country$gdp_complete,
        na.rm = TRUE
      )
    ),
    
    as.character(
      sum(
        wb_coverage_by_country$population_complete,
        na.rm = TRUE
      )
    ),
    
    path_health_exp_ppp,
    
    ifelse(
      is.na(path_health_exp_nominal),
      "Not available",
      path_health_exp_nominal
    ),
    
    ifelse(
      is.na(path_gdp_ppp),
      "Not available",
      path_gdp_ppp
    ),
    
    path_population,
    
    as.character(
      sum(
        imputation_log$n_country_years,
        na.rm = TRUE
      )
    )
  )
)


## -------------
# Save outputs
## -------------

readr::write_csv(
  wb_ranked,
  here::here(
    "data_clean",
    "world_bank_country_context.csv"
  )
)


# Backward-compatible filename for downstream scripts during transition.
# Remove this duplicate once 05_build_master_dataset.R has been updated.
readr::write_csv(
  wb_ranked,
  here::here(
    "data_clean",
    "world_bank_country_rankings.csv"
  )
)


write_table(
  wb_file_log,
  "world_bank_file_log.csv"
)


write_table(
  wb_coverage_by_country,
  "world_bank_country_coverage.csv"
)


write_table(
  wb_coverage_summary,
  "world_bank_coverage_summary.csv"
)


write_table(
  imputation_log,
  "world_bank_health_expenditure_processing_log.csv"
)


write_table(
  imputation_log,
  "table_s6_world_bank_health_expenditure_processing_log.csv"
)


write_table(
  remaining_health_exp_missing,
  "world_bank_remaining_health_exp_missing.csv"
)


## -------------
# Run log
## -------------

write_run_log(
  script_name = "04c_world_bank_context.R",
  notes = c(
    paste0(
      "Rows saved: ",
      nrow(wb_ranked)
    ),
    
    paste0(
      "Countries: ",
      dplyr::n_distinct(wb_ranked$iso3)
    ),
    
    paste0(
      "Years: ",
      min(wb_ranked$year),
      "-",
      max(wb_ranked$year)
    ),
    
    paste0(
      "PPP health expenditure complete countries: ",
      sum(
        wb_coverage_by_country$health_exp_ppp_complete,
        na.rm = TRUE
      )
    ),
    
    paste0(
      "Nominal health expenditure complete countries: ",
      sum(
        wb_coverage_by_country$health_exp_nominal_complete,
        na.rm = TRUE
      )
    ),
    
    paste0(
      "GDP per capita PPP complete countries: ",
      sum(
        wb_coverage_by_country$gdp_complete,
        na.rm = TRUE
      )
    ),
    
    paste0(
      "Population complete countries: ",
      sum(
        wb_coverage_by_country$population_complete,
        na.rm = TRUE
      )
    ),
    
    paste0(
      "Sensitivity-only imputed country-years: ",
      sum(
        imputation_log$n_country_years,
        na.rm = TRUE
      )
    ),
    
    paste0(
      "Primary health expenditure variable: ",
      "health_exp_pc_ppp_observed"
    ),
    
    paste0(
      "Population-weighted ridit variable: ",
      "health_exp_ppp_population_ridit"
    )
  )
)


message(
  "Saved world_bank_country_context.csv."
)

message(
  "Rows: ",
  nrow(wb_ranked)
)

message(
  "Countries: ",
  dplyr::n_distinct(wb_ranked$iso3)
)

message(
  "PPP health expenditure complete countries: ",
  sum(
    wb_coverage_by_country$health_exp_ppp_complete,
    na.rm = TRUE
  )
)

message(
  "Nominal health expenditure complete countries: ",
  sum(
    wb_coverage_by_country$health_exp_nominal_complete,
    na.rm = TRUE
  )
)

message(
  "GDP per capita PPP complete countries: ",
  sum(
    wb_coverage_by_country$gdp_complete,
    na.rm = TRUE
  )
)

message(
  "Population complete countries: ",
  sum(
    wb_coverage_by_country$population_complete,
    na.rm = TRUE
  )
)

message(
  "Sensitivity-only imputed country-years: ",
  sum(
    imputation_log$n_country_years,
    na.rm = TRUE
  )
)