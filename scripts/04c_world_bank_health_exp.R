# ============================================================
# The shifting burden of multiple myeloma in Europe
# 04c. World Bank context variables
# ============================================================

source("scripts/01_project_setup.R")

# ============================================================
# 1) Helpers
# ============================================================

find_world_bank_file <- function(patterns) {
  search_dirs <- c(
    here::here("data_raw", "world_bank"),
    here::here("data_raw", "World Bank"),
    here::here("data_raw")
  )
  
  candidates <- purrr::map(
    search_dirs[fs::dir_exists(search_dirs)],
    ~ fs::dir_ls(.x, recurse = TRUE, type = "file")
  ) %>%
    purrr::list_c() %>%
    as.character()
  
  hits <- candidates[
    purrr::map_lgl(
      basename(candidates),
      ~ any(stringr::str_detect(
        .x,
        stringr::regex(paste(patterns, collapse = "|"), ignore_case = TRUE)
      ))
    )
  ]
  
  # Do not use World Bank metadata files as indicator inputs.
  hits <- hits[
    !stringr::str_detect(
      basename(hits),
      stringr::regex("^Metadata_|Metadata_Country|Metadata_Indicator", ignore_case = TRUE)
    )
  ]
  
  # Prefer the actual API indicator CSV, then ZIP.
  csv_hits <- hits[
    stringr::str_detect(basename(hits), stringr::regex("^API_.*\\.csv$", ignore_case = TRUE))
  ]
  
  zip_hits <- hits[
    stringr::str_detect(basename(hits), stringr::regex("^API_.*\\.zip$", ignore_case = TRUE))
  ]
  
  if (length(csv_hits) > 0) {
    return(csv_hits[[1]])
  }
  
  if (length(zip_hits) > 0) {
    return(zip_hits[[1]])
  }
  
  if (length(hits) > 0) {
    return(hits[[1]])
  }
  
  NA_character_
}

read_world_bank_csv <- function(path) {
  if (is.na(path) || !file.exists(path)) {
    stop("World Bank input file not found.", call. = FALSE)
  }
  
  if (stringr::str_detect(path, "\\.zip$")) {
    zip_files <- utils::unzip(path, list = TRUE)
    
    csv_inside <- zip_files$Name[
      stringr::str_detect(zip_files$Name, "\\.csv$") &
        !stringr::str_detect(zip_files$Name, "Metadata")
    ]
    
    if (length(csv_inside) == 0) {
      stop("No indicator CSV found inside zip file: ", path, call. = FALSE)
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
      "\nAvailable columns are:\n",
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
      year = as.integer(stringr::str_remove(year_col, "^x"))
    ) %>%
    dplyr::filter(year %in% 2000:2022) %>%
    dplyr::transmute(
      iso3 = stringr::str_to_upper(as.character(country_code)),
      country_raw = as.character(country_name),
      year = year,
      "{value_name}" := safe_numeric(.data[[value_name]])
    )
}

rank_fractional <- function(x) {
  out <- rep(NA_real_, length(x))
  ok <- !is.na(x)
  
  if (sum(ok) == 0) {
    return(out)
  }
  
  r <- rank(x[ok], ties.method = "average")
  out[ok] <- (r - 0.5) / sum(ok)
  out
}

# ============================================================
# 2) Input files
# ============================================================

path_health_exp <- find_world_bank_file(c(
  "API_SH\\.XPD\\.CHEX\\.PC\\.CD",
  "SH_XPD_CHEX_PC_CD",
  "SH.XPD.CHEX.PC.CD"
))

path_gdp_ppp <- find_world_bank_file(c(
  "API_NY\\.GDP\\.PCAP\\.PP\\.KD",
  "NY_GDP_PCAP_PP_KD",
  "NY.GDP.PCAP.PP.KD"
))

path_population <- find_world_bank_file(c(
  "API_SP\\.POP\\.TOTL",
  "SP_POP_TOTL",
  "SP.POP.TOTL"
))

if (is.na(path_health_exp) || !file.exists(path_health_exp)) {
  stop(
    "World Bank health expenditure file not found. Expected indicator SH.XPD.CHEX.PC.CD as CSV or ZIP.",
    call. = FALSE
  )
}

wb_file_log <- tibble::tibble(
  source = "World Bank",
  dataset = c(
    "current_health_expenditure_per_capita",
    "gdp_per_capita_ppp_constant",
    "population_total"
  ),
  indicator = c(
    "SH.XPD.CHEX.PC.CD",
    "NY.GDP.PCAP.PP.KD",
    "SP.POP.TOTL"
  ),
  path = c(path_health_exp, path_gdp_ppp, path_population),
  file_exists = c(
    !is.na(path_health_exp) && file.exists(path_health_exp),
    !is.na(path_gdp_ppp) && file.exists(path_gdp_ppp),
    !is.na(path_population) && file.exists(path_population)
  ),
  purpose = c(
    "Country-level health-system context and SII ranking",
    "Macroeconomic sensitivity analysis",
    "Population-weighted sensitivity if available"
  )
)

write_table(
  wb_file_log,
  "world_bank_file_log.csv"
)

message("Health expenditure file: ", path_health_exp)
message("GDP per capita PPP file: ", ifelse(is.na(path_gdp_ppp), "not found", path_gdp_ppp))
message("Population file: ", ifelse(is.na(path_population), "not found", path_population))

# ============================================================
# 3) Read indicators
# ============================================================

health_long <- clean_world_bank_indicator(
  path = path_health_exp,
  value_name = "health_exp_pc"
)

gdp_long <- if (!is.na(path_gdp_ppp) && file.exists(path_gdp_ppp)) {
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

population_long <- if (!is.na(path_population) && file.exists(path_population)) {
  clean_world_bank_indicator(
    path = path_population,
    value_name = "population_wb"
  )
} else {
  tibble::tibble(
    iso3 = character(),
    country_raw = character(),
    year = integer(),
    population_wb = numeric()
  )
}

# ============================================================
# 4) Build project-country panel
# ============================================================

country_year_panel <- tidyr::expand_grid(
  country_dictionary %>%
    dplyr::select(country, iso3, region),
  year = 2000:2022
)

wb_context <- country_year_panel %>%
  dplyr::left_join(
    health_long %>% dplyr::select(iso3, year, health_exp_pc),
    by = c("iso3", "year")
  ) %>%
  dplyr::left_join(
    gdp_long %>% dplyr::select(iso3, year, gdp_pc_ppp_constant),
    by = c("iso3", "year")
  ) %>%
  dplyr::left_join(
    population_long %>% dplyr::select(iso3, year, population_wb),
    by = c("iso3", "year")
  ) %>%
  dplyr::mutate(
    health_exp_pc_source = dplyr::if_else(
      !is.na(health_exp_pc),
      "World Bank",
      NA_character_
    ),
    gdp_pc_ppp_source = dplyr::if_else(
      !is.na(gdp_pc_ppp_constant),
      "World Bank",
      NA_character_
    ),
    population_source = dplyr::if_else(
      !is.na(population_wb),
      "World Bank",
      NA_character_
    )
  )

# ============================================================
# 5) Impute documented health-expenditure gaps
# ============================================================

imputation_log <- tibble::tibble(
  iso3 = character(),
  country = character(),
  variable = character(),
  years = character(),
  method = character(),
  source = character()
)

# Montenegro 2000-2010: linear back-extrapolation from 2011-2015
mne_known <- wb_context %>%
  dplyr::filter(iso3 == "MNE", year >= 2011, year <= 2015, !is.na(health_exp_pc))

if (nrow(mne_known) >= 2) {
  mne_fit <- stats::lm(health_exp_pc ~ year, data = mne_known)
  
  mne_pred <- tibble::tibble(year = 2000:2010) %>%
    dplyr::mutate(
      iso3 = "MNE",
      health_exp_pc_imputed = pmax(
        as.numeric(stats::predict(mne_fit, newdata = .)),
        0
      )
    )
  
  wb_context <- wb_context %>%
    dplyr::left_join(mne_pred, by = c("iso3", "year")) %>%
    dplyr::mutate(
      health_exp_pc = dplyr::coalesce(health_exp_pc, health_exp_pc_imputed),
      health_exp_pc_source = dplyr::case_when(
        !is.na(health_exp_pc_imputed) ~ "Linear extrapolation from 2011-2015 World Bank trend",
        TRUE ~ health_exp_pc_source
      )
    ) %>%
    dplyr::select(-health_exp_pc_imputed)
  
  imputation_log <- dplyr::bind_rows(
    imputation_log,
    tibble::tibble(
      iso3 = "MNE",
      country = "Montenegro",
      variable = "health_exp_pc",
      years = "2000-2010",
      method = "Linear back-extrapolation",
      source = "World Bank 2011-2015"
    )
  )
}

# Ukraine 2022: carry forward from 2021
ukr_2021 <- wb_context %>%
  dplyr::filter(iso3 == "UKR", year == 2021) %>%
  dplyr::pull(health_exp_pc)

if (length(ukr_2021) == 1 && !is.na(ukr_2021)) {
  wb_context <- wb_context %>%
    dplyr::mutate(
      health_exp_pc = dplyr::if_else(
        iso3 == "UKR" & year == 2022 & is.na(health_exp_pc),
        ukr_2021,
        health_exp_pc
      ),
      health_exp_pc_source = dplyr::if_else(
        iso3 == "UKR" & year == 2022 & health_exp_pc == ukr_2021,
        "Carry-forward from 2021 World Bank value",
        health_exp_pc_source
      )
    )
  
  imputation_log <- dplyr::bind_rows(
    imputation_log,
    tibble::tibble(
      iso3 = "UKR",
      country = "Ukraine",
      variable = "health_exp_pc",
      years = "2022",
      method = "Last observation carried forward",
      source = "World Bank 2021"
    )
  )
}

# Czech Republic and Slovakia: WHO GHE fallback values if missing
cze_who <- tibble::tibble(
  iso3 = "CZE",
  year = 2000:2022,
  health_exp_pc_who = c(
    521, 568, 617, 675, 770, 1012, 1212, 1346, 1554, 1440,
    1507, 1716, 1806, 1920, 2048, 1705, 1753, 1840, 2032, 2173,
    2088, 2406, 2627
  )
)

svk_who <- tibble::tibble(
  iso3 = "SVK",
  year = 2000:2022,
  health_exp_pc_who = c(
    362, 397, 452, 527, 621, 787, 1016, 1153, 1330, 1225,
    1296, 1488, 1569, 1672, 1780, 1516, 1566, 1644, 1813, 1946,
    1875, 2156, 2353
  )
)

who_fallback <- dplyr::bind_rows(cze_who, svk_who)

n_missing_cze_svk_before <- wb_context %>%
  dplyr::filter(iso3 %in% c("CZE", "SVK"), is.na(health_exp_pc)) %>%
  nrow()

wb_context <- wb_context %>%
  dplyr::left_join(who_fallback, by = c("iso3", "year")) %>%
  dplyr::mutate(
    health_exp_pc = dplyr::coalesce(health_exp_pc, health_exp_pc_who),
    health_exp_pc_source = dplyr::case_when(
      iso3 %in% c("CZE", "SVK") &
        is.na(health_exp_pc_source) &
        !is.na(health_exp_pc_who) ~ "WHO Global Health Expenditure Database",
      TRUE ~ health_exp_pc_source
    )
  ) %>%
  dplyr::select(-health_exp_pc_who)

n_missing_cze_svk_after <- wb_context %>%
  dplyr::filter(iso3 %in% c("CZE", "SVK"), is.na(health_exp_pc)) %>%
  nrow()

if (n_missing_cze_svk_before > n_missing_cze_svk_after) {
  imputation_log <- dplyr::bind_rows(
    imputation_log,
    tibble::tibble(
      iso3 = c("CZE", "SVK"),
      country = c("Czech Republic", "Slovakia"),
      variable = "health_exp_pc",
      years = "2000-2022 where World Bank value missing",
      method = "WHO GHE fallback",
      source = "WHO Global Health Expenditure Database"
    )
  )
}

# ============================================================
# 6) Ranking variables
# ============================================================

wb_ranked <- wb_context %>%
  dplyr::group_by(year) %>%
  dplyr::mutate(
    health_exp_frac_rank = rank_fractional(health_exp_pc),
    gdp_frac_rank = rank_fractional(gdp_pc_ppp_constant),
    health_exp_tertile = dplyr::case_when(
      is.na(health_exp_frac_rank) ~ NA_character_,
      health_exp_frac_rank <= 1 / 3 ~ "Lower expenditure tertile",
      health_exp_frac_rank <= 2 / 3 ~ "Middle expenditure tertile",
      TRUE ~ "Higher expenditure tertile"
    ),
    gdp_tertile = dplyr::case_when(
      is.na(gdp_frac_rank) ~ NA_character_,
      gdp_frac_rank <= 1 / 3 ~ "Lower GDP tertile",
      gdp_frac_rank <= 2 / 3 ~ "Middle GDP tertile",
      TRUE ~ "Higher GDP tertile"
    )
  ) %>%
  dplyr::ungroup() %>%
  dplyr::mutate(
    # Backward-compatible column used by existing SII code.
    frac_rank = health_exp_frac_rank
  ) %>%
  dplyr::select(
    iso3, country, region, year,
    health_exp_pc,
    health_exp_pc_source,
    health_exp_frac_rank,
    health_exp_tertile,
    gdp_pc_ppp_constant,
    gdp_pc_ppp_source,
    gdp_frac_rank,
    gdp_tertile,
    population_wb,
    population_source,
    frac_rank
  ) %>%
  dplyr::arrange(region, country, year)

assert_unique_keys(
  data = wb_ranked,
  keys = c("iso3", "year"),
  data_name = "World Bank country rankings"
)

# ============================================================
# 7) Coverage tables
# ============================================================

wb_coverage_by_country <- wb_ranked %>%
  dplyr::group_by(country, iso3, region) %>%
  dplyr::summarise(
    n_years = dplyr::n_distinct(year),
    n_health_exp_missing = sum(is.na(health_exp_pc)),
    n_gdp_missing = sum(is.na(gdp_pc_ppp_constant)),
    n_population_missing = sum(is.na(population_wb)),
    health_exp_complete = n_health_exp_missing == 0,
    gdp_complete = n_gdp_missing == 0,
    population_complete = n_population_missing == 0,
    health_exp_sources = paste(sort(unique(stats::na.omit(health_exp_pc_source))), collapse = "; "),
    .groups = "drop"
  ) %>%
  dplyr::arrange(region, country)

wb_coverage_summary <- tibble::tibble(
  item = c(
    "Countries in project dictionary",
    "Countries with complete health expenditure, 2000-2022",
    "Countries with complete GDP per capita PPP, 2000-2022",
    "Countries with complete population, 2000-2022",
    "Health expenditure file",
    "GDP per capita PPP file",
    "Population file"
  ),
  value = c(
    as.character(dplyr::n_distinct(wb_ranked$iso3)),
    as.character(sum(wb_coverage_by_country$health_exp_complete, na.rm = TRUE)),
    as.character(sum(wb_coverage_by_country$gdp_complete, na.rm = TRUE)),
    as.character(sum(wb_coverage_by_country$population_complete, na.rm = TRUE)),
    path_health_exp,
    ifelse(is.na(path_gdp_ppp), "Not available", path_gdp_ppp),
    ifelse(is.na(path_population), "Not available", path_population)
  )
)

# ============================================================
# 8) Save
# ============================================================

readr::write_csv(
  wb_ranked,
  here::here("data_clean", "world_bank_country_rankings.csv")
)

write_table(
  wb_file_log,
  "world_bank_file_log.csv"
)

write_table(
  wb_coverage_by_country,
  "table_s0_world_bank_country_coverage.csv"
)

write_table(
  wb_coverage_summary,
  "world_bank_coverage_summary.csv"
)

write_table(
  imputation_log,
  "world_bank_health_expenditure_imputation_log.csv"
)

write_run_log(
  script_name = "04c_world_bank_context.R",
  notes = c(
    paste0("Rows saved: ", nrow(wb_ranked)),
    paste0("Countries: ", dplyr::n_distinct(wb_ranked$iso3)),
    paste0("Years: ", min(wb_ranked$year), "-", max(wb_ranked$year)),
    paste0("Health expenditure complete countries: ", sum(wb_coverage_by_country$health_exp_complete, na.rm = TRUE)),
    paste0("GDP per capita PPP complete countries: ", sum(wb_coverage_by_country$gdp_complete, na.rm = TRUE)),
    paste0("Population complete countries: ", sum(wb_coverage_by_country$population_complete, na.rm = TRUE))
  )
)

message("Saved world_bank_country_rankings.csv.")
message("Rows: ", nrow(wb_ranked))
message("Countries: ", dplyr::n_distinct(wb_ranked$iso3))
message("Health expenditure complete countries: ", sum(wb_coverage_by_country$health_exp_complete, na.rm = TRUE))
message("GDP per capita PPP complete countries: ", sum(wb_coverage_by_country$gdp_complete, na.rm = TRUE))
message("Population complete countries: ", sum(wb_coverage_by_country$population_complete, na.rm = TRUE))