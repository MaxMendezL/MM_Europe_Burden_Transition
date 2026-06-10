# ============================================================
# The shifting burden of multiple myeloma in Europe
# 06. Main analysis
# ============================================================

source("scripts/01_project_setup.R")

# ============================================================
# 1) Paths
# ============================================================

path_analysis_master <- here::here("data_clean", "analysis_master_mm_europe_2000_2022.csv")
path_comparison_both <- here::here("data_clean", "comparison_2022_both_mm_sources.csv")

path_comparison_prev <- dplyr::case_when(
  file.exists(here::here("data_clean", "comparison_2020_prevalence_concordance.csv")) ~
    here::here("data_clean", "comparison_2020_prevalence_concordance.csv"),
  file.exists(here::here("data_clean", "comparison_2020_prevalence_validation.csv")) ~
    here::here("data_clean", "comparison_2020_prevalence_validation.csv"),
  TRUE ~ NA_character_
)

path_wb_rankings <- here::here("data_clean", "world_bank_country_rankings.csv")
path_controls_master <- here::here("data_clean", "gbd_controls_master_europe_2000_2022.csv")
path_ecis_historical <- here::here("data_clean", "ecis_mm_selected_countries_bothsex_long.csv")
path_ecis_age <- here::here("data_clean", "ecis_age_specific_country_mean.csv")

if (!file.exists(path_analysis_master)) {
  stop("Run script 05_build_master_dataset.R first. Missing: ", path_analysis_master, call. = FALSE)
}

if (!file.exists(path_comparison_both)) {
  stop("Run script 05_build_master_dataset.R first. Missing: ", path_comparison_both, call. = FALSE)
}

if (is.na(path_comparison_prev) || !file.exists(path_comparison_prev)) {
  stop("Run script 05_build_master_dataset.R first. Missing prevalence concordance file.", call. = FALSE)
}

sii_available <- file.exists(path_wb_rankings)

if (!sii_available) {
  message("World Bank context file not found. Figure 3 and SII analyses will be skipped.")
}

# ============================================================
# 2) Load data
# ============================================================

df_all <- readr::read_csv(path_analysis_master, show_col_types = FALSE) %>%
  janitor::clean_names()

comparison_2022 <- readr::read_csv(path_comparison_both, show_col_types = FALSE) %>%
  janitor::clean_names() %>%
  dplyr::distinct()

comparison_prev_2020 <- readr::read_csv(path_comparison_prev, show_col_types = FALSE) %>%
  janitor::clean_names() %>%
  dplyr::distinct()

assert_unique_keys(
  data = df_all,
  keys = c("iso3", "sex", "year"),
  data_name = "analysis_master"
)

assert_unique_keys(
  data = comparison_2022,
  keys = c("iso3"),
  data_name = "comparison_2022_both"
)

assert_unique_keys(
  data = comparison_prev_2020,
  keys = c("iso3"),
  data_name = "comparison_2020_prevalence_concordance"
)

# Backward compatibility
if (!"yll_yld_ratio" %in% names(df_all) && "fatal_to_chronic_ratio" %in% names(df_all)) {
  df_all <- df_all %>%
    dplyr::mutate(yll_yld_ratio = fatal_to_chronic_ratio)
}

if (!"fatal_to_chronic_ratio" %in% names(df_all) && "yll_yld_ratio" %in% names(df_all)) {
  df_all <- df_all %>%
    dplyr::mutate(fatal_to_chronic_ratio = yll_yld_ratio)
}

message("Rows in analysis_master: ", nrow(df_all))

# ============================================================
# 3) Shared settings
# ============================================================

region_colours <- region_cols

therapy_bands <- tibble::tibble(
  xmin = c(2000, 2008, 2016),
  xmax = c(2007, 2015, 2022),
  label = c(
    "First-generation novel agents",
    "Triplet combinations",
    "Monoclonal antibodies and quadruplets"
  )
)

# ============================================================
# 4) Analysis subsets
# ============================================================

df_both <- df_all %>%
  dplyr::filter(sex == "Both", !is.na(region))

df_both_clean <- df_both %>%
  dplyr::select(
    iso3, country, region, sex, year,
    dalys_rate, deaths_rate, incidence_rate, prevalence_rate,
    yld_rate, yll_rate,
    yll_yld_ratio, fatal_to_chronic_ratio,
    yld_share_dalys, yll_share_dalys,
    dplyr::any_of(c(
      "population_proxy",
      "population_wb",
      "health_exp_pc",
      "health_exp_frac_rank",
      "frac_rank",
      "gdp_pc_ppp_constant",
      "gdp_frac_rank",
      "dalys_rate_lower", "dalys_rate_upper",
      "deaths_rate_lower", "deaths_rate_upper",
      "incidence_rate_lower", "incidence_rate_upper",
      "prevalence_rate_lower", "prevalence_rate_upper",
      "yld_rate_lower", "yld_rate_upper",
      "yll_rate_lower", "yll_rate_upper",
      "yll_yld_ratio_lower", "yll_yld_ratio_upper",
      "fatal_to_chronic_ratio_lower", "fatal_to_chronic_ratio_upper",
      "yld_share_dalys_lower", "yld_share_dalys_upper",
      "yll_share_dalys_lower", "yll_share_dalys_upper"
    ))
  ) %>%
  dplyr::distinct()

df_sex <- df_all %>%
  dplyr::filter(sex %in% c("Male", "Female"), !is.na(region))

df_sex_clean <- df_sex %>%
  dplyr::select(
    iso3, country, region, sex, year,
    dalys_rate, deaths_rate, incidence_rate, prevalence_rate,
    yld_rate, yll_rate,
    yll_yld_ratio, fatal_to_chronic_ratio,
    yld_share_dalys, yll_share_dalys,
    dplyr::any_of(c(
      "yll_yld_ratio_lower",
      "yll_yld_ratio_upper",
      "fatal_to_chronic_ratio_lower",
      "fatal_to_chronic_ratio_upper"
    ))
  ) %>%
  dplyr::distinct()

expected_n_primary_countries <- df_both_clean %>%
  dplyr::filter(year == 2022) %>%
  dplyr::summarise(n = dplyr::n_distinct(iso3)) %>%
  dplyr::pull(n)

message("Countries in primary both-sex analysis: ", expected_n_primary_countries)

# ============================================================
# 5) Main summary tables
# ============================================================

europe_overall <- df_both_clean %>%
  dplyr::group_by(year) %>%
  dplyr::summarise(
    n_countries = dplyr::n_distinct(iso3),
    incidence_rate = mean(incidence_rate, na.rm = TRUE),
    deaths_rate = mean(deaths_rate, na.rm = TRUE),
    dalys_rate = mean(dalys_rate, na.rm = TRUE),
    yll_rate = mean(yll_rate, na.rm = TRUE),
    yld_rate = mean(yld_rate, na.rm = TRUE),
    
    # Primary estimand: mean of country-level ratios.
    yll_yld_ratio_mean_country = mean(yll_yld_ratio, na.rm = TRUE),
    
    # Secondary estimand: ratio of mean components.
    yll_yld_ratio_aggregate = dplyr::if_else(
      mean(yld_rate, na.rm = TRUE) > 0,
      mean(yll_rate, na.rm = TRUE) / mean(yld_rate, na.rm = TRUE),
      NA_real_
    ),
    
    fatal_to_chronic_ratio = yll_yld_ratio_mean_country,
    fatal_to_chronic_ratio_aggregate = yll_yld_ratio_aggregate,
    yld_share_dalys = mean(yld_share_dalys, na.rm = TRUE),
    yll_share_dalys = mean(yll_share_dalys, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  dplyr::arrange(year)

regional_trends <- df_both_clean %>%
  dplyr::group_by(region, year) %>%
  dplyr::summarise(
    n_countries = dplyr::n_distinct(iso3),
    incidence_rate = mean(incidence_rate, na.rm = TRUE),
    deaths_rate = mean(deaths_rate, na.rm = TRUE),
    yll_rate = mean(yll_rate, na.rm = TRUE),
    yld_rate = mean(yld_rate, na.rm = TRUE),
    yll_yld_ratio = mean(yll_yld_ratio, na.rm = TRUE),
    fatal_to_chronic_ratio = yll_yld_ratio,
    yld_share_dalys = mean(yld_share_dalys, na.rm = TRUE),
    yll_share_dalys = mean(yll_share_dalys, na.rm = TRUE),
    .groups = "drop"
  )

sex_region_trends <- df_sex_clean %>%
  dplyr::group_by(sex, region, year) %>%
  dplyr::summarise(
    yll_yld_ratio = mean(yll_yld_ratio, na.rm = TRUE),
    fatal_to_chronic_ratio = yll_yld_ratio,
    .groups = "drop"
  )

region_summary <- df_both_clean %>%
  dplyr::group_by(region) %>%
  dplyr::summarise(
    ratio_2000 = mean(yll_yld_ratio[year == 2000], na.rm = TRUE),
    ratio_2022 = mean(yll_yld_ratio[year == 2022], na.rm = TRUE),
    absolute_change = ratio_2022 - ratio_2000,
    percent_change = 100 * absolute_change / ratio_2000,
    .groups = "drop"
  ) %>%
  dplyr::arrange(absolute_change)

sex_summary <- df_sex_clean %>%
  dplyr::group_by(sex) %>%
  dplyr::summarise(
    ratio_2000 = mean(yll_yld_ratio[year == 2000], na.rm = TRUE),
    ratio_2022 = mean(yll_yld_ratio[year == 2022], na.rm = TRUE),
    absolute_change = ratio_2022 - ratio_2000,
    percent_change = 100 * absolute_change / ratio_2000,
    yll_2000 = mean(yll_rate[year == 2000], na.rm = TRUE),
    yll_2022 = mean(yll_rate[year == 2022], na.rm = TRUE),
    yld_2000 = mean(yld_rate[year == 2000], na.rm = TRUE),
    yld_2022 = mean(yld_rate[year == 2022], na.rm = TRUE),
    .groups = "drop"
  ) %>%
  dplyr::arrange(sex)

sex_region_summary <- df_sex_clean %>%
  dplyr::group_by(sex, region) %>%
  dplyr::summarise(
    ratio_2000 = mean(yll_yld_ratio[year == 2000], na.rm = TRUE),
    ratio_2022 = mean(yll_yld_ratio[year == 2022], na.rm = TRUE),
    absolute_change = ratio_2022 - ratio_2000,
    percent_change = 100 * absolute_change / ratio_2000,
    .groups = "drop"
  ) %>%
  dplyr::arrange(sex, region)

sex_gap_summary <- df_sex_clean %>%
  dplyr::filter(region %in% c("Eastern Europe", "Western Europe")) %>%
  dplyr::mutate(
    region_short = dplyr::case_when(
      region == "Eastern Europe" ~ "Eastern",
      region == "Western Europe" ~ "Western",
      TRUE ~ as.character(region)
    )
  ) %>%
  dplyr::group_by(sex, region_short) %>%
  dplyr::summarise(
    ratio_2000 = mean(yll_yld_ratio[year == 2000], na.rm = TRUE),
    ratio_2022 = mean(yll_yld_ratio[year == 2022], na.rm = TRUE),
    .groups = "drop"
  ) %>%
  tidyr::pivot_wider(
    names_from = region_short,
    values_from = c(ratio_2000, ratio_2022),
    names_glue = "{.value}_{region_short}"
  ) %>%
  dplyr::mutate(
    east_west_gap_2000 = ratio_2000_Eastern - ratio_2000_Western,
    east_west_gap_2022 = ratio_2022_Eastern - ratio_2022_Western
  )

country_change_wide <- df_both_clean %>%
  dplyr::filter(year %in% c(2000, 2022)) %>%
  dplyr::select(
    iso3, country, region, year,
    yll_yld_ratio,
    yll_rate,
    yld_rate,
    deaths_rate,
    incidence_rate
  ) %>%
  dplyr::distinct() %>%
  tidyr::pivot_wider(
    names_from = year,
    values_from = c(
      yll_yld_ratio,
      yll_rate,
      yld_rate,
      deaths_rate,
      incidence_rate
    ),
    names_glue = "{.value}_{year}"
  )

assert_unique_keys(
  data = country_change_wide,
  keys = c("iso3"),
  data_name = "country_change_wide"
)

country_change <- country_change_wide %>%
  dplyr::mutate(
    change_yll_yld_ratio = yll_yld_ratio_2022 - yll_yld_ratio_2000,
    change_fatal_to_chronic_ratio = change_yll_yld_ratio,
    change_yll_rate = yll_rate_2022 - yll_rate_2000,
    change_yld_rate = yld_rate_2022 - yld_rate_2000,
    change_deaths_rate = deaths_rate_2022 - deaths_rate_2000,
    change_incidence_rate = incidence_rate_2022 - incidence_rate_2000,
    yll_percent_change = 100 * change_yll_rate / yll_rate_2000,
    yld_percent_change = 100 * change_yld_rate / yld_rate_2000,
    ratio_percent_change = 100 * change_yll_yld_ratio / yll_yld_ratio_2000
  ) %>%
  dplyr::arrange(change_yll_yld_ratio)

ineq_dispersion <- df_both_clean %>%
  dplyr::group_by(year) %>%
  dplyr::summarise(
    sd_ratio = stats::sd(yll_yld_ratio, na.rm = TRUE),
    iqr_ratio = stats::IQR(yll_yld_ratio, na.rm = TRUE),
    .groups = "drop"
  )

# ============================================================
# 5b) Country typology and transition quadrant
# ============================================================

country_transition_typology <- country_change %>%
  dplyr::mutate(
    ratio_absolute_decline = yll_yld_ratio_2000 - yll_yld_ratio_2022,
    ratio_percent_decline = 100 * ratio_absolute_decline / yll_yld_ratio_2000,
    ratio_2022_group = dplyr::case_when(
      yll_yld_ratio_2022 <= stats::median(yll_yld_ratio_2022, na.rm = TRUE) ~
        "Low residual fatal burden",
      TRUE ~ "High residual fatal burden"
    ),
    decline_group = dplyr::case_when(
      ratio_absolute_decline >= stats::median(ratio_absolute_decline, na.rm = TRUE) ~
        "Large decline",
      TRUE ~ "Small decline"
    ),
    transition_category = dplyr::case_when(
      ratio_2022_group == "Low residual fatal burden" & decline_group == "Large decline" ~
        "Advanced transition",
      ratio_2022_group == "Low residual fatal burden" & decline_group == "Small decline" ~
        "Established low-fatal-burden state",
      ratio_2022_group == "High residual fatal burden" & decline_group == "Large decline" ~
        "Improving but delayed transition",
      ratio_2022_group == "High residual fatal burden" & decline_group == "Small decline" ~
        "Delayed transition",
      TRUE ~ "Unclassified"
    )
  ) %>%
  dplyr::select(
    iso3, country, region,
    yll_yld_ratio_2000,
    yll_yld_ratio_2022,
    ratio_absolute_decline,
    ratio_percent_decline,
    yll_rate_2000,
    yll_rate_2022,
    yll_percent_change,
    yld_rate_2000,
    yld_rate_2022,
    yld_percent_change,
    transition_category
  ) %>%
  dplyr::arrange(region, transition_category, yll_yld_ratio_2022)

transition_category_summary <- country_transition_typology %>%
  dplyr::count(region, transition_category, name = "n_countries") %>%
  dplyr::arrange(region, transition_category)

country_transition_quadrant <- country_change %>%
  dplyr::mutate(
    quadrant = dplyr::case_when(
      yll_percent_change < 0 & yld_percent_change > 0 ~ "Survivorship transition",
      yll_percent_change < 0 & yld_percent_change <= 0 ~ "Compressed burden",
      yll_percent_change >= 0 & yld_percent_change > 0 ~ "Expanding burden",
      yll_percent_change >= 0 & yld_percent_change <= 0 ~ "Persistent fatal burden",
      TRUE ~ "Unclassified"
    )
  ) %>%
  dplyr::select(
    iso3, country, region,
    yll_percent_change,
    yld_percent_change,
    yll_yld_ratio_2000,
    yll_yld_ratio_2022,
    quadrant
  )

# ============================================================
# 5c) Robustness checks
# ============================================================

# Leave-one-country-out
overall_ratio_change <- europe_overall %>%
  dplyr::filter(year %in% c(2000, 2022)) %>%
  dplyr::summarise(
    ratio_2000 = yll_yld_ratio_mean_country[year == 2000],
    ratio_2022 = yll_yld_ratio_mean_country[year == 2022],
    absolute_change = ratio_2022 - ratio_2000,
    percent_change = 100 * absolute_change / ratio_2000,
    .groups = "drop"
  )

leave_one_country_out <- purrr::map_dfr(
  sort(unique(df_both_clean$iso3)),
  function(drop_iso3) {
    
    dropped_country <- df_both_clean %>%
      dplyr::filter(iso3 == drop_iso3) %>%
      dplyr::distinct(country) %>%
      dplyr::pull(country) %>%
      dplyr::first()
    
    df_both_clean %>%
      dplyr::filter(iso3 != drop_iso3) %>%
      dplyr::group_by(year) %>%
      dplyr::summarise(
        yll_yld_ratio = mean(yll_yld_ratio, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      dplyr::filter(year %in% c(2000, 2022)) %>%
      tidyr::pivot_wider(
        names_from = year,
        values_from = yll_yld_ratio,
        names_prefix = "ratio_"
      ) %>%
      dplyr::mutate(
        dropped_iso3 = drop_iso3,
        dropped_country = dropped_country,
        absolute_change = ratio_2022 - ratio_2000,
        percent_change = 100 * absolute_change / ratio_2000
      )
  }
) %>%
  dplyr::arrange(percent_change)

# Alternative burden-composition metrics
burden_share_trends <- df_both_clean %>%
  dplyr::group_by(region, year) %>%
  dplyr::summarise(
    yld_share_dalys = mean(yld_share_dalys, na.rm = TRUE),
    yll_share_dalys = mean(yll_share_dalys, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  tidyr::pivot_longer(
    cols = c(yld_share_dalys, yll_share_dalys),
    names_to = "component",
    values_to = "share"
  ) %>%
  dplyr::mutate(
    component = dplyr::recode(
      component,
      yld_share_dalys = "YLD share of DALYs",
      yll_share_dalys = "YLL share of DALYs"
    )
  )

# Normalised ratio
regional_ratio_normalised <- regional_trends %>%
  dplyr::group_by(region) %>%
  dplyr::arrange(year, .by_group = TRUE) %>%
  dplyr::mutate(
    yll_yld_ratio_normalised = yll_yld_ratio / yll_yld_ratio[year == 2000]
  ) %>%
  dplyr::ungroup()

# Aggregate-ratio sensitivity
europe_ratio_estimand_sensitivity <- europe_overall %>%
  dplyr::select(
    year,
    n_countries,
    yll_yld_ratio_mean_country,
    yll_yld_ratio_aggregate
  ) %>%
  tidyr::pivot_longer(
    cols = c(yll_yld_ratio_mean_country, yll_yld_ratio_aggregate),
    names_to = "estimand",
    values_to = "yll_yld_ratio"
  ) %>%
  dplyr::mutate(
    estimand = dplyr::recode(
      estimand,
      yll_yld_ratio_mean_country = "Mean of country-level ratios",
      yll_yld_ratio_aggregate = "Ratio of mean YLL and YLD rates"
    )
  )

# Population-weighted sensitivity
population_weight_col <- dplyr::case_when(
  "population_proxy" %in% names(df_both_clean) &&
    any(!is.na(df_both_clean$population_proxy)) ~ "population_proxy",
  "population_wb" %in% names(df_both_clean) &&
    any(!is.na(df_both_clean$population_wb)) ~ "population_wb",
  TRUE ~ NA_character_
)

if (!is.na(population_weight_col)) {
  
  europe_overall_population_weighted <- df_both_clean %>%
    dplyr::filter(!is.na(.data[[population_weight_col]]), .data[[population_weight_col]] > 0) %>%
    dplyr::group_by(year) %>%
    dplyr::summarise(
      n_countries = dplyr::n_distinct(iso3),
      population_total = sum(.data[[population_weight_col]], na.rm = TRUE),
      incidence_rate = safe_weighted_mean(incidence_rate, .data[[population_weight_col]]),
      deaths_rate = safe_weighted_mean(deaths_rate, .data[[population_weight_col]]),
      dalys_rate = safe_weighted_mean(dalys_rate, .data[[population_weight_col]]),
      yll_rate = safe_weighted_mean(yll_rate, .data[[population_weight_col]]),
      yld_rate = safe_weighted_mean(yld_rate, .data[[population_weight_col]]),
      yll_yld_ratio_aggregate = yll_rate / yld_rate,
      yld_share_dalys = safe_weighted_mean(yld_share_dalys, .data[[population_weight_col]]),
      yll_share_dalys = safe_weighted_mean(yll_share_dalys, .data[[population_weight_col]]),
      .groups = "drop"
    )
  
  weighting_sensitivity <- dplyr::bind_rows(
    europe_overall %>%
      dplyr::transmute(
        year,
        weighting = "Equal-country",
        yll_yld_ratio = yll_yld_ratio_mean_country
      ),
    europe_overall_population_weighted %>%
      dplyr::transmute(
        year,
        weighting = "Population-weighted",
        yll_yld_ratio = yll_yld_ratio_aggregate
      )
  )
  
} else {
  
  europe_overall_population_weighted <- tibble::tibble()
  weighting_sensitivity <- tibble::tibble()
  
  message("Population-weighted sensitivity skipped: no population_proxy or population_wb column available.")
}

# Approximate uncertainty propagation
has_ratio_ui_inputs <- all(
  c(
    "yll_rate_lower", "yll_rate_upper",
    "yld_rate_lower", "yld_rate_upper"
  ) %in% names(df_both_clean)
)

if (has_ratio_ui_inputs) {
  
  europe_component_ui <- df_both_clean %>%
    dplyr::group_by(year) %>%
    dplyr::summarise(
      yll_rate = mean(yll_rate, na.rm = TRUE),
      yll_rate_lower = mean(yll_rate_lower, na.rm = TRUE),
      yll_rate_upper = mean(yll_rate_upper, na.rm = TRUE),
      yld_rate = mean(yld_rate, na.rm = TRUE),
      yld_rate_lower = mean(yld_rate_lower, na.rm = TRUE),
      yld_rate_upper = mean(yld_rate_upper, na.rm = TRUE),
      .groups = "drop"
    )
  
  europe_ratio_simulated_ui <- purrr::pmap_dfr(
    europe_component_ui,
    function(year, yll_rate, yll_rate_lower, yll_rate_upper,
             yld_rate, yld_rate_lower, yld_rate_upper) {
      simulate_ratio_ui(
        yll_mean = yll_rate,
        yll_lower = yll_rate_lower,
        yll_upper = yll_rate_upper,
        yld_mean = yld_rate,
        yld_lower = yld_rate_lower,
        yld_upper = yld_rate_upper,
        seed = year
      ) %>%
        dplyr::mutate(year = year)
    }
  ) %>%
    dplyr::select(year, ratio_mean, ratio_lower, ratio_upper)
  
} else {
  
  europe_ratio_simulated_ui <- tibble::tibble()
  
  message("Simulated ratio uncertainty skipped: required GBD uncertainty columns unavailable.")
}

# Regional component decomposition
regional_component_decomposition_2022 <- regional_trends %>%
  dplyr::filter(year == 2022) %>%
  dplyr::select(region, n_countries, yll_rate, yld_rate, yll_yld_ratio)

# ============================================================
# 6) Mixed models
# ============================================================

model_data <- df_all %>%
  dplyr::filter(
    sex %in% c("Male", "Female"),
    !is.na(region),
    !is.na(yll_yld_ratio)
  ) %>%
  dplyr::mutate(
    year_c = year - 2000,
    sex = factor(sex, levels = c("Male", "Female")),
    region = factor(region, levels = c(
      "Eastern Europe",
      "Northern Europe",
      "Southern Europe",
      "Western Europe"
    ))
  )

mixed_model <- tryCatch(
  lme4::lmer(
    yll_yld_ratio ~ year_c * region * sex + (1 + year_c | iso3),
    data = model_data,
    REML = FALSE,
    control = lme4::lmerControl(
      optimizer = "bobyqa",
      optCtrl = list(maxfun = 200000)
    )
  ),
  error = function(e) {
    message("Random-slope model failed. Fitting random-intercept model.")
    lme4::lmer(
      yll_yld_ratio ~ year_c * region * sex + (1 | iso3),
      data = model_data,
      REML = FALSE,
      control = lme4::lmerControl(
        optimizer = "bobyqa",
        optCtrl = list(maxfun = 200000)
      )
    )
  }
)

model_fixed_effects <- broom.mixed::tidy(
  mixed_model,
  effects = "fixed",
  conf.int = TRUE
)

model_log <- tryCatch(
  lme4::lmer(
    log(yll_yld_ratio) ~ year_c * region * sex + (1 + year_c | iso3),
    data = model_data,
    REML = FALSE,
    control = lme4::lmerControl(
      optimizer = "bobyqa",
      optCtrl = list(maxfun = 200000)
    )
  ),
  error = function(e) {
    message("Log-scale random-slope model failed. Fitting random-intercept model.")
    lme4::lmer(
      log(yll_yld_ratio) ~ year_c * region * sex + (1 | iso3),
      data = model_data,
      REML = FALSE,
      control = lme4::lmerControl(
        optimizer = "bobyqa",
        optCtrl = list(maxfun = 200000)
      )
    )
  }
)

model_log_fixed_effects <- broom.mixed::tidy(
  model_log,
  effects = "fixed",
  conf.int = TRUE
) %>%
  dplyr::mutate(
    exp_estimate = exp(estimate),
    exp_conf.low = exp(conf.low),
    exp_conf.high = exp(conf.high)
  )

sex_model_terms <- model_fixed_effects %>%
  dplyr::filter(
    term %in% c(
      "sexFemale",
      "year_c:sexFemale",
      "regionNorthern Europe:sexFemale",
      "regionSouthern Europe:sexFemale",
      "regionWestern Europe:sexFemale",
      "year_c:regionNorthern Europe:sexFemale",
      "year_c:regionSouthern Europe:sexFemale",
      "year_c:regionWestern Europe:sexFemale"
    )
  ) %>%
  dplyr::arrange(term)

# ============================================================
# 7) Therapy-era context and joinpoint sensitivity
# ============================================================

era_data <- model_data %>%
  dplyr::mutate(
    era = dplyr::case_when(
      year <= 2007 ~ "First-generation novel agents",
      year <= 2015 ~ "Triplet combinations",
      TRUE ~ "Monoclonal antibodies and quadruplets"
    ),
    era = factor(
      era,
      levels = c(
        "First-generation novel agents",
        "Triplet combinations",
        "Monoclonal antibodies and quadruplets"
      )
    )
  )

therapy_era_slopes <- era_data %>%
  dplyr::group_by(era, region) %>%
  dplyr::summarise(
    n_obs = dplyr::n(),
    mean_ratio = mean(yll_yld_ratio, na.rm = TRUE),
    slope_per_year = tryCatch({
      fit <- stats::lm(yll_yld_ratio ~ year, data = dplyr::cur_data())
      unname(stats::coef(fit)["year"])
    }, error = function(e) NA_real_),
    .groups = "drop"
  ) %>%
  dplyr::arrange(era, region)

joinpoint_breaks <- tryCatch({
  fit_lm <- stats::lm(yll_yld_ratio_mean_country ~ year, data = europe_overall)
  fit_seg <- segmented::segmented(fit_lm, seg.Z = ~ year, npsi = 2)
  out <- as.data.frame(fit_seg$psi)
  out$segment <- rownames(out)
  rownames(out) <- NULL
  tibble::as_tibble(out) %>%
    dplyr::select(segment, dplyr::everything())
}, error = function(e) {
  message("Joinpoint failed: ", e$message)
  tibble::tibble(
    segment = character(),
    Est. = numeric(),
    St.Err = numeric()
  )
})

# ============================================================
# 8) External-source concordance
# ============================================================

ecis_asr_col <- dplyr::case_when(
  "ecis_prevalence_asr" %in% names(comparison_prev_2020) ~ "ecis_prevalence_asr",
  "prevalence_asr" %in% names(comparison_prev_2020) ~ "prevalence_asr",
  TRUE ~ NA_character_
)

if (is.na(ecis_asr_col)) {
  stop("No ECIS prevalence ASR column found in comparison_prev_2020.", call. = FALSE)
}

concordance_x_name <- if ("prevalence_rate" %in% names(comparison_prev_2020) &&
                          sum(!is.na(comparison_prev_2020$prevalence_rate)) > 0) {
  "prevalence_rate"
} else {
  "yld_rate"
}

concordance_x_label <- if (concordance_x_name == "prevalence_rate") {
  "GBD prevalence rate, age-standardised per 100,000"
} else {
  "GBD years lived with disability rate, age-standardised per 100,000"
}

prev_concordance <- comparison_prev_2020 %>%
  dplyr::mutate(
    concordance_x = .data[[concordance_x_name]],
    ecis_prevalence_asr_final = .data[[ecis_asr_col]]
  ) %>%
  dplyr::filter(!is.na(concordance_x), !is.na(ecis_prevalence_asr_final)) %>%
  dplyr::select(country, region, iso3, concordance_x, ecis_prevalence_asr_final) %>%
  dplyr::distinct()

prev_concordance_stats <- prev_concordance %>%
  dplyr::summarise(
    n_countries = dplyr::n_distinct(iso3),
    pearson_r = stats::cor(
      concordance_x,
      ecis_prevalence_asr_final,
      use = "complete.obs",
      method = "pearson"
    ),
    spearman_rho = stats::cor(
      concordance_x,
      ecis_prevalence_asr_final,
      use = "complete.obs",
      method = "spearman"
    )
  )

incidence_concordance <- comparison_2022 %>%
  dplyr::filter(!is.na(incidence_asr)) %>%
  dplyr::select(country, region, iso3, incidence_rate, incidence_asr) %>%
  dplyr::distinct()

mortality_concordance <- comparison_2022 %>%
  dplyr::filter(!is.na(mortality_asr)) %>%
  dplyr::select(country, region, iso3, deaths_rate, mortality_asr) %>%
  dplyr::distinct()

source_concordance_stats <- dplyr::bind_rows(
  tibble::tibble(
    metric = "Incidence",
    n_countries = dplyr::n_distinct(incidence_concordance$iso3),
    pearson_r = stats::cor(
      incidence_concordance$incidence_rate,
      incidence_concordance$incidence_asr,
      use = "complete.obs"
    ),
    spearman_rho = stats::cor(
      incidence_concordance$incidence_rate,
      incidence_concordance$incidence_asr,
      use = "complete.obs",
      method = "spearman"
    )
  ),
  tibble::tibble(
    metric = "Mortality",
    n_countries = dplyr::n_distinct(mortality_concordance$iso3),
    pearson_r = stats::cor(
      mortality_concordance$deaths_rate,
      mortality_concordance$mortality_asr,
      use = "complete.obs"
    ),
    spearman_rho = stats::cor(
      mortality_concordance$deaths_rate,
      mortality_concordance$mortality_asr,
      use = "complete.obs",
      method = "spearman"
    )
  )
)

# ============================================================
# 9) SII / RII and health expenditure
# ============================================================

if (sii_available) {
  wb_rankings <- readr::read_csv(path_wb_rankings, show_col_types = FALSE) %>%
    janitor::clean_names()
  
  if (!all(c("iso3", "year") %in% names(wb_rankings))) {
    message("SII skipped: rankings file missing iso3/year.")
    sii_available <- FALSE
  }
  
  if (sii_available && !("frac_rank" %in% names(wb_rankings))) {
    if ("health_exp_pc" %in% names(wb_rankings)) {
      wb_rankings <- wb_rankings %>%
        dplyr::group_by(year) %>%
        dplyr::mutate(frac_rank = rank_fractional(health_exp_pc)) %>%
        dplyr::ungroup()
    } else {
      message("SII skipped: no frac_rank or health_exp_pc.")
      sii_available <- FALSE
    }
  }
}

if (sii_available) {
  wb_join_cols <- intersect(
    c(
      "iso3", "year",
      "health_exp_pc", "frac_rank",
      "health_exp_frac_rank",
      "gdp_pc_ppp_constant", "gdp_frac_rank"
    ),
    names(wb_rankings)
  )
  
  dfSII <- df_both_clean %>%
    dplyr::select(-dplyr::any_of(c(
      "health_exp_pc", "frac_rank",
      "health_exp_frac_rank",
      "gdp_pc_ppp_constant", "gdp_frac_rank"
    ))) %>%
    dplyr::left_join(
      wb_rankings %>% dplyr::select(dplyr::all_of(wb_join_cols)),
      by = c("iso3", "year")
    )
  
  sii_by_year <- dfSII %>%
    dplyr::filter(!is.na(frac_rank), !is.na(yll_yld_ratio)) %>%
    dplyr::group_by(year) %>%
    dplyr::group_map(~ {
      if (nrow(.x) < 3 || length(unique(.x$frac_rank)) < 2) {
        return(tibble::tibble(
          year = .y$year,
          SII = NA_real_,
          SII_lo = NA_real_,
          SII_hi = NA_real_
        ))
      }
      
      fit <- stats::lm(yll_yld_ratio ~ frac_rank, data = .x)
      ci <- stats::confint(fit)
      
      tibble::tibble(
        year = .y$year,
        SII = unname(stats::coef(fit)["frac_rank"]),
        SII_lo = ci["frac_rank", 1],
        SII_hi = ci["frac_rank", 2]
      )
    }) %>%
    dplyr::bind_rows()
  
  sii_by_year <- sii_by_year %>%
    dplyr::left_join(
      dfSII %>%
        dplyr::group_by(year) %>%
        dplyr::summarise(
          mean_ratio = mean(yll_yld_ratio, na.rm = TRUE),
          .groups = "drop"
        ),
      by = "year"
    ) %>%
    dplyr::mutate(RII = SII / mean_ratio)
  
  if ("gdp_frac_rank" %in% names(dfSII)) {
    sii_gdp_by_year <- dfSII %>%
      dplyr::filter(!is.na(gdp_frac_rank), !is.na(yll_yld_ratio)) %>%
      dplyr::group_by(year) %>%
      dplyr::group_map(~ {
        if (nrow(.x) < 3 || length(unique(.x$gdp_frac_rank)) < 2) {
          return(tibble::tibble(
            year = .y$year,
            SII_gdp = NA_real_,
            SII_gdp_lo = NA_real_,
            SII_gdp_hi = NA_real_
          ))
        }
        
        fit <- stats::lm(yll_yld_ratio ~ gdp_frac_rank, data = .x)
        ci <- stats::confint(fit)
        
        tibble::tibble(
          year = .y$year,
          SII_gdp = unname(stats::coef(fit)["gdp_frac_rank"]),
          SII_gdp_lo = ci["gdp_frac_rank", 1],
          SII_gdp_hi = ci["gdp_frac_rank", 2]
        )
      }) %>%
      dplyr::bind_rows()
  } else {
    sii_gdp_by_year <- tibble::tibble()
  }
  
  ineq_full <- ineq_dispersion %>%
    dplyr::left_join(
      sii_by_year %>% dplyr::select(year, SII, SII_lo, SII_hi, RII),
      by = "year"
    )
  
} else {
  dfSII <- tibble::tibble()
  sii_by_year <- tibble::tibble(
    year = integer(),
    SII = numeric(),
    SII_lo = numeric(),
    SII_hi = numeric(),
    mean_ratio = numeric(),
    RII = numeric()
  )
  sii_gdp_by_year <- tibble::tibble()
  ineq_full <- ineq_dispersion
}

# ============================================================
# 10) Main figures
# ============================================================

# Figure 1. Europe-wide burden composition
fig1_index <- europe_overall %>%
  dplyr::arrange(year) %>%
  dplyr::mutate(
    yll_index = 100 * yll_rate / yll_rate[year == 2000],
    yld_index = 100 * yld_rate / yld_rate[year == 2000]
  ) %>%
  dplyr::select(year, yll_index, yld_index) %>%
  tidyr::pivot_longer(
    cols = c(yll_index, yld_index),
    names_to = "component",
    values_to = "index"
  ) %>%
  dplyr::mutate(
    component = dplyr::recode(
      component,
      yll_index = "Years of life lost",
      yld_index = "Years lived with disability"
    )
  )

fig1_index_endpoints <- fig1_index %>%
  dplyr::filter(year %in% c(2000, 2022)) %>%
  dplyr::mutate(
    label = round(index, 0),
    hjust = dplyr::case_when(
      year == 2000 ~ 1.15,
      year == 2022 ~ -0.15,
      TRUE ~ 0.5
    )
  )

p1a <- ggplot2::ggplot(
  fig1_index,
  ggplot2::aes(x = year, y = index, linetype = component)
) +
  ggplot2::geom_hline(
    yintercept = 100,
    linetype = "dashed",
    colour = "grey70",
    linewidth = 0.4
  ) +
  ggplot2::geom_line(linewidth = 0.9) +
  ggplot2::geom_point(data = fig1_index_endpoints, size = 2) +
  ggplot2::geom_text(
    data = fig1_index_endpoints,
    ggplot2::aes(label = label, hjust = hjust),
    vjust = -0.8,
    size = 3,
    show.legend = FALSE
  ) +
  ggplot2::labs(
    x = "Year",
    y = "Indexed rate, 2000 = 100",
    linetype = NULL
  ) +
  theme_mm(base_size = 10) +
  ggplot2::theme(legend.position = "top")

fig1_ratio_endpoints <- europe_overall %>%
  dplyr::filter(year %in% c(2000, 2022)) %>%
  dplyr::mutate(
    label = round(yll_yld_ratio_mean_country, 1),
    hjust = dplyr::case_when(
      year == 2000 ~ 1.15,
      year == 2022 ~ -0.15,
      TRUE ~ 0.5
    )
  )

p1b <- ggplot2::ggplot(
  europe_overall,
  ggplot2::aes(x = year, y = yll_yld_ratio_mean_country)
) +
  ggplot2::geom_line(linewidth = 0.9) +
  ggplot2::geom_point(data = fig1_ratio_endpoints, size = 2) +
  ggplot2::geom_text(
    data = fig1_ratio_endpoints,
    ggplot2::aes(label = label, hjust = hjust),
    vjust = -0.8,
    size = 3,
    show.legend = FALSE
  ) +
  ggplot2::scale_x_continuous(
    breaks = c(2000, 2005, 2010, 2015, 2020),
    limits = c(1998.8, 2023.2),
    expand = c(0, 0)
  ) +
  ggplot2::scale_y_continuous(
    limits = c(0, 40),
    breaks = seq(0, 40, by = 10),
    expand = c(0, 0)
  ) +
  ggplot2::labs(
    x = "Year",
    y = "YLL:YLD ratio"
  ) +
  theme_mm(base_size = 10)

fig1_main <- p1a / p1b +
  patchwork::plot_layout(heights = c(1, 1)) +
  patchwork::plot_annotation(tag_levels = "a") &
  ggplot2::theme(plot.tag = ggplot2::element_text(face = "bold"))

# Figure 2. Regional and country trends
p2a <- ggplot2::ggplot(
  regional_trends,
  ggplot2::aes(
    x = year,
    y = yll_yld_ratio,
    colour = region
  )
) +
  ggplot2::geom_line(linewidth = 0.9) +
  ggplot2::scale_colour_manual(values = region_colours, name = NULL) +
  ggplot2::labs(
    x = "Year",
    y = "YLL:YLD ratio"
  ) +
  theme_mm(base_size = 10) +
  ggplot2::theme(legend.position = "top")

country_levels <- country_change %>%
  dplyr::mutate(
    country = forcats::fct_reorder(country, yll_yld_ratio_2022)
  ) %>%
  dplyr::pull(country)

p2b <- country_change %>%
  dplyr::mutate(country = factor(country, levels = country_levels)) %>%
  ggplot2::ggplot() +
  ggplot2::geom_segment(
    ggplot2::aes(
      x = yll_yld_ratio_2000,
      xend = yll_yld_ratio_2022,
      y = country,
      yend = country
    ),
    colour = "grey70",
    linewidth = 0.75
  ) +
  ggplot2::geom_point(
    ggplot2::aes(x = yll_yld_ratio_2000, y = country),
    colour = "grey40",
    size = 1.8
  ) +
  ggplot2::geom_point(
    ggplot2::aes(x = yll_yld_ratio_2022, y = country, colour = region),
    size = 2.3
  ) +
  ggplot2::scale_colour_manual(values = region_colours, name = NULL) +
  ggplot2::labs(
    x = "YLL:YLD ratio",
    y = NULL
  ) +
  theme_mm(base_size = 8.5) +
  ggplot2::theme(
    legend.position = "none",
    panel.grid.minor = ggplot2::element_blank()
  )

fig2_main <- p2a / p2b +
  patchwork::plot_layout(heights = c(1, 2.4)) +
  patchwork::plot_annotation(tag_levels = "a") &
  ggplot2::theme(plot.tag = ggplot2::element_text(face = "bold"))

# Figure 3. Health expenditure and 2022 YLL:YLD ratio
if (sii_available && nrow(dfSII) > 0 && "health_exp_pc" %in% names(dfSII)) {
  
  health_exp_scatter_data <- dfSII %>%
    dplyr::filter(
      year == 2022,
      !is.na(health_exp_pc),
      !is.na(yll_yld_ratio)
    ) %>%
    dplyr::distinct(
      iso3,
      country,
      region,
      health_exp_pc,
      yll_yld_ratio
    )
  
  fig3_main <- ggplot2::ggplot(
    health_exp_scatter_data,
    ggplot2::aes(
      x = health_exp_pc,
      y = yll_yld_ratio,
      colour = region,
      label = country
    )
  ) +
    ggplot2::geom_smooth(
      mapping = ggplot2::aes(
        x = health_exp_pc,
        y = yll_yld_ratio
      ),
      inherit.aes = FALSE,
      method = "lm",
      se = TRUE,
      colour = "grey30",
      fill = "grey75",
      alpha = 0.25
    ) +
    ggplot2::geom_point(size = 2.4) +
    ggrepel::geom_text_repel(
      size = 2.5,
      max.overlaps = 18,
      show.legend = FALSE
    ) +
    ggplot2::scale_colour_manual(values = region_colours, name = NULL) +
    ggplot2::scale_x_continuous(labels = scales::label_number(big.mark = ",")) +
    ggplot2::labs(
      x = "Current health expenditure per capita",
      y = "YLL:YLD ratio in 2022"
    ) +
    theme_mm(base_size = 10) +
    ggplot2::theme(legend.position = "top")
  
} else {
  
  message("Main Figure 3 skipped: health expenditure data unavailable.")
  
  fig3_main <- ggplot2::ggplot() +
    ggplot2::annotate(
      "text",
      x = 0,
      y = 0,
      label = "Health expenditure data unavailable",
      size = 5
    ) +
    ggplot2::theme_void()
}

# ============================================================
# 11) Supplementary figures
# ============================================================

# S1. ECIS prevalence concordance
p_s1_ecis <- ggplot2::ggplot(
  prev_concordance,
  ggplot2::aes(
    x = concordance_x,
    y = ecis_prevalence_asr_final,
    label = country,
    colour = region
  )
) +
  ggplot2::geom_smooth(
    mapping = ggplot2::aes(
      x = concordance_x,
      y = ecis_prevalence_asr_final
    ),
    inherit.aes = FALSE,
    method = "lm",
    se = TRUE,
    colour = "grey30",
    fill = "grey70",
    alpha = 0.25
  ) +
  ggplot2::geom_point(size = 2.5) +
  ggrepel::geom_text_repel(
    size = 3,
    max.overlaps = 20,
    show.legend = FALSE
  ) +
  ggplot2::scale_colour_manual(values = region_colours, name = NULL) +
  ggplot2::labs(
    x = concordance_x_label,
    y = "ECIS prevalence, age-standardised per 100,000"
  ) +
  theme_mm(base_size = 10)

# S2. GBD versus GLOBOCAN incidence
p_s2_incidence <- ggplot2::ggplot(
  incidence_concordance,
  ggplot2::aes(
    x = incidence_rate,
    y = incidence_asr,
    label = country,
    colour = region
  )
) +
  ggplot2::geom_smooth(
    mapping = ggplot2::aes(
      x = incidence_rate,
      y = incidence_asr
    ),
    inherit.aes = FALSE,
    method = "lm",
    se = FALSE,
    colour = "grey30"
  ) +
  ggplot2::geom_point(size = 2.5) +
  ggrepel::geom_text_repel(
    size = 3,
    max.overlaps = 15,
    show.legend = FALSE
  ) +
  ggplot2::scale_colour_manual(values = region_colours, name = NULL) +
  ggplot2::labs(
    x = "GBD incidence rate, age-standardised per 100,000",
    y = "GLOBOCAN incidence ASR per 100,000"
  ) +
  theme_mm(base_size = 10)

# S3. GBD versus GLOBOCAN mortality
p_s3_mortality <- ggplot2::ggplot(
  mortality_concordance,
  ggplot2::aes(
    x = deaths_rate,
    y = mortality_asr,
    label = country,
    colour = region
  )
) +
  ggplot2::geom_smooth(
    mapping = ggplot2::aes(
      x = deaths_rate,
      y = mortality_asr
    ),
    inherit.aes = FALSE,
    method = "lm",
    se = FALSE,
    colour = "grey30"
  ) +
  ggplot2::geom_point(size = 2.5) +
  ggrepel::geom_text_repel(
    size = 3,
    max.overlaps = 15,
    show.legend = FALSE
  ) +
  ggplot2::scale_colour_manual(values = region_colours, name = NULL) +
  ggplot2::labs(
    x = "GBD mortality rate, age-standardised per 100,000",
    y = "GLOBOCAN mortality ASR per 100,000"
  ) +
  theme_mm(base_size = 10)

# S4. Inequality metrics
ineq_for_plot <- ineq_full %>%
  dplyr::select(
    year,
    sd_ratio,
    iqr_ratio,
    dplyr::any_of(c("SII", "RII"))
  ) %>%
  tidyr::pivot_longer(
    cols = -year,
    names_to = "metric",
    values_to = "value"
  ) %>%
  dplyr::mutate(
    metric = dplyr::recode(
      metric,
      sd_ratio = "SD",
      iqr_ratio = "IQR",
      SII = "SII",
      RII = "RII"
    ),
    metric = factor(metric, levels = c("SD", "IQR", "SII", "RII"))
  )

p_s4_ineq_all <- ggplot2::ggplot(
  ineq_for_plot,
  ggplot2::aes(x = year, y = value)
) +
  ggplot2::geom_line(linewidth = 0.9, na.rm = TRUE) +
  ggplot2::facet_wrap(~ metric, scales = "free_y", ncol = 2) +
  ggplot2::labs(
    x = "Year",
    y = NULL
  ) +
  theme_mm(base_size = 10) +
  ggplot2::theme(
    strip.text = ggplot2::element_text(face = "bold"),
    legend.position = "none"
  )

# S5. Therapy-era context
p_s5_therapy <- ggplot2::ggplot(
  regional_trends,
  ggplot2::aes(
    x = year,
    y = yll_yld_ratio,
    colour = region
  )
) +
  ggplot2::geom_rect(
    data = therapy_bands,
    mapping = ggplot2::aes(
      xmin = xmin,
      xmax = xmax,
      ymin = -Inf,
      ymax = Inf,
      fill = label
    ),
    inherit.aes = FALSE,
    alpha = 0.12
  ) +
  ggplot2::geom_line(linewidth = 0.9) +
  ggplot2::scale_colour_manual(values = region_colours, name = NULL) +
  ggplot2::labs(
    x = "Year",
    y = "YLL:YLD ratio",
    fill = "Contextual era"
  ) +
  theme_mm(base_size = 10)

# S6. SII trend
if (sii_available && nrow(sii_by_year) > 0) {
  
  p_s6_sii <- ggplot2::ggplot(
    sii_by_year,
    ggplot2::aes(x = year, y = SII)
  ) +
    ggplot2::geom_ribbon(
      ggplot2::aes(ymin = SII_lo, ymax = SII_hi),
      alpha = 0.2
    ) +
    ggplot2::geom_line(linewidth = 0.9) +
    ggplot2::geom_hline(
      yintercept = 0,
      linetype = "dashed",
      colour = "grey50"
    ) +
    ggplot2::labs(
      x = "Year",
      y = "Slope index of inequality"
    ) +
    theme_mm(base_size = 10)
}

# S7. Sex-specific regional trends
p_s7_sex_region <- ggplot2::ggplot(
  sex_region_trends,
  ggplot2::aes(
    x = year,
    y = yll_yld_ratio,
    colour = region
  )
) +
  ggplot2::geom_line(linewidth = 0.9) +
  ggplot2::scale_colour_manual(values = region_colours, name = NULL) +
  ggplot2::facet_wrap(~ sex, ncol = 2) +
  ggplot2::labs(
    x = "Year",
    y = "YLL:YLD ratio"
  ) +
  theme_mm(base_size = 10) +
  ggplot2::theme(
    legend.position = "top",
    strip.text = ggplot2::element_text(face = "bold")
  )

# S8-S9. Comparator cancers
if (file.exists(path_controls_master)) {
  
  controls_master <- readr::read_csv(path_controls_master, show_col_types = FALSE) %>%
    janitor::clean_names()
  
  if (!"yll_yld_ratio" %in% names(controls_master) && "fatal_to_chronic_ratio" %in% names(controls_master)) {
    controls_master <- controls_master %>%
      dplyr::mutate(yll_yld_ratio = fatal_to_chronic_ratio)
  }
  
  controls_europe <- controls_master %>%
    dplyr::filter(
      sex == "Both",
      age_group %in% c("Age-standardized", "Age-standardised", "All ages")
    ) %>%
    dplyr::mutate(
      age_priority = dplyr::case_when(
        age_group %in% c("Age-standardized", "Age-standardised") ~ 1,
        age_group == "All ages" ~ 2,
        TRUE ~ 3
      )
    ) %>%
    dplyr::group_by(cause, year, iso3) %>%
    dplyr::arrange(age_priority, .by_group = TRUE) %>%
    dplyr::slice(1) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(cause, year) %>%
    dplyr::summarise(
      n_countries = dplyr::n_distinct(iso3),
      yll_rate = mean(yll_rate, na.rm = TRUE),
      yld_rate = mean(yld_rate, na.rm = TRUE),
      yll_yld_ratio = mean(yll_yld_ratio, na.rm = TRUE),
      yld_share_dalys = mean(yld_share_dalys, na.rm = TRUE),
      .groups = "drop"
    )
  
  controls_yll_yld_long <- controls_europe %>%
    dplyr::select(cause, year, yll_rate, yld_rate) %>%
    tidyr::pivot_longer(
      cols = c(yll_rate, yld_rate),
      names_to = "component",
      values_to = "rate"
    ) %>%
    dplyr::mutate(
      component = dplyr::recode(
        component,
        yll_rate = "Years of life lost",
        yld_rate = "Years lived with disability"
      )
    )
  
  p_s8_comparator_yll_yld <- ggplot2::ggplot(
    controls_yll_yld_long,
    ggplot2::aes(
      x = year,
      y = rate,
      linetype = component
    )
  ) +
    ggplot2::geom_line(linewidth = 0.9, na.rm = TRUE) +
    ggplot2::scale_y_log10() +
    ggplot2::facet_wrap(~ cause, scales = "free_y", ncol = 1) +
    ggplot2::labs(
      x = "Year",
      y = "Rate, log scale",
      linetype = NULL
    ) +
    theme_mm(base_size = 10) +
    ggplot2::theme(
      legend.position = "top",
      strip.text = ggplot2::element_text(face = "bold")
    )
  
  p_s9_comparator_yld_share <- ggplot2::ggplot(
    controls_europe,
    ggplot2::aes(
      x = year,
      y = yld_share_dalys,
      linetype = cause
    )
  ) +
    ggplot2::geom_line(linewidth = 0.9, na.rm = TRUE) +
    ggplot2::scale_y_continuous(
      labels = scales::percent_format(accuracy = 1)
    ) +
    ggplot2::labs(
      x = "Year",
      y = "YLD share of DALYs",
      linetype = NULL
    ) +
    theme_mm(base_size = 10) +
    ggplot2::theme(legend.position = "top")
}

# S10. ECIS historical selected countries
if (file.exists(path_ecis_historical)) {
  
  ecis_historical <- readr::read_csv(path_ecis_historical, show_col_types = FALSE) %>%
    janitor::clean_names()
  
  p_s10_ecis_historical <- ecis_historical %>%
    dplyr::filter(year >= 1990) %>%
    dplyr::mutate(
      indicator = factor(indicator, levels = c("Incidence", "Mortality"))
    ) %>%
    ggplot2::ggplot(
      ggplot2::aes(
        x = year,
        y = unadjusted_rate_per_100000,
        linetype = indicator
      )
    ) +
    ggplot2::geom_line(linewidth = 0.6, na.rm = TRUE) +
    ggplot2::scale_linetype_manual(
      values = c("Incidence" = "solid", "Mortality" = "dotted")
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
}

# S10b. ECIS age 60+ trends
if (file.exists(path_ecis_age)) {
  
  ecis_age_country_mean <- readr::read_csv(path_ecis_age, show_col_types = FALSE) %>%
    janitor::clean_names()
  
  p_s10b_ecis_age_60plus <- ecis_age_country_mean %>%
    dplyr::filter(
      age_group_broad == "60+",
      year >= 2000,
      indicator %in% c("Incidence", "Mortality")
    ) %>%
    dplyr::mutate(
      indicator = factor(indicator, levels = c("Incidence", "Mortality"))
    ) %>%
    ggplot2::ggplot(
      ggplot2::aes(
        x = year,
        y = age_specific_rate,
        linetype = indicator
      )
    ) +
    ggplot2::geom_line(linewidth = 0.6, na.rm = TRUE) +
    ggplot2::scale_linetype_manual(
      values = c("Incidence" = "solid", "Mortality" = "dotted")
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
}

# S11. Country transition quadrant
p_s11_transition_quadrant <- ggplot2::ggplot(
  country_transition_quadrant,
  ggplot2::aes(
    x = yll_percent_change,
    y = yld_percent_change,
    colour = region,
    label = country
  )
) +
  ggplot2::geom_hline(
    yintercept = 0,
    linetype = "dashed",
    colour = "grey60",
    linewidth = 0.4
  ) +
  ggplot2::geom_vline(
    xintercept = 0,
    linetype = "dashed",
    colour = "grey60",
    linewidth = 0.4
  ) +
  ggplot2::geom_point(size = 2.4) +
  ggrepel::geom_text_repel(
    size = 2.5,
    max.overlaps = 18,
    show.legend = FALSE
  ) +
  ggplot2::scale_colour_manual(values = region_colours, name = NULL) +
  ggplot2::labs(
    x = "Change in YLL rate, 2000-2022 (%)",
    y = "Change in YLD rate, 2000-2022 (%)"
  ) +
  theme_mm(base_size = 10) +
  ggplot2::theme(legend.position = "top")

# S12. Weighting sensitivity
if (nrow(weighting_sensitivity) > 0) {
  
  p_s12_weighting <- ggplot2::ggplot(
    weighting_sensitivity,
    ggplot2::aes(
      x = year,
      y = yll_yld_ratio,
      linetype = weighting
    )
  ) +
    ggplot2::geom_line(linewidth = 0.9) +
    ggplot2::labs(
      x = "Year",
      y = "YLL:YLD ratio",
      linetype = NULL
    ) +
    theme_mm(base_size = 10)
}

# S13. Leave-one-country-out
p_s13_leave_one_out <- ggplot2::ggplot(
  leave_one_country_out,
  ggplot2::aes(
    x = percent_change,
    y = forcats::fct_reorder(dropped_country, percent_change)
  )
) +
  ggplot2::geom_vline(
    xintercept = overall_ratio_change$percent_change,
    linetype = "dashed",
    colour = "grey50"
  ) +
  ggplot2::geom_point(size = 2) +
  ggplot2::labs(
    x = "Relative change in Europe-wide YLL:YLD ratio after excluding one country (%)",
    y = "Excluded country"
  ) +
  theme_mm(base_size = 9)

# S14. YLD and YLL share of DALYs
p_s14_burden_shares <- ggplot2::ggplot(
  burden_share_trends,
  ggplot2::aes(
    x = year,
    y = share,
    colour = region
  )
) +
  ggplot2::geom_line(linewidth = 0.9) +
  ggplot2::facet_wrap(~ component, scales = "free_y", ncol = 1) +
  ggplot2::scale_colour_manual(values = region_colours, name = NULL) +
  ggplot2::scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  ggplot2::labs(
    x = "Year",
    y = NULL
  ) +
  theme_mm(base_size = 10) +
  ggplot2::theme(legend.position = "top")

# S15. Simulated uncertainty propagation
if (nrow(europe_ratio_simulated_ui) > 0) {
  
  p_s15_ratio_uncertainty <- ggplot2::ggplot(
    europe_ratio_simulated_ui,
    ggplot2::aes(x = year, y = ratio_mean)
  ) +
    ggplot2::geom_ribbon(
      ggplot2::aes(ymin = ratio_lower, ymax = ratio_upper),
      alpha = 0.2
    ) +
    ggplot2::geom_line(linewidth = 0.9) +
    ggplot2::labs(
      x = "Year",
      y = "YLL:YLD ratio"
    ) +
    theme_mm(base_size = 10)
}

# S16. GDP per capita sensitivity
if (sii_available && nrow(dfSII) > 0 && "gdp_pc_ppp_constant" %in% names(dfSII)) {
  
  gdp_scatter_data <- dfSII %>%
    dplyr::filter(
      year == 2022,
      !is.na(gdp_pc_ppp_constant),
      !is.na(yll_yld_ratio)
    ) %>%
    dplyr::distinct(
      iso3,
      country,
      region,
      gdp_pc_ppp_constant,
      yll_yld_ratio
    )
  
  p_s16_gdp_scatter <- ggplot2::ggplot(
    gdp_scatter_data,
    ggplot2::aes(
      x = gdp_pc_ppp_constant,
      y = yll_yld_ratio,
      colour = region,
      label = country
    )
  ) +
    ggplot2::geom_smooth(
      mapping = ggplot2::aes(
        x = gdp_pc_ppp_constant,
        y = yll_yld_ratio
      ),
      inherit.aes = FALSE,
      method = "lm",
      se = TRUE,
      colour = "grey30",
      fill = "grey75",
      alpha = 0.25
    ) +
    ggplot2::geom_point(size = 2.4) +
    ggrepel::geom_text_repel(
      size = 2.5,
      max.overlaps = 18,
      show.legend = FALSE
    ) +
    ggplot2::scale_colour_manual(values = region_colours, name = NULL) +
    ggplot2::scale_x_continuous(labels = scales::label_number(big.mark = ",")) +
    ggplot2::labs(
      x = "GDP per capita, PPP",
      y = "YLL:YLD ratio in 2022"
    ) +
    theme_mm(base_size = 10) +
    ggplot2::theme(legend.position = "top")
}

# S17. Regional component decomposition
p_s17_regional_components <- regional_component_decomposition_2022 %>%
  dplyr::select(region, yll_rate, yld_rate) %>%
  tidyr::pivot_longer(
    cols = c(yll_rate, yld_rate),
    names_to = "component",
    values_to = "rate"
  ) %>%
  dplyr::mutate(
    component = dplyr::recode(
      component,
      yll_rate = "Years of life lost",
      yld_rate = "Years lived with disability"
    )
  ) %>%
  ggplot2::ggplot(
    ggplot2::aes(
      x = region,
      y = rate,
      fill = component
    )
  ) +
  ggplot2::geom_col(position = "dodge") +
  ggplot2::coord_flip() +
  ggplot2::labs(
    x = NULL,
    y = "Age-standardised rate per 100,000",
    fill = NULL
  ) +
  theme_mm(base_size = 10)

# S18. Normalised regional ratio
p_s18_ratio_normalised <- ggplot2::ggplot(
  regional_ratio_normalised,
  ggplot2::aes(
    x = year,
    y = yll_yld_ratio_normalised,
    colour = region
  )
) +
  ggplot2::geom_hline(
    yintercept = 1,
    linetype = "dashed",
    colour = "grey70"
  ) +
  ggplot2::geom_line(linewidth = 0.9) +
  ggplot2::scale_colour_manual(values = region_colours, name = NULL) +
  ggplot2::labs(
    x = "Year",
    y = "Normalised YLL:YLD ratio, 2000 = 1"
  ) +
  theme_mm(base_size = 10) +
  ggplot2::theme(legend.position = "top")

# S19. Ratio estimand sensitivity
p_s19_estimand_sensitivity <- ggplot2::ggplot(
  europe_ratio_estimand_sensitivity,
  ggplot2::aes(
    x = year,
    y = yll_yld_ratio,
    linetype = estimand
  )
) +
  ggplot2::geom_line(linewidth = 0.9) +
  ggplot2::labs(
    x = "Year",
    y = "YLL:YLD ratio",
    linetype = NULL
  ) +
  theme_mm(base_size = 10)

# ============================================================
# 12) Save figures
# ============================================================

save_plot_pdf(
  fig1_main,
  "figure_1_burden_composition_and_ratio.pdf",
  width = 7.5,
  height = 7
)

save_plot_pdf(
  fig2_main,
  "figure_2_yll_yld_ratio_regional_trends_and_country_dumbbell.pdf",
  width = 7.5,
  height = 11
)

save_plot_pdf(
  fig3_main,
  "figure_3_health_expenditure_yll_yld_ratio_2022.pdf",
  width = 7.5,
  height = 5
)

save_plot_pdf(
  p_s1_ecis,
  "figure_s1_ecis_prevalence_concordance_2020.pdf",
  width = 7.5,
  height = 5
)

save_plot_pdf(
  p_s2_incidence,
  "figure_s2_gbd_globocan_incidence_concordance.pdf",
  width = 7.5,
  height = 5
)

save_plot_pdf(
  p_s3_mortality,
  "figure_s3_gbd_globocan_mortality_concordance.pdf",
  width = 7.5,
  height = 5
)

save_plot_pdf(
  p_s4_ineq_all,
  "figure_s4_inequality_all_metrics.pdf",
  width = 7.5,
  height = 6
)

save_plot_pdf(
  p_s5_therapy,
  "figure_s5_therapy_context_ratio_by_region.pdf",
  width = 7.5,
  height = 5
)

if (exists("p_s6_sii")) {
  save_plot_pdf(
    p_s6_sii,
    "figure_s6_sii_inequality_trend.pdf",
    width = 7.5,
    height = 5
  )
}

save_plot_pdf(
  p_s7_sex_region,
  "figure_s7_region_sex_yll_yld_ratio.pdf",
  width = 7.5,
  height = 5
)

if (exists("p_s8_comparator_yll_yld")) {
  save_plot_pdf(
    p_s8_comparator_yll_yld,
    "figure_s8_context_yll_yld_three_cancers_logscale.pdf",
    width = 7.5,
    height = 7
  )
}

if (exists("p_s9_comparator_yld_share")) {
  save_plot_pdf(
    p_s9_comparator_yld_share,
    "figure_s9_context_yld_share_dalys_three_cancers.pdf",
    width = 7.5,
    height = 5
  )
}

if (exists("p_s10_ecis_historical")) {
  save_plot_pdf(
    p_s10_ecis_historical,
    "figure_s10_ecis_selected_country_trends.pdf",
    width = 7.5,
    height = 10
  )
}

if (exists("p_s10b_ecis_age_60plus")) {
  save_plot_pdf(
    p_s10b_ecis_age_60plus,
    "figure_s10b_ecis_age_specific_60plus_trends.pdf",
    width = 8.5,
    height = 8
  )
}

save_plot_pdf(
  p_s11_transition_quadrant,
  "figure_s11_country_transition_quadrant.pdf",
  width = 7.5,
  height = 5.5
)

if (exists("p_s12_weighting")) {
  save_plot_pdf(
    p_s12_weighting,
    "figure_s12_weighting_sensitivity.pdf",
    width = 7.5,
    height = 5
  )
}

save_plot_pdf(
  p_s13_leave_one_out,
  "figure_s13_leave_one_country_out_sensitivity.pdf",
  width = 7.5,
  height = 8
)

save_plot_pdf(
  p_s14_burden_shares,
  "figure_s14_yll_yld_share_dalys_by_region.pdf",
  width = 7.5,
  height = 6
)

if (exists("p_s15_ratio_uncertainty")) {
  save_plot_pdf(
    p_s15_ratio_uncertainty,
    "figure_s15_simulated_ratio_uncertainty.pdf",
    width = 7.5,
    height = 5
  )
}

if (exists("p_s16_gdp_scatter")) {
  save_plot_pdf(
    p_s16_gdp_scatter,
    "figure_s16_gdp_per_capita_yll_yld_ratio_2022.pdf",
    width = 7.5,
    height = 5
  )
}

save_plot_pdf(
  p_s17_regional_components,
  "figure_s17_regional_component_decomposition_2022.pdf",
  width = 7.5,
  height = 5
)

save_plot_pdf(
  p_s18_ratio_normalised,
  "figure_s18_normalised_yll_yld_ratio_by_region.pdf",
  width = 7.5,
  height = 5
)

save_plot_pdf(
  p_s19_estimand_sensitivity,
  "figure_s19_ratio_estimand_sensitivity.pdf",
  width = 7.5,
  height = 5
)

# ============================================================
# 13) Save tables
# ============================================================

write_table(europe_overall, "table_europe_overall_trends.csv")
write_table(regional_trends, "table_regional_trends.csv")
write_table(region_summary, "table_region_summary_2000_2022.csv")
write_table(sex_summary, "table_sex_summary_2000_2022.csv")
write_table(sex_region_summary, "table_sex_region_summary_2000_2022.csv")
write_table(sex_gap_summary, "table_sex_east_west_gap_summary.csv")
write_table(country_change, "table_country_change_2000_2022.csv")
write_table(country_transition_typology, "table_2_country_transition_typology.csv")
write_table(transition_category_summary, "table_s_transition_category_summary.csv")
write_table(country_transition_quadrant, "table_s_country_transition_quadrant.csv")
write_table(ineq_dispersion, "table_inequality_dispersion.csv")
write_table(ineq_full, "table_inequality_full_sii_rii.csv")
write_table(model_fixed_effects, "table_mixed_model_fixed_effects.csv")
write_table(model_log_fixed_effects, "table_log_mixed_model_fixed_effects.csv")
write_table(sex_model_terms, "table_sex_model_terms.csv")
write_table(therapy_era_slopes, "table_therapy_era_slopes.csv")
write_table(joinpoint_breaks, "table_joinpoint_breaks.csv")
write_table(prev_concordance_stats, "table_ecis_prevalence_concordance_stats.csv")
write_table(source_concordance_stats, "table_gbd_globocan_concordance_stats.csv")
write_table(overall_ratio_change, "table_overall_ratio_change.csv")
write_table(leave_one_country_out, "table_s_leave_one_country_out.csv")
write_table(burden_share_trends, "table_s_burden_share_trends.csv")
write_table(regional_ratio_normalised, "table_s_regional_ratio_normalised.csv")
write_table(europe_ratio_estimand_sensitivity, "table_s_ratio_estimand_sensitivity.csv")
write_table(regional_component_decomposition_2022, "table_s_regional_component_decomposition_2022.csv")

if (nrow(europe_overall_population_weighted) > 0) {
  write_table(europe_overall_population_weighted, "table_s_population_weighted_europe_overall.csv")
  write_table(weighting_sensitivity, "table_s_weighting_sensitivity.csv")
}

if (nrow(europe_ratio_simulated_ui) > 0) {
  write_table(europe_ratio_simulated_ui, "table_s_simulated_ratio_uncertainty.csv")
}

if (exists("health_exp_scatter_data")) {
  write_table(health_exp_scatter_data, "table_health_expenditure_scatter_data.csv")
}

if (exists("gdp_scatter_data")) {
  write_table(gdp_scatter_data, "table_s_gdp_scatter_data.csv")
}

if (exists("controls_europe")) {
  write_table(controls_europe, "table_s_comparator_cancer_europe_trends.csv")
}

if (exists("sii_by_year") && nrow(sii_by_year) > 0) {
  write_table(sii_by_year, "table_s_sii_by_year.csv")
}

if (exists("sii_gdp_by_year") && nrow(sii_gdp_by_year) > 0) {
  write_table(sii_gdp_by_year, "table_s_sii_gdp_by_year.csv")
}

# Legacy-compatible names for extraction script
write_table(europe_overall, "europe_overall_average_country_both.csv")
write_table(region_summary, "table_1_region_summary_2000_2022.csv")
write_table(country_change, "country_change_2000_2022.csv")
write_table(model_fixed_effects, "table_2_model_fixed_effects.csv")
write_table(source_concordance_stats, "gbd_globocan_source_concordance_stats_2022.csv")
write_table(prev_concordance_stats, "prevalence_concordance_stats_2020.csv")

write_run_log(
  script_name = "06_analysis_main.R",
  notes = c(
    paste0("Rows in analysis master: ", nrow(df_all)),
    paste0("Countries in both-sex analysis: ", expected_n_primary_countries),
    paste0("Population-weighted sensitivity available: ", ifelse(nrow(weighting_sensitivity) > 0, "Yes", "No")),
    paste0("Simulated ratio uncertainty available: ", ifelse(nrow(europe_ratio_simulated_ui) > 0, "Yes", "No"))
  )
)

message("Main figures, supplementary figures, and tables saved.")