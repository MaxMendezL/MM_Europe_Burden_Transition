# The shifting burden of multiple myeloma in Europe
# 07. Extract headline numbers for manuscript

source("scripts/01_project_setup.R")

# ---
# Helpers
# ---

first_existing_path <- function(
    candidates,
    required = FALSE,
    label = "file"
) {
  candidates <- candidates[
    !is.na(candidates)
  ]
  
  existing <- candidates[
    file.exists(candidates)
  ]
  
  if (length(existing) > 0) {
    return(existing[[1]])
  }
  
  if (required) {
    stop(
      "Required ",
      label,
      " not found. Checked:\n",
      paste(
        candidates,
        collapse = "\n"
      ),
      call. = FALSE
    )
  }
  
  NA_character_
}


read_required_csv <- function(
    path,
    label
) {
  if (
    is.na(path) ||
    !file.exists(path)
  ) {
    stop(
      "Missing required ",
      label,
      ": ",
      path,
      call. = FALSE
    )
  }
  
  readr::read_csv(
    path,
    show_col_types = FALSE
  ) %>%
    janitor::clean_names()
}


read_optional_csv <- function(path) {
  if (
    is.na(path) ||
    !file.exists(path)
  ) {
    return(NULL)
  }
  
  readr::read_csv(
    path,
    show_col_types = FALSE
  ) %>%
    janitor::clean_names()
}


fmt <- function(
    x,
    digits = 2
) {
  if (
    length(x) == 0 ||
    all(is.na(x))
  ) {
    return("NA")
  }
  
  format(
    round(
      as.numeric(x[[1]]),
      digits
    ),
    nsmall = digits,
    trim = TRUE
  )
}


fmt0 <- function(x) {
  fmt(x, 0)
}


fmt1 <- function(x) {
  fmt(x, 1)
}


fmt2 <- function(x) {
  fmt(x, 2)
}


fmt3 <- function(x) {
  fmt(x, 3)
}


fmt_percent <- function(
    x,
    digits = 1
) {
  if (
    length(x) == 0 ||
    all(is.na(x))
  ) {
    return("NA")
  }
  
  paste0(
    fmt(
      100 * as.numeric(x[[1]]),
      digits
    ),
    "%"
  )
}


pull_first <- function(
    data,
    column,
    default = NA_real_
) {
  if (
    is.null(data) ||
    nrow(data) == 0 ||
    !column %in% names(data)
  ) {
    return(default)
  }
  
  value <- data[[column]]
  
  if (length(value) == 0) {
    default
  } else {
    value[[1]]
  }
}


pull_matching_value <- function(
    data,
    filters,
    value_column,
    default = NA_real_
) {
  if (
    is.null(data) ||
    nrow(data) == 0 ||
    !value_column %in% names(data)
  ) {
    return(default)
  }
  
  filtered <- data
  
  for (filter_name in names(filters)) {
    if (!filter_name %in% names(filtered)) {
      return(default)
    }
    
    filtered <- filtered %>%
      dplyr::filter(
        .data[[filter_name]] ==
          filters[[filter_name]]
      )
  }
  
  if (nrow(filtered) == 0) {
    return(default)
  }
  
  filtered[[value_column]][[1]]
}


safe_percent_change <- function(
    start,
    end
) {
  if (
    length(start) == 0 ||
    length(end) == 0 ||
    is.na(start) ||
    is.na(end) ||
    start == 0
  ) {
    return(NA_real_)
  }
  
  100 * (end - start) / start
}


safe_absolute_change <- function(
    start,
    end
) {
  if (
    length(start) == 0 ||
    length(end) == 0 ||
    is.na(start) ||
    is.na(end)
  ) {
    return(NA_real_)
  }
  
  end - start
}


add_key <- function(
    claim_id,
    section,
    metric,
    value,
    unit,
    estimand,
    analysis_population,
    source_table,
    interpretation
) {
  tibble::tibble(
    claim_id = claim_id,
    section = section,
    metric = metric,
    value = as.numeric(value),
    unit = unit,
    estimand = estimand,
    analysis_population = analysis_population,
    source_table = source_table,
    interpretation = interpretation
  )
}


extract_endpoint_row <- function(
    data,
    measure_name,
    estimand_name
) {
  selected <- data %>%
    dplyr::filter(measure == measure_name, estimand == estimand_name)
  if (nrow(selected) != 1L) {
    stop("Expected one endpoint row for '", measure_name, "' / '",
         estimand_name, "'; found ", nrow(selected), call. = FALSE)
  }
  selected
}


extract_model_term <- function(
    data,
    model_name,
    term_name
) {
  data %>%
    dplyr::filter(
      model == model_name,
      term == term_name
    ) %>%
    dplyr::slice(1)
}


# ---
# Paths
# ---

path_equal_country <- first_existing_path(
  c(
    here::here(
      "outputs",
      "tables",
      "table_europe_equal_country_trends.csv"
    )
  ),
  required = TRUE,
  label = "equal-country Europe-wide trend table"
)


path_population_weighted <- first_existing_path(
  c(
    here::here(
      "outputs",
      "tables",
      "table_europe_population_weighted_trends.csv"
    )
  ),
  required = TRUE,
  label = "population-weighted Europe-wide trend table"
)


path_endpoint_summary <- first_existing_path(
  c(
    here::here(
      "outputs",
      "tables",
      "table_s2_european_burden_estimates_2000_2022.csv"
    )
  ),
  required = TRUE,
  label = "European endpoint summary table"
)


path_region <- first_existing_path(
  c(
    here::here(
      "outputs",
      "tables",
      "table_s3_regional_yll_yld_summary_2000_2022.csv"
    )
  ),
  required = TRUE,
  label = "regional component summary table"
)


path_country <- first_existing_path(
  c(
    here::here(
      "outputs",
      "tables",
      "table_s4_country_component_changes_2000_2022.csv"
    )
  ),
  required = TRUE,
  label = "country component-change table"
)


path_country_patterns <- first_existing_path(
  c(
    here::here(
      "outputs",
      "tables",
      "table_country_component_pattern_counts.csv"
    )
  ),
  required = TRUE,
  label = "country component-pattern count table"
)


path_model_change <- first_existing_path(
  c(
    here::here(
      "outputs",
      "tables",
      "table_s14_longitudinal_model_based_changes.csv"
    )
  ),
  required = TRUE,
  label = "model-based change summary"
)


path_model_fixed <- first_existing_path(
  c(
    here::here(
      "outputs",
      "tables",
      "table_s15_longitudinal_mixed_model_fixed_effects.csv"
    )
  ),
  required = TRUE,
  label = "longitudinal model fixed effects"
)


path_model_diagnostics <- first_existing_path(
  c(
    here::here(
      "outputs",
      "tables",
      "table_s16_longitudinal_model_diagnostics.csv"
    )
  ),
  required = TRUE,
  label = "longitudinal model diagnostics"
)


path_sex <- first_existing_path(
  c(
    here::here(
      "outputs",
      "tables",
      "table_s13_sex_specific_component_summary_2000_2022.csv"
    )
  ),
  required = FALSE,
  label = "sex-specific component summary"
)


path_health_corr <- first_existing_path(
  c(
    here::here(
      "outputs",
      "tables",
      "table_s6_health_expenditure_correlations_2022.csv"
    )
  ),
  required = TRUE,
  label = "PPP health-expenditure correlation table"
)


path_health_regression <- first_existing_path(
  c(
    here::here(
      "outputs",
      "tables",
      "table_s7_health_expenditure_regression_results_2022.csv"
    )
  ),
  required = TRUE,
  label = "PPP health-expenditure regression table"
)


path_health_fit <- first_existing_path(
  c(
    here::here(
      "outputs",
      "tables",
      "table_s8_health_expenditure_model_fit.csv"
    )
  ),
  required = TRUE,
  label = "health-expenditure model-fit table"
)


path_health_leave_one_out <- first_existing_path(
  c(
    here::here(
      "outputs",
      "tables",
      "table_s10_health_expenditure_leave_one_country_out.csv"
    )
  ),
  required = FALSE,
  label = "health-expenditure leave-one-country-out table"
)


path_nominal_sensitivity <- first_existing_path(
  c(
    here::here(
      "outputs",
      "tables",
      "table_s11_nominal_health_expenditure_sensitivity.csv"
    )
  ),
  required = FALSE,
  label = "nominal health-expenditure sensitivity table"
)


path_gdp_sensitivity <- first_existing_path(
  c(
    here::here(
      "outputs",
      "tables",
      "table_s12_gdp_per_capita_ppp_sensitivity.csv"
    )
  ),
  required = FALSE,
  label = "GDP PPP sensitivity table"
)


path_external <- first_existing_path(
  c(
    here::here(
      "outputs",
      "tables",
      "table_s17_cross_source_comparison_statistics.csv"
    )
  ),
  required = TRUE,
  label = "external-source comparison table"
)


path_comparator <- first_existing_path(
  c(
    here::here(
      "outputs",
      "tables",
      "table_s5_comparator_disease_burden_summary_2000_2022.csv"
    )
  ),
  required = FALSE,
  label = "comparator disease summary"
)


path_leave_one_out <- first_existing_path(
  c(
    here::here(
      "outputs",
      "tables",
      "table_leave_one_country_out_component_sensitivity.csv"
    )
  ),
  required = FALSE,
  label = "leave-one-country-out component sensitivity"
)


path_estimand_sensitivity <- first_existing_path(
  c(
    here::here(
      "outputs",
      "tables",
      "table_estimand_sensitivity_trajectories.csv"
    )
  ),
  required = FALSE,
  label = "estimand sensitivity trajectories"
)


path_dispersion <- first_existing_path(
  c(
    here::here(
      "outputs",
      "tables",
      "table_between_country_dispersion.csv"
    )
  ),
  required = FALSE,
  label = "between-country dispersion table"
)


path_source_availability <- first_existing_path(
  c(
    here::here(
      "outputs",
      "tables",
      "table_s1_country_inclusion_source_availability.csv"
    )
  ),
  required = FALSE,
  label = "source availability table"
)


# ---
# Load data
# ---

europe_equal_country <- read_required_csv(
  path_equal_country,
  "equal-country Europe-wide trend table"
)


europe_population_weighted <- read_required_csv(
  path_population_weighted,
  "population-weighted Europe-wide trend table"
)


endpoint_summary <- read_required_csv(
  path_endpoint_summary,
  "European endpoint summary table"
)


region_summary <- read_required_csv(
  path_region,
  "regional component summary table"
)


country_change <- read_required_csv(
  path_country,
  "country component-change table"
)


country_pattern_counts <- read_required_csv(
  path_country_patterns,
  "country component-pattern count table"
)


model_change <- read_required_csv(
  path_model_change,
  "model-based change summary"
)


model_fixed <- read_required_csv(
  path_model_fixed,
  "longitudinal model fixed effects"
)


model_diagnostics <- read_required_csv(
  path_model_diagnostics,
  "longitudinal model diagnostics"
)


sex_summary <- read_optional_csv(
  path_sex
)


health_corr <- read_required_csv(
  path_health_corr,
  "PPP health-expenditure correlation table"
)


health_regression <- read_required_csv(
  path_health_regression,
  "PPP health-expenditure regression table"
)


health_fit <- read_required_csv(
  path_health_fit,
  "health-expenditure model-fit table"
)


health_leave_one_out <- read_optional_csv(
  path_health_leave_one_out
)


nominal_sensitivity <- read_optional_csv(
  path_nominal_sensitivity
)


gdp_sensitivity <- read_optional_csv(
  path_gdp_sensitivity
)


external_comparison <- read_required_csv(
  path_external,
  "external-source comparison table"
)


comparator_summary <- read_optional_csv(
  path_comparator
)


leave_one_out <- read_optional_csv(
  path_leave_one_out
)


estimand_sensitivity <- read_optional_csv(
  path_estimand_sensitivity
)


dispersion <- read_optional_csv(
  path_dispersion
)


source_availability <- read_optional_csv(
  path_source_availability
)


# ---
# Core endpoint rows
# ---

equal_yll <- extract_endpoint_row(
  endpoint_summary,
  "Age-standardised YLL rate",
  "Equal-country mean"
)


equal_yld <- extract_endpoint_row(
  endpoint_summary,
  "Age-standardised YLD rate",
  "Equal-country mean"
)


equal_yld_share <- extract_endpoint_row(
  endpoint_summary,
  "Mean country-level YLD share of DALYs",
  "Equal-country mean"
)


equal_ratio <- extract_endpoint_row(
  endpoint_summary,
  "Mean country-level YLL:YLD ratio",
  "Equal-country mean"
)


equal_incidence <- extract_endpoint_row(
  endpoint_summary,
  "Age-standardised incidence rate",
  "Equal-country mean"
)


equal_prevalence <- extract_endpoint_row(
  endpoint_summary,
  "Age-standardised prevalence rate",
  "Equal-country mean"
)


equal_mortality <- extract_endpoint_row(
  endpoint_summary,
  "Age-standardised mortality rate",
  "Equal-country mean"
)


equal_dalys <- extract_endpoint_row(
  endpoint_summary,
  "Age-standardised DALY rate",
  "Equal-country mean"
)


weighted_yll <- extract_endpoint_row(
  endpoint_summary,
  "Age-standardised YLL rate",
  "Population-weighted"
)


weighted_yld <- extract_endpoint_row(
  endpoint_summary,
  "Age-standardised YLD rate",
  "Population-weighted"
)


weighted_yld_share <- extract_endpoint_row(
  endpoint_summary,
  "Aggregate YLD share of DALYs",
  "Population-weighted"
)


weighted_ratio <- extract_endpoint_row(
  endpoint_summary,
  "Ratio of population-weighted mean country rates",
  "Population-weighted"
)


# ---
# Regional rows
# ---

eastern_row <- region_summary %>%
  dplyr::filter(
    region == "Eastern Europe"
  ) %>%
  dplyr::slice(1)


northern_row <- region_summary %>%
  dplyr::filter(
    region == "Northern Europe"
  ) %>%
  dplyr::slice(1)


southern_row <- region_summary %>%
  dplyr::filter(
    region == "Southern Europe"
  ) %>%
  dplyr::slice(1)


western_row <- region_summary %>%
  dplyr::filter(
    region == "Western Europe"
  ) %>%
  dplyr::slice(1)


east_west_ratio_gap_2000 <-
  pull_first(
    eastern_row,
    "mean_country_yll_yld_ratio_2000"
  ) -
  pull_first(
    western_row,
    "mean_country_yll_yld_ratio_2000"
  )


east_west_ratio_gap_2022 <-
  pull_first(
    eastern_row,
    "mean_country_yll_yld_ratio_2022"
  ) -
  pull_first(
    western_row,
    "mean_country_yll_yld_ratio_2022"
  )


east_west_yll_gap_2022 <-
  pull_first(
    eastern_row,
    "yll_rate_2022"
  ) -
  pull_first(
    western_row,
    "yll_rate_2022"
  )


east_west_yld_gap_2022 <-
  pull_first(
    eastern_row,
    "yld_rate_2022"
  ) -
  pull_first(
    western_row,
    "yld_rate_2022"
  )


# ---
# Country component patterns
# ---

pattern_yll_down_yld_up <- pull_matching_value(
  country_pattern_counts,
  list(
    component_pattern =
      "YLL decreased; YLD increased"
  ),
  "n_countries",
  default = 0
)


pattern_both_down <- pull_matching_value(
  country_pattern_counts,
  list(
    component_pattern =
      "YLL and YLD decreased"
  ),
  "n_countries",
  default = 0
)


pattern_both_up <- pull_matching_value(
  country_pattern_counts,
  list(
    component_pattern =
      "YLL and YLD increased"
  ),
  "n_countries",
  default = 0
)


pattern_yll_up_yld_down <- pull_matching_value(
  country_pattern_counts,
  list(
    component_pattern =
      "YLL increased; YLD decreased or remained stable"
  ),
  "n_countries",
  default = 0
)


largest_yll_declines <- country_change %>%
  dplyr::arrange(
    yll_percent_change
  ) %>%
  dplyr::slice_head(
    n = 3
  )


largest_yll_increases <- country_change %>%
  dplyr::arrange(
    dplyr::desc(
      yll_percent_change
    )
  ) %>%
  dplyr::slice_head(
    n = 3
  )


largest_yld_increases <- country_change %>%
  dplyr::arrange(
    dplyr::desc(
      yld_percent_change
    )
  ) %>%
  dplyr::slice_head(
    n = 3
  )


largest_yld_declines <- country_change %>%
  dplyr::arrange(
    yld_percent_change
  ) %>%
  dplyr::slice_head(
    n = 3
  )


# ---
# Model-based values
# ---

yll_model_changes <- model_change %>%
  dplyr::filter(
    outcome == "YLL rate"
  )


yld_model_changes <- model_change %>%
  dplyr::filter(
    outcome == "YLD rate"
  )


ratio_model_changes <- model_change %>%
  dplyr::filter(
    outcome == "YLL:YLD ratio"
  )


model_ar1_yll <- pull_matching_value(
  model_diagnostics,
  list(
    model =
      "Spline model: log YLL rate"
  ),
  "ar1"
)


model_ar1_yld <- pull_matching_value(
  model_diagnostics,
  list(
    model =
      "Spline model: log YLD rate"
  ),
  "ar1"
)


model_ar1_ratio <- pull_matching_value(
  model_diagnostics,
  list(
    model =
      "Spline model: log YLL:YLD ratio"
  ),
  "ar1"
)


# ---
# Health-expenditure values
# ---

health_exp_pearson <- pull_first(
  health_corr,
  "pearson_r"
)


health_exp_spearman <- pull_first(
  health_corr,
  "spearman_rho"
)


health_exp_n <- pull_first(
  health_corr,
  "n_countries"
)


health_unadjusted_term <- health_regression %>%
  dplyr::filter(
    model ==
      "Unadjusted ratio model",
    term ==
      "log_health_exp_pc_ppp"
  ) %>%
  dplyr::slice(1)


health_adjusted_term <- health_regression %>%
  dplyr::filter(
    model ==
      "Region-adjusted ratio model",
    term ==
      "log_health_exp_pc_ppp"
  ) %>%
  dplyr::slice(1)


health_log_outcome_term <- health_regression %>%
  dplyr::filter(
    model ==
      "Region-adjusted log-ratio model",
    term ==
      "log_health_exp_pc_ppp"
  ) %>%
  dplyr::slice(1)


health_adjusted_r_squared <- pull_matching_value(
  health_fit,
  list(
    model =
      "Region-adjusted ratio model"
  ),
  "adjusted_r_squared"
)


health_leave_one_out_min <- if (
  !is.null(health_leave_one_out) &&
  nrow(health_leave_one_out) > 0
) {
  min(
    health_leave_one_out$estimate,
    na.rm = TRUE
  )
} else {
  NA_real_
}


health_leave_one_out_max <- if (
  !is.null(health_leave_one_out) &&
  nrow(health_leave_one_out) > 0
) {
  max(
    health_leave_one_out$estimate,
    na.rm = TRUE
  )
} else {
  NA_real_
}


nominal_term <- if (
  !is.null(nominal_sensitivity)
) {
  nominal_sensitivity %>%
    dplyr::filter(
      term ==
        "log_health_exp_pc_nominal_sensitivity"
    ) %>%
    dplyr::slice(1)
} else {
  tibble::tibble()
}


gdp_term <- if (
  !is.null(gdp_sensitivity)
) {
  gdp_sensitivity %>%
    dplyr::filter(
      term ==
        "log_gdp_pc_ppp"
    ) %>%
    dplyr::slice(1)
} else {
  tibble::tibble()
}


# ---
# External-source values
# ---

external_incidence <- external_comparison %>%
  dplyr::filter(
    metric == "Incidence"
  ) %>%
  dplyr::slice(1)


external_mortality <- external_comparison %>%
  dplyr::filter(
    metric == "Mortality"
  ) %>%
  dplyr::slice(1)


external_prevalence <- external_comparison %>%
  dplyr::filter(
    metric == "Prevalence"
  ) %>%
  dplyr::slice(1)


# ---
# Comparator values
# ---

get_comparator_value <- function(
    cause_name,
    column
) {
  if (
    is.null(comparator_summary) ||
    !column %in% names(comparator_summary)
  ) {
    return(NA_real_)
  }
  
  comparator_summary %>%
    dplyr::filter(
      cause == cause_name
    ) %>%
    dplyr::pull(
      .data[[column]]
    ) %>%
    dplyr::first(
      default = NA_real_
    )
}


pancreatic_ratio_2022 <- get_comparator_value(
  "Pancreatic cancer",
  "yll_yld_ratio_2022"
)


pancreatic_yld_share_2022 <- get_comparator_value(
  "Pancreatic cancer",
  "yld_share_dalys_2022"
)


pancreatic_yll_pct <- get_comparator_value(
  "Pancreatic cancer",
  "yll_percent_change"
)


pancreatic_yld_pct <- get_comparator_value(
  "Pancreatic cancer",
  "yld_percent_change"
)


cml_ratio_2022 <- get_comparator_value(
  "Chronic myeloid leukaemia",
  "yll_yld_ratio_2022"
)


if (is.na(cml_ratio_2022)) {
  cml_ratio_2022 <- get_comparator_value(
    "Chronic myeloid leukemia",
    "yll_yld_ratio_2022"
  )
}


cml_yld_share_2022 <- get_comparator_value(
  "Chronic myeloid leukaemia",
  "yld_share_dalys_2022"
)


if (is.na(cml_yld_share_2022)) {
  cml_yld_share_2022 <- get_comparator_value(
    "Chronic myeloid leukemia",
    "yld_share_dalys_2022"
  )
}


cml_yll_pct <- get_comparator_value(
  "Chronic myeloid leukaemia",
  "yll_percent_change"
)


if (is.na(cml_yll_pct)) {
  cml_yll_pct <- get_comparator_value(
    "Chronic myeloid leukemia",
    "yll_percent_change"
  )
}


cml_yld_pct <- get_comparator_value(
  "Chronic myeloid leukaemia",
  "yld_percent_change"
)


if (is.na(cml_yld_pct)) {
  cml_yld_pct <- get_comparator_value(
    "Chronic myeloid leukemia",
    "yld_percent_change"
  )
}


# ---
# Leave-one-country-out values
# ---

loo_yll_min <- if (
  !is.null(leave_one_out) &&
  nrow(leave_one_out) > 0
) {
  min(
    leave_one_out$yll_percent_change,
    na.rm = TRUE
  )
} else {
  NA_real_
}


loo_yll_max <- if (
  !is.null(leave_one_out) &&
  nrow(leave_one_out) > 0
) {
  max(
    leave_one_out$yll_percent_change,
    na.rm = TRUE
  )
} else {
  NA_real_
}


loo_yld_min <- if (
  !is.null(leave_one_out) &&
  nrow(leave_one_out) > 0
) {
  min(
    leave_one_out$yld_percent_change,
    na.rm = TRUE
  )
} else {
  NA_real_
}


loo_yld_max <- if (
  !is.null(leave_one_out) &&
  nrow(leave_one_out) > 0
) {
  max(
    leave_one_out$yld_percent_change,
    na.rm = TRUE
  )
} else {
  NA_real_
}


loo_ratio_min <- if (
  !is.null(leave_one_out) &&
  nrow(leave_one_out) > 0
) {
  min(
    leave_one_out$ratio_percent_change,
    na.rm = TRUE
  )
} else {
  NA_real_
}


loo_ratio_max <- if (
  !is.null(leave_one_out) &&
  nrow(leave_one_out) > 0
) {
  max(
    leave_one_out$ratio_percent_change,
    na.rm = TRUE
  )
} else {
  NA_real_
}


# ---
# Build claim-level key-number table
# ---

key_numbers_tidy <- dplyr::bind_rows(
  add_key(
    "EU_COUNTRIES_2022",
    "Study coverage",
    "Countries in the 2022 equal-country analysis",
    pull_first(
      europe_equal_country %>%
        dplyr::filter(
          year == 2022
        ),
      "n_countries"
    ),
    "countries",
    "Equal-country",
    "Both-sex GBD estimates",
    basename(path_equal_country),
    "Number of countries contributing to the 2022 equal-country estimate"
  ),
  
  add_key(
    "EU_YLL_2000",
    "Europe overall",
    "Age-standardised YLL rate in 2000",
    pull_first(
      equal_yll,
      "value_2000"
    ),
    "per 100,000",
    "Equal-country mean",
    "Both-sex GBD estimates",
    basename(path_endpoint_summary),
    "Co-primary fatal burden component"
  ),
  
  add_key(
    "EU_YLL_2022",
    "Europe overall",
    "Age-standardised YLL rate in 2022",
    pull_first(
      equal_yll,
      "value_2022"
    ),
    "per 100,000",
    "Equal-country mean",
    "Both-sex GBD estimates",
    basename(path_endpoint_summary),
    "Co-primary fatal burden component"
  ),
  
  add_key(
    "EU_YLL_REL_CHANGE",
    "Europe overall",
    "Relative change in age-standardised YLL rate, 2000-2022",
    pull_first(
      equal_yll,
      "percent_change"
    ),
    "%",
    "Equal-country mean",
    "Both-sex GBD estimates",
    basename(path_endpoint_summary),
    "Negative values indicate declining fatal burden"
  ),
  
  add_key(
    "EU_YLD_2000",
    "Europe overall",
    "Age-standardised YLD rate in 2000",
    pull_first(
      equal_yld,
      "value_2000"
    ),
    "per 100,000",
    "Equal-country mean",
    "Both-sex GBD estimates",
    basename(path_endpoint_summary),
    "Co-primary non-fatal burden component"
  ),
  
  add_key(
    "EU_YLD_2022",
    "Europe overall",
    "Age-standardised YLD rate in 2022",
    pull_first(
      equal_yld,
      "value_2022"
    ),
    "per 100,000",
    "Equal-country mean",
    "Both-sex GBD estimates",
    basename(path_endpoint_summary),
    "Co-primary non-fatal burden component"
  ),
  
  add_key(
    "EU_YLD_REL_CHANGE",
    "Europe overall",
    "Relative change in age-standardised YLD rate, 2000-2022",
    pull_first(
      equal_yld,
      "percent_change"
    ),
    "%",
    "Equal-country mean",
    "Both-sex GBD estimates",
    basename(path_endpoint_summary),
    "Positive values indicate increasing modelled non-fatal burden"
  ),
  
  add_key(
    "EU_YLD_SHARE_2000",
    "Europe overall",
    "Mean country-level YLD share of DALYs in 2000",
    pull_first(
      equal_yld_share,
      "value_2000"
    ),
    "proportion",
    "Equal-country mean",
    "Both-sex GBD estimates",
    basename(path_endpoint_summary),
    "Key secondary burden-composition measure"
  ),
  
  add_key(
    "EU_YLD_SHARE_2022",
    "Europe overall",
    "Mean country-level YLD share of DALYs in 2022",
    pull_first(
      equal_yld_share,
      "value_2022"
    ),
    "proportion",
    "Equal-country mean",
    "Both-sex GBD estimates",
    basename(path_endpoint_summary),
    "Key secondary burden-composition measure"
  ),
  
  add_key(
    "EU_RATIO_2000",
    "Europe overall",
    "Mean country-level YLL:YLD ratio in 2000",
    pull_first(
      equal_ratio,
      "value_2000"
    ),
    "ratio",
    "Equal-country mean",
    "Both-sex GBD estimates",
    basename(path_endpoint_summary),
    "Secondary summary of fatal-to-non-fatal burden composition"
  ),
  
  add_key(
    "EU_RATIO_2022",
    "Europe overall",
    "Mean country-level YLL:YLD ratio in 2022",
    pull_first(
      equal_ratio,
      "value_2022"
    ),
    "ratio",
    "Equal-country mean",
    "Both-sex GBD estimates",
    basename(path_endpoint_summary),
    "Secondary summary of fatal-to-non-fatal burden composition"
  ),
  
  add_key(
    "EU_RATIO_REL_CHANGE",
    "Europe overall",
    "Relative change in mean country-level YLL:YLD ratio, 2000-2022",
    pull_first(
      equal_ratio,
      "percent_change"
    ),
    "%",
    "Equal-country mean",
    "Both-sex GBD estimates",
    basename(path_endpoint_summary),
    "Negative values indicate a less mortality-dominant burden composition"
  ),
  
  add_key(
    "EU_PREVALENCE_REL_CHANGE",
    "Europe overall",
    "Relative change in age-standardised prevalence rate, 2000-2022",
    pull_first(
      equal_prevalence,
      "percent_change"
    ),
    "%",
    "Equal-country mean",
    "Both-sex GBD estimates",
    basename(path_endpoint_summary),
    "Contextual epidemiological measure"
  ),
  
  add_key(
    "EU_MORTALITY_REL_CHANGE",
    "Europe overall",
    "Relative change in age-standardised mortality rate, 2000-2022",
    pull_first(
      equal_mortality,
      "percent_change"
    ),
    "%",
    "Equal-country mean",
    "Both-sex GBD estimates",
    basename(path_endpoint_summary),
    "Contextual epidemiological measure"
  ),
  
  add_key(
    "EU_WEIGHTED_YLL_REL_CHANGE",
    "Estimand sensitivity",
    "Population-weighted relative change in YLL rate, 2000-2022",
    pull_first(
      weighted_yll,
      "percent_change"
    ),
    "%",
    "Population-weighted",
    "Both-sex GBD estimates with World Bank population weights",
    basename(path_endpoint_summary),
    "Sensitivity to the equal-country estimand"
  ),
  
  add_key(
    "EU_WEIGHTED_YLD_REL_CHANGE",
    "Estimand sensitivity",
    "Population-weighted relative change in YLD rate, 2000-2022",
    pull_first(
      weighted_yld,
      "percent_change"
    ),
    "%",
    "Population-weighted",
    "Both-sex GBD estimates with World Bank population weights",
    basename(path_endpoint_summary),
    "Sensitivity to the equal-country estimand"
  ),
  
  add_key(
    "EU_WEIGHTED_RATIO_2022",
    "Estimand sensitivity",
    "Ratio of population-weighted mean country YLL and YLD rates in 2022",
    pull_first(
      weighted_ratio,
      "value_2022"
    ),
    "ratio",
    "Population-weighted",
    "Both-sex GBD estimates with World Bank population weights",
    basename(path_endpoint_summary),
    "Population-level sensitivity estimate"
  ),
  
  add_key(
    "EAST_RATIO_2022",
    "Regional patterns",
    "Eastern Europe mean country-level YLL:YLD ratio in 2022",
    pull_first(
      eastern_row,
      "mean_country_yll_yld_ratio_2022"
    ),
    "ratio",
    "Equal-country regional mean",
    "Both-sex GBD estimates",
    basename(path_region),
    "Regional burden-composition estimate"
  ),
  
  add_key(
    "WEST_RATIO_2022",
    "Regional patterns",
    "Western Europe mean country-level YLL:YLD ratio in 2022",
    pull_first(
      western_row,
      "mean_country_yll_yld_ratio_2022"
    ),
    "ratio",
    "Equal-country regional mean",
    "Both-sex GBD estimates",
    basename(path_region),
    "Regional burden-composition estimate"
  ),
  
  add_key(
    "EAST_WEST_RATIO_GAP_2000",
    "Regional patterns",
    "East-West YLL:YLD ratio gap in 2000",
    east_west_ratio_gap_2000,
    "ratio points",
    "Difference between equal-country regional means",
    "Both-sex GBD estimates",
    basename(path_region),
    "Eastern Europe minus Western Europe"
  ),
  
  add_key(
    "EAST_WEST_RATIO_GAP_2022",
    "Regional patterns",
    "East-West YLL:YLD ratio gap in 2022",
    east_west_ratio_gap_2022,
    "ratio points",
    "Difference between equal-country regional means",
    "Both-sex GBD estimates",
    basename(path_region),
    "Eastern Europe minus Western Europe"
  ),
  
  add_key(
    "EAST_WEST_YLL_GAP_2022",
    "Regional patterns",
    "East-West YLL-rate gap in 2022",
    east_west_yll_gap_2022,
    "per 100,000",
    "Difference between equal-country regional means",
    "Both-sex GBD estimates",
    basename(path_region),
    "Eastern Europe minus Western Europe"
  ),
  
  add_key(
    "EAST_WEST_YLD_GAP_2022",
    "Regional patterns",
    "East-West YLD-rate gap in 2022",
    east_west_yld_gap_2022,
    "per 100,000",
    "Difference between equal-country regional means",
    "Both-sex GBD estimates",
    basename(path_region),
    "Eastern Europe minus Western Europe"
  ),
  
  add_key(
    "PATTERN_YLL_DOWN_YLD_UP",
    "Country patterns",
    "Countries with decreasing YLL and increasing YLD",
    pattern_yll_down_yld_up,
    "countries",
    "Country-level component classification",
    "Both-sex GBD estimates",
    basename(path_country_patterns),
    "Main component pattern of interest"
  ),
  
  add_key(
    "PATTERN_BOTH_DOWN",
    "Country patterns",
    "Countries with decreasing YLL and decreasing YLD",
    pattern_both_down,
    "countries",
    "Country-level component classification",
    "Both-sex GBD estimates",
    basename(path_country_patterns),
    "Both burden components declined"
  ),
  
  add_key(
    "PATTERN_BOTH_UP",
    "Country patterns",
    "Countries with increasing YLL and increasing YLD",
    pattern_both_up,
    "countries",
    "Country-level component classification",
    "Both-sex GBD estimates",
    basename(path_country_patterns),
    "Both burden components increased"
  ),
  
  add_key(
    "HEALTH_EXP_PEARSON",
    "Health expenditure",
    "Pearson correlation between log PPP health expenditure and YLL:YLD ratio, 2022",
    health_exp_pearson,
    "correlation coefficient",
    "Cross-sectional ecological analysis",
    "Countries with observed 2022 PPP health expenditure",
    basename(path_health_corr),
    "Unadjusted linear association"
  ),
  
  add_key(
    "HEALTH_EXP_SPEARMAN",
    "Health expenditure",
    "Spearman correlation between PPP health expenditure and YLL:YLD ratio, 2022",
    health_exp_spearman,
    "rank correlation coefficient",
    "Cross-sectional ecological analysis",
    "Countries with observed 2022 PPP health expenditure",
    basename(path_health_corr),
    "Unadjusted rank association"
  ),
  
  add_key(
    "HEALTH_EXP_N",
    "Health expenditure",
    "Countries in the primary 2022 PPP health-expenditure analysis",
    health_exp_n,
    "countries",
    "Cross-sectional ecological analysis",
    "Countries with observed 2022 PPP health expenditure",
    basename(path_health_corr),
    "Analysis denominator"
  ),
  
  add_key(
    "HEALTH_EXP_UNADJ_BETA",
    "Health expenditure",
    "Unadjusted coefficient for log PPP health expenditure",
    pull_first(
      health_unadjusted_term,
      "estimate"
    ),
    "ratio points per one-unit increase in natural log expenditure",
    "Robust linear regression",
    "Countries with observed 2022 PPP health expenditure",
    basename(path_health_regression),
    "Unadjusted ecological association"
  ),
  
  add_key(
    "HEALTH_EXP_ADJ_BETA",
    "Health expenditure",
    "Region-adjusted coefficient for log PPP health expenditure",
    pull_first(
      health_adjusted_term,
      "estimate"
    ),
    "ratio points per one-unit increase in natural log expenditure",
    "Region-adjusted robust linear regression",
    "Countries with observed 2022 PPP health expenditure",
    basename(path_health_regression),
    "Primary adjusted ecological association"
  ),
  
  add_key(
    "HEALTH_EXP_ADJ_CI_LOW",
    "Health expenditure",
    "Region-adjusted coefficient 95% CI lower bound",
    pull_first(
      health_adjusted_term,
      "conf_low"
    ),
    "ratio points",
    "Region-adjusted robust linear regression",
    "Countries with observed 2022 PPP health expenditure",
    basename(path_health_regression),
    "Lower confidence bound"
  ),
  
  add_key(
    "HEALTH_EXP_ADJ_CI_HIGH",
    "Health expenditure",
    "Region-adjusted coefficient 95% CI upper bound",
    pull_first(
      health_adjusted_term,
      "conf_high"
    ),
    "ratio points",
    "Region-adjusted robust linear regression",
    "Countries with observed 2022 PPP health expenditure",
    basename(path_health_regression),
    "Upper confidence bound"
  ),
  
  add_key(
    "HEALTH_EXP_ADJ_R2",
    "Health expenditure",
    "Adjusted R-squared of region-adjusted ratio model",
    health_adjusted_r_squared,
    "proportion",
    "Region-adjusted robust linear regression",
    "Countries with observed 2022 PPP health expenditure",
    basename(path_health_fit),
    "Model explanatory fit"
  ),
  
  add_key(
    "HEALTH_EXP_LOO_MIN",
    "Health expenditure",
    "Minimum leave-one-country-out expenditure coefficient",
    health_leave_one_out_min,
    "ratio points per log expenditure unit",
    "Region-adjusted leave-one-country-out analysis",
    "Countries with observed 2022 PPP health expenditure",
    basename(path_health_leave_one_out),
    "Influence sensitivity"
  ),
  
  add_key(
    "HEALTH_EXP_LOO_MAX",
    "Health expenditure",
    "Maximum leave-one-country-out expenditure coefficient",
    health_leave_one_out_max,
    "ratio points per log expenditure unit",
    "Region-adjusted leave-one-country-out analysis",
    "Countries with observed 2022 PPP health expenditure",
    basename(path_health_leave_one_out),
    "Influence sensitivity"
  ),
  
  add_key(
    "EXTERNAL_INC_PEARSON",
    "Cross-source comparisons",
    "GBD versus GLOBOCAN incidence Pearson correlation",
    pull_first(
      external_incidence,
      "pearson_r"
    ),
    "correlation coefficient",
    "Cross-source comparison",
    "Countries with paired 2022 incidence estimates",
    basename(path_external),
    "Correlation does not imply numerical agreement"
  ),
  
  add_key(
    "EXTERNAL_INC_SPEARMAN",
    "Cross-source comparisons",
    "GBD versus GLOBOCAN incidence Spearman correlation",
    pull_first(
      external_incidence,
      "spearman_rho"
    ),
    "rank correlation coefficient",
    "Cross-source comparison",
    "Countries with paired 2022 incidence estimates",
    basename(path_external),
    "Country-ranking comparison"
  ),
  
  add_key(
    "EXTERNAL_MORT_PEARSON",
    "Cross-source comparisons",
    "GBD versus GLOBOCAN mortality Pearson correlation",
    pull_first(
      external_mortality,
      "pearson_r"
    ),
    "correlation coefficient",
    "Cross-source comparison",
    "Countries with paired 2022 mortality estimates",
    basename(path_external),
    "Correlation does not imply numerical agreement"
  ),
  
  add_key(
    "EXTERNAL_PREV_PEARSON",
    "Cross-source comparisons",
    "GBD versus ECIS prevalence Pearson correlation",
    pull_first(
      external_prevalence,
      "pearson_r"
    ),
    "correlation coefficient",
    "Cross-source comparison",
    "Countries with paired 2020 prevalence estimates",
    basename(path_external),
    "Correlation does not imply numerical agreement"
  ),
  
  add_key(
    "LOO_YLL_MIN",
    "Leave-one-country-out sensitivity",
    "Minimum YLL relative change after excluding one country",
    loo_yll_min,
    "%",
    "Equal-country leave-one-country-out",
    "Both-sex GBD estimates",
    basename(path_leave_one_out),
    "Most negative component estimate"
  ),
  
  add_key(
    "LOO_YLL_MAX",
    "Leave-one-country-out sensitivity",
    "Maximum YLL relative change after excluding one country",
    loo_yll_max,
    "%",
    "Equal-country leave-one-country-out",
    "Both-sex GBD estimates",
    basename(path_leave_one_out),
    "Least negative or highest component estimate"
  ),
  
  add_key(
    "LOO_YLD_MIN",
    "Leave-one-country-out sensitivity",
    "Minimum YLD relative change after excluding one country",
    loo_yld_min,
    "%",
    "Equal-country leave-one-country-out",
    "Both-sex GBD estimates",
    basename(path_leave_one_out),
    "Lowest component estimate"
  ),
  
  add_key(
    "LOO_YLD_MAX",
    "Leave-one-country-out sensitivity",
    "Maximum YLD relative change after excluding one country",
    loo_yld_max,
    "%",
    "Equal-country leave-one-country-out",
    "Both-sex GBD estimates",
    basename(path_leave_one_out),
    "Highest component estimate"
  ),
  
  add_key(
    "LOO_RATIO_MIN",
    "Leave-one-country-out sensitivity",
    "Minimum YLL:YLD ratio relative change after excluding one country",
    loo_ratio_min,
    "%",
    "Equal-country leave-one-country-out",
    "Both-sex GBD estimates",
    basename(path_leave_one_out),
    "Most negative ratio estimate"
  ),
  
  add_key(
    "LOO_RATIO_MAX",
    "Leave-one-country-out sensitivity",
    "Maximum YLL:YLD ratio relative change after excluding one country",
    loo_ratio_max,
    "%",
    "Equal-country leave-one-country-out",
    "Both-sex GBD estimates",
    basename(path_leave_one_out),
    "Least negative or highest ratio estimate"
  )
)


# ---
# Add model-based regional changes
# ---

require_columns(model_change, c("covariance_review_required", "inference_status"),
                "model change table")
model_key_rows <- model_change %>%
  dplyr::mutate(
    claim_id = paste0(
      "MODEL_",
      stringr::str_to_upper(
        stringr::str_replace_all(
          outcome,
          "[^A-Za-z0-9]+",
          "_"
        )
      ),
      "_",
      stringr::str_to_upper(
        stringr::str_replace_all(
          region,
          "[^A-Za-z0-9]+",
          "_"
        )
      ),
      "_",
      stringr::str_to_upper(
        sex
      )
    ),
    
    section = "Model-based trends",
    
    metric = paste(
      outcome,
      region,
      sex,
      "predicted relative change, 2000-2022"
    ),
    
    value = percent_change,
    
    unit = "%",
    
    estimand =
      "Log-scale linear mixed-effects spline model with AR(1) residual correlation",
    
    analysis_population =
      "Sex-specific annual GBD estimates",
    
    source_table =
      basename(path_model_change),
    
    interpretation = paste0("Model-based proportional change between 2000 and 2022. ",
      inference_status, ". The sex term imposes a common proportional time trend. ",
      "Intervals are conditional on GBD point estimates")
  ) %>%
  dplyr::select(
    claim_id,
    section,
    metric,
    value,
    unit,
    estimand,
    analysis_population,
    source_table,
    interpretation
  )


key_numbers_tidy <- dplyr::bind_rows(
  key_numbers_tidy,
  model_key_rows
)


# ---
# Add sex-specific values
# ---

if (
  !is.null(sex_summary) &&
  nrow(sex_summary) > 0
) {
  sex_key_rows <- sex_summary %>%
    dplyr::transmute(
      claim_id = paste0(
        "SEX_",
        stringr::str_to_upper(sex),
        "_YLL_CHANGE"
      ),
      
      section = "Sex-specific patterns",
      
      metric = paste(
        sex,
        "relative change in YLL rate, 2000-2022"
      ),
      
      value = yll_percent_change,
      
      unit = "%",
      
      estimand = "Equal-country sex-specific mean",
      
      analysis_population =
        "Sex-specific GBD estimates",
      
      source_table =
        basename(path_sex),
      
      interpretation =
        "Sex-specific fatal burden change"
    ) %>%
    dplyr::bind_rows(
      sex_summary %>%
        dplyr::transmute(
          claim_id = paste0(
            "SEX_",
            stringr::str_to_upper(sex),
            "_YLD_CHANGE"
          ),
          
          section =
            "Sex-specific patterns",
          
          metric = paste(
            sex,
            "relative change in YLD rate, 2000-2022"
          ),
          
          value =
            yld_percent_change,
          
          unit = "%",
          
          estimand =
            "Equal-country sex-specific mean",
          
          analysis_population =
            "Sex-specific GBD estimates",
          
          source_table =
            basename(path_sex),
          
          interpretation =
            "Sex-specific non-fatal burden change"
        )
    )
  
  key_numbers_tidy <- dplyr::bind_rows(
    key_numbers_tidy,
    sex_key_rows
  )
}


# ---
# Add comparator context
# ---

if (
  !is.null(comparator_summary) &&
  nrow(comparator_summary) > 0
) {
  comparator_key_rows <- comparator_summary %>%
    dplyr::transmute(
      claim_id = paste0(
        "COMPARATOR_",
        stringr::str_to_upper(
          stringr::str_replace_all(
            cause,
            "[^A-Za-z0-9]+",
            "_"
          )
        ),
        "_RATIO_2022"
      ),
      
      section =
        "Comparator disease context",
      
      metric = paste(
        cause,
        "YLL:YLD ratio in 2022"
      ),
      
      value =
        yll_yld_ratio_2022,
      
      unit = "ratio",
      
      estimand =
        "Equal-country disease-context comparison",
      
      analysis_population =
        "Both-sex age-standardised GBD estimates",
      
      source_table =
        basename(path_comparator),
      
      interpretation =
        "Descriptive disease-context comparison; not validation"
    ) %>%
    dplyr::bind_rows(
      comparator_summary %>%
        dplyr::transmute(
          claim_id = paste0(
            "COMPARATOR_",
            stringr::str_to_upper(
              stringr::str_replace_all(
                cause,
                "[^A-Za-z0-9]+",
                "_"
              )
            ),
            "_YLD_SHARE_2022"
          ),
          
          section =
            "Comparator disease context",
          
          metric = paste(
            cause,
            "YLD share of DALYs in 2022"
          ),
          
          value =
            yld_share_dalys_2022,
          
          unit =
            "proportion",
          
          estimand =
            "Equal-country disease-context comparison",
          
          analysis_population =
            "Both-sex age-standardised GBD estimates",
          
          source_table =
            basename(path_comparator),
          
          interpretation =
            "Descriptive disease-context comparison; not validation"
        )
    )
  
  key_numbers_tidy <- dplyr::bind_rows(
    key_numbers_tidy,
    comparator_key_rows
  )
}


# ---
# Add country extremes
# ---

country_extreme_rows <- dplyr::bind_rows(
  largest_yll_declines %>%
    dplyr::transmute(
      claim_id = paste0(
        "COUNTRY_YLL_DECLINE_",
        dplyr::row_number()
      ),
      
      section = "Country extremes",
      
      metric = paste0(
        "Largest YLL decline: ",
        country,
        " (",
        region,
        ")"
      ),
      
      value =
        yll_percent_change,
      
      unit = "%",
      
      estimand =
        "Country-level endpoint change",
      
      analysis_population =
        "Both-sex GBD estimates",
      
      source_table =
        basename(path_country),
      
      interpretation =
        "Country-level relative change in age-standardised YLL rate"
    ),
  
  largest_yll_increases %>%
    dplyr::transmute(
      claim_id = paste0(
        "COUNTRY_YLL_INCREASE_",
        dplyr::row_number()
      ),
      
      section = "Country extremes",
      
      metric = paste0(
        "Largest YLL increase or smallest decline: ",
        country,
        " (",
        region,
        ")"
      ),
      
      value =
        yll_percent_change,
      
      unit = "%",
      
      estimand =
        "Country-level endpoint change",
      
      analysis_population =
        "Both-sex GBD estimates",
      
      source_table =
        basename(path_country),
      
      interpretation =
        "Country-level relative change in age-standardised YLL rate"
    ),
  
  largest_yld_increases %>%
    dplyr::transmute(
      claim_id = paste0(
        "COUNTRY_YLD_INCREASE_",
        dplyr::row_number()
      ),
      
      section = "Country extremes",
      
      metric = paste0(
        "Largest YLD increase: ",
        country,
        " (",
        region,
        ")"
      ),
      
      value =
        yld_percent_change,
      
      unit = "%",
      
      estimand =
        "Country-level endpoint change",
      
      analysis_population =
        "Both-sex GBD estimates",
      
      source_table =
        basename(path_country),
      
      interpretation =
        "Country-level relative change in age-standardised YLD rate"
    ),
  
  largest_yld_declines %>%
    dplyr::transmute(
      claim_id = paste0(
        "COUNTRY_YLD_DECLINE_",
        dplyr::row_number()
      ),
      
      section = "Country extremes",
      
      metric = paste0(
        "Largest YLD decline or smallest increase: ",
        country,
        " (",
        region,
        ")"
      ),
      
      value =
        yld_percent_change,
      
      unit = "%",
      
      estimand =
        "Country-level endpoint change",
      
      analysis_population =
        "Both-sex GBD estimates",
      
      source_table =
        basename(path_country),
      
      interpretation =
        "Country-level relative change in age-standardised YLD rate"
    )
)


key_numbers_tidy <- dplyr::bind_rows(
  key_numbers_tidy,
  country_extreme_rows
)


# ---
# Remove accidental duplicate claims
# ---

duplicate_claim_ids <- key_numbers_tidy %>%
  dplyr::count(
    claim_id
  ) %>%
  dplyr::filter(
    n > 1
  )

if (nrow(duplicate_claim_ids) > 0) {
  stop(
    "Duplicate claim IDs detected: ",
    paste(
      duplicate_claim_ids$claim_id,
      collapse = ", "
    ),
    call. = FALSE
  )
}


key_numbers_tidy <- key_numbers_tidy %>%
  dplyr::arrange(
    section,
    claim_id
  )


# ---
# Wide manuscript dictionary
# ---

key_numbers_wide <- key_numbers_tidy %>%
  dplyr::select(
    claim_id,
    value
  ) %>%
  tidyr::pivot_wider(
    names_from = claim_id,
    values_from = value
  )


# ---
# Manuscript claim audit
# ---

model_claim_status <- model_key_rows %>%
  dplyr::transmute(claim_id,
    model_status = ifelse(model_change$covariance_review_required,
      model_change$inference_status,
      "Model diagnostics still require author review. Intervals are conditional on GBD point estimates"))

manuscript_claim_audit <- key_numbers_tidy %>%
  dplyr::left_join(model_claim_status, by = "claim_id") %>%
  dplyr::mutate(
    rounded_value_1dp =
      round(
        value,
        1
      ),
    
    rounded_value_2dp =
      round(
        value,
        2
      ),
    
    rounded_value_3dp =
      round(
        value,
        3
      ),
    
    manuscript_status =
      dplyr::coalesce(model_status, "Available for manuscript use after author verification")
  ) %>%
  dplyr::select(
    claim_id,
    section,
    metric,
    value,
    rounded_value_1dp,
    rounded_value_2dp,
    rounded_value_3dp,
    unit,
    estimand,
    analysis_population,
    source_table,
    interpretation,
    manuscript_status
  )


# ---
# Headline manuscript brief
# ---

equal_country_2022 <- europe_equal_country %>%
  dplyr::filter(
    year == 2022
  ) %>%
  dplyr::slice(1)


weighted_2022 <- europe_population_weighted %>%
  dplyr::filter(
    year == 2022
  ) %>%
  dplyr::slice(1)


lines <- c(
  "Headline numbers for manuscript drafting",
  "",
  "Methods note",
  paste0(
    "The co-primary outcomes are age-standardised YLL and YLD rates. ",
    "Europe-wide primary summaries are unweighted equal-country means, ",
    "with population-weighted estimates reported as sensitivity analyses."
  ),
  paste0(
    "YLD share of DALYs is the key secondary composition measure. ",
    "The YLL:YLD ratio is a secondary summary measure and is not interpreted ",
    "as a direct measure of survivorship, quality of life, or treatment effect."
  ),
  paste0(
    "PPP-adjusted health expenditure is the primary economic exposure. ",
    "Cross-source analyses assess correlation and broad consistency, not formal validation."
  ),
  "",
  "Europe overall",
  glue::glue(
    "Across {fmt0(pull_first(equal_country_2022, 'n_countries'))} included countries, ",
    "the equal-country mean age-standardised YLL rate changed from ",
    "{fmt2(pull_first(equal_yll, 'value_2000'))} to ",
    "{fmt2(pull_first(equal_yll, 'value_2022'))} per 100,000 ",
    "({fmt1(pull_first(equal_yll, 'percent_change'))}%)."
  ),
  glue::glue(
    "The equal-country mean age-standardised YLD rate changed from ",
    "{fmt2(pull_first(equal_yld, 'value_2000'))} to ",
    "{fmt2(pull_first(equal_yld, 'value_2022'))} per 100,000 ",
    "({fmt1(pull_first(equal_yld, 'percent_change'))}%)."
  ),
  glue::glue(
    "The mean country-level YLD share of DALYs changed from ",
    "{fmt_percent(pull_first(equal_yld_share, 'value_2000'), 1)} to ",
    "{fmt_percent(pull_first(equal_yld_share, 'value_2022'), 1)}."
  ),
  glue::glue(
    "The mean country-level YLL:YLD ratio changed from ",
    "{fmt2(pull_first(equal_ratio, 'value_2000'))} to ",
    "{fmt2(pull_first(equal_ratio, 'value_2022'))}, ",
    "a relative change of {fmt1(pull_first(equal_ratio, 'percent_change'))}%."
  ),
  glue::glue(
    "In 2022, YLL still accounted for approximately ",
    "{fmt1(100 * (1 - pull_first(equal_yld_share, 'value_2022')))}% ",
    "of DALYs under the equal-country estimand."
  ),
  "",
  "Population-weighted sensitivity",
  glue::glue(
    "The population-weighted YLL rate changed by ",
    "{fmt1(pull_first(weighted_yll, 'percent_change'))}%, ",
    "and the population-weighted YLD rate changed by ",
    "{fmt1(pull_first(weighted_yld, 'percent_change'))}%."
  ),
  glue::glue(
    "The population-weighted aggregate YLL:YLD ratio was ",
    "{fmt2(pull_first(weighted_ratio, 'value_2022'))} in 2022."
  ),
  "",
  "Regional patterns",
  glue::glue(
    "Eastern Europe had a mean country-level YLL:YLD ratio of ",
    "{fmt2(pull_first(eastern_row, 'mean_country_yll_yld_ratio_2022'))} in 2022, ",
    "compared with {fmt2(pull_first(western_row, 'mean_country_yll_yld_ratio_2022'))} ",
    "in Western Europe."
  ),
  glue::glue(
    "The East-West ratio gap changed from ",
    "{fmt2(east_west_ratio_gap_2000)} in 2000 to ",
    "{fmt2(east_west_ratio_gap_2022)} in 2022."
  ),
  glue::glue(
    "In 2022, the East-West difference was ",
    "{fmt2(east_west_yll_gap_2022)} per 100,000 for YLL and ",
    "{fmt2(east_west_yld_gap_2022)} per 100,000 for YLD."
  ),
  "",
  "Country component patterns",
  glue::glue(
    "{fmt0(pattern_yll_down_yld_up)} countries had decreasing YLL and increasing YLD."
  ),
  glue::glue(
    "{fmt0(pattern_both_down)} countries had decreases in both YLL and YLD."
  ),
  glue::glue(
    "{fmt0(pattern_both_up)} countries had increases in both YLL and YLD."
  ),
  "",
  "Health expenditure",
  glue::glue(
    "In 2022, the association between log PPP-adjusted health expenditure and ",
    "the YLL:YLD ratio included {fmt0(health_exp_n)} countries: ",
    "Pearson r = {fmt3(health_exp_pearson)} and ",
    "Spearman rho = {fmt3(health_exp_spearman)}."
  ),
  glue::glue(
    "After adjustment for region, the coefficient for log PPP health expenditure was ",
    "{fmt3(pull_first(health_adjusted_term, 'estimate'))} ",
    "(robust 95% CI {fmt3(pull_first(health_adjusted_term, 'conf_low'))} to ",
    "{fmt3(pull_first(health_adjusted_term, 'conf_high'))})."
  ),
  glue::glue(
    "Leave-one-country-out coefficients ranged from ",
    "{fmt3(health_leave_one_out_min)} to ",
    "{fmt3(health_leave_one_out_max)}."
  ),
  "",
  "Leave-one-country-out component sensitivity",
  glue::glue(
    "YLL relative-change estimates ranged from ",
    "{fmt1(loo_yll_min)}% to {fmt1(loo_yll_max)}%."
  ),
  glue::glue(
    "YLD relative-change estimates ranged from ",
    "{fmt1(loo_yld_min)}% to {fmt1(loo_yld_max)}%."
  ),
  glue::glue(
    "YLL:YLD ratio relative-change estimates ranged from ",
    "{fmt1(loo_ratio_min)}% to {fmt1(loo_ratio_max)}%."
  ),
  "",
  "Cross-source comparisons",
  glue::glue(
    "GBD versus GLOBOCAN incidence: Pearson r = ",
    "{fmt3(pull_first(external_incidence, 'pearson_r'))}, ",
    "Spearman rho = {fmt3(pull_first(external_incidence, 'spearman_rho'))}, ",
    "n = {fmt0(pull_first(external_incidence, 'n_countries'))}."
  ),
  glue::glue(
    "GBD versus GLOBOCAN mortality: Pearson r = ",
    "{fmt3(pull_first(external_mortality, 'pearson_r'))}, ",
    "Spearman rho = {fmt3(pull_first(external_mortality, 'spearman_rho'))}, ",
    "n = {fmt0(pull_first(external_mortality, 'n_countries'))}."
  ),
  glue::glue(
    "GBD versus ECIS prevalence: Pearson r = ",
    "{fmt3(pull_first(external_prevalence, 'pearson_r'))}, ",
    "Spearman rho = {fmt3(pull_first(external_prevalence, 'spearman_rho'))}, ",
    "n = {fmt0(pull_first(external_prevalence, 'n_countries'))}."
  )
)


if (
  !is.null(comparator_summary) &&
  nrow(comparator_summary) > 0
) {
  lines <- c(
    lines,
    "",
    "Comparator disease context",
    glue::glue(
      "Pancreatic cancer had a YLL:YLD ratio of ",
      "{fmt2(pancreatic_ratio_2022)} and a YLD share of ",
      "{fmt_percent(pancreatic_yld_share_2022, 1)} in 2022."
    ),
    glue::glue(
      "Chronic myeloid leukaemia had a YLL:YLD ratio of ",
      "{fmt2(cml_ratio_2022)} and a YLD share of ",
      "{fmt_percent(cml_yld_share_2022, 1)} in 2022."
    ),
    glue::glue(
      "In chronic myeloid leukaemia, YLL changed by ",
      "{fmt1(cml_yll_pct)}% and YLD changed by ",
      "{fmt1(cml_yld_pct)}%, demonstrating why a declining ratio does not ",
      "necessarily imply increasing non-fatal burden."
    )
  )
}


if (
  !is.null(source_availability)
) {
  lines <- c(
    lines,
    "",
    "Source availability",
    glue::glue(
      "The source-availability appendix contains ",
      "{nrow(source_availability)} country rows."
    )
  )
}


# ---
# Save outputs
# ---

write_table(
  key_numbers_tidy,
  "key_numbers_for_manuscript.csv"
)


write_table(
  key_numbers_tidy,
  "manuscript_key_numbers_tidy.csv"
)


write_table(
  key_numbers_wide,
  "manuscript_key_numbers_wide.csv"
)


write_table(
  key_numbers_wide,
  "manuscript_key_numbers.csv"
)


write_table(
  manuscript_claim_audit,
  "manuscript_claim_audit.csv"
)


writeLines(
  lines,
  con = here::here(
    "outputs",
    "tables",
    "key_messages_brief.txt"
  )
)


# ---
# Run log
# ---

write_run_log(
  script_name = "07_extract_key_numbers.R",
  notes = c(
    paste0(
      "Equal-country YLL change: ",
      fmt1(
        pull_first(
          equal_yll,
          "percent_change"
        )
      ),
      "%"
    ),
    
    paste0(
      "Equal-country YLD change: ",
      fmt1(
        pull_first(
          equal_yld,
          "percent_change"
        )
      ),
      "%"
    ),
    
    paste0(
      "Equal-country YLL:YLD ratio change: ",
      fmt1(
        pull_first(
          equal_ratio,
          "percent_change"
        )
      ),
      "%"
    ),
    
    paste0(
      "Rows in key-number table: ",
      nrow(key_numbers_tidy)
    ),
    
    paste0(
      "Rows in manuscript claim audit: ",
      nrow(manuscript_claim_audit)
    ),
    
    "Primary manuscript numbers are component-led rather than ratio-led.",
    
    "No simulated ratio uncertainty, SII/RII, therapy-era slopes, or subjective transition categories are extracted."
  )
)


message(
  "Key numbers, claim audit, and manuscript brief saved."
)

message(
  "- outputs/tables/key_numbers_for_manuscript.csv"
)

message(
  "- outputs/tables/manuscript_key_numbers_tidy.csv"
)

message(
  "- outputs/tables/manuscript_key_numbers_wide.csv"
)

message(
  "- outputs/tables/manuscript_key_numbers.csv"
)

message(
  "- outputs/tables/manuscript_claim_audit.csv"
)

message(
  "- outputs/tables/key_messages_brief.txt"
)
