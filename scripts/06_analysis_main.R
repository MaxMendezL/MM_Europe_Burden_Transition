# The shifting burden of multiple myeloma in Europe
# 06. Main analysis

source("scripts/01_project_setup.R")
source(here::here("R", "additional_analyses.R"))

# ---
# Package checks
# ---

required_packages <- c(
  "dplyr",
  "tidyr",
  "purrr",
  "readr",
  "janitor",
  "ggplot2",
  "ggrepel",
  "patchwork",
  "forcats",
  "broom",
  "nlme",
  "splines",
  "sandwich",
  "lmtest"
)

missing_packages <- required_packages[
  !vapply(
    required_packages,
    requireNamespace,
    logical(1),
    quietly = TRUE
  )
]

if (length(missing_packages) > 0) {
  stop(
    "Install the following required packages before running script 06: ",
    paste(missing_packages, collapse = ", "),
    call. = FALSE
  )
}

# ---
# Paths
# ---

path_analysis_master <- here::here(
  "data_clean",
  "analysis_master_mm_europe_2000_2022.csv"
)

path_comparison_both <- here::here(
  "data_clean",
  "comparison_2022_both_mm_sources.csv"
)

path_comparison_prev_primary <- here::here(
  "data_clean",
  "comparison_2020_prevalence_sources.csv"
)

path_comparison_prev_legacy <- here::here(
  "data_clean",
  "comparison_2020_prevalence_concordance.csv"
)

path_comparison_prev <- dplyr::case_when(
  file.exists(path_comparison_prev_primary) ~ path_comparison_prev_primary,
  file.exists(path_comparison_prev_legacy) ~ path_comparison_prev_legacy,
  TRUE ~ NA_character_
)

path_controls_master <- here::here(
  "data_clean",
  "gbd_controls_master_europe_2000_2022.csv"
)

if (!file.exists(path_analysis_master)) {
  stop(
    "Run 05_build_master_dataset.R first. Missing: ",
    path_analysis_master,
    call. = FALSE
  )
}

if (!file.exists(path_comparison_both)) {
  stop(
    "Run 05_build_master_dataset.R first. Missing: ",
    path_comparison_both,
    call. = FALSE
  )
}

if (is.na(path_comparison_prev) || !file.exists(path_comparison_prev)) {
  stop(
    "Run 05_build_master_dataset.R first. Missing the 2020 GBD-ECIS comparison file.",
    call. = FALSE
  )
}

if (!file.exists(path_controls_master)) {
  stop(
    "Run 04b_build_gbd_controls_master.R first. Missing: ",
    path_controls_master,
    call. = FALSE
  )
}

# ---
# Load data
# ---

df_all <- readr::read_csv(
  path_analysis_master,
  show_col_types = FALSE
) %>%
  janitor::clean_names() %>%
  ensure_yll_yld_ratio_aliases()

comparison_2022 <- readr::read_csv(
  path_comparison_both,
  show_col_types = FALSE
) %>%
  janitor::clean_names() %>%
  dplyr::distinct() %>%
  ensure_yll_yld_ratio_aliases()

comparison_prev_2020 <- readr::read_csv(
  path_comparison_prev,
  show_col_types = FALSE
) %>%
  janitor::clean_names() %>%
  dplyr::distinct() %>%
  ensure_yll_yld_ratio_aliases()

controls_master <- readr::read_csv(
  path_controls_master,
  show_col_types = FALSE
) %>%
  janitor::clean_names() %>%
  ensure_yll_yld_ratio_aliases()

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
  data_name = "comparison_2020_prevalence"
)

message("Rows in analysis_master: ", nrow(df_all))

# ---
# Required columns
# ---

required_analysis_cols <- c(
  "iso3",
  "country",
  "region",
  "sex",
  "year",
  "incidence_rate",
  "prevalence_rate",
  "deaths_rate",
  "dalys_rate",
  "yll_rate",
  "yld_rate",
  "yll_yld_ratio",
  "yld_share_dalys",
  "yll_share_dalys",
  "population_wb",
  "health_exp_pc_ppp_observed",
  "log_health_exp_pc_ppp",
  "health_exp_pc_nominal_observed",
  "health_exp_pc_nominal_sensitivity",
  "gdp_pc_ppp_constant"
)

missing_analysis_cols <- setdiff(
  required_analysis_cols,
  names(df_all)
)

if (length(missing_analysis_cols) > 0) {
  stop(
    "analysis_master is missing required revised variables: ",
    paste(missing_analysis_cols, collapse = ", "),
    call. = FALSE
  )
}
check_rate_panel(df_all, label = "analysis master")
check_cohort_dictionary(df_all, country_dictionary)
check_weighted_panel(df_all[df_all$sex == "Both", ])

# ---
# Shared settings
# ---

region_colours <- region_cols

region_levels <- c(
  "Eastern Europe",
  "Northern Europe",
  "Southern Europe",
  "Western Europe"
)

analysis_years <- 2000:2022
endpoint_years <- c(2000, 2022)

# ---
# Helper functions
# ---

safe_percent_change <- function(start, end) {
  dplyr::if_else(
    !is.na(start) &
      !is.na(end) &
      start != 0,
    100 * (end - start) / start,
    NA_real_
  )
}

safe_absolute_change <- function(start, end) {
  dplyr::if_else(
    !is.na(start) &
      !is.na(end),
    end - start,
    NA_real_
  )
}

weighted_mean_safe <- function(x, w) {
  keep <- !is.na(x) &
    !is.na(w) &
    w > 0
  
  if (!any(keep)) {
    return(NA_real_)
  }
  
  stats::weighted.mean(
    x[keep],
    w[keep]
  )
}

extract_endpoint_change <- function(
    data,
    measure,
    measure_label,
    estimand_label
) {
  measure <- rlang::ensym(measure)
  
  data %>%
    dplyr::filter(
      year %in% endpoint_years
    ) %>%
    dplyr::select(
      year,
      value = !!measure
    ) %>%
    tidyr::pivot_wider(
      names_from = year,
      values_from = value,
      names_prefix = "value_"
    ) %>%
    dplyr::transmute(
      estimand = estimand_label,
      measure = measure_label,
      value_2000 = value_2000,
      value_2022 = value_2022,
      absolute_change = safe_absolute_change(
        value_2000,
        value_2022
      ),
      percent_change = safe_percent_change(
        value_2000,
        value_2022
      )
    )
}

robust_lm_tidy <- function(model) {
  robust_test <- lmtest::coeftest(
    model,
    vcov = sandwich::vcovHC(
      model,
      type = "HC3"
    )
  )
  
  robust_ci <- lmtest::coefci(
    model,
    vcov = sandwich::vcovHC(
      model,
      type = "HC3"
    )
  )
  
  tibble::tibble(
    term = rownames(robust_test),
    estimate = robust_test[, 1],
    std_error = robust_test[, 2],
    statistic = robust_test[, 3],
    p_value = robust_test[, 4],
    conf_low = robust_ci[, 1],
    conf_high = robust_ci[, 2]
  ) %>%
    dplyr::mutate(
      row.names = NULL
    )
}

fit_nlme_model <- function(
    outcome,
    data,
    spline_df = 3
) {
  outcome <- rlang::ensym(outcome)
  outcome_name <- rlang::as_string(outcome)
  
  formula_text <- paste0(
    "log(",
    outcome_name,
    ") ~ splines::ns(year_c, df = ",
    spline_df,
    ") * region + sex"
  )
  
  nlme::lme(
    fixed = stats::as.formula(formula_text),
    random = ~ 1 | series_id,
    correlation = nlme::corAR1(
      form = ~ year_c | series_id
    ),
    data = data,
    method = "REML",
    na.action = stats::na.exclude,
    control = nlme::lmeControl(
      opt = "optim",
      maxIter = 200,
      msMaxIter = 200,
      returnObject = FALSE
    )
  )
}

predict_nlme_fixed <- function(
    model,
    newdata,
    outcome_label
) {
  design_matrix <- stats::model.matrix(
    stats::delete.response(
      stats::terms(model)
    ),
    data = newdata
  )
  
  beta <- nlme::fixed.effects(model)
  vcov_beta <- stats::vcov(model)
  
  linear_predictor <- as.numeric(
    design_matrix %*% beta
  )
  
  standard_error <- sqrt(
    diag(
      design_matrix %*%
        vcov_beta %*%
        t(design_matrix)
    )
  )
  
  newdata %>%
    dplyr::mutate(
      outcome = outcome_label,
      estimate_log = linear_predictor,
      se_log = standard_error,
      conf_low_log =
        estimate_log -
        stats::qnorm(0.975) * se_log,
      conf_high_log =
        estimate_log +
        stats::qnorm(0.975) * se_log,
      estimate = exp(estimate_log),
      conf_low = exp(conf_low_log),
      conf_high = exp(conf_high_log)
    )
}

summarise_model_change <- function(
    prediction_data,
    outcome_label,
    model
) {
  summary <- prediction_data %>%
    dplyr::filter(
      outcome == outcome_label,
      year %in% endpoint_years
    ) %>%
    dplyr::select(
      region,
      sex,
      year,
      estimate,
      conf_low,
      conf_high
    ) %>%
    tidyr::pivot_wider(
      names_from = year,
      values_from = c(
        estimate,
        conf_low,
        conf_high
      ),
      names_glue = "{.value}_{year}"
    ) %>%
    dplyr::mutate(
      outcome = outcome_label,
      absolute_change =
        estimate_2022 -
        estimate_2000,
      percent_change =
        100 *
        (
          estimate_2022 /
            estimate_2000 -
            1
        )
    ) %>%
    dplyr::select(
      outcome,
      region,
      sex,
      estimate_2000,
      conf_low_2000,
      conf_high_2000,
      estimate_2022,
      conf_low_2022,
      conf_high_2022,
      absolute_change,
      percent_change
    )

  grid <- prediction_data[
    prediction_data$outcome == outcome_label &
      prediction_data$year %in% endpoint_years,
  ]
  design <- stats::model.matrix(
    stats::delete.response(stats::terms(model)),
    data = grid
  )
  covariance <- stats::vcov(model)

  contrasts <- lapply(
    split(
      seq_len(nrow(grid)),
      interaction(grid$region, grid$sex, drop = TRUE)
    ),
    function(index) {
      first <- index[grid$year[index] == 2000]
      last <- index[grid$year[index] == 2022]
      if (length(first) != 1 || length(last) != 1)
        stop(
          "Model change needs one prediction at each endpoint.",
          call. = FALSE
        )

      # Endpoint predictions share coefficients; use their full covariance.
      difference <- design[last, ] - design[first, ]
      estimate <- as.numeric(difference %*% nlme::fixed.effects(model))
      se <- sqrt(as.numeric(difference %*% covariance %*% difference))

      tibble::tibble(
        region = grid$region[first],
        sex = grid$sex[first],
        percent_change_conf_low =
          100 * (exp(estimate - stats::qnorm(.975) * se) - 1),
        percent_change_conf_high =
          100 * (exp(estimate + stats::qnorm(.975) * se) - 1),
        uncertainty_scope =
          "Confidence interval for the fitted fixed-effect change, conditional on GBD point estimates"
      )
    }
  )

  dplyr::left_join(
    summary,
    dplyr::bind_rows(contrasts),
    by = c("region", "sex")
  )

}

model_diagnostics_table <- function(
    fit,
    model_name
) {
  if (!inherits(fit, "lme")) {
    stop(
      "model_diagnostics_table() expected an nlme::lme object for ",
      model_name,
      ", but received class: ",
      paste(class(fit), collapse = ", "),
      call. = FALSE
    )
  }
  
  residuals_normalised <- stats::residuals(
    fit,
    type = "normalized"
  )
  
  n_observations <- tryCatch(
    nrow(
      nlme::getData(fit)
    ),
    error = function(e) {
      sum(
        !is.na(residuals_normalised)
      )
    }
  )
  
  fit_log_likelihood <- stats::logLik(fit)
  fit_aic <- stats::AIC(fit)
  fit_bic <- stats::BIC(fit)
  
  ar1_value <- tryCatch(
    as.numeric(
      stats::coef(
        fit$modelStruct$corStruct,
        unconstrained = FALSE
      )
    ),
    error = function(e) NA_real_
  )
  
  lag1 <- nlme::ACF(fit, resType = "normalized", maxLag = 1)$ACF[2]
  flags <- longitudinal_covariance_flags(ar1_value, lag1)
  variance_status <- covariance_matrix_status(fit$apVar)
  fixed_status <- covariance_matrix_status(stats::vcov(fit))
  flags$covariance_review_required <- flags$covariance_review_required ||
    !variance_status$positive_definite || !fixed_status$positive_definite
  if (flags$covariance_review_required)
    flags$inference_status <- "Covariance review pending before manuscript inference. See both covariance matrix checks"
  tibble::tibble(
    model_name = model_name,
    model_class = paste(class(fit), collapse = "; "),
    estimation_method = fit$method,
    n_observations = as.integer(n_observations),
    aic = as.numeric(fit_aic),
    bic = as.numeric(fit_bic),
    log_likelihood = as.numeric(fit_log_likelihood),
    residual_sd = stats::sd(
      residuals_normalised,
      na.rm = TRUE
    ),
    residual_mean = mean(
      residuals_normalised,
      na.rm = TRUE
    ),
    ar1 = ar1_value,
    normalized_residual_sd = stats::sd(residuals_normalised, na.rm = TRUE),
    marginal_residual_sd = fit$sigma,
    random_intercept_variance = as.numeric(nlme::VarCorr(fit)[1, "Variance"]),
    normalized_residual_lag1_acf = lag1,
    variance_parameter_covariance_positive = variance_status$positive_definite,
    variance_parameter_covariance_message = variance_status$message,
    fixed_effect_covariance_positive = fixed_status$positive_definite,
    fixed_effect_covariance_smallest_eigenvalue = fixed_status$smallest_eigenvalue
  ) %>% dplyr::bind_cols(flags)
}

# ---
# Analysis subsets
# ---

df_both_clean <- df_all %>%
  dplyr::filter(
    sex == "Both",
    year %in% analysis_years,
    !is.na(region)
  ) %>%
  dplyr::mutate(
    region = factor(
      region,
      levels = region_levels
    )
  ) %>%
  dplyr::distinct()

df_sex_clean <- df_all %>%
  dplyr::filter(
    sex %in% c("Male", "Female"),
    year %in% analysis_years,
    !is.na(region)
  ) %>%
  dplyr::mutate(
    region = factor(
      region,
      levels = region_levels
    ),
    sex = factor(
      as.character(sex),
      levels = c("Male", "Female")
    )
  ) %>%
  dplyr::distinct()

expected_n_primary_countries <- df_both_clean %>%
  dplyr::filter(
    year == 2022
  ) %>%
  dplyr::summarise(
    n = dplyr::n_distinct(iso3)
  ) %>%
  dplyr::pull(n)

message(
  "Countries in primary both-sex analysis: ",
  expected_n_primary_countries
)

# ---
# Equal-country summaries
# ---

europe_equal_country <- df_both_clean %>%
  dplyr::group_by(year) %>%
  dplyr::summarise(
    n_countries =
      dplyr::n_distinct(iso3),
    
    incidence_rate =
      mean(
        incidence_rate,
        na.rm = TRUE
      ),
    
    prevalence_rate =
      mean(
        prevalence_rate,
        na.rm = TRUE
      ),
    
    deaths_rate =
      mean(
        deaths_rate,
        na.rm = TRUE
      ),
    
    dalys_rate =
      mean(
        dalys_rate,
        na.rm = TRUE
      ),
    
    yll_rate =
      mean(
        yll_rate,
        na.rm = TRUE
      ),
    
    yld_rate =
      mean(
        yld_rate,
        na.rm = TRUE
      ),
    
    mean_country_yld_share =
      mean(
        yld_share_dalys,
        na.rm = TRUE
      ),
    
    aggregate_yld_share =
      mean(
        yld_rate,
        na.rm = TRUE
      ) /
      (
        mean(
          yll_rate,
          na.rm = TRUE
        ) +
          mean(
            yld_rate,
            na.rm = TRUE
          )
      ),
    
    mean_country_yll_yld_ratio =
      mean(
        yll_yld_ratio,
        na.rm = TRUE
      ),
    
    aggregate_yll_yld_ratio =
      mean(
        yll_rate,
        na.rm = TRUE
      ) /
      mean(
        yld_rate,
        na.rm = TRUE
      ),
    
    .groups = "drop"
  ) %>%
  dplyr::arrange(year)

# ---
# Population-weighted summaries
# ---

europe_population_weighted <- df_both_clean %>%
  dplyr::filter(
    !is.na(population_wb),
    population_wb > 0
  ) %>%
  dplyr::group_by(year) %>%
  dplyr::summarise(
    n_countries =
      dplyr::n_distinct(iso3),
    
    population_total =
      sum(
        population_wb,
        na.rm = TRUE
      ),
    
    incidence_rate =
      weighted_mean_safe(
        incidence_rate,
        population_wb
      ),
    
    prevalence_rate =
      weighted_mean_safe(
        prevalence_rate,
        population_wb
      ),
    
    deaths_rate =
      weighted_mean_safe(
        deaths_rate,
        population_wb
      ),
    
    dalys_rate =
      weighted_mean_safe(
        dalys_rate,
        population_wb
      ),
    
    yll_rate =
      weighted_mean_safe(
        yll_rate,
        population_wb
      ),
    
    yld_rate =
      weighted_mean_safe(
        yld_rate,
        population_wb
      ),
    
    aggregate_yld_share =
      yld_rate /
      (
        yll_rate +
          yld_rate
      ),
    
    aggregate_yll_yld_ratio =
      yll_rate /
      yld_rate,
    
    .groups = "drop"
  ) %>%
  dplyr::arrange(year)

# ---
# Endpoint change tables
# ---

equal_country_endpoint_changes <- dplyr::bind_rows(
  extract_endpoint_change(
    europe_equal_country,
    incidence_rate,
    "Age-standardised incidence rate",
    "Equal-country mean"
  ),
  extract_endpoint_change(
    europe_equal_country,
    prevalence_rate,
    "Age-standardised prevalence rate",
    "Equal-country mean"
  ),
  extract_endpoint_change(
    europe_equal_country,
    deaths_rate,
    "Age-standardised mortality rate",
    "Equal-country mean"
  ),
  extract_endpoint_change(
    europe_equal_country,
    dalys_rate,
    "Age-standardised DALY rate",
    "Equal-country mean"
  ),
  extract_endpoint_change(
    europe_equal_country,
    yll_rate,
    "Age-standardised YLL rate",
    "Equal-country mean"
  ),
  extract_endpoint_change(
    europe_equal_country,
    yld_rate,
    "Age-standardised YLD rate",
    "Equal-country mean"
  ),
  extract_endpoint_change(
    europe_equal_country,
    mean_country_yld_share,
    "Mean country-level YLD share of DALYs",
    "Equal-country mean"
  ),
  extract_endpoint_change(
    europe_equal_country,
    mean_country_yll_yld_ratio,
    "Mean country-level YLL:YLD ratio",
    "Equal-country mean"
  )
)

population_weighted_endpoint_changes <- dplyr::bind_rows(
  extract_endpoint_change(
    europe_population_weighted,
    incidence_rate,
    "Age-standardised incidence rate",
    "Population-weighted"
  ),
  extract_endpoint_change(
    europe_population_weighted,
    prevalence_rate,
    "Age-standardised prevalence rate",
    "Population-weighted"
  ),
  extract_endpoint_change(
    europe_population_weighted,
    deaths_rate,
    "Age-standardised mortality rate",
    "Population-weighted"
  ),
  extract_endpoint_change(
    europe_population_weighted,
    dalys_rate,
    "Age-standardised DALY rate",
    "Population-weighted"
  ),
  extract_endpoint_change(
    europe_population_weighted,
    yll_rate,
    "Age-standardised YLL rate",
    "Population-weighted"
  ),
  extract_endpoint_change(
    europe_population_weighted,
    yld_rate,
    "Age-standardised YLD rate",
    "Population-weighted"
  ),
  extract_endpoint_change(
    europe_population_weighted,
    aggregate_yld_share,
    "Aggregate YLD share of DALYs",
    "Population-weighted"
  ),
  extract_endpoint_change(
    europe_population_weighted,
    aggregate_yll_yld_ratio,
    "Ratio of population-weighted mean country rates",
    "Population-weighted"
  )
)

table_s2_european_burden_estimates_2000_2022 <-
  dplyr::bind_rows(
    equal_country_endpoint_changes,
    population_weighted_endpoint_changes
  )

# ---
# Regional summaries
# ---

regional_trends <- df_both_clean %>%
  dplyr::group_by(
    region,
    year
  ) %>%
  dplyr::summarise(
    n_countries =
      dplyr::n_distinct(iso3),
    
    incidence_rate =
      mean(
        incidence_rate,
        na.rm = TRUE
      ),
    
    prevalence_rate =
      mean(
        prevalence_rate,
        na.rm = TRUE
      ),
    
    deaths_rate =
      mean(
        deaths_rate,
        na.rm = TRUE
      ),
    
    yll_rate =
      mean(
        yll_rate,
        na.rm = TRUE
      ),
    
    yld_rate =
      mean(
        yld_rate,
        na.rm = TRUE
      ),
    
    mean_country_yld_share =
      mean(
        yld_share_dalys,
        na.rm = TRUE
      ),
    
    mean_country_yll_yld_ratio =
      mean(
        yll_yld_ratio,
        na.rm = TRUE
      ),
    
    .groups = "drop"
  )

regional_endpoint_summary <- regional_trends %>%
  dplyr::filter(
    year %in% endpoint_years
  ) %>%
  tidyr::pivot_wider(
    names_from = year,
    values_from = c(
      n_countries,
      incidence_rate,
      prevalence_rate,
      deaths_rate,
      yll_rate,
      yld_rate,
      mean_country_yld_share,
      mean_country_yll_yld_ratio
    ),
    names_glue = "{.value}_{year}"
  ) %>%
  dplyr::mutate(
    yll_absolute_change =
      yll_rate_2022 -
      yll_rate_2000,
    
    yll_percent_change =
      safe_percent_change(
        yll_rate_2000,
        yll_rate_2022
      ),
    
    yld_absolute_change =
      yld_rate_2022 -
      yld_rate_2000,
    
    yld_percent_change =
      safe_percent_change(
        yld_rate_2000,
        yld_rate_2022
      ),
    
    yld_share_absolute_change =
      mean_country_yld_share_2022 -
      mean_country_yld_share_2000,
    
    ratio_absolute_change =
      mean_country_yll_yld_ratio_2022 -
      mean_country_yll_yld_ratio_2000,
    
    ratio_percent_change =
      safe_percent_change(
        mean_country_yll_yld_ratio_2000,
        mean_country_yll_yld_ratio_2022
      )
  ) %>%
  dplyr::arrange(region)

# ---
# Country-level component change
# ---

country_change <- df_both_clean %>%
  dplyr::filter(
    year %in% endpoint_years
  ) %>%
  dplyr::select(
    iso3,
    country,
    region,
    year,
    incidence_rate,
    prevalence_rate,
    deaths_rate,
    dalys_rate,
    yll_rate,
    yld_rate,
    yld_share_dalys,
    yll_yld_ratio,
    population_wb
  ) %>%
  tidyr::pivot_wider(
    names_from = year,
    values_from = c(
      incidence_rate,
      prevalence_rate,
      deaths_rate,
      dalys_rate,
      yll_rate,
      yld_rate,
      yld_share_dalys,
      yll_yld_ratio,
      population_wb
    ),
    names_glue = "{.value}_{year}"
  ) %>%
  dplyr::mutate(
    yll_absolute_change =
      yll_rate_2022 -
      yll_rate_2000,
    
    yll_percent_change =
      safe_percent_change(
        yll_rate_2000,
        yll_rate_2022
      ),
    
    yld_absolute_change =
      yld_rate_2022 -
      yld_rate_2000,
    
    yld_percent_change =
      safe_percent_change(
        yld_rate_2000,
        yld_rate_2022
      ),
    
    ratio_absolute_change =
      yll_yld_ratio_2022 -
      yll_yld_ratio_2000,
    
    ratio_percent_change =
      safe_percent_change(
        yll_yld_ratio_2000,
        yll_yld_ratio_2022
      ),
    
    yld_share_absolute_change =
      yld_share_dalys_2022 -
      yld_share_dalys_2000,
    
    component_pattern =
      dplyr::case_when(
        yll_percent_change < 0 &
          yld_percent_change > 0 ~
          "YLL decreased; YLD increased",
        
        yll_percent_change < 0 &
          yld_percent_change <= 0 ~
          "YLL and YLD decreased",
        
        yll_percent_change >= 0 &
          yld_percent_change > 0 ~
          "YLL and YLD increased",
        
        yll_percent_change >= 0 &
          yld_percent_change <= 0 ~
          "YLL increased; YLD decreased or remained stable",
        
        TRUE ~
          "Unclassified"
      )
  ) %>%
  dplyr::arrange(
    region,
    country
  )

assert_unique_keys(
  data = country_change,
  keys = c("iso3"),
  data_name = "country_change"
)

country_pattern_counts <- country_change %>%
  dplyr::count(
    component_pattern,
    name = "n_countries"
  ) %>%
  dplyr::mutate(
    percent_countries =
      100 *
      n_countries /
      sum(n_countries)
  ) %>%
  dplyr::arrange(
    dplyr::desc(n_countries)
  )

# ---
# Between-country dispersion
# ---

inequality_dispersion <- df_both_clean %>%
  dplyr::group_by(year) %>%
  dplyr::summarise(
    yll_sd =
      stats::sd(
        yll_rate,
        na.rm = TRUE
      ),
    
    yll_iqr =
      stats::IQR(
        yll_rate,
        na.rm = TRUE
      ),
    
    yld_sd =
      stats::sd(
        yld_rate,
        na.rm = TRUE
      ),
    
    yld_iqr =
      stats::IQR(
        yld_rate,
        na.rm = TRUE
      ),
    
    ratio_sd =
      stats::sd(
        yll_yld_ratio,
        na.rm = TRUE
      ),
    
    ratio_iqr =
      stats::IQR(
        yll_yld_ratio,
        na.rm = TRUE
      ),
    
    .groups = "drop"
  )

# ---
# Leave-one-country-out sensitivity
# ---

leave_one_country_out <- purrr::map_dfr(
  sort(
    unique(
      df_both_clean$iso3
    )
  ),
  function(drop_iso3) {
    dropped_country <- df_both_clean %>%
      dplyr::filter(
        iso3 == drop_iso3
      ) %>%
      dplyr::distinct(country) %>%
      dplyr::pull(country) %>%
      dplyr::first()
    
    summary_data <- df_both_clean %>%
      dplyr::filter(
        iso3 != drop_iso3
      ) %>%
      dplyr::group_by(year) %>%
      dplyr::summarise(
        yll_rate =
          mean(
            yll_rate,
            na.rm = TRUE
          ),
        
        yld_rate =
          mean(
            yld_rate,
            na.rm = TRUE
          ),
        
        yld_share =
          mean(
            yld_share_dalys,
            na.rm = TRUE
          ),
        
        ratio =
          mean(
            yll_yld_ratio,
            na.rm = TRUE
          ),
        
        .groups = "drop"
      ) %>%
      dplyr::filter(
        year %in% endpoint_years
      ) %>%
      tidyr::pivot_wider(
        names_from = year,
        values_from = c(
          yll_rate,
          yld_rate,
          yld_share,
          ratio
        ),
        names_glue = "{.value}_{year}"
      )
    
    summary_data %>%
      dplyr::mutate(
        dropped_iso3 = drop_iso3,
        dropped_country = dropped_country,
        
        yll_percent_change =
          safe_percent_change(
            yll_rate_2000,
            yll_rate_2022
          ),
        
        yld_percent_change =
          safe_percent_change(
            yld_rate_2000,
            yld_rate_2022
          ),
        
        yld_share_absolute_change =
          yld_share_2022 -
          yld_share_2000,
        
        ratio_percent_change =
          safe_percent_change(
            ratio_2000,
            ratio_2022
          )
      )
  }
) %>%
  dplyr::arrange(
    ratio_percent_change
  )

# ---
# Equal-country versus population-weighted sensitivity
# ---

# Compare country ratios/shares under each weighting scheme on the same panel.
burden_aggregation_sensitivity <- summarise_burden_aggregation(df_both_clean)
estimand_sensitivity <- burden_aggregation_sensitivity %>%
  dplyr::transmute(year,
                   estimand = dplyr::if_else(estimand == "Fixed baseline population weights",
                     paste0("Fixed ", reference_year, " population weights"), estimand),
                   n_countries, reference_year, yll_rate, yld_rate,
                   yld_share_dalys = mean_country_yld_share,
                   yll_yld_ratio = mean_country_yll_yld_ratio)

# ---
# Sex-specific descriptive summaries
# ---

sex_summary <- df_sex_clean %>%
  dplyr::group_by(
    sex,
    year
  ) %>%
  dplyr::summarise(
    n_countries =
      dplyr::n_distinct(iso3),
    
    yll_rate =
      mean(
        yll_rate,
        na.rm = TRUE
      ),
    
    yld_rate =
      mean(
        yld_rate,
        na.rm = TRUE
      ),
    
    yld_share_dalys =
      mean(
        yld_share_dalys,
        na.rm = TRUE
      ),
    
    yll_yld_ratio =
      mean(
        yll_yld_ratio,
        na.rm = TRUE
      ),
    
    .groups = "drop"
  )

sex_endpoint_summary <- sex_summary %>%
  dplyr::filter(
    year %in% endpoint_years
  ) %>%
  tidyr::pivot_wider(
    names_from = year,
    values_from = c(
      n_countries,
      yll_rate,
      yld_rate,
      yld_share_dalys,
      yll_yld_ratio
    ),
    names_glue = "{.value}_{year}"
  ) %>%
  dplyr::mutate(
    yll_percent_change =
      safe_percent_change(
        yll_rate_2000,
        yll_rate_2022
      ),
    
    yld_percent_change =
      safe_percent_change(
        yld_rate_2000,
        yld_rate_2022
      ),
    
    ratio_percent_change =
      safe_percent_change(
        yll_yld_ratio_2000,
        yll_yld_ratio_2022
      )
  )

# ---
# Longitudinal models
# ---

model_data <- df_sex_clean %>%
  dplyr::filter(
    !is.na(yll_rate),
    yll_rate > 0,
    !is.na(yld_rate),
    yld_rate > 0,
    !is.na(yll_yld_ratio),
    yll_yld_ratio > 0
  ) %>%
  dplyr::mutate(
    year_c = year - 2000,
    region = factor(
      region,
      levels = region_levels
    ),
    sex = factor(
      sex,
      levels = c("Male", "Female")
    ),
    series_id = factor(
      interaction(
        iso3,
        sex,
        drop = TRUE,
        lex.order = TRUE
      )
    )
  )

series_coverage_check <- model_data %>%
  dplyr::count(
    series_id,
    name = "n_years"
  )

if (any(series_coverage_check$n_years < 2)) {
  stop(
    "At least one country-sex series has fewer than two observations.",
    call. = FALSE
  )
}

model_yll <- fit_nlme_model(
  outcome = yll_rate,
  data = model_data,
  spline_df = 3
)

model_yld <- fit_nlme_model(
  outcome = yld_rate,
  data = model_data,
  spline_df = 3
)

model_ratio <- fit_nlme_model(
  outcome = yll_yld_ratio,
  data = model_data,
  spline_df = 3
)

prediction_grid <- tidyr::expand_grid(
  year = endpoint_years,
  region = factor(
    region_levels,
    levels = region_levels
  ),
  sex = factor(
    c("Male", "Female"),
    levels = c("Male", "Female")
  )
) %>%
  dplyr::mutate(
    year_c = year - 2000,
    series_id = factor(
      interaction(
        region,
        sex,
        drop = TRUE,
        lex.order = TRUE
      )
    )
  )

assert_unique_keys(
  data = prediction_grid,
  keys = c("region", "sex", "year"),
  data_name = "prediction_grid"
)

prediction_yll <- predict_nlme_fixed(
  model = model_yll,
  newdata = prediction_grid,
  outcome_label = "YLL rate"
)

prediction_yld <- predict_nlme_fixed(
  model = model_yld,
  newdata = prediction_grid,
  outcome_label = "YLD rate"
)

prediction_ratio <- predict_nlme_fixed(
  model = model_ratio,
  newdata = prediction_grid,
  outcome_label = "YLL:YLD ratio"
)

model_predictions <- dplyr::bind_rows(
  prediction_yll,
  prediction_yld,
  prediction_ratio
)

model_change_summary <- dplyr::bind_rows(
  summarise_model_change(
    model_predictions,
    "YLL rate",
    model_yll
  ),
  summarise_model_change(
    model_predictions,
    "YLD rate",
    model_yld
  ),
  summarise_model_change(
    model_predictions,
    "YLL:YLD ratio",
    model_ratio
  )
)

model_fixed_effects <- dplyr::bind_rows(
  broom::tidy(
    model_yll,
    effects = "fixed",
    conf.int = TRUE
  ) %>%
    dplyr::mutate(
      model = "Spline model: log YLL rate"
    ),
  
  broom::tidy(
    model_yld,
    effects = "fixed",
    conf.int = TRUE
  ) %>%
    dplyr::mutate(
      model = "Spline model: log YLD rate"
    ),
  
  broom::tidy(
    model_ratio,
    effects = "fixed",
    conf.int = TRUE
  ) %>%
    dplyr::mutate(
      model = "Spline model: log YLL:YLD ratio"
    )
)

model_diagnostics <- dplyr::bind_rows(
  model_diagnostics_table(
    fit = model_yll,
    model_name = "Spline model: log YLL rate"
  ),
  model_diagnostics_table(
    fit = model_yld,
    model_name = "Spline model: log YLD rate"
  ),
  model_diagnostics_table(
    fit = model_ratio,
    model_name = "Spline model: log YLL:YLD ratio"
  )
) %>%
  dplyr::rename(
    model = model_name
  )

model_change_summary <- model_change_summary %>%
  dplyr::left_join(model_diagnostics %>%
    dplyr::transmute(outcome = sub("^Spline model: log ", "", model),
                     covariance_review_required, inference_status), by = "outcome")
model_change_summary <- model_change_summary %>%
  dplyr::mutate(prediction_estimand = "Exponentiated fixed-effect trajectory on the log scale",
                 sex_trend_assumption = "Common proportional time change for both sexes within each region",
                 analysis_role = "Conditional model sensitivity. Fixed-country descriptive summaries are primary")
if (anyNA(model_change_summary$covariance_review_required))
  stop("Each model change needs a matching covariance diagnostic.", call. = FALSE)
if (any(model_diagnostics$covariance_review_required))
  warning("Longitudinal covariance needs review before manuscript inference. See table_s16_longitudinal_model_diagnostics.csv.", call. = FALSE)

# ---
# Model diagnostic data
# ---

model_diagnostic_data <- dplyr::bind_rows(
  tibble::tibble(
    model = "YLL",
    fitted =
      stats::fitted(model_yll),
    residual =
      stats::residuals(
        model_yll,
        type = "normalized"
      )
  ),
  
  tibble::tibble(
    model = "YLD",
    fitted =
      stats::fitted(model_yld),
    residual =
      stats::residuals(
        model_yld,
        type = "normalized"
      )
  ),
  
  tibble::tibble(
    model = "YLL:YLD ratio",
    fitted =
      stats::fitted(model_ratio),
    residual =
      stats::residuals(
        model_ratio,
        type = "normalized"
      )
  )
)

# ---
# Health-expenditure analysis
# ---

health_exp_2022 <- df_both_clean %>%
  dplyr::filter(
    year == 2022,
    !is.na(health_exp_pc_ppp_observed),
    health_exp_pc_ppp_observed > 0,
    !is.na(yll_yld_ratio),
    yll_yld_ratio > 0
  ) %>%
  dplyr::transmute(
    iso3,
    country,
    region = factor(
      region,
      levels = region_levels
    ),
    health_exp_pc_ppp =
      health_exp_pc_ppp_observed,
    log_health_exp_pc_ppp =
      log_health_exp_pc_ppp,
    yll_yld_ratio,
    log_yll_yld_ratio =
      log(yll_yld_ratio)
  ) %>%
  dplyr::distinct()

health_exp_correlation_2022 <- health_exp_2022 %>%
  dplyr::summarise(
    n_countries =
      dplyr::n_distinct(iso3),
    
    pearson_r =
      stats::cor(
        log_health_exp_pc_ppp,
        yll_yld_ratio,
        use = "complete.obs",
        method = "pearson"
      ),
    
    spearman_rho =
      stats::cor(
        health_exp_pc_ppp,
        yll_yld_ratio,
        use = "complete.obs",
        method = "spearman"
      )
  )

fit_health_unadjusted <- stats::lm(
  yll_yld_ratio ~ log_health_exp_pc_ppp,
  data = health_exp_2022
)

fit_health_region_adjusted <- stats::lm(
  yll_yld_ratio ~
    log_health_exp_pc_ppp +
    region,
  data = health_exp_2022
)

fit_health_log_outcome <- stats::lm(
  log_yll_yld_ratio ~
    log_health_exp_pc_ppp +
    region,
  data = health_exp_2022
)

health_exp_regression_results <- dplyr::bind_rows(
  robust_lm_tidy(
    fit_health_unadjusted
  ) %>%
    dplyr::mutate(
      model =
        "Unadjusted ratio model"
    ),
  
  robust_lm_tidy(
    fit_health_region_adjusted
  ) %>%
    dplyr::mutate(
      model =
        "Region-adjusted ratio model"
    ),
  
  robust_lm_tidy(
    fit_health_log_outcome
  ) %>%
    dplyr::mutate(
      model =
        "Region-adjusted log-ratio model"
    )
)

health_exp_model_fit <- tibble::tibble(
  model = c(
    "Unadjusted ratio model",
    "Region-adjusted ratio model",
    "Region-adjusted log-ratio model"
  ),
  n_countries = c(
    stats::nobs(fit_health_unadjusted),
    stats::nobs(fit_health_region_adjusted),
    stats::nobs(fit_health_log_outcome)
  ),
  r_squared = c(
    summary(fit_health_unadjusted)$r.squared,
    summary(fit_health_region_adjusted)$r.squared,
    summary(fit_health_log_outcome)$r.squared
  ),
  adjusted_r_squared = c(
    summary(fit_health_unadjusted)$adj.r.squared,
    summary(fit_health_region_adjusted)$adj.r.squared,
    summary(fit_health_log_outcome)$adj.r.squared
  )
)

health_exp_influence <- broom::augment(
  fit_health_region_adjusted,
  data = health_exp_2022
) %>%
  dplyr::transmute(
    iso3,
    country,
    region,
    health_exp_pc_ppp,
    log_health_exp_pc_ppp,
    yll_yld_ratio,
    fitted = .fitted,
    residual = .resid,
    standardised_residual = .std.resid,
    leverage = .hat,
    cooks_distance = .cooksd
  ) %>%
  dplyr::arrange(
    dplyr::desc(cooks_distance)
  )

health_exp_leave_one_out <- purrr::map_dfr(
  health_exp_2022$iso3,
  function(drop_iso3) {
    analysis_data <- health_exp_2022 %>%
      dplyr::filter(
        iso3 != drop_iso3
      )
    
    dropped_country <- health_exp_2022 %>%
      dplyr::filter(
        iso3 == drop_iso3
      ) %>%
      dplyr::pull(country) %>%
      dplyr::first()
    
    fit <- stats::lm(
      yll_yld_ratio ~
        log_health_exp_pc_ppp +
        region,
      data = analysis_data
    )
    
    robust_result <- robust_lm_tidy(
      fit
    ) %>%
      dplyr::filter(
        term == "log_health_exp_pc_ppp"
      )
    
    robust_result %>%
      dplyr::mutate(
        dropped_iso3 = drop_iso3,
        dropped_country = dropped_country,
        n_countries = nrow(analysis_data)
      )
  }
) %>%
  dplyr::arrange(estimate)

# ---
# Nominal-expenditure and GDP sensitivity analyses
# ---

nominal_health_exp_2022 <- df_both_clean %>%
  dplyr::filter(
    year == 2022,
    !is.na(health_exp_pc_nominal_sensitivity),
    health_exp_pc_nominal_sensitivity > 0,
    !is.na(yll_yld_ratio)
  ) %>%
  dplyr::mutate(
    log_health_exp_pc_nominal_sensitivity =
      log(
        health_exp_pc_nominal_sensitivity
      )
  )

fit_nominal_sensitivity <- stats::lm(
  yll_yld_ratio ~
    log_health_exp_pc_nominal_sensitivity +
    region,
  data = nominal_health_exp_2022
)

nominal_health_exp_sensitivity_results <-
  robust_lm_tidy(
    fit_nominal_sensitivity
  ) %>%
  dplyr::mutate(
    model =
      "Region-adjusted nominal expenditure sensitivity"
  )

gdp_2022 <- df_both_clean %>%
  dplyr::filter(
    year == 2022,
    !is.na(gdp_pc_ppp_constant),
    gdp_pc_ppp_constant > 0,
    !is.na(yll_yld_ratio)
  ) %>%
  dplyr::mutate(
    log_gdp_pc_ppp =
      log(gdp_pc_ppp_constant)
  )

fit_gdp_sensitivity <- stats::lm(
  yll_yld_ratio ~
    log_gdp_pc_ppp +
    region,
  data = gdp_2022
)

gdp_sensitivity_results <- robust_lm_tidy(
  fit_gdp_sensitivity
) %>%
  dplyr::mutate(
    model =
      "Region-adjusted GDP PPP sensitivity"
  )

# ---
# Cross-source comparison analyses
# ---

ecis_asr_col <- dplyr::case_when(
  "ecis_prevalence_asr" %in%
    names(comparison_prev_2020) ~
    "ecis_prevalence_asr",
  
  "prevalence_asr" %in%
    names(comparison_prev_2020) ~
    "prevalence_asr",
  
  TRUE ~
    NA_character_
)

if (is.na(ecis_asr_col)) {
  stop(
    "No ECIS prevalence ASR column found in the 2020 comparison dataset.",
    call. = FALSE
  )
}

prevalence_cross_source <- comparison_prev_2020 %>%
  dplyr::mutate(
    gbd_value = prevalence_rate,
    external_value = .data[[ecis_asr_col]]
  ) %>%
  dplyr::filter(
    !is.na(gbd_value),
    !is.na(external_value)
  ) %>%
  dplyr::transmute(
    country,
    region,
    iso3,
    gbd_value,
    external_value,
    difference =
      external_value -
      gbd_value,
    ratio =
      dplyr::if_else(
        gbd_value != 0,
        external_value /
          gbd_value,
        NA_real_
      )
  ) %>%
  dplyr::distinct()

incidence_cross_source <- comparison_2022 %>%
  dplyr::filter(
    !is.na(incidence_rate),
    !is.na(incidence_asr)
  ) %>%
  dplyr::transmute(
    country,
    region,
    iso3,
    gbd_value = incidence_rate,
    external_value = incidence_asr,
    difference =
      incidence_asr -
      incidence_rate,
    ratio =
      dplyr::if_else(
        incidence_rate != 0,
        incidence_asr /
          incidence_rate,
        NA_real_
      )
  ) %>%
  dplyr::distinct()

mortality_cross_source <- comparison_2022 %>%
  dplyr::filter(
    !is.na(deaths_rate),
    !is.na(mortality_asr)
  ) %>%
  dplyr::transmute(
    country,
    region,
    iso3,
    gbd_value = deaths_rate,
    external_value = mortality_asr,
    difference =
      mortality_asr -
      deaths_rate,
    ratio =
      dplyr::if_else(
        deaths_rate != 0,
        mortality_asr /
          deaths_rate,
        NA_real_
      )
  ) %>%
  dplyr::distinct()

summarise_cross_source <- function(
    data,
    source_pair,
    metric
) {
  agreement_allowed <- isTRUE(source_metadata$comparable_rates[[metric]])
  if (nrow(data) < 3 || stats::sd(data$gbd_value) == 0 || stats::sd(data$external_value) == 0)
    stop("Too few or constant observations for cross-source comparison: ", metric, call. = FALSE)
  fit <- stats::lm(
    external_value ~ gbd_value,
    data = data
  )
  
  tibble::tibble(
    source_pair = source_pair,
    metric = metric,
    agreement_assessed = agreement_allowed,
    comparison_note = if (agreement_allowed) "Definitions and standards confirmed comparable" else
      "Country-pattern correlation. Comparison of levels requires confirmed age standards and prevalence duration",
    n_countries =
      dplyr::n_distinct(data$iso3),
    
    pearson_r =
      stats::cor(
        data$gbd_value,
        data$external_value,
        use = "complete.obs",
        method = "pearson"
      ),
    
    spearman_rho =
      stats::cor(
        data$gbd_value,
        data$external_value,
        use = "complete.obs",
        method = "spearman"
      ),
    
    mean_difference =
      if (agreement_allowed) mean(data$difference) else NA_real_,
    
    median_absolute_difference =
      if (agreement_allowed) stats::median(abs(data$difference)) else NA_real_,
    
    median_ratio =
      if (agreement_allowed) stats::median(data$ratio, na.rm = TRUE) else NA_real_,
    
    regression_intercept =
      if (agreement_allowed) unname(stats::coef(fit)[["(Intercept)"]]) else NA_real_,
    regression_slope =
      if (agreement_allowed) unname(stats::coef(fit)[["gbd_value"]]) else NA_real_
  )
}

external_source_comparison_statistics <- dplyr::bind_rows(
  summarise_cross_source(
    incidence_cross_source,
    "GBD 2022 and GLOBOCAN 2022",
    "Incidence"
  ),
  summarise_cross_source(
    mortality_cross_source,
    "GBD 2022 and GLOBOCAN 2022",
    "Mortality"
  ),
  summarise_cross_source(
    prevalence_cross_source,
    "GBD 2020 and ECIS 2020",
    "Prevalence"
  )
)

# ---
# Comparator disease context
# ---

comparator_iso3 <- Reduce(intersect, split(controls_master$iso3, controls_master$cause))
write_table(country_dictionary %>% dplyr::mutate(
  included_in_comparator_panel = iso3 %in% comparator_iso3), "comparator_country_panel.csv")
controls_master <- controls_master %>% dplyr::filter(iso3 %in% comparator_iso3)

controls_europe <- controls_master %>%
  dplyr::filter(
    sex == "Both",
    age_group == "Age-standardized"
  ) %>%
  dplyr::group_by(
    cause,
    year
  ) %>%
  dplyr::summarise(
    n_countries =
      dplyr::n_distinct(iso3),
    
    yll_rate =
      mean(
        yll_rate,
        na.rm = TRUE
      ),
    
    yld_rate =
      mean(
        yld_rate,
        na.rm = TRUE
      ),
    
    yll_yld_ratio =
      mean(
        yll_yld_ratio,
        na.rm = TRUE
      ),
    
    yld_share_dalys =
      mean(
        yld_share_dalys,
        na.rm = TRUE
      ),
    
    .groups = "drop"
  )

comparator_summary_2000_2022 <- controls_europe %>%
  dplyr::filter(
    year %in% endpoint_years
  ) %>%
  tidyr::pivot_wider(
    names_from = year,
    values_from = c(
      n_countries,
      yll_rate,
      yld_rate,
      yll_yld_ratio,
      yld_share_dalys
    ),
    names_glue = "{.value}_{year}"
  ) %>%
  dplyr::mutate(
    yll_percent_change =
      safe_percent_change(
        yll_rate_2000,
        yll_rate_2022
      ),
    
    yld_percent_change =
      safe_percent_change(
        yld_rate_2000,
        yld_rate_2022
      ),
    
    ratio_percent_change =
      safe_percent_change(
        yll_yld_ratio_2000,
        yll_yld_ratio_2022
      ),
    
    yld_share_absolute_change =
      yld_share_dalys_2022 -
      yld_share_dalys_2000
  ) %>%
  dplyr::arrange(cause)

### Main Figure 1
### Fatal and non-fatal burden trajectories with comparator context

format_lancet_number <- function(x, digits = 1) {
  out <- ifelse(
    is.na(x),
    "NA",
    sprintf(paste0("%.", digits, "f"), x)
  )
  
  stringr::str_replace_all(out, "\\.", "·")
}

format_lancet_percent <- function(x, digits = 2) {
  paste0(
    format_lancet_number(100 * x, digits = digits),
    "%"
  )
}

### Panel A: indexed YLL and YLD trajectories

fig1_index <- europe_equal_country %>%
  dplyr::arrange(year) %>%
  dplyr::mutate(
    yll_index = 100 * yll_rate / yll_rate[year == 2000],
    yld_index = 100 * yld_rate / yld_rate[year == 2000]
  ) %>%
  dplyr::select(
    year,
    yll_index,
    yld_index
  ) %>%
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
    label = format_lancet_number(index, digits = 0),
    hjust = dplyr::case_when(
      year == 2000 ~ -0.15,
      year == 2022 ~ 1.15,
      TRUE ~ 0.5
    )
  )

p1a <- ggplot2::ggplot(
  fig1_index,
  ggplot2::aes(
    x = year,
    y = index,
    colour = component
  )
) +
  ggplot2::geom_hline(
    yintercept = 100,
    linetype = "dashed",
    colour = "grey70",
    linewidth = 0.4
  ) +
  ggplot2::geom_line(
    linewidth = 1
  ) +
  ggplot2::geom_point(
    data = fig1_index_endpoints,
    size = 2
  ) +
  ggplot2::geom_text(
    data = fig1_index_endpoints,
    ggplot2::aes(
      label = label,
      hjust = hjust
    ),
    vjust = -0.8,
    size = 3,
    show.legend = FALSE
  ) +
  ggplot2::scale_colour_manual(
    values = c(
      "Years of life lost" = "#2B4C7E",
      "Years lived with disability" = "#D9822B"
    ),
    name = NULL
  ) +
  ggplot2::scale_y_continuous(
    breaks = scales::breaks_pretty(n = 5),
    expand = ggplot2::expansion(mult = c(0.08, 0.15))
  ) +
  ggplot2::scale_x_continuous(
    breaks = c(2000, 2005, 2010, 2015, 2020),
    limits = c(1998.8, 2023.2),
    expand = c(0, 0)
  ) +
  ggplot2::labs(
    x = "Year",
    y = "Indexed age-standardised rate, 2000 = 100"
  ) +
  theme_mm(
    base_size = 10
  ) +
  ggplot2::theme(
    legend.position = "top"
  )

### Panel B: YLD share of DALYs

fig1_yld_share_endpoints <- europe_equal_country %>%
  dplyr::filter(year %in% c(2000, 2022)) %>%
  dplyr::mutate(
    label = format_lancet_percent(mean_country_yld_share, digits = 2),
    hjust = dplyr::case_when(
      year == 2000 ~ -0.15,
      year == 2022 ~ 1.15,
      TRUE ~ 0.5
    )
  )

p1b <- ggplot2::ggplot(
  europe_equal_country,
  ggplot2::aes(
    x = year,
    y = mean_country_yld_share
  )
) +
  ggplot2::geom_line(
    linewidth = 1,
    colour = "#D9822B"
  ) +
  ggplot2::geom_point(
    data = fig1_yld_share_endpoints,
    size = 2,
    colour = "#D9822B"
  ) +
  ggplot2::geom_text(
    data = fig1_yld_share_endpoints,
    ggplot2::aes(
      label = label,
      hjust = hjust
    ),
    vjust = -0.8,
    size = 3
  ) +
  ggplot2::scale_y_continuous(
    labels = scales::percent_format(accuracy = 1),
    limits = c(0, NA),
    expand = ggplot2::expansion(mult = c(0, 0.15))
  ) +
  ggplot2::scale_x_continuous(
    breaks = c(2000, 2005, 2010, 2015, 2020),
    limits = c(1998.8, 2023.2),
    expand = c(0, 0)
  ) +
  ggplot2::labs(
    x = "Year",
    y = "YLD share of DALYs"
  ) +
  theme_mm(
    base_size = 10
  )

### Panel C: YLL:YLD ratio

fig1_ratio_endpoints <- europe_equal_country %>%
  dplyr::filter(year %in% c(2000, 2022)) %>%
  dplyr::mutate(
    label = format_lancet_number(mean_country_yll_yld_ratio, digits = 1),
    hjust = dplyr::case_when(
      year == 2000 ~ -0.15,
      year == 2022 ~ 1.15,
      TRUE ~ 0.5
    )
  )

p1c <- ggplot2::ggplot(
  europe_equal_country,
  ggplot2::aes(
    x = year,
    y = mean_country_yll_yld_ratio
  )
) +
  ggplot2::geom_line(
    linewidth = 1,
    colour = "#2B4C7E"
  ) +
  ggplot2::geom_point(
    data = fig1_ratio_endpoints,
    size = 2,
    colour = "#2B4C7E"
  ) +
  ggplot2::geom_text(
    data = fig1_ratio_endpoints,
    ggplot2::aes(
      label = label,
      hjust = hjust
    ),
    vjust = -0.8,
    size = 3
  ) +
  ggplot2::scale_y_continuous(
    limits = c(0, NA),
    breaks = scales::breaks_pretty(n = 5),
    expand = ggplot2::expansion(mult = c(0, 0.15))
  ) +
  ggplot2::scale_x_continuous(
    breaks = c(2000, 2005, 2010, 2015, 2020),
    limits = c(1998.8, 2023.2),
    expand = c(0, 0)
  ) +
  ggplot2::labs(
    x = "Year",
    y = "YLL:YLD ratio"
  ) +
  theme_mm(
    base_size = 10
  )

### Panel D: simplified comparator table

fig1d_table <- comparator_summary_2000_2022 %>%
  dplyr::mutate(
    disease = dplyr::case_when(
      cause == "Pancreatic cancer" ~ "Pancreatic cancer",
      cause == "Multiple myeloma" ~ "Multiple myeloma",
      cause %in% c(
        "Chronic myeloid leukaemia",
        "Chronic myeloid leukemia"
      ) ~ "Chronic myeloid leukaemia",
      TRUE ~ as.character(cause)
    ),
    disease = factor(
      disease,
      levels = c(
        "Pancreatic cancer",
        "Multiple myeloma",
        "Chronic myeloid leukaemia"
      )
    ),
    yld_share_text = paste0(
      format_lancet_percent(yld_share_dalys_2000, digits = 2),
      " \u2192 ",
      format_lancet_percent(yld_share_dalys_2022, digits = 2)
    ),
    ratio_2022_text =
      format_lancet_number(yll_yld_ratio_2022, digits = 2),
    component_pattern = dplyr::case_when(
      yll_percent_change > 0 & yld_percent_change > 0 ~
        "YLL \u2191; YLD \u2191",
      yll_percent_change < 0 & yld_percent_change > 0 ~
        "YLL \u2193; YLD \u2191",
      yll_percent_change < 0 & yld_percent_change < 0 ~
        "YLL \u2193; YLD \u2193",
      yll_percent_change > 0 & yld_percent_change < 0 ~
        "YLL \u2191; YLD \u2193",
      TRUE ~
        "Mixed"
    )
  ) %>%
  dplyr::arrange(disease) %>%
  dplyr::mutate(
    row = dplyr::row_number(),
    y = dplyr::case_when(
      row == 1 ~ 3,
      row == 2 ~ 2,
      row == 3 ~ 1,
      TRUE ~ NA_real_
    )
  )

fig1d_header <- tibble::tibble(
  x = c(0.02, 0.42, 0.67, 0.86),
  y = 4,
  label = c(
    "Disease",
    "YLD share of DALYs\n2000 \u2192 2022",
    "YLL:YLD\nratio, 2022",
    "Component\npattern"
  ),
  hjust = c(0, 0.5, 0.5, 0.5),
  fontface = "bold",
  size = c(3.2, 3.1, 3.1, 3.1)
)

fig1d_body <- dplyr::bind_rows(
  fig1d_table %>%
    dplyr::transmute(
      x = 0.02,
      y = y,
      label = as.character(disease),
      hjust = 0,
      fontface = dplyr::if_else(
        disease == "Multiple myeloma",
        "bold",
        "plain"
      ),
      size = 3.1
    ),
  
  fig1d_table %>%
    dplyr::transmute(
      x = 0.42,
      y = y,
      label = yld_share_text,
      hjust = 0.5,
      fontface = "plain",
      size = 3.1
    ),
  
  fig1d_table %>%
    dplyr::transmute(
      x = 0.67,
      y = y,
      label = ratio_2022_text,
      hjust = 0.5,
      fontface = "plain",
      size = 3.1
    ),
  
  fig1d_table %>%
    dplyr::transmute(
      x = 0.86,
      y = y,
      label = component_pattern,
      hjust = 0.5,
      fontface = "plain",
      size = 3.1
    )
)

p1d <- ggplot2::ggplot() +
  ggplot2::annotate(
    "rect",
    xmin = 0,
    xmax = 1,
    ymin = 3.55,
    ymax = 4.45,
    fill = "grey95",
    colour = NA
  ) +
  ggplot2::geom_hline(
    yintercept = c(3.5, 2.5, 1.5, 0.5),
    colour = "grey85",
    linewidth = 0.3
  ) +
  ggplot2::geom_text(
    data = fig1d_header,
    ggplot2::aes(
      x = x,
      y = y,
      label = label,
      hjust = hjust,
      fontface = fontface,
      size = size
    ),
    lineheight = 0.9
  ) +
  ggplot2::geom_text(
    data = fig1d_body,
    ggplot2::aes(
      x = x,
      y = y,
      label = label,
      hjust = hjust,
      fontface = fontface,
      size = size
    )
  ) +
  ggplot2::scale_size_identity() +
  ggplot2::coord_cartesian(
    xlim = c(0, 1),
    ylim = c(0.45, 4.45),
    clip = "off"
  ) +
  ggplot2::labs(
    x = NULL,
    y = NULL
  ) +
  ggplot2::theme_void() +
  ggplot2::theme(
    plot.margin = ggplot2::margin(4, 8, 4, 8)
  )

fig1_main <- p1a / (p1b | p1c) / p1d +
  patchwork::plot_layout(
    heights = c(1.1, 1, 0.9)
  ) +
  patchwork::plot_annotation(
    tag_levels = "a",
    caption = paste0("Panels a-c: ", expected_n_primary_countries,
      " countries. Panel d: common ", length(comparator_iso3),
      "-country disease-comparison panel.\nRomania comparator estimates are absent from the supplied age-standardised export.")
  ) &
  ggplot2::theme(
    plot.tag =
      ggplot2::element_text(
        face = "bold"
      )
  )


### Main Figure 2
### Regional trajectories and country-level ratio heterogeneity

if (!exists("format_lancet_number")) {
  format_lancet_number <- function(x, digits = 1) {
    out <- ifelse(
      is.na(x),
      "NA",
      sprintf(paste0("%.", digits, "f"), x)
    )
    
    stringr::str_replace_all(out, "\\.", "·")
  }
}

### Regional line panels

regional_2022_labels <- regional_trends %>%
  dplyr::filter(year == 2022)

p2a <- ggplot2::ggplot(
  regional_trends,
  ggplot2::aes(
    x = year,
    y = yll_rate,
    colour = region
  )
) +
  ggplot2::geom_line(
    linewidth = 0.9
  ) +
  ggplot2::geom_point(
    data = regional_2022_labels,
    size = 1.8
  ) +
  ggplot2::scale_colour_manual(
    values = region_colours,
    name = NULL
  ) +
  ggplot2::scale_x_continuous(
    breaks = c(2000, 2005, 2010, 2015, 2020),
    limits = c(2000, 2022),
    expand = ggplot2::expansion(mult = c(0.01, 0.04))
  ) +
  ggplot2::labs(
    x = NULL,
    y = "YLL rate"
  ) +
  theme_mm(
    base_size = 9.5
  ) +
  ggplot2::theme(
    legend.position = "top",
    axis.title.y = ggplot2::element_text(face = "bold")
  )

p2b <- ggplot2::ggplot(
  regional_trends,
  ggplot2::aes(
    x = year,
    y = yld_rate,
    colour = region
  )
) +
  ggplot2::geom_line(
    linewidth = 0.9
  ) +
  ggplot2::geom_point(
    data = regional_2022_labels,
    size = 1.8
  ) +
  ggplot2::scale_colour_manual(
    values = region_colours,
    name = NULL
  ) +
  ggplot2::scale_x_continuous(
    breaks = c(2000, 2005, 2010, 2015, 2020),
    limits = c(2000, 2022),
    expand = ggplot2::expansion(mult = c(0.01, 0.04))
  ) +
  ggplot2::labs(
    x = NULL,
    y = "YLD rate"
  ) +
  theme_mm(
    base_size = 9.5
  ) +
  ggplot2::theme(
    legend.position = "none",
    axis.title.y = ggplot2::element_text(face = "bold")
  )

p2c <- ggplot2::ggplot(
  regional_trends,
  ggplot2::aes(
    x = year,
    y = mean_country_yll_yld_ratio,
    colour = region
  )
) +
  ggplot2::geom_line(
    linewidth = 0.9
  ) +
  ggplot2::geom_point(
    data = regional_2022_labels,
    size = 1.8
  ) +
  ggplot2::scale_colour_manual(
    values = region_colours,
    name = NULL
  ) +
  ggplot2::scale_x_continuous(
    breaks = c(2000, 2005, 2010, 2015, 2020),
    limits = c(2000, 2022),
    expand = ggplot2::expansion(mult = c(0.01, 0.04))
  ) +
  ggplot2::labs(
    x = "Year",
    y = "YLL:YLD ratio"
  ) +
  theme_mm(
    base_size = 9.5
  ) +
  ggplot2::theme(
    legend.position = "none",
    axis.title.y = ggplot2::element_text(face = "bold")
  )

### Country-level YLL:YLD ratio dumbbell

country_ratio_plot_data <- country_change %>%
  dplyr::mutate(
    country = forcats::fct_reorder(
      country,
      yll_yld_ratio_2022
    )
  )

ratio_x_max <- max(
  country_ratio_plot_data$yll_yld_ratio_2000,
  country_ratio_plot_data$yll_yld_ratio_2022,
  na.rm = TRUE
) * 1.05

p2d <- ggplot2::ggplot(
  country_ratio_plot_data
) +
  ggplot2::geom_segment(
    ggplot2::aes(
      x = yll_yld_ratio_2000,
      xend = yll_yld_ratio_2022,
      y = country,
      yend = country
    ),
    colour = "grey75",
    linewidth = 0.65
  ) +
  ggplot2::geom_point(
    ggplot2::aes(
      x = yll_yld_ratio_2000,
      y = country
    ),
    colour = "grey45",
    size = 1.5
  ) +
  ggplot2::geom_point(
    ggplot2::aes(
      x = yll_yld_ratio_2022,
      y = country,
      colour = region
    ),
    size = 2
  ) +
  ggplot2::scale_colour_manual(
    values = region_colours,
    name = NULL
  ) +
  ggplot2::scale_x_continuous(
    limits = c(0, ratio_x_max),
    breaks = seq(0, ceiling(ratio_x_max / 10) * 10, by = 10),
    expand = c(0, 0)
  ) +
  ggplot2::labs(
    x = "YLL:YLD ratio",
    y = NULL,
    caption = "Grey dots indicate 2000; coloured dots indicate 2022."
  ) +
  theme_mm(
    base_size = 7.7
  ) +
  ggplot2::theme(
    legend.position = "none",
    axis.text.y = ggplot2::element_text(size = 6.8),
    plot.caption = ggplot2::element_text(
      hjust = 0,
      colour = "grey35",
      size = 7.2
    )
  )

p2b <- p2b + ggplot2::guides(colour = "none")
p2c <- p2c + ggplot2::guides(colour = "none")
p2d <- p2d + ggplot2::guides(colour = "none")

fig2_main <- ((p2a / p2b / p2c) | p2d) +
  patchwork::plot_layout(
    widths = c(1.0, 1.35),
    guides = "collect"
  ) +
  patchwork::plot_annotation(
    tag_levels = "a"
  ) &
  ggplot2::theme(
    plot.tag = ggplot2::element_text(face = "bold"),
    legend.position = "bottom"
  )


### Main Figure 3
### Country-level joint change in YLL and YLD

fig3_label_data <- dplyr::bind_rows(
  country_change %>%
    dplyr::slice_min(yll_percent_change, n = 2, with_ties = FALSE),
  country_change %>%
    dplyr::slice_max(yll_percent_change, n = 2, with_ties = FALSE),
  country_change %>%
    dplyr::slice_min(yld_percent_change, n = 2, with_ties = FALSE),
  country_change %>%
    dplyr::slice_max(yld_percent_change, n = 2, with_ties = FALSE)
) %>%
  dplyr::distinct(
    iso3,
    .keep_all = TRUE
  )

### Explicit axis limits so the bottom-left quadrant is visible

fig3_x_min <- min(
  -35,
  floor(min(country_change$yll_percent_change, na.rm = TRUE) / 10) * 10
)

fig3_x_max <- max(
  175,
  ceiling(max(country_change$yll_percent_change, na.rm = TRUE) / 25) * 25
)

fig3_y_min <- min(
  -25,
  floor(min(country_change$yld_percent_change, na.rm = TRUE) / 10) * 10 - 5
)

fig3_y_max <- max(
  350,
  ceiling(max(country_change$yld_percent_change, na.rm = TRUE) / 50) * 50
)

fig3_quadrant_labels <- tibble::tibble(
  label = c(
    "YLL decreased\nYLD increased",
    "Both increased",
    "Both decreased"
  ),
  x = c(
    fig3_x_min + 0.10 * (fig3_x_max - fig3_x_min),
    fig3_x_max - 0.18 * (fig3_x_max - fig3_x_min),
    fig3_x_min + 0.10 * (fig3_x_max - fig3_x_min)
  ),
  y = c(
    fig3_y_max - 0.13 * (fig3_y_max - fig3_y_min),
    fig3_y_max - 0.13 * (fig3_y_max - fig3_y_min),
    fig3_y_min + 0.32 * (0 - fig3_y_min)
  )
)

fig3_main <- ggplot2::ggplot(
  country_change,
  ggplot2::aes(
    x = yll_percent_change,
    y = yld_percent_change,
    colour = region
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
  ggplot2::geom_abline(
    intercept = 0,
    slope = 1,
    linetype = "dotdash",
    colour = "grey45",
    linewidth = 0.45
  ) +
  ggplot2::annotate(
    "label",
    x = 85,
    y = 105,
    label = "Equal relative change\nYLL:YLD ratio unchanged",
    size = 2.6,
    lineheight = 0.9,
    fill = "white",
    colour = "grey30",
    linewidth = 0.15
  ) +
  ggplot2::geom_label(
    data = fig3_quadrant_labels,
    ggplot2::aes(
      x = x,
      y = y,
      label = label
    ),
    inherit.aes = FALSE,
    fill = "white",
    colour = "grey35",
    linewidth = 0.15,
    alpha = 0.90,
    size = 2.7,
    lineheight = 0.9
  ) +
  ggplot2::geom_point(
    size = 2.6,
    alpha = 0.9
  ) +
  ggrepel::geom_text_repel(
    seed = 20260929,
    data = fig3_label_data,
    ggplot2::aes(
      label = country
    ),
    size = 2.6,
    max.overlaps = Inf,
    show.legend = FALSE
  ) +
  ggplot2::scale_colour_manual(
    values = region_colours,
    name = NULL
  ) +
  ggplot2::scale_x_continuous(
    limits = c(fig3_x_min, fig3_x_max),
    breaks = seq(-50, 200, by = 50),
    labels = function(x) paste0(x, "%")
  ) +
  ggplot2::scale_y_continuous(
    limits = c(fig3_y_min, fig3_y_max),
    breaks = seq(0, fig3_y_max, by = 100),
    labels = function(x) paste0(x, "%")
  ) +
  ggplot2::labs(
    x = "Change in age-standardised YLL rate, 2000-2022",
    y = "Change in age-standardised YLD rate, 2000-2022"
  ) +
  theme_mm(
    base_size = 10
  ) +
  ggplot2::theme(
    legend.position = "top"
  )

### Main Figure 4
### Health expenditure and burden composition

health_exp_region_term <- health_exp_regression_results %>%
  dplyr::filter(
    model == "Region-adjusted ratio model",
    term == "log_health_exp_pc_ppp"
  ) %>%
  dplyr::slice(1)

health_exp_annotation <- paste0(
  "Pearson r = ",
  format_lancet_number(
    health_exp_correlation_2022$pearson_r,
    digits = 2
  ),
  "\nSpearman \u03c1 = ",
  format_lancet_number(
    health_exp_correlation_2022$spearman_rho,
    digits = 2
  ),
  "\nRegion-adjusted \u03b2 = ",
  format_lancet_number(
    health_exp_region_term$estimate,
    digits = 2
  )
)

health_exp_label_data <- dplyr::bind_rows(
  health_exp_2022 %>%
    dplyr::slice_min(health_exp_pc_ppp, n = 1, with_ties = FALSE),
  health_exp_2022 %>%
    dplyr::slice_max(health_exp_pc_ppp, n = 1, with_ties = FALSE),
  health_exp_2022 %>%
    dplyr::slice_min(yll_yld_ratio, n = 1, with_ties = FALSE),
  health_exp_2022 %>%
    dplyr::slice_max(yll_yld_ratio, n = 1, with_ties = FALSE),
  health_exp_influence %>%
    dplyr::slice_head(n = 3) %>%
    dplyr::select(
      iso3,
      country,
      region,
      health_exp_pc_ppp,
      yll_yld_ratio
    )
) %>%
  dplyr::distinct(
    iso3,
    .keep_all = TRUE
  )
# Predict before the log-axis transformation; the ribbon uses HC3 covariance.
health_exp_curve <- data.frame(
  health_exp_pc_ppp = exp(seq(log(min(health_exp_2022$health_exp_pc_ppp)),
                            log(max(health_exp_2022$health_exp_pc_ppp)), length.out = 200)))
health_exp_curve$log_health_exp_pc_ppp <- log(health_exp_curve$health_exp_pc_ppp)
curve_design <- stats::model.matrix(stats::delete.response(stats::terms(fit_health_unadjusted)), health_exp_curve)
curve_vcov <- sandwich::vcovHC(fit_health_unadjusted, type = "HC3")
health_exp_curve$estimate <- as.numeric(stats::predict(fit_health_unadjusted, newdata = health_exp_curve))
curve_se <- sqrt(rowSums((curve_design %*% curve_vcov) * curve_design))
curve_critical <- stats::qt(.975, df = stats::df.residual(fit_health_unadjusted))
health_exp_curve$conf_low <- health_exp_curve$estimate - curve_critical * curve_se
health_exp_curve$conf_high <- health_exp_curve$estimate + curve_critical * curve_se
write_table(health_exp_curve, "table_health_expenditure_unadjusted_curve.csv")

fig4_main <- ggplot2::ggplot(
  health_exp_2022,
  ggplot2::aes(
    x = health_exp_pc_ppp,
    y = yll_yld_ratio,
    colour = region
  )
) +
  ggplot2::geom_ribbon(data = health_exp_curve,
    mapping = ggplot2::aes(x = health_exp_pc_ppp, ymin = conf_low, ymax = conf_high),
    inherit.aes = FALSE, fill = "grey75", alpha = 0.25) +
  ggplot2::geom_line(data = health_exp_curve,
    mapping = ggplot2::aes(x = health_exp_pc_ppp, y = estimate),
    inherit.aes = FALSE, colour = "grey30", linewidth = 0.8) +
  ggplot2::geom_point(
    size = 2.6,
    alpha = 0.9
  ) +
  ggrepel::geom_text_repel(
    seed = 20260929,
    data = health_exp_label_data,
    ggplot2::aes(
      label = country
    ),
    size = 2.6,
    max.overlaps = Inf,
    show.legend = FALSE
  ) +
  ggplot2::annotate(
    "label",
    x = min(health_exp_2022$health_exp_pc_ppp, na.rm = TRUE) * 1.08,
    y = max(health_exp_2022$yll_yld_ratio, na.rm = TRUE) * 0.97,
    label = health_exp_annotation,
    hjust = 0,
    vjust = 1,
    size = 3,
    lineheight = 0.95,
    fill = "white",
    colour = "grey20",
    linewidth = 0.2
  ) +
  ggplot2::scale_colour_manual(
    values = region_colours,
    name = NULL
  ) +
  ggplot2::scale_x_log10(
    labels = scales::label_number(
      big.mark = ","
    )
  ) +
  ggplot2::labs(
    x = "Current health expenditure per capita, PPP",
    y = "YLL:YLD ratio in 2022",
    caption = paste0("Line and shading: unadjusted model and pointwise 95% HC3 confidence band.\n",
      "Annotation: region-adjusted coefficient. n = ", nrow(health_exp_2022),
      ". Missing observed PPP: ", paste(setdiff(df_both_clean$country[df_both_clean$year == 2022],
                                               health_exp_2022$country), collapse = ", "),
      ".\nCountry-level association conditional on GBD point estimates.")
  ) +
  theme_mm(
    base_size = 10
  ) +
  ggplot2::theme(
    legend.position = "top",
    plot.caption = ggplot2::element_text(
      hjust = 0,
      colour = "grey35",
      size = 8
    )
  )

# ---
# Supplementary figures
# ---

p_s1_estimand_yll <- ggplot2::ggplot(
  estimand_sensitivity,
  ggplot2::aes(
    x = year,
    y = yll_rate,
    linetype = estimand
  )
) +
  ggplot2::geom_line(
    linewidth = 0.9
  ) +
  ggplot2::labs(
    x = "Year",
    y = "Age-standardised YLL rate per 100,000",
    linetype = NULL
  ) +
  theme_mm(
    base_size = 10
  )

p_s2_estimand_yld <- ggplot2::ggplot(
  estimand_sensitivity,
  ggplot2::aes(
    x = year,
    y = yld_rate,
    linetype = estimand
  )
) +
  ggplot2::geom_line(
    linewidth = 0.9
  ) +
  ggplot2::labs(
    x = "Year",
    y = "Age-standardised YLD rate per 100,000",
    linetype = NULL
  ) +
  theme_mm(
    base_size = 10
  )

p_s3_estimand_share <- ggplot2::ggplot(
  estimand_sensitivity,
  ggplot2::aes(
    x = year,
    y = yld_share_dalys,
    linetype = estimand
  )
) +
  ggplot2::geom_line(
    linewidth = 0.9
  ) +
  ggplot2::scale_y_continuous(
    labels =
      scales::percent_format(
        accuracy = 0.1
      )
  ) +
  ggplot2::labs(
    x = "Year",
    y = "Mean country-level YLD share of DALYs",
    linetype = NULL
  ) +
  theme_mm(
    base_size = 10
  )

p_s4_estimand_ratio <- ggplot2::ggplot(
  estimand_sensitivity,
  ggplot2::aes(
    x = year,
    y = yll_yld_ratio,
    linetype = estimand
  )
) +
  ggplot2::geom_line(
    linewidth = 0.9
  ) +
  ggplot2::labs(
    x = "Year",
    y = "Mean country-level YLL:YLD ratio",
    linetype = NULL
  ) +
  theme_mm(
    base_size = 10
  )

dispersion_long <- inequality_dispersion %>%
  tidyr::pivot_longer(
    cols = -year,
    names_to = c("component", "metric"),
    names_pattern = "(.*)_(sd|iqr)",
    values_to = "value"
  ) %>%
  dplyr::mutate(
    component = dplyr::recode(
      component,
      yll = "YLL rate",
      yld = "YLD rate",
      ratio = "YLL:YLD ratio"
    ),
    metric = dplyr::recode(
      metric,
      sd = "SD",
      iqr = "IQR"
    )
  )

p_s6_dispersion <- ggplot2::ggplot(
  dispersion_long,
  ggplot2::aes(
    x = year,
    y = value,
    linetype = metric
  )
) +
  ggplot2::geom_line(
    linewidth = 0.9
  ) +
  ggplot2::facet_wrap(
    ~ component,
    scales = "free_y",
    ncol = 1
  ) +
  ggplot2::labs(
    x = "Year",
    y = NULL,
    linetype = NULL
  ) +
  theme_mm(
    base_size = 10
  )

p_s7_sex_yll <- ggplot2::ggplot(
  sex_summary,
  ggplot2::aes(
    x = year,
    y = yll_rate,
    linetype = sex
  )
) +
  ggplot2::geom_line(
    linewidth = 0.9
  ) +
  ggplot2::labs(
    x = "Year",
    y = "Age-standardised YLL rate per 100,000",
    linetype = NULL
  ) +
  theme_mm(
    base_size = 10
  )

p_s8_sex_yld <- ggplot2::ggplot(
  sex_summary,
  ggplot2::aes(
    x = year,
    y = yld_rate,
    linetype = sex
  )
) +
  ggplot2::geom_line(
    linewidth = 0.9
  ) +
  ggplot2::labs(
    x = "Year",
    y = "Age-standardised YLD rate per 100,000",
    linetype = NULL
  ) +
  theme_mm(
    base_size = 10
  )

p_s9_leave_one_out <- leave_one_country_out %>%
  tidyr::pivot_longer(
    cols = c(
      yll_percent_change,
      yld_percent_change,
      ratio_percent_change
    ),
    names_to = "measure",
    values_to = "percent_change"
  ) %>%
  dplyr::mutate(
    measure = dplyr::recode(
      measure,
      yll_percent_change =
        "YLL rate",
      yld_percent_change =
        "YLD rate",
      ratio_percent_change =
        "YLL:YLD ratio"
    )
  ) %>%
  ggplot2::ggplot(
    ggplot2::aes(
      x = percent_change,
      y = forcats::fct_reorder(
        dropped_country,
        percent_change
      )
    )
  ) +
  ggplot2::geom_point(
    size = 1.8
  ) +
  ggplot2::facet_wrap(
    ~ measure,
    scales = "free_x",
    ncol = 1
  ) +
  ggplot2::labs(
    x = "Relative change after excluding one country (%)",
    y = "Excluded country"
  ) +
  theme_mm(
    base_size = 8.5
  )

p_s10_health_influence <- ggplot2::ggplot(
  health_exp_influence,
  ggplot2::aes(
    x = leverage,
    y = cooks_distance,
    label = country,
    colour = region
  )
) +
  ggplot2::geom_point(
    size = 2.4
  ) +
  ggrepel::geom_text_repel(
    seed = 20260929,
    size = 2.5,
    max.overlaps = 20,
    show.legend = FALSE
  ) +
  ggplot2::scale_colour_manual(
    values = region_colours,
    name = NULL
  ) +
  ggplot2::labs(
    x = "Leverage",
    y = "Cook's distance"
  ) +
  theme_mm(
    base_size = 10
  ) +
  ggplot2::theme(
    legend.position = "top"
  )

p_s11_health_leave_one_out <- ggplot2::ggplot(
  health_exp_leave_one_out,
  ggplot2::aes(
    x = estimate,
    y = forcats::fct_reorder(
      dropped_country,
      estimate
    )
  )
) +
  ggplot2::geom_errorbarh(
    ggplot2::aes(
      xmin = conf_low,
      xmax = conf_high
    ),
    height = 0.15
  ) +
  ggplot2::geom_point(
    size = 1.8
  ) +
  ggplot2::geom_vline(
    xintercept = 0,
    linetype = "dashed",
    colour = "grey60"
  ) +
  ggplot2::labs(
    x = "Coefficient for log PPP health expenditure",
    y = "Excluded country"
  ) +
  theme_mm(
    base_size = 8.5
  )

p_s12_model_residuals <- ggplot2::ggplot(
  model_diagnostic_data,
  ggplot2::aes(
    x = fitted,
    y = residual
  )
) +
  ggplot2::geom_hline(
    yintercept = 0,
    linetype = "dashed",
    colour = "grey60"
  ) +
  ggplot2::geom_point(
    alpha = 0.45,
    size = 1
  ) +
  ggplot2::facet_wrap(
    ~ model,
    scales = "free_x",
    ncol = 1
  ) +
  ggplot2::labs(
    x = "Fitted value",
    y = "Normalised residual"
  ) +
  theme_mm(
    base_size = 10
  )

p_s13_model_qq <- ggplot2::ggplot(
  model_diagnostic_data,
  ggplot2::aes(
    sample = residual
  )
) +
  ggplot2::stat_qq(
    alpha = 0.45,
    size = 1
  ) +
  ggplot2::stat_qq_line() +
  ggplot2::facet_wrap(
    ~ model,
    scales = "free",
    ncol = 1
  ) +
  ggplot2::labs(
    x = "Theoretical quantiles",
    y = "Observed quantiles"
  ) +
  theme_mm(
    base_size = 10
  )

p_s14_incidence <- ggplot2::ggplot(
  incidence_cross_source,
  ggplot2::aes(
    x = gbd_value,
    y = external_value,
    label = country,
    colour = region
  )
) +
  ggplot2::geom_smooth(
    mapping = ggplot2::aes(x = gbd_value, y = external_value),
    inherit.aes = FALSE,
    method = "lm",
    se = FALSE,
    colour = "grey30"
  ) +
  ggplot2::geom_point(
    size = 2.4
  ) +
  ggrepel::geom_text_repel(
    seed = 20260929,
    size = 2.5,
    max.overlaps = 15,
    show.legend = FALSE
  ) +
  ggplot2::scale_colour_manual(
    values = region_colours,
    name = NULL
  ) +
  ggplot2::labs(
    x = "GBD incidence rate, age-standardised per 100,000",
    y = "GLOBOCAN incidence ASR per 100,000"
  ) +
  theme_mm(
    base_size = 10
  )

p_s15_mortality <- ggplot2::ggplot(
  mortality_cross_source,
  ggplot2::aes(
    x = gbd_value,
    y = external_value,
    label = country,
    colour = region
  )
) +
  ggplot2::geom_smooth(
    mapping = ggplot2::aes(x = gbd_value, y = external_value),
    inherit.aes = FALSE,
    method = "lm",
    se = FALSE,
    colour = "grey30"
  ) +
  ggplot2::geom_point(
    size = 2.4
  ) +
  ggrepel::geom_text_repel(
    seed = 20260929,
    size = 2.5,
    max.overlaps = 15,
    show.legend = FALSE
  ) +
  ggplot2::scale_colour_manual(
    values = region_colours,
    name = NULL
  ) +
  ggplot2::labs(
    x = "GBD mortality rate, age-standardised per 100,000",
    y = "GLOBOCAN mortality ASR per 100,000"
  ) +
  theme_mm(
    base_size = 10
  )

p_s16_prevalence <- ggplot2::ggplot(
  prevalence_cross_source,
  ggplot2::aes(
    x = gbd_value,
    y = external_value,
    label = country,
    colour = region
  )
) +
  ggplot2::geom_smooth(
    mapping = ggplot2::aes(x = gbd_value, y = external_value),
    inherit.aes = FALSE,
    method = "lm",
    se = TRUE,
    colour = "grey30",
    fill = "grey75",
    alpha = 0.25
  ) +
  ggplot2::geom_point(
    size = 2.4
  ) +
  ggrepel::geom_text_repel(
    seed = 20260929,
    size = 2.5,
    max.overlaps = 20,
    show.legend = FALSE
  ) +
  ggplot2::scale_colour_manual(
    values = region_colours,
    name = NULL
  ) +
  ggplot2::labs(
    x = "GBD prevalence rate, age-standardised per 100,000",
    y = "ECIS prevalence ASR per 100,000"
  ) +
  theme_mm(
    base_size = 10
  )

controls_long <- controls_europe %>%
  dplyr::select(
    cause,
    year,
    yll_rate,
    yld_rate
  ) %>%
  tidyr::pivot_longer(
    cols = c(
      yll_rate,
      yld_rate
    ),
    names_to = "component",
    values_to = "rate"
  ) %>%
  dplyr::mutate(
    component = dplyr::recode(
      component,
      yll_rate =
        "Years of life lost",
      yld_rate =
        "Years lived with disability"
    )
  )

p_s17_comparator_components <- ggplot2::ggplot(
  controls_long,
  ggplot2::aes(
    x = year,
    y = rate,
    linetype = component
  )
) +
  ggplot2::geom_line(
    linewidth = 0.9
  ) +
  ggplot2::scale_y_log10() +
  ggplot2::facet_wrap(
    ~ cause,
    scales = "free_y",
    ncol = 1
  ) +
  ggplot2::labs(
    x = "Year",
    y = "Age-standardised rate, log scale",
    linetype = NULL
  ) +
  theme_mm(
    base_size = 10
  )

# ---
# Save figures
# ---

obsolete_figure_files <- here::here(
  "outputs",
  "figures",
  c(
    "figure_s5_country_yll_yld_ratio_2000_2022.pdf",
    "figure_s6_between_country_dispersion.pdf",
    "figure_s7_sex_specific_yll_trajectories.pdf",
    "figure_s8_sex_specific_yld_trajectories.pdf",
    "figure_s9_leave_one_country_out_component_sensitivity.pdf",
    "figure_s10_health_expenditure_influence_diagnostics.pdf",
    "figure_s11_health_expenditure_leave_one_country_out.pdf",
    "figure_s12_longitudinal_model_residuals.pdf",
    "figure_s13_longitudinal_model_qq_plots.pdf",
    "figure_s14_gbd_globocan_incidence_cross_source.pdf",
    "figure_s15_gbd_globocan_mortality_cross_source.pdf",
    "figure_s16_gbd_ecis_prevalence_cross_source.pdf",
    "figure_s17_comparator_disease_components.pdf"
  )
)

unlink(
  obsolete_figure_files[file.exists(obsolete_figure_files)]
)

save_plot_pdf(
  fig1_main,
  "figure_1_yll_yld_and_yld_share_trajectories.pdf",
  width = 7.5,
  height = 8
)

save_plot_pdf(
  fig2_main,
  "figure_2_regional_and_country_ratio_heterogeneity.pdf",
  width = 8.5,
  height = 9.5
)

save_plot_pdf(
  fig3_main,
  "figure_3_country_joint_change_yll_yld.pdf",
  width = 7.5,
  height = 6
)

save_plot_pdf(
  fig4_main,
  "figure_4_health_expenditure_ppp_yll_yld_ratio_2022.pdf",
  width = 7.5,
  height = 5.5
)

save_plot_pdf(
  p_s1_estimand_yll,
  "figure_s1_equal_country_vs_population_weighted_yll.pdf",
  width = 7.5,
  height = 5
)

save_plot_pdf(
  p_s2_estimand_yld,
  "figure_s2_equal_country_vs_population_weighted_yld.pdf",
  width = 7.5,
  height = 5
)

save_plot_pdf(
  p_s3_estimand_share,
  "figure_s3_equal_country_vs_population_weighted_yld_share.pdf",
  width = 7.5,
  height = 5
)

save_plot_pdf(
  p_s4_estimand_ratio,
  "figure_s4_equal_country_vs_population_weighted_ratio.pdf",
  width = 7.5,
  height = 5
)

save_plot_pdf(
  p_s6_dispersion,
  "figure_s5_between_country_dispersion_yll_yld_ratio.pdf",
  width = 7.5,
  height = 8
)

save_plot_pdf(
  p_s17_comparator_components,
  "figure_s6_comparator_disease_yll_yld_trajectories.pdf",
  width = 7.5,
  height = 7
)

save_plot_pdf(
  p_s10_health_influence,
  "figure_s7_health_expenditure_influence_diagnostics.pdf",
  width = 7.5,
  height = 5
)

save_plot_pdf(
  p_s11_health_leave_one_out,
  "figure_s8_health_expenditure_leave_one_country_out.pdf",
  width = 7.5,
  height = 8
)

save_plot_pdf(
  p_s7_sex_yll,
  "figure_s9_sex_specific_yll_trajectories.pdf",
  width = 7.5,
  height = 5
)

save_plot_pdf(
  p_s8_sex_yld,
  "figure_s10_sex_specific_yld_trajectories.pdf",
  width = 7.5,
  height = 5
)

save_plot_pdf(
  p_s12_model_residuals,
  "figure_s11_longitudinal_model_residual_diagnostics.pdf",
  width = 7.5,
  height = 8
)

save_plot_pdf(
  p_s13_model_qq,
  "figure_s12_longitudinal_model_qq_plots.pdf",
  width = 7.5,
  height = 8
)

save_plot_pdf(
  p_s9_leave_one_out,
  "figure_s13_leave_one_country_out_component_sensitivity.pdf",
  width = 7.5,
  height = 11
)

save_plot_pdf(
  p_s14_incidence,
  "figure_s14_gbd_globocan_incidence_cross_source.pdf",
  width = 7.5,
  height = 5
)

save_plot_pdf(
  p_s15_mortality,
  "figure_s15_gbd_globocan_mortality_cross_source.pdf",
  width = 7.5,
  height = 5
)

save_plot_pdf(
  p_s16_prevalence,
  "figure_s16_gbd_ecis_prevalence_cross_source.pdf",
  width = 7.5,
  height = 5
)

# ---
# Save tables
# ---

obsolete_table_files <- here::here(
  "outputs",
  "tables",
  c(
    "table_s5_longitudinal_model_based_changes.csv",
    "table_s6_longitudinal_model_fixed_effects.csv",
    "table_s7_longitudinal_model_diagnostics.csv",
    "table_s8_sex_specific_component_summary_2000_2022.csv",
    "table_s9_health_expenditure_correlation_2022.csv",
    "table_s10_health_expenditure_regression_results.csv",
    "table_s11_health_expenditure_model_fit.csv",
    "table_s12_health_expenditure_influence.csv",
    "table_s13_health_expenditure_leave_one_country_out.csv",
    "table_s14_nominal_health_expenditure_sensitivity.csv",
    "table_s15_gdp_ppp_sensitivity.csv",
    "table_s16_external_source_comparison_statistics.csv",
    "table_s17_comparator_disease_summary_2000_2022.csv"
  )
)

unlink(
  obsolete_table_files[file.exists(obsolete_table_files)]
)

write_table(
  europe_equal_country,
  "table_europe_equal_country_trends.csv"
)

write_table(
  europe_population_weighted,
  "table_europe_population_weighted_trends.csv"
)

write_table(
  country_pattern_counts,
  "table_country_component_pattern_counts.csv"
)

write_table(
  leave_one_country_out,
  "table_leave_one_country_out_component_sensitivity.csv"
)

write_table(
  estimand_sensitivity,
  "table_estimand_sensitivity_trajectories.csv"
)
write_table(burden_aggregation_sensitivity, "table_burden_aggregation_sensitivity.csv")

write_table(
  inequality_dispersion,
  "table_between_country_dispersion.csv"
)

write_table(
  model_diagnostic_data,
  "table_longitudinal_model_diagnostic_data.csv"
)

write_table(
  incidence_cross_source,
  "table_gbd_globocan_incidence_cross_source_data.csv"
)

write_table(
  mortality_cross_source,
  "table_gbd_globocan_mortality_cross_source_data.csv"
)

write_table(
  prevalence_cross_source,
  "table_gbd_ecis_prevalence_cross_source_data.csv"
)

write_table(
  table_s2_european_burden_estimates_2000_2022,
  "table_s2_european_burden_estimates_2000_2022.csv"
)

write_table(
  regional_endpoint_summary,
  "table_s3_regional_yll_yld_summary_2000_2022.csv"
)

write_table(
  country_change,
  "table_s4_country_component_changes_2000_2022.csv"
)

write_table(
  comparator_summary_2000_2022,
  "table_s5_comparator_disease_burden_summary_2000_2022.csv"
)

write_table(
  health_exp_correlation_2022,
  "table_s6_health_expenditure_correlations_2022.csv"
)

write_table(
  health_exp_regression_results,
  "table_s7_health_expenditure_regression_results_2022.csv"
)

write_table(
  health_exp_model_fit,
  "table_s8_health_expenditure_model_fit.csv"
)

write_table(
  health_exp_influence,
  "table_s9_health_expenditure_influence_diagnostics.csv"
)

write_table(
  health_exp_leave_one_out,
  "table_s10_health_expenditure_leave_one_country_out.csv"
)

write_table(
  nominal_health_exp_sensitivity_results,
  "table_s11_nominal_health_expenditure_sensitivity.csv"
)

write_table(
  gdp_sensitivity_results,
  "table_s12_gdp_per_capita_ppp_sensitivity.csv"
)

write_table(
  sex_endpoint_summary,
  "table_s13_sex_specific_component_summary_2000_2022.csv"
)

write_table(
  model_change_summary,
  "table_s14_longitudinal_model_based_changes.csv"
)

write_table(
  model_fixed_effects,
  "table_s15_longitudinal_mixed_model_fixed_effects.csv"
)

write_table(
  model_diagnostics,
  "table_s16_longitudinal_model_diagnostics.csv"
)

write_table(
  external_source_comparison_statistics,
  "table_s17_cross_source_comparison_statistics.csv"
)

# ---
# Run log
# ---

write_run_log(
  script_name = "06_analysis_main.R",
  notes = c(
    paste0(
      "Rows in analysis master: ",
      nrow(df_all)
    ),
    paste0(
      "Countries in primary both-sex analysis: ",
      expected_n_primary_countries
    ),
    paste0(
      "Countries in 2022 PPP health-expenditure analysis: ",
      nrow(health_exp_2022)
    ),
    "Equal-country and population-weighted estimands created: Yes",
    "Primary burden components: yll_rate and yld_rate",
    "Key secondary composition measure: yld_share_dalys",
    "Secondary ratio measure: yll_yld_ratio",
    "Nonlinear spline models with country-sex random intercepts and AR(1) fitted: Yes",
    "Approximate simulated ratio uncertainty removed: Yes",
    "Subjective country transition typology removed: Yes",
    "Therapy-era slope analysis removed: Yes",
    "Conventional SII/RII analysis removed from primary script: Yes",
    "External-source analyses renamed and expanded: Yes",
    "Supplementary figures and tables reordered to match manuscript Results sequence: Yes",
    "Old Supplementary Figure S5 country-ratio dumbbell moved into main Figure 2D: Yes"
  )
)

message("Main analysis completed.")
message("Primary figures and supplementary figures saved in manuscript order.")
message("Supplementary Figure S5 country-ratio dumbbell removed; content is now main Figure 2D.")
message("YLL and YLD are the co-primary analytical outcomes.")
message("PPP-adjusted health expenditure is the primary economic exposure.")
