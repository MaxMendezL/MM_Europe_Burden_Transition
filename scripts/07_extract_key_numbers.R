# The shifting burden of multiple myeloma in Europe
# 07. Extract headline numbers for manuscript

source("scripts/01_project_setup.R")

### Helpers

first_existing_path <- function(candidates, required = FALSE, label = "file") {
  candidates <- candidates[!is.na(candidates)]
  existing <- candidates[file.exists(candidates)]
  
  if (length(existing) > 0) {
    return(existing[[1]])
  }
  
  if (required) {
    stop(
      "Required ", label, " not found. Checked:\n",
      paste(candidates, collapse = "\n"),
      call. = FALSE
    )
  }
  
  NA_character_
}

read_required_csv <- function(path, label) {
  if (is.na(path) || !file.exists(path)) {
    stop("Missing required ", label, ": ", path, call. = FALSE)
  }
  
  readr::read_csv(path, show_col_types = FALSE) %>%
    janitor::clean_names()
}

read_optional_csv <- function(path) {
  if (is.na(path) || !file.exists(path)) {
    return(NULL)
  }
  
  readr::read_csv(path, show_col_types = FALSE) %>%
    janitor::clean_names()
}

fmt <- function(x, digits = 2) {
  if (length(x) == 0 || all(is.na(x))) {
    return("NA")
  }
  
  format(round(as.numeric(x[1]), digits), nsmall = digits, trim = TRUE)
}

fmt1 <- function(x) fmt(x, 1)
fmt2 <- function(x) fmt(x, 2)
fmt3 <- function(x) fmt(x, 3)

pick_col <- function(data, choices) {
  found <- choices[choices %in% names(data)]
  
  if (length(found) == 0) {
    return(NA_character_)
  }
  
  found[[1]]
}

pull_first <- function(data, col) {
  if (is.null(data) || is.na(col) || !col %in% names(data) || nrow(data) == 0) {
    return(NA_real_)
  }
  
  out <- data[[col]]
  
  if (length(out) == 0) {
    NA_real_
  } else {
    out[[1]]
  }
}

get_year_row <- function(data, year_value) {
  data %>%
    dplyr::filter(year == year_value) %>%
    dplyr::slice(1)
}

get_region_value <- function(region_summary, region_name, variable_name) {
  if (!variable_name %in% names(region_summary)) {
    return(NA_real_)
  }
  
  out <- region_summary %>%
    dplyr::filter(region == region_name) %>%
    dplyr::pull(.data[[variable_name]])
  
  if (length(out) == 0) {
    NA_real_
  } else {
    out[[1]]
  }
}

get_model_value <- function(model_table, term_name, variable_name) {
  if (
    is.null(model_table) ||
    !"term" %in% names(model_table) ||
    !variable_name %in% names(model_table)
  ) {
    return(NA_real_)
  }
  
  out <- model_table %>%
    dplyr::filter(term == term_name) %>%
    dplyr::slice(1) %>%
    dplyr::pull(.data[[variable_name]])
  
  if (length(out) == 0) {
    NA_real_
  } else {
    out[[1]]
  }
}

add_key <- function(section, metric, value, interpretation) {
  tibble::tibble(
    section = section,
    metric = metric,
    value = value,
    interpretation = interpretation
  )
}

### Paths

path_europe <- first_existing_path(
  c(
    here::here("outputs", "tables", "table_europe_overall_trends.csv"),
    here::here("outputs", "tables", "europe_overall_average_country_both.csv")
  ),
  required = TRUE,
  label = "Europe-wide trend table"
)

path_region <- first_existing_path(
  c(
    here::here("outputs", "tables", "table_s3_regional_summary_2000_2022.csv"),
    here::here("outputs", "tables", "table_region_summary_2000_2022.csv"),
    here::here("outputs", "tables", "table_1_region_summary_2000_2022.csv")
  ),
  required = TRUE,
  label = "regional summary table"
)

path_country <- first_existing_path(
  c(
    here::here("outputs", "tables", "table_country_change_2000_2022.csv"),
    here::here("outputs", "tables", "country_change_2000_2022.csv")
  ),
  required = TRUE,
  label = "country change table"
)

path_model <- first_existing_path(
  c(
    here::here("outputs", "tables", "table_s8_mixed_model_fixed_effects.csv"),
    here::here("outputs", "tables", "table_mixed_model_fixed_effects.csv"),
    here::here("outputs", "tables", "table_2_model_fixed_effects.csv")
  ),
  required = TRUE,
  label = "mixed model table"
)

path_log_model <- first_existing_path(
  c(
    here::here("outputs", "tables", "table_s9_log_scale_mixed_model_fixed_effects.csv"),
    here::here("outputs", "tables", "table_log_mixed_model_fixed_effects.csv")
  ),
  required = FALSE,
  label = "log-scale mixed model table"
)

path_external_concordance <- first_existing_path(
  c(
    here::here("outputs", "tables", "table_s12_external_source_concordance_statistics.csv"),
    here::here("outputs", "tables", "table_gbd_globocan_concordance_stats.csv"),
    here::here("outputs", "tables", "gbd_globocan_source_concordance_stats_2022.csv")
  ),
  required = TRUE,
  label = "external-source concordance table"
)

path_ecis_legacy <- first_existing_path(
  c(
    here::here("outputs", "tables", "table_ecis_prevalence_concordance_stats.csv"),
    here::here("outputs", "tables", "prevalence_concordance_stats_2020.csv")
  ),
  required = FALSE,
  label = "legacy ECIS concordance table"
)

path_sii <- first_existing_path(
  c(
    here::here("outputs", "tables", "table_s5_health_expenditure_inequality_metrics.csv"),
    here::here("outputs", "tables", "table_s_sii_by_year.csv"),
    here::here("outputs", "tables", "table_inequality_full_sii_rii.csv")
  ),
  required = FALSE,
  label = "health-expenditure inequality table"
)

path_sex_summary <- first_existing_path(
  c(
    here::here("outputs", "tables", "table_s7_sex_specific_summary_2000_2022.csv"),
    here::here("outputs", "tables", "table_sex_summary_2000_2022.csv")
  ),
  required = FALSE,
  label = "sex-specific summary table"
)

path_leave_one_out <- first_existing_path(
  c(
    here::here("outputs", "tables", "table_s10_leave_one_country_out.csv"),
    here::here("outputs", "tables", "table_s_leave_one_country_out.csv")
  ),
  required = FALSE,
  label = "leave-one-country-out table"
)

path_simulated_ui <- first_existing_path(
  c(
    here::here("outputs", "tables", "table_s11_simulated_ratio_uncertainty.csv"),
    here::here("outputs", "tables", "table_s_simulated_ratio_uncertainty.csv")
  ),
  required = FALSE,
  label = "simulated uncertainty table"
)

path_ratio_estimand <- first_existing_path(
  c(
    here::here("outputs", "tables", "table_s_ratio_estimand_sensitivity.csv"),
    here::here("outputs", "tables", "table_s12_ratio_estimand_sensitivity.csv")
  ),
  required = FALSE,
  label = "ratio estimand sensitivity table"
)

path_comparator <- first_existing_path(
  c(
    here::here("outputs", "tables", "table_s2_comparator_cancer_summary_2000_2022.csv"),
    here::here("outputs", "tables", "table_s_context_comparator_summary.csv")
  ),
  required = FALSE,
  label = "comparator cancer table"
)

path_source_availability <- first_existing_path(
  c(
    here::here("outputs", "tables", "table_s1_country_inclusion_source_availability.csv"),
    here::here("outputs", "tables", "table_s0_source_availability.csv")
  ),
  required = FALSE,
  label = "source availability table"
)

path_health_exp_corr <- first_existing_path(
  c(
    here::here("outputs", "tables", "table_health_expenditure_correlation_2022.csv")
  ),
  required = FALSE,
  label = "health-expenditure correlation table"
)

path_health_exp_lm <- first_existing_path(
  c(
    here::here("outputs", "tables", "table_health_expenditure_lm_2022.csv")
  ),
  required = FALSE,
  label = "health-expenditure regression table"
)

path_gdp_corr <- first_existing_path(
  c(
    here::here("outputs", "tables", "table_gdp_correlation_2022.csv")
  ),
  required = FALSE,
  label = "GDP correlation table"
)

### Load data

europe_overall <- read_required_csv(path_europe, "Europe-wide trend table")
region_summary <- read_required_csv(path_region, "regional summary table")
country_change <- read_required_csv(path_country, "country change table")
model_fixed <- read_required_csv(path_model, "mixed model table")
external_concordance <- read_required_csv(path_external_concordance, "external-source concordance table")

model_log <- read_optional_csv(path_log_model)
ecis_legacy <- read_optional_csv(path_ecis_legacy)
sii_table <- read_optional_csv(path_sii)
sex_summary <- read_optional_csv(path_sex_summary)
leave_one_out <- read_optional_csv(path_leave_one_out)
simulated_ui <- read_optional_csv(path_simulated_ui)
ratio_estimand <- read_optional_csv(path_ratio_estimand)
comparator_summary <- read_optional_csv(path_comparator)
source_availability <- read_optional_csv(path_source_availability)
health_exp_corr <- read_optional_csv(path_health_exp_corr)
health_exp_lm <- read_optional_csv(path_health_exp_lm)
gdp_corr <- read_optional_csv(path_gdp_corr)

### Harmonise key columns

ratio_col <- pick_col(
  europe_overall,
  c("yll_yld_ratio_mean_country", "yll_yld_ratio", "fatal_to_chronic_ratio")
)

aggregate_ratio_col <- pick_col(
  europe_overall,
  c("yll_yld_ratio_aggregate", "fatal_to_chronic_ratio_aggregate")
)

if (is.na(ratio_col)) {
  stop("No Europe-wide YLL:YLD ratio column found in europe_overall.", call. = FALSE)
}

country_change_col <- pick_col(
  country_change,
  c("change_yll_yld_ratio", "change_fatal_to_chronic_ratio")
)

if (is.na(country_change_col)) {
  stop("No country-level YLL:YLD change column found in country_change.", call. = FALSE)
}

country_ratio_2000_col <- pick_col(
  country_change,
  c("yll_yld_ratio_2000", "fatal_to_chronic_ratio_2000")
)

country_ratio_2022_col <- pick_col(
  country_change,
  c("yll_yld_ratio_2022", "fatal_to_chronic_ratio_2022")
)

external_metric_col <- pick_col(external_concordance, c("metric"))
external_pearson_col <- pick_col(external_concordance, c("pearson_r"))
external_spearman_col <- pick_col(external_concordance, c("spearman_rho"))
external_n_col <- pick_col(external_concordance, c("n_countries"))

### Core numbers

europe_2000 <- get_year_row(europe_overall, 2000)
europe_2022 <- get_year_row(europe_overall, 2022)

europe_ratio_2000 <- europe_2000[[ratio_col]]
europe_ratio_2022 <- europe_2022[[ratio_col]]

europe_ratio_aggregate_2000 <- if (!is.na(aggregate_ratio_col)) europe_2000[[aggregate_ratio_col]] else NA_real_
europe_ratio_aggregate_2022 <- if (!is.na(aggregate_ratio_col)) europe_2022[[aggregate_ratio_col]] else NA_real_

europe_yll_2000 <- europe_2000$yll_rate
europe_yll_2022 <- europe_2022$yll_rate
europe_yld_2000 <- europe_2000$yld_rate
europe_yld_2022 <- europe_2022$yld_rate

europe_yll_index_2022 <- 100 * europe_yll_2022 / europe_yll_2000
europe_yld_index_2022 <- 100 * europe_yld_2022 / europe_yld_2000

europe_yld_share_2000 <- europe_2000$yld_share_dalys
europe_yld_share_2022 <- europe_2022$yld_share_dalys
europe_yll_share_2000 <- if ("yll_share_dalys" %in% names(europe_2000)) europe_2000$yll_share_dalys else NA_real_
europe_yll_share_2022 <- if ("yll_share_dalys" %in% names(europe_2022)) europe_2022$yll_share_dalys else NA_real_

europe_ratio_abs_change <- europe_ratio_2022 - europe_ratio_2000
europe_ratio_pct_change <- 100 * europe_ratio_abs_change / europe_ratio_2000
europe_ratio_normalised_2022 <- europe_ratio_2022 / europe_ratio_2000

eastern_2000 <- get_region_value(region_summary, "Eastern Europe", "ratio_2000")
eastern_2022 <- get_region_value(region_summary, "Eastern Europe", "ratio_2022")
southern_2000 <- get_region_value(region_summary, "Southern Europe", "ratio_2000")
southern_2022 <- get_region_value(region_summary, "Southern Europe", "ratio_2022")
northern_2000 <- get_region_value(region_summary, "Northern Europe", "ratio_2000")
northern_2022 <- get_region_value(region_summary, "Northern Europe", "ratio_2022")
western_2000 <- get_region_value(region_summary, "Western Europe", "ratio_2000")
western_2022 <- get_region_value(region_summary, "Western Europe", "ratio_2022")

east_west_gap_2000 <- eastern_2000 - western_2000
east_west_gap_2022 <- eastern_2022 - western_2022

year_effect_est <- get_model_value(model_fixed, "year_c", "estimate")
year_effect_low <- get_model_value(model_fixed, "year_c", "conf_low")
year_effect_high <- get_model_value(model_fixed, "year_c", "conf_high")

sex_effect_est <- get_model_value(model_fixed, "sexFemale", "estimate")
sex_effect_low <- get_model_value(model_fixed, "sexFemale", "conf_low")
sex_effect_high <- get_model_value(model_fixed, "sexFemale", "conf_high")

west_interaction_est <- get_model_value(model_fixed, "year_c:regionWestern Europe", "estimate")
west_interaction_low <- get_model_value(model_fixed, "year_c:regionWestern Europe", "conf_low")
west_interaction_high <- get_model_value(model_fixed, "year_c:regionWestern Europe", "conf_high")

log_year_exp <- if (!is.null(model_log)) {
  get_model_value(model_log, "year_c", "exp_estimate")
} else {
  NA_real_
}

incidence_concordance_row <- external_concordance %>%
  dplyr::filter(metric == "Incidence") %>%
  dplyr::slice(1)

mortality_concordance_row <- external_concordance %>%
  dplyr::filter(metric == "Mortality") %>%
  dplyr::slice(1)

prevalence_concordance_row <- external_concordance %>%
  dplyr::filter(metric == "Prevalence") %>%
  dplyr::slice(1)

if (nrow(prevalence_concordance_row) == 0 && !is.null(ecis_legacy)) {
  prevalence_concordance_row <- ecis_legacy %>%
    dplyr::slice(1) %>%
    dplyr::mutate(metric = "Prevalence")
}

best_improvers <- country_change %>%
  dplyr::arrange(.data[[country_change_col]]) %>%
  dplyr::slice_head(n = 3) %>%
  dplyr::select(country, region, change = dplyr::all_of(country_change_col))

slowest_improvers <- country_change %>%
  dplyr::arrange(dplyr::desc(.data[[country_change_col]])) %>%
  dplyr::slice_head(n = 3) %>%
  dplyr::select(country, region, change = dplyr::all_of(country_change_col))

### Health expenditure and GDP context

health_exp_pearson <- pull_first(health_exp_corr, "pearson_r")
health_exp_spearman <- pull_first(health_exp_corr, "spearman_rho")
health_exp_n <- pull_first(health_exp_corr, "n_countries")

health_exp_lm_term <- if (!is.null(health_exp_lm) && "term" %in% names(health_exp_lm)) {
  health_exp_lm %>%
    dplyr::filter(term == "health_exp_pc_1000") %>%
    dplyr::slice(1)
} else {
  tibble::tibble()
}

health_exp_lm_est <- pull_first(health_exp_lm_term, "estimate")
health_exp_lm_low <- pull_first(health_exp_lm_term, "conf_low")
health_exp_lm_high <- pull_first(health_exp_lm_term, "conf_high")

gdp_pearson <- pull_first(gdp_corr, "pearson_r")
gdp_spearman <- pull_first(gdp_corr, "spearman_rho")
gdp_n <- pull_first(gdp_corr, "n_countries")

### Comparator cancers

comparator_ratio_2022_col <- if (!is.null(comparator_summary)) {
  pick_col(
    comparator_summary,
    c(
      "yll_yld_ratio_2022",
      "yll_yld_ratio_mean_country_2022",
      "fatal_to_chronic_ratio_2022"
    )
  )
} else {
  NA_character_
}

comparator_yld_share_2022_col <- if (!is.null(comparator_summary)) {
  pick_col(comparator_summary, c("yld_share_dalys_2022"))
} else {
  NA_character_
}

get_comparator_value <- function(cause_name, col) {
  if (is.null(comparator_summary) || is.na(col) || !col %in% names(comparator_summary)) {
    return(NA_real_)
  }
  
  out <- comparator_summary %>%
    dplyr::filter(cause == cause_name) %>%
    dplyr::pull(.data[[col]])
  
  if (length(out) == 0) {
    NA_real_
  } else {
    out[[1]]
  }
}

pancreatic_ratio_2022 <- get_comparator_value("Pancreatic cancer", comparator_ratio_2022_col)
myeloma_ratio_2022 <- get_comparator_value("Multiple myeloma", comparator_ratio_2022_col)
cml_ratio_2022 <- get_comparator_value("Chronic myeloid leukaemia", comparator_ratio_2022_col)
if (is.na(cml_ratio_2022)) {
  cml_ratio_2022 <- get_comparator_value("Chronic myeloid leukemia", comparator_ratio_2022_col)
}

pancreatic_yld_share_2022 <- get_comparator_value("Pancreatic cancer", comparator_yld_share_2022_col)
myeloma_yld_share_2022 <- get_comparator_value("Multiple myeloma", comparator_yld_share_2022_col)
cml_yld_share_2022 <- get_comparator_value("Chronic myeloid leukaemia", comparator_yld_share_2022_col)
if (is.na(cml_yld_share_2022)) {
  cml_yld_share_2022 <- get_comparator_value("Chronic myeloid leukemia", comparator_yld_share_2022_col)
}

### Build tidy key-number table

key_numbers_tidy <- dplyr::bind_rows(
  add_key(
    "Europe overall",
    "Included countries, both-sex primary analysis",
    europe_2022$n_countries,
    "Number of countries contributing to the 2022 Europe-wide estimate"
  ),
  add_key(
    "Europe overall",
    "YLL:YLD ratio in 2000",
    europe_ratio_2000,
    "Unweighted mean of country-level YLL:YLD ratios"
  ),
  add_key(
    "Europe overall",
    "YLL:YLD ratio in 2022",
    europe_ratio_2022,
    "Unweighted mean of country-level YLL:YLD ratios"
  ),
  add_key(
    "Europe overall",
    "Absolute change in YLL:YLD ratio, 2000-2022",
    europe_ratio_abs_change,
    "Negative values indicate a lower YLL:YLD ratio"
  ),
  add_key(
    "Europe overall",
    "Relative change in YLL:YLD ratio, %",
    europe_ratio_pct_change,
    "Relative change in the YLL:YLD ratio"
  ),
  add_key(
    "Europe overall",
    "Normalised YLL:YLD ratio in 2022, 2000 = 1",
    europe_ratio_normalised_2022,
    "Relative ratio value in 2022 after normalising 2000 to 1"
  ),
  add_key(
    "Europe overall",
    "Aggregate YLL:YLD ratio in 2000",
    europe_ratio_aggregate_2000,
    "Ratio of mean YLL rate to mean YLD rate"
  ),
  add_key(
    "Europe overall",
    "Aggregate YLL:YLD ratio in 2022",
    europe_ratio_aggregate_2022,
    "Ratio of mean YLL rate to mean YLD rate"
  ),
  add_key(
    "Europe overall",
    "YLL indexed value in 2022, 2000 = 100",
    europe_yll_index_2022,
    "Age-standardised YLL rate indexed to 2000"
  ),
  add_key(
    "Europe overall",
    "YLD indexed value in 2022, 2000 = 100",
    europe_yld_index_2022,
    "Age-standardised YLD rate indexed to 2000"
  ),
  add_key(
    "Europe overall",
    "YLD share of DALYs in 2000",
    europe_yld_share_2000,
    "Proportion of DALYs attributable to YLDs"
  ),
  add_key(
    "Europe overall",
    "YLD share of DALYs in 2022",
    europe_yld_share_2022,
    "Proportion of DALYs attributable to YLDs"
  ),
  add_key(
    "Europe overall",
    "YLL share of DALYs in 2000",
    europe_yll_share_2000,
    "Proportion of DALYs attributable to YLLs"
  ),
  add_key(
    "Europe overall",
    "YLL share of DALYs in 2022",
    europe_yll_share_2022,
    "Proportion of DALYs attributable to YLLs"
  ),
  add_key(
    "Regional patterns",
    "Eastern Europe YLL:YLD ratio in 2000",
    eastern_2000,
    "Unweighted regional mean"
  ),
  add_key(
    "Regional patterns",
    "Eastern Europe YLL:YLD ratio in 2022",
    eastern_2022,
    "Unweighted regional mean"
  ),
  add_key(
    "Regional patterns",
    "Southern Europe YLL:YLD ratio in 2022",
    southern_2022,
    "Unweighted regional mean"
  ),
  add_key(
    "Regional patterns",
    "Northern Europe YLL:YLD ratio in 2022",
    northern_2022,
    "Unweighted regional mean"
  ),
  add_key(
    "Regional patterns",
    "Western Europe YLL:YLD ratio in 2022",
    western_2022,
    "Unweighted regional mean"
  ),
  add_key(
    "Regional patterns",
    "East-West gap in 2000",
    east_west_gap_2000,
    "Eastern Europe minus Western Europe"
  ),
  add_key(
    "Regional patterns",
    "East-West gap in 2022",
    east_west_gap_2022,
    "Eastern Europe minus Western Europe"
  ),
  add_key(
    "Model-based trends",
    "Overall yearly slope",
    year_effect_est,
    "Change in YLL:YLD ratio per calendar year"
  ),
  add_key(
    "Model-based trends",
    "Overall yearly slope CI low",
    year_effect_low,
    "95% confidence interval lower bound"
  ),
  add_key(
    "Model-based trends",
    "Overall yearly slope CI high",
    year_effect_high,
    "95% confidence interval upper bound"
  ),
  add_key(
    "Model-based trends",
    "Log-scale yearly multiplicative change",
    log_year_exp,
    "Exponentiated year effect from log-scale model"
  ),
  add_key(
    "Model-based trends",
    "Female versus male coefficient",
    sex_effect_est,
    "Estimated difference in YLL:YLD ratio for female versus male"
  ),
  add_key(
    "Model-based trends",
    "Western Europe year interaction",
    west_interaction_est,
    "Additional yearly change compared with Eastern Europe reference"
  ),
  add_key(
    "Health expenditure",
    "Health expenditure Pearson r, 2022",
    health_exp_pearson,
    "Country-level association between current health expenditure per capita and YLL:YLD ratio"
  ),
  add_key(
    "Health expenditure",
    "Health expenditure Spearman rho, 2022",
    health_exp_spearman,
    "Country-level rank association between current health expenditure per capita and YLL:YLD ratio"
  ),
  add_key(
    "Health expenditure",
    "Health expenditure association countries, 2022",
    health_exp_n,
    "Number of countries in health-expenditure association"
  ),
  add_key(
    "Health expenditure",
    "Linear regression coefficient per 1000 current US dollars",
    health_exp_lm_est,
    "Difference in YLL:YLD ratio per 1000 current US dollars higher health expenditure per capita"
  ),
  add_key(
    "Health expenditure",
    "Linear regression coefficient CI low",
    health_exp_lm_low,
    "95% confidence interval lower bound"
  ),
  add_key(
    "Health expenditure",
    "Linear regression coefficient CI high",
    health_exp_lm_high,
    "95% confidence interval upper bound"
  ),
  add_key(
    "GDP sensitivity",
    "GDP Pearson r, 2022",
    gdp_pearson,
    "Country-level association between GDP per capita PPP and YLL:YLD ratio"
  ),
  add_key(
    "GDP sensitivity",
    "GDP Spearman rho, 2022",
    gdp_spearman,
    "Country-level rank association between GDP per capita PPP and YLL:YLD ratio"
  ),
  add_key(
    "Comparator cancers",
    "Pancreatic cancer YLL:YLD ratio in 2022",
    pancreatic_ratio_2022,
    "Comparator cancer ratio"
  ),
  add_key(
    "Comparator cancers",
    "Chronic myeloid leukaemia YLL:YLD ratio in 2022",
    cml_ratio_2022,
    "Comparator cancer ratio"
  ),
  add_key(
    "Comparator cancers",
    "Multiple myeloma YLL:YLD ratio in 2022",
    myeloma_ratio_2022,
    "Comparator cancer ratio"
  ),
  add_key(
    "Comparator cancers",
    "Pancreatic cancer YLD share of DALYs in 2022",
    pancreatic_yld_share_2022,
    "Comparator cancer non-fatal share"
  ),
  add_key(
    "Comparator cancers",
    "Chronic myeloid leukaemia YLD share of DALYs in 2022",
    cml_yld_share_2022,
    "Comparator cancer non-fatal share"
  ),
  add_key(
    "Comparator cancers",
    "Multiple myeloma YLD share of DALYs in 2022",
    myeloma_yld_share_2022,
    "Comparator cancer non-fatal share"
  ),
  add_key(
    "External-source concordance",
    "GBD versus GLOBOCAN incidence Pearson r",
    pull_first(incidence_concordance_row, "pearson_r"),
    "Country-level incidence concordance, 2022"
  ),
  add_key(
    "External-source concordance",
    "GBD versus GLOBOCAN incidence Spearman rho",
    pull_first(incidence_concordance_row, "spearman_rho"),
    "Country-level incidence rank concordance, 2022"
  ),
  add_key(
    "External-source concordance",
    "GBD versus GLOBOCAN incidence countries",
    pull_first(incidence_concordance_row, "n_countries"),
    "Number of countries included"
  ),
  add_key(
    "External-source concordance",
    "GBD versus GLOBOCAN mortality Pearson r",
    pull_first(mortality_concordance_row, "pearson_r"),
    "Country-level mortality concordance, 2022"
  ),
  add_key(
    "External-source concordance",
    "GBD versus GLOBOCAN mortality Spearman rho",
    pull_first(mortality_concordance_row, "spearman_rho"),
    "Country-level mortality rank concordance, 2022"
  ),
  add_key(
    "External-source concordance",
    "GBD versus GLOBOCAN mortality countries",
    pull_first(mortality_concordance_row, "n_countries"),
    "Number of countries included"
  ),
  add_key(
    "External-source concordance",
    "GBD versus ECIS prevalence Pearson r",
    pull_first(prevalence_concordance_row, "pearson_r"),
    "Country-level prevalence concordance, 2020"
  ),
  add_key(
    "External-source concordance",
    "GBD versus ECIS prevalence Spearman rho",
    pull_first(prevalence_concordance_row, "spearman_rho"),
    "Country-level prevalence rank concordance, 2020"
  ),
  add_key(
    "External-source concordance",
    "GBD versus ECIS prevalence countries",
    pull_first(prevalence_concordance_row, "n_countries"),
    "Number of countries included"
  )
)

### Optional additions

if (!is.null(sex_summary) && nrow(sex_summary) > 0) {
  sex_add <- sex_summary %>%
    dplyr::select(
      sex,
      dplyr::any_of(c(
        "ratio_2000",
        "ratio_2022",
        "absolute_change",
        "percent_change",
        "east_west_gap_2000",
        "east_west_gap_2022"
      ))
    ) %>%
    tidyr::pivot_longer(
      cols = -sex,
      names_to = "metric_raw",
      values_to = "value"
    ) %>%
    dplyr::mutate(
      section = "Sex-specific patterns",
      metric = paste(sex, metric_raw),
      interpretation = "Sex-specific unweighted country-level estimate"
    ) %>%
    dplyr::select(section, metric, value, interpretation)
  
  key_numbers_tidy <- dplyr::bind_rows(key_numbers_tidy, sex_add)
}

if (!is.null(sii_table) && all(c("year", "sii", "rii") %in% names(sii_table))) {
  sii_add <- sii_table %>%
    dplyr::filter(year %in% c(2000, 2022)) %>%
    dplyr::select(year, sii, rii) %>%
    tidyr::pivot_longer(
      cols = c(sii, rii),
      names_to = "metric_raw",
      values_to = "value"
    ) %>%
    dplyr::mutate(
      section = "Health-expenditure inequality",
      metric = paste(toupper(metric_raw), year),
      interpretation = "Inequality metric based on health-expenditure fractional rank"
    ) %>%
    dplyr::select(section, metric, value, interpretation)
  
  key_numbers_tidy <- dplyr::bind_rows(key_numbers_tidy, sii_add)
}

if (!is.null(leave_one_out) && nrow(leave_one_out) > 0) {
  leave_one_add <- dplyr::bind_rows(
    add_key(
      "Leave-one-country-out sensitivity",
      "Minimum relative change after excluding one country, %",
      min(leave_one_out$percent_change, na.rm = TRUE),
      "Most negative Europe-wide relative change after excluding one country"
    ),
    add_key(
      "Leave-one-country-out sensitivity",
      "Maximum relative change after excluding one country, %",
      max(leave_one_out$percent_change, na.rm = TRUE),
      "Least negative or highest Europe-wide relative change after excluding one country"
    )
  )
  
  key_numbers_tidy <- dplyr::bind_rows(key_numbers_tidy, leave_one_add)
}

if (!is.null(ratio_estimand) && nrow(ratio_estimand) > 0) {
  ratio_estimand_add <- ratio_estimand %>%
    dplyr::filter(year %in% c(2000, 2022)) %>%
    dplyr::mutate(
      section = "Ratio estimand sensitivity",
      metric = paste(estimand, year),
      value = yll_yld_ratio,
      interpretation = "Comparison of primary and aggregate ratio estimands"
    ) %>%
    dplyr::select(section, metric, value, interpretation)
  
  key_numbers_tidy <- dplyr::bind_rows(key_numbers_tidy, ratio_estimand_add)
}

if (!is.null(simulated_ui) && nrow(simulated_ui) > 0) {
  ui_add <- simulated_ui %>%
    dplyr::filter(year %in% c(2000, 2022)) %>%
    tidyr::pivot_longer(
      cols = c(ratio_mean, ratio_lower, ratio_upper),
      names_to = "metric_raw",
      values_to = "value"
    ) %>%
    dplyr::mutate(
      section = "Simulated ratio uncertainty",
      metric = paste(metric_raw, year),
      interpretation = "Approximate simulation-based uncertainty propagation for the YLL:YLD ratio"
    ) %>%
    dplyr::select(section, metric, value, interpretation)
  
  key_numbers_tidy <- dplyr::bind_rows(key_numbers_tidy, ui_add)
}

country_extremes <- dplyr::bind_rows(
  best_improvers %>%
    dplyr::mutate(
      section = "Country extremes",
      metric = paste0("Largest shift away from fatal burden: ", country, " (", region, ")"),
      value = change,
      interpretation = "Change in YLL:YLD ratio, 2000-2022"
    ) %>%
    dplyr::select(section, metric, value, interpretation),
  slowest_improvers %>%
    dplyr::mutate(
      section = "Country extremes",
      metric = paste0("Smallest shift or residual worsening: ", country, " (", region, ")"),
      value = change,
      interpretation = "Change in YLL:YLD ratio, 2000-2022"
    ) %>%
    dplyr::select(section, metric, value, interpretation)
)

key_numbers_tidy <- dplyr::bind_rows(key_numbers_tidy, country_extremes)

### Wide version

key_numbers_wide <- key_numbers_tidy %>%
  dplyr::mutate(
    metric_clean = metric %>%
      stringr::str_to_lower() %>%
      stringr::str_replace_all("[^a-z0-9]+", "_") %>%
      stringr::str_replace_all("^_|_$", "")
  ) %>%
  dplyr::select(section, metric_clean, value) %>%
  dplyr::mutate(name = paste(section, metric_clean, sep = "__")) %>%
  dplyr::select(name, value) %>%
  tidyr::pivot_wider(names_from = name, values_from = value)

### Manuscript brief

lines <- c(
  "Headline numbers for manuscript drafting",
  "",
  "Methods note:",
  "Europe-wide and regional summaries are unweighted mean country-level estimates unless stated otherwise.",
  "The primary metric is the YLL:YLD ratio, calculated from age-standardised YLL and YLD rates.",
  "External-source analyses are concordance or triangulation checks, not formal validation.",
  "",
  "Europe overall",
  glue::glue(
    "YLL:YLD ratio declined from {fmt2(europe_ratio_2000)} in 2000 to {fmt2(europe_ratio_2022)} in 2022."
  ),
  glue::glue(
    "Absolute change: {fmt2(europe_ratio_abs_change)}; relative change: {fmt1(europe_ratio_pct_change)}%."
  ),
  glue::glue(
    "Normalised to 2000, the 2022 ratio was {fmt2(europe_ratio_normalised_2022)}."
  ),
  glue::glue(
    "Indexed rates in 2022 were {fmt1(europe_yll_index_2022)} for YLL and {fmt1(europe_yld_index_2022)} for YLD, with 2000 = 100."
  ),
  glue::glue(
    "The YLD share of DALYs changed from {fmt1(100 * europe_yld_share_2000)}% in 2000 to {fmt1(100 * europe_yld_share_2022)}% in 2022."
  ),
  "",
  "Regional patterns",
  glue::glue(
    "Eastern Europe YLL:YLD ratio: {fmt2(eastern_2000)} in 2000 and {fmt2(eastern_2022)} in 2022."
  ),
  glue::glue(
    "Western Europe YLL:YLD ratio: {fmt2(western_2000)} in 2000 and {fmt2(western_2022)} in 2022."
  ),
  glue::glue(
    "East-West gap: {fmt2(east_west_gap_2000)} in 2000 and {fmt2(east_west_gap_2022)} in 2022."
  ),
  "",
  "Health expenditure",
  glue::glue(
    "Health expenditure correlation in 2022: Pearson r = {fmt3(health_exp_pearson)}, Spearman rho = {fmt3(health_exp_spearman)}, n = {fmt0 <- function(x) fmt(x, 0); fmt0(health_exp_n)} countries."
  ),
  glue::glue(
    "Linear regression coefficient per 1000 current US dollars higher health expenditure: {fmt2(health_exp_lm_est)} ",
    "(95% CI {fmt2(health_exp_lm_low)} to {fmt2(health_exp_lm_high)})."
  ),
  "",
  "Comparator cancers",
  glue::glue(
    "Pancreatic cancer YLL:YLD ratio in 2022: {fmt2(pancreatic_ratio_2022)}; YLD share: {fmt1(100 * pancreatic_yld_share_2022)}%."
  ),
  glue::glue(
    "Chronic myeloid leukaemia YLL:YLD ratio in 2022: {fmt2(cml_ratio_2022)}; YLD share: {fmt1(100 * cml_yld_share_2022)}%."
  ),
  glue::glue(
    "Multiple myeloma YLL:YLD ratio in 2022: {fmt2(myeloma_ratio_2022)}; YLD share: {fmt1(100 * myeloma_yld_share_2022)}%."
  ),
  "",
  "Model-based trends",
  glue::glue(
    "Overall yearly slope: {fmt3(year_effect_est)} ",
    "(95% CI {fmt3(year_effect_low)} to {fmt3(year_effect_high)})."
  ),
  glue::glue(
    "Female versus male coefficient: {fmt3(sex_effect_est)} ",
    "(95% CI {fmt3(sex_effect_low)} to {fmt3(sex_effect_high)})."
  ),
  glue::glue(
    "Western Europe year interaction: {fmt3(west_interaction_est)} ",
    "(95% CI {fmt3(west_interaction_low)} to {fmt3(west_interaction_high)})."
  ),
  "",
  "Leave-one-country-out sensitivity",
  if (!is.null(leave_one_out) && nrow(leave_one_out) > 0) {
    glue::glue(
      "Relative change range after excluding each country: {fmt1(min(leave_one_out$percent_change, na.rm = TRUE))}% to {fmt1(max(leave_one_out$percent_change, na.rm = TRUE))}%."
    )
  } else {
    "Leave-one-country-out results unavailable."
  },
  "",
  "External-source concordance",
  glue::glue(
    "GBD versus GLOBOCAN incidence, 2022: Pearson r = {fmt3(pull_first(incidence_concordance_row, 'pearson_r'))}, ",
    "Spearman rho = {fmt3(pull_first(incidence_concordance_row, 'spearman_rho'))}, ",
    "n = {fmt(pull_first(incidence_concordance_row, 'n_countries'), 0)} countries."
  ),
  glue::glue(
    "GBD versus GLOBOCAN mortality, 2022: Pearson r = {fmt3(pull_first(mortality_concordance_row, 'pearson_r'))}, ",
    "Spearman rho = {fmt3(pull_first(mortality_concordance_row, 'spearman_rho'))}, ",
    "n = {fmt(pull_first(mortality_concordance_row, 'n_countries'), 0)} countries."
  ),
  glue::glue(
    "GBD versus ECIS prevalence, 2020: Pearson r = {fmt3(pull_first(prevalence_concordance_row, 'pearson_r'))}, ",
    "Spearman rho = {fmt3(pull_first(prevalence_concordance_row, 'spearman_rho'))}, ",
    "n = {fmt(pull_first(prevalence_concordance_row, 'n_countries'), 0)} countries."
  )
)

if (!is.null(sii_table) && all(c("year", "sii", "rii") %in% names(sii_table))) {
  sii_2000 <- sii_table %>%
    dplyr::filter(year == 2000) %>%
    dplyr::slice(1)
  
  sii_2022 <- sii_table %>%
    dplyr::filter(year == 2022) %>%
    dplyr::slice(1)
  
  lines <- c(
    lines,
    "",
    "Health-expenditure inequality",
    glue::glue(
      "SII: {fmt2(sii_2000$sii)} in 2000 and {fmt2(sii_2022$sii)} in 2022."
    ),
    glue::glue(
      "RII: {fmt3(sii_2000$rii)} in 2000 and {fmt3(sii_2022$rii)} in 2022."
    ),
    "Negative SII means higher health expenditure was associated with a lower YLL:YLD ratio."
  )
}

if (!is.null(simulated_ui) && nrow(simulated_ui) > 0) {
  ui_2000 <- simulated_ui %>%
    dplyr::filter(year == 2000) %>%
    dplyr::slice(1)
  
  ui_2022 <- simulated_ui %>%
    dplyr::filter(year == 2022) %>%
    dplyr::slice(1)
  
  lines <- c(
    lines,
    "",
    "Simulated ratio uncertainty",
    glue::glue(
      "2000 simulated ratio: {fmt2(ui_2000$ratio_mean)} ",
      "({fmt2(ui_2000$ratio_lower)} to {fmt2(ui_2000$ratio_upper)})."
    ),
    glue::glue(
      "2022 simulated ratio: {fmt2(ui_2022$ratio_mean)} ",
      "({fmt2(ui_2022$ratio_lower)} to {fmt2(ui_2022$ratio_upper)})."
    )
  )
}

if (!is.null(source_availability)) {
  lines <- c(
    lines,
    "",
    "Source availability",
    glue::glue("Countries in source availability table: {nrow(source_availability)}.")
  )
}

### Save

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

writeLines(
  lines,
  con = here::here("outputs", "tables", "key_messages_brief.txt")
)

write_run_log(
  script_name = "07_extract_key_numbers.R",
  notes = c(
    paste0("Europe 2000 YLL:YLD ratio: ", fmt2(europe_ratio_2000)),
    paste0("Europe 2022 YLL:YLD ratio: ", fmt2(europe_ratio_2022)),
    paste0("Europe relative change: ", fmt1(europe_ratio_pct_change), "%"),
    paste0("Rows in key-number table: ", nrow(key_numbers_tidy))
  )
)

message("Key numbers and manuscript brief saved.")
message("- outputs/tables/key_numbers_for_manuscript.csv")
message("- outputs/tables/manuscript_key_numbers_tidy.csv")
message("- outputs/tables/manuscript_key_numbers_wide.csv")
message("- outputs/tables/manuscript_key_numbers.csv")
message("- outputs/tables/key_messages_brief.txt")