# ============================================================
# The shifting burden of multiple myeloma in Europe
# 07. Extract headline numbers for manuscript
# ============================================================

source("scripts/01_project_setup.R")

# ============================================================
# 1) Paths
# ============================================================

path_europe <- dplyr::case_when(
  file.exists(here::here("outputs", "tables", "table_europe_overall_trends.csv")) ~
    here::here("outputs", "tables", "table_europe_overall_trends.csv"),
  file.exists(here::here("outputs", "tables", "europe_overall_average_country_both.csv")) ~
    here::here("outputs", "tables", "europe_overall_average_country_both.csv"),
  TRUE ~ NA_character_
)

path_region <- dplyr::case_when(
  file.exists(here::here("outputs", "tables", "table_region_summary_2000_2022.csv")) ~
    here::here("outputs", "tables", "table_region_summary_2000_2022.csv"),
  file.exists(here::here("outputs", "tables", "table_1_region_summary_2000_2022.csv")) ~
    here::here("outputs", "tables", "table_1_region_summary_2000_2022.csv"),
  TRUE ~ NA_character_
)

path_country <- dplyr::case_when(
  file.exists(here::here("outputs", "tables", "table_country_change_2000_2022.csv")) ~
    here::here("outputs", "tables", "table_country_change_2000_2022.csv"),
  file.exists(here::here("outputs", "tables", "country_change_2000_2022.csv")) ~
    here::here("outputs", "tables", "country_change_2000_2022.csv"),
  TRUE ~ NA_character_
)

path_model <- dplyr::case_when(
  file.exists(here::here("outputs", "tables", "table_mixed_model_fixed_effects.csv")) ~
    here::here("outputs", "tables", "table_mixed_model_fixed_effects.csv"),
  file.exists(here::here("outputs", "tables", "table_2_model_fixed_effects.csv")) ~
    here::here("outputs", "tables", "table_2_model_fixed_effects.csv"),
  TRUE ~ NA_character_
)

path_concordance <- dplyr::case_when(
  file.exists(here::here("outputs", "tables", "table_gbd_globocan_concordance_stats.csv")) ~
    here::here("outputs", "tables", "table_gbd_globocan_concordance_stats.csv"),
  file.exists(here::here("outputs", "tables", "gbd_globocan_source_concordance_stats_2022.csv")) ~
    here::here("outputs", "tables", "gbd_globocan_source_concordance_stats_2022.csv"),
  TRUE ~ NA_character_
)

path_ecis <- dplyr::case_when(
  file.exists(here::here("outputs", "tables", "table_ecis_prevalence_concordance_stats.csv")) ~
    here::here("outputs", "tables", "table_ecis_prevalence_concordance_stats.csv"),
  file.exists(here::here("outputs", "tables", "prevalence_concordance_stats_2020.csv")) ~
    here::here("outputs", "tables", "prevalence_concordance_stats_2020.csv"),
  TRUE ~ NA_character_
)

path_joinpoint <- dplyr::case_when(
  file.exists(here::here("outputs", "tables", "table_joinpoint_breaks.csv")) ~
    here::here("outputs", "tables", "table_joinpoint_breaks.csv"),
  file.exists(here::here("outputs", "tables", "joinpoint_breaks_europe_overall.csv")) ~
    here::here("outputs", "tables", "joinpoint_breaks_europe_overall.csv"),
  TRUE ~ NA_character_
)

path_sii <- here::here("outputs", "tables", "table_s_sii_by_year.csv")
path_sii_gdp <- here::here("outputs", "tables", "table_s_sii_gdp_by_year.csv")

path_sex_summary <- dplyr::case_when(
  file.exists(here::here("outputs", "tables", "table_sex_summary_2000_2022.csv")) ~
    here::here("outputs", "tables", "table_sex_summary_2000_2022.csv"),
  file.exists(here::here("outputs", "tables", "table_s_sex_summary_2000_2022.csv")) ~
    here::here("outputs", "tables", "table_s_sex_summary_2000_2022.csv"),
  TRUE ~ NA_character_
)

path_sex_gap_summary <- dplyr::case_when(
  file.exists(here::here("outputs", "tables", "table_sex_east_west_gap_summary.csv")) ~
    here::here("outputs", "tables", "table_sex_east_west_gap_summary.csv"),
  file.exists(here::here("outputs", "tables", "table_s_sex_east_west_gap_2000_2022.csv")) ~
    here::here("outputs", "tables", "table_s_sex_east_west_gap_2000_2022.csv"),
  TRUE ~ NA_character_
)

path_sex_model_terms <- dplyr::case_when(
  file.exists(here::here("outputs", "tables", "table_sex_model_terms.csv")) ~
    here::here("outputs", "tables", "table_sex_model_terms.csv"),
  file.exists(here::here("outputs", "tables", "table_s_sex_model_terms.csv")) ~
    here::here("outputs", "tables", "table_s_sex_model_terms.csv"),
  TRUE ~ NA_character_
)

path_overall_change <- here::here("outputs", "tables", "table_overall_ratio_change.csv")
path_leave_one_out <- here::here("outputs", "tables", "table_s_leave_one_country_out.csv")
path_weighting <- here::here("outputs", "tables", "table_s_weighting_sensitivity.csv")
path_simulated_ui <- here::here("outputs", "tables", "table_s_simulated_ratio_uncertainty.csv")
path_burden_shares <- here::here("outputs", "tables", "table_s_burden_share_trends.csv")
path_comparator <- here::here("outputs", "tables", "table_s_context_comparator_summary.csv")
path_source_availability <- here::here("outputs", "tables", "table_s0_source_availability.csv")

required <- c(
  path_europe,
  path_region,
  path_country,
  path_model,
  path_concordance,
  path_ecis
)

missing_required <- required[is.na(required) | !file.exists(required)]

if (length(missing_required) > 0) {
  stop(
    "Run script 06_analysis_main.R first.\nMissing:\n",
    paste(missing_required, collapse = "\n"),
    call. = FALSE
  )
}

# ============================================================
# 2) Load
# ============================================================

europe_overall <- readr::read_csv(path_europe, show_col_types = FALSE) %>%
  janitor::clean_names()

region_summary <- readr::read_csv(path_region, show_col_types = FALSE) %>%
  janitor::clean_names()

country_change <- readr::read_csv(path_country, show_col_types = FALSE) %>%
  janitor::clean_names()

model_fixed <- readr::read_csv(path_model, show_col_types = FALSE) %>%
  janitor::clean_names()

source_concordance <- readr::read_csv(path_concordance, show_col_types = FALSE) %>%
  janitor::clean_names()

ecis_concordance <- readr::read_csv(path_ecis, show_col_types = FALSE) %>%
  janitor::clean_names() %>%
  dplyr::slice(1)

joinpoint <- if (!is.na(path_joinpoint) && file.exists(path_joinpoint)) {
  readr::read_csv(path_joinpoint, show_col_types = FALSE) %>%
    janitor::clean_names()
} else {
  NULL
}

sii_table <- if (file.exists(path_sii)) {
  readr::read_csv(path_sii, show_col_types = FALSE) %>%
    janitor::clean_names()
} else {
  NULL
}

sii_gdp_table <- if (file.exists(path_sii_gdp)) {
  readr::read_csv(path_sii_gdp, show_col_types = FALSE) %>%
    janitor::clean_names()
} else {
  NULL
}

sex_summary <- if (!is.na(path_sex_summary) && file.exists(path_sex_summary)) {
  readr::read_csv(path_sex_summary, show_col_types = FALSE) %>%
    janitor::clean_names()
} else {
  NULL
}

sex_gap_summary <- if (!is.na(path_sex_gap_summary) && file.exists(path_sex_gap_summary)) {
  readr::read_csv(path_sex_gap_summary, show_col_types = FALSE) %>%
    janitor::clean_names()
} else {
  NULL
}

sex_model_terms <- if (!is.na(path_sex_model_terms) && file.exists(path_sex_model_terms)) {
  readr::read_csv(path_sex_model_terms, show_col_types = FALSE) %>%
    janitor::clean_names()
} else {
  NULL
}

overall_change <- if (file.exists(path_overall_change)) {
  readr::read_csv(path_overall_change, show_col_types = FALSE) %>%
    janitor::clean_names()
} else {
  NULL
}

leave_one_out <- if (file.exists(path_leave_one_out)) {
  readr::read_csv(path_leave_one_out, show_col_types = FALSE) %>%
    janitor::clean_names()
} else {
  NULL
}

weighting_sensitivity <- if (file.exists(path_weighting)) {
  readr::read_csv(path_weighting, show_col_types = FALSE) %>%
    janitor::clean_names()
} else {
  NULL
}

simulated_ui <- if (file.exists(path_simulated_ui)) {
  readr::read_csv(path_simulated_ui, show_col_types = FALSE) %>%
    janitor::clean_names()
} else {
  NULL
}

burden_shares <- if (file.exists(path_burden_shares)) {
  readr::read_csv(path_burden_shares, show_col_types = FALSE) %>%
    janitor::clean_names()
} else {
  NULL
}

comparator_summary <- if (file.exists(path_comparator)) {
  readr::read_csv(path_comparator, show_col_types = FALSE) %>%
    janitor::clean_names()
} else {
  NULL
}

source_availability <- if (file.exists(path_source_availability)) {
  readr::read_csv(path_source_availability, show_col_types = FALSE) %>%
    janitor::clean_names()
} else {
  NULL
}

# ============================================================
# 3) Helpers
# ============================================================

fmt <- function(x, digits = 2) {
  if (length(x) == 0 || all(is.na(x))) return("NA")
  format(round(as.numeric(x[1]), digits), nsmall = digits, trim = TRUE)
}

fmt1 <- function(x) fmt(x, 1)
fmt2 <- function(x) fmt(x, 2)
fmt3 <- function(x) fmt(x, 3)

pick_col <- function(data, choices) {
  found <- choices[choices %in% names(data)]
  if (length(found) == 0) return(NA_character_)
  found[[1]]
}

get_year_row <- function(data, year_value) {
  data %>%
    dplyr::filter(year == year_value) %>%
    dplyr::slice(1)
}

get_region_value <- function(region_name, variable_name) {
  if (!variable_name %in% names(region_summary)) return(NA_real_)
  
  out <- region_summary %>%
    dplyr::filter(region == region_name) %>%
    dplyr::pull(.data[[variable_name]])
  
  if (length(out) == 0) NA_real_ else out[1]
}

get_model_row <- function(term_name) {
  model_fixed %>%
    dplyr::filter(term == term_name) %>%
    dplyr::slice(1)
}

add_key <- function(section, metric, value, interpretation) {
  tibble::tibble(
    section = section,
    metric = metric,
    value = value,
    interpretation = interpretation
  )
}

# ============================================================
# 4) Harmonise key columns
# ============================================================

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

country_ratio_2000_col <- pick_col(
  country_change,
  c("yll_yld_ratio_2000", "fatal_to_chronic_ratio_2000")
)

country_ratio_2022_col <- pick_col(
  country_change,
  c("yll_yld_ratio_2022", "fatal_to_chronic_ratio_2022")
)

if (is.na(country_change_col)) {
  stop("No country change column found in country_change.", call. = FALSE)
}

# ============================================================
# 5) Core numbers
# ============================================================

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

eastern_2000 <- get_region_value("Eastern Europe", "ratio_2000")
eastern_2022 <- get_region_value("Eastern Europe", "ratio_2022")
western_2000 <- get_region_value("Western Europe", "ratio_2000")
western_2022 <- get_region_value("Western Europe", "ratio_2022")

east_west_gap_2000 <- eastern_2000 - western_2000
east_west_gap_2022 <- eastern_2022 - western_2022

year_effect <- get_model_row("year_c")
sex_effect <- get_model_row("sexFemale")
west_interaction <- get_model_row("year_c:regionWestern Europe")

incidence_concordance_row <- source_concordance %>%
  dplyr::filter(metric == "Incidence") %>%
  dplyr::slice(1)

mortality_concordance_row <- source_concordance %>%
  dplyr::filter(metric == "Mortality") %>%
  dplyr::slice(1)

best_improvers <- country_change %>%
  dplyr::arrange(.data[[country_change_col]]) %>%
  dplyr::slice(1:3) %>%
  dplyr::select(country, region, change = dplyr::all_of(country_change_col))

slowest_improvers <- country_change %>%
  dplyr::arrange(dplyr::desc(.data[[country_change_col]])) %>%
  dplyr::slice(1:3) %>%
  dplyr::select(country, region, change = dplyr::all_of(country_change_col))

# ============================================================
# 6) Build tidy key-number table
# ============================================================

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
    "Ratio of average YLL rate to average YLD rate"
  ),
  add_key(
    "Europe overall",
    "Aggregate YLL:YLD ratio in 2022",
    europe_ratio_aggregate_2022,
    "Ratio of average YLL rate to average YLD rate"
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
    "Regional inequality",
    "Eastern Europe YLL:YLD ratio in 2000",
    eastern_2000,
    "Unweighted regional mean"
  ),
  add_key(
    "Regional inequality",
    "Eastern Europe YLL:YLD ratio in 2022",
    eastern_2022,
    "Unweighted regional mean"
  ),
  add_key(
    "Regional inequality",
    "Western Europe YLL:YLD ratio in 2000",
    western_2000,
    "Unweighted regional mean"
  ),
  add_key(
    "Regional inequality",
    "Western Europe YLL:YLD ratio in 2022",
    western_2022,
    "Unweighted regional mean"
  ),
  add_key(
    "Regional inequality",
    "East-West gap in 2000",
    east_west_gap_2000,
    "Eastern Europe minus Western Europe"
  ),
  add_key(
    "Regional inequality",
    "East-West gap in 2022",
    east_west_gap_2022,
    "Eastern Europe minus Western Europe"
  ),
  add_key(
    "Mixed model",
    "Overall yearly slope",
    year_effect$estimate,
    "Change in YLL:YLD ratio per calendar year"
  ),
  add_key(
    "Mixed model",
    "Overall yearly slope CI low",
    year_effect$conf_low,
    "95% confidence interval lower bound"
  ),
  add_key(
    "Mixed model",
    "Overall yearly slope CI high",
    year_effect$conf_high,
    "95% confidence interval upper bound"
  ),
  add_key(
    "Mixed model",
    "Female versus male coefficient",
    sex_effect$estimate,
    "Estimated difference in YLL:YLD ratio for female versus male"
  ),
  add_key(
    "Mixed model",
    "Female versus male CI low",
    sex_effect$conf_low,
    "95% confidence interval lower bound"
  ),
  add_key(
    "Mixed model",
    "Female versus male CI high",
    sex_effect$conf_high,
    "95% confidence interval upper bound"
  ),
  add_key(
    "Mixed model",
    "Western Europe year interaction",
    west_interaction$estimate,
    "Additional yearly change compared with Eastern Europe reference"
  ),
  add_key(
    "Mixed model",
    "Western Europe year interaction CI low",
    west_interaction$conf_low,
    "95% confidence interval lower bound"
  ),
  add_key(
    "Mixed model",
    "Western Europe year interaction CI high",
    west_interaction$conf_high,
    "95% confidence interval upper bound"
  ),
  add_key(
    "External-source concordance",
    "ECIS prevalence concordance Pearson r",
    ecis_concordance$pearson_r,
    "GBD prevalence or YLD signal versus ECIS prevalence, 2020"
  ),
  add_key(
    "External-source concordance",
    "ECIS prevalence concordance Spearman rho",
    ecis_concordance$spearman_rho,
    "Rank correlation across countries"
  ),
  add_key(
    "External-source concordance",
    "ECIS prevalence concordance countries",
    ecis_concordance$n_countries,
    "Number of countries included"
  ),
  add_key(
    "External-source concordance",
    "GBD versus GLOBOCAN incidence Pearson r",
    incidence_concordance_row$pearson_r,
    "Country-level incidence concordance, 2022"
  ),
  add_key(
    "External-source concordance",
    "GBD versus GLOBOCAN incidence Spearman rho",
    incidence_concordance_row$spearman_rho,
    "Country-level incidence rank concordance, 2022"
  ),
  add_key(
    "External-source concordance",
    "GBD versus GLOBOCAN mortality Pearson r",
    mortality_concordance_row$pearson_r,
    "Country-level mortality concordance, 2022"
  ),
  add_key(
    "External-source concordance",
    "GBD versus GLOBOCAN mortality Spearman rho",
    mortality_concordance_row$spearman_rho,
    "Country-level mortality rank concordance, 2022"
  )
)

# ============================================================
# 7) Optional additions
# ============================================================

if (!is.null(sex_summary)) {
  sex_add <- sex_summary %>%
    dplyr::select(sex, ratio_2000, ratio_2022, absolute_change, percent_change) %>%
    tidyr::pivot_longer(
      cols = -sex,
      names_to = "metric_raw",
      values_to = "value"
    ) %>%
    dplyr::mutate(
      section = "Sex-specific summary",
      metric = paste(sex, metric_raw),
      interpretation = "Unweighted country-level estimate by sex"
    ) %>%
    dplyr::select(section, metric, value, interpretation)
  
  key_numbers_tidy <- dplyr::bind_rows(key_numbers_tidy, sex_add)
}

if (!is.null(sex_gap_summary)) {
  sex_gap_add <- sex_gap_summary %>%
    tidyr::pivot_longer(
      cols = dplyr::starts_with("east_west_gap"),
      names_to = "metric_raw",
      values_to = "value"
    ) %>%
    dplyr::mutate(
      section = "Sex-specific East-West gap",
      metric = paste(sex, metric_raw),
      interpretation = "Eastern Europe minus Western Europe"
    ) %>%
    dplyr::select(section, metric, value, interpretation)
  
  key_numbers_tidy <- dplyr::bind_rows(key_numbers_tidy, sex_gap_add)
}

if (!is.null(sex_model_terms)) {
  sex_model_add <- sex_model_terms %>%
    dplyr::mutate(
      section = "Sex-specific model terms",
      metric = term,
      value = estimate,
      interpretation = "Mixed-model fixed-effect estimate"
    ) %>%
    dplyr::select(section, metric, value, interpretation)
  
  key_numbers_tidy <- dplyr::bind_rows(key_numbers_tidy, sex_model_add)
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
      section = "Health expenditure inequality",
      metric = paste(toupper(metric_raw), year),
      interpretation = "Ecological inequality metric based on health expenditure fractional rank"
    ) %>%
    dplyr::select(section, metric, value, interpretation)
  
  key_numbers_tidy <- dplyr::bind_rows(key_numbers_tidy, sii_add)
}

if (!is.null(sii_gdp_table) && all(c("year", "sii_gdp") %in% names(sii_gdp_table))) {
  sii_gdp_add <- sii_gdp_table %>%
    dplyr::filter(year %in% c(2000, 2022)) %>%
    dplyr::select(year, sii_gdp) %>%
    dplyr::mutate(
      section = "GDP inequality sensitivity",
      metric = paste("GDP-based SII", year),
      value = sii_gdp,
      interpretation = "Ecological inequality metric based on GDP fractional rank"
    ) %>%
    dplyr::select(section, metric, value, interpretation)
  
  key_numbers_tidy <- dplyr::bind_rows(key_numbers_tidy, sii_gdp_add)
}

if (!is.null(joinpoint) && nrow(joinpoint) > 0 && "est" %in% names(joinpoint)) {
  jp_add <- joinpoint %>%
    dplyr::mutate(
      section = "Joinpoint sensitivity",
      metric = paste0("Breakpoint ", dplyr::row_number(), " year"),
      value = est,
      interpretation = "Exploratory segmented regression breakpoint"
    ) %>%
    dplyr::select(section, metric, value, interpretation)
  
  key_numbers_tidy <- dplyr::bind_rows(key_numbers_tidy, jp_add)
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

if (!is.null(weighting_sensitivity) && nrow(weighting_sensitivity) > 0) {
  weight_add <- weighting_sensitivity %>%
    dplyr::filter(year %in% c(2000, 2022)) %>%
    dplyr::mutate(
      section = "Weighting sensitivity",
      metric = paste(weighting, "YLL:YLD ratio", year),
      value = yll_yld_ratio,
      interpretation = "Comparison of equal-country and population-weighted European summaries"
    ) %>%
    dplyr::select(section, metric, value, interpretation)
  
  key_numbers_tidy <- dplyr::bind_rows(key_numbers_tidy, weight_add)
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

if (!is.null(comparator_summary) && nrow(comparator_summary) > 0) {
  comparator_ratio_col <- pick_col(
    comparator_summary,
    c("yll_yld_ratio_mean_country_2022", "fatal_to_chronic_ratio_2022")
  )
  
  if (!is.na(comparator_ratio_col)) {
    comparator_add <- comparator_summary %>%
      dplyr::transmute(
        section = "Comparator cancers",
        metric = paste(cause, "YLL:YLD ratio in 2022"),
        value = .data[[comparator_ratio_col]],
        interpretation = "Supplementary comparator cancer analysis"
      )
    
    key_numbers_tidy <- dplyr::bind_rows(key_numbers_tidy, comparator_add)
  }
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

# ============================================================
# 8) Wide version
# ============================================================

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

# ============================================================
# 9) Manuscript brief
# ============================================================

lines <- c(
  "=== HEADLINE NUMBERS FOR MANUSCRIPT DRAFTING ===",
  "",
  "Methods note:",
  "Europe-wide and regional summaries are unweighted average-country estimates unless stated otherwise.",
  "The primary metric is the YLL:YLD ratio, calculated from age-standardised YLL and YLD rates.",
  "External-source analyses are concordance or triangulation checks, not formal validation.",
  "",
  "--- EUROPE OVERALL ---",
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
  "--- REGIONAL INEQUALITY ---",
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
  "--- MIXED MODEL ---",
  glue::glue(
    "Overall yearly slope: {fmt3(year_effect$estimate)} ",
    "(95% CI {fmt3(year_effect$conf_low)} to {fmt3(year_effect$conf_high)})."
  ),
  glue::glue(
    "Female versus male coefficient: {fmt3(sex_effect$estimate)} ",
    "(95% CI {fmt3(sex_effect$conf_low)} to {fmt3(sex_effect$conf_high)})."
  ),
  glue::glue(
    "Western Europe year interaction: {fmt3(west_interaction$estimate)} ",
    "(95% CI {fmt3(west_interaction$conf_low)} to {fmt3(west_interaction$conf_high)})."
  ),
  "",
  "--- COUNTRY EXTREMES ---",
  "Largest shifts away from fatal burden:",
  purrr::pmap_chr(best_improvers, function(country, region, change) {
    glue::glue("  {country} ({region}): {fmt2(change)}")
  }),
  "",
  "Smallest shifts or residual worsening:",
  purrr::pmap_chr(slowest_improvers, function(country, region, change) {
    glue::glue("  {country} ({region}): {fmt2(change)}")
  }),
  "",
  "--- EXTERNAL-SOURCE CONCORDANCE ---",
  glue::glue(
    "ECIS prevalence concordance, 2020: Pearson r = {fmt3(ecis_concordance$pearson_r)}, ",
    "Spearman rho = {fmt3(ecis_concordance$spearman_rho)}, ",
    "n = {ecis_concordance$n_countries} countries."
  ),
  glue::glue(
    "GBD versus GLOBOCAN incidence, 2022: Pearson r = {fmt3(incidence_concordance_row$pearson_r)}, ",
    "Spearman rho = {fmt3(incidence_concordance_row$spearman_rho)}, ",
    "n = {incidence_concordance_row$n_countries} countries."
  ),
  glue::glue(
    "GBD versus GLOBOCAN mortality, 2022: Pearson r = {fmt3(mortality_concordance_row$pearson_r)}, ",
    "Spearman rho = {fmt3(mortality_concordance_row$spearman_rho)}, ",
    "n = {mortality_concordance_row$n_countries} countries."
  )
)

if (!is.null(sii_table) && all(c("year", "sii", "rii") %in% names(sii_table))) {
  sii_2000 <- sii_table %>% dplyr::filter(year == 2000) %>% dplyr::slice(1)
  sii_2022 <- sii_table %>% dplyr::filter(year == 2022) %>% dplyr::slice(1)
  
  lines <- c(
    lines,
    "",
    "--- HEALTH EXPENDITURE INEQUALITY ---",
    glue::glue(
      "SII: {fmt2(sii_2000$sii)} in 2000 and {fmt2(sii_2022$sii)} in 2022."
    ),
    glue::glue(
      "RII: {fmt3(sii_2000$rii)} in 2000 and {fmt3(sii_2022$rii)} in 2022."
    ),
    "Negative SII means higher health expenditure was associated with a lower YLL:YLD ratio."
  )
}

if (!is.null(leave_one_out) && nrow(leave_one_out) > 0) {
  lines <- c(
    lines,
    "",
    "--- LEAVE-ONE-COUNTRY-OUT SENSITIVITY ---",
    glue::glue(
      "Relative change range after excluding each country: {fmt1(min(leave_one_out$percent_change, na.rm = TRUE))}% to {fmt1(max(leave_one_out$percent_change, na.rm = TRUE))}%."
    )
  )
}

if (!is.null(weighting_sensitivity) && nrow(weighting_sensitivity) > 0) {
  wt_2022 <- weighting_sensitivity %>%
    dplyr::filter(year == 2022)
  
  lines <- c(
    lines,
    "",
    "--- WEIGHTING SENSITIVITY ---",
    purrr::pmap_chr(wt_2022, function(year, weighting, yll_yld_ratio) {
      glue::glue("{weighting} YLL:YLD ratio in 2022: {fmt2(yll_yld_ratio)}.")
    })
  )
}

if (!is.null(simulated_ui) && nrow(simulated_ui) > 0) {
  ui_2000 <- simulated_ui %>% dplyr::filter(year == 2000) %>% dplyr::slice(1)
  ui_2022 <- simulated_ui %>% dplyr::filter(year == 2022) %>% dplyr::slice(1)
  
  lines <- c(
    lines,
    "",
    "--- SIMULATED RATIO UNCERTAINTY ---",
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

if (!is.null(comparator_summary) && nrow(comparator_summary) > 0) {
  comparator_ratio_col <- pick_col(
    comparator_summary,
    c("yll_yld_ratio_mean_country_2022", "fatal_to_chronic_ratio_2022")
  )
  
  if (!is.na(comparator_ratio_col)) {
    lines <- c(
      lines,
      "",
      "--- COMPARATOR CANCERS ---",
      purrr::pmap_chr(
        comparator_summary %>% dplyr::select(cause, dplyr::all_of(comparator_ratio_col)),
        function(cause, value) {
          glue::glue("{cause} YLL:YLD ratio in 2022: {fmt2(value)}.")
        }
      )
    )
  }
}

if (!is.null(joinpoint) && nrow(joinpoint) > 0 && "est" %in% names(joinpoint)) {
  bp <- round(joinpoint$est, 1)
  
  lines <- c(
    lines,
    "",
    "--- JOINPOINT SENSITIVITY ---"
  )
  
  if (length(bp) >= 1) lines <- c(lines, glue::glue("Breakpoint 1: {bp[1]}"))
  if (length(bp) >= 2) lines <- c(lines, glue::glue("Breakpoint 2: {bp[2]}"))
}

if (!is.null(source_availability)) {
  lines <- c(
    lines,
    "",
    "--- SOURCE AVAILABILITY ---",
    glue::glue("Countries in source availability table: {nrow(source_availability)}.")
  )
}

# ============================================================
# 10) Save
# ============================================================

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