# ============================================================
# Multiple myeloma burden in Europe
# Script 07 of 07: extract headline numbers for manuscript
# ============================================================

source("scripts/01_project_setup.R")

# ------------------------------------------------------------
# 1) Paths
# ------------------------------------------------------------
path_key_numbers <- here::here("outputs", "tables", "manuscript_key_numbers.csv")

path_europe      <- here::here("outputs", "tables", "europe_overall_average_country_both.csv")
path_region      <- here::here("outputs", "tables", "table_1_region_summary_2000_2022.csv")
path_country     <- here::here("outputs", "tables", "country_change_2000_2022.csv")
path_model       <- here::here("outputs", "tables", "table_2_model_fixed_effects.csv")
path_concordance <- here::here("outputs", "tables", "gbd_globocan_source_concordance_stats_2022.csv")
path_ecis        <- here::here("outputs", "tables", "prevalence_concordance_stats_2020.csv")
path_joinpoint   <- here::here("outputs", "tables", "joinpoint_breaks_europe_overall.csv")
path_sii         <- here::here("outputs", "tables", "table_s_sii_by_year.csv")

path_sex_summary        <- here::here("outputs", "tables", "table_s_sex_summary_2000_2022.csv")
path_sex_gap_summary    <- here::here("outputs", "tables", "table_s_sex_east_west_gap_2000_2022.csv")
path_sex_model_terms    <- here::here("outputs", "tables", "table_s_sex_model_terms.csv")
path_analysis_defs      <- here::here("outputs", "tables", "analysis_definitions.csv")

required <- c(
  path_key_numbers,
  path_europe,
  path_region,
  path_country,
  path_model,
  path_concordance,
  path_ecis
)

missing <- required[!file.exists(required)]

if (length(missing) > 0) {
  stop(
    "Run script 06_analysis_main.R first.\nMissing:\n",
    paste(missing, collapse = "\n"),
    call. = FALSE
  )
}

# ------------------------------------------------------------
# 2) Load
# ------------------------------------------------------------
key_numbers_wide <- readr::read_csv(path_key_numbers, show_col_types = FALSE)
europe_overall   <- readr::read_csv(path_europe, show_col_types = FALSE)
region_summary   <- readr::read_csv(path_region, show_col_types = FALSE)
country_change   <- readr::read_csv(path_country, show_col_types = FALSE)
model_fixed      <- readr::read_csv(path_model, show_col_types = FALSE)
source_concordance <- readr::read_csv(path_concordance, show_col_types = FALSE)
ecis_concordance <- readr::read_csv(path_ecis, show_col_types = FALSE) %>%
  dplyr::slice(1)

joinpoint <- if (file.exists(path_joinpoint)) {
  readr::read_csv(path_joinpoint, show_col_types = FALSE)
} else {
  NULL
}

sii_table <- if (file.exists(path_sii)) {
  readr::read_csv(path_sii, show_col_types = FALSE)
} else {
  NULL
}

sex_summary <- if (file.exists(path_sex_summary)) {
  readr::read_csv(path_sex_summary, show_col_types = FALSE)
} else {
  NULL
}

sex_gap_summary <- if (file.exists(path_sex_gap_summary)) {
  readr::read_csv(path_sex_gap_summary, show_col_types = FALSE)
} else {
  NULL
}

sex_model_terms <- if (file.exists(path_sex_model_terms)) {
  readr::read_csv(path_sex_model_terms, show_col_types = FALSE)
} else {
  NULL
}

analysis_definitions <- if (file.exists(path_analysis_defs)) {
  readr::read_csv(path_analysis_defs, show_col_types = FALSE)
} else {
  NULL
}

# ------------------------------------------------------------
# 3) Helper functions
# ------------------------------------------------------------
fmt <- function(x, digits = 2) {
  if (length(x) == 0 || is.na(x)) return("NA")
  format(round(as.numeric(x), digits), nsmall = digits, trim = TRUE)
}

fmt1 <- function(x) fmt(x, 1)
fmt2 <- function(x) fmt(x, 2)
fmt3 <- function(x) fmt(x, 3)

pull1 <- function(data, col) {
  if (!col %in% names(data)) return(NA)
  data[[col]][1]
}

get_region_value <- function(region_name, variable) {
  out <- region_summary %>%
    dplyr::filter(region == region_name) %>%
    dplyr::pull({{ variable }})
  
  if (length(out) == 0) NA_real_ else out[1]
}

get_model_row <- function(term_name) {
  model_fixed %>%
    dplyr::filter(term == term_name) %>%
    dplyr::slice(1)
}

# ------------------------------------------------------------
# 4) Core numbers
# ------------------------------------------------------------
europe_2000 <- europe_overall %>% dplyr::filter(year == 2000)
europe_2022 <- europe_overall %>% dplyr::filter(year == 2022)

europe_ratio_2000 <- europe_2000$fatal_to_chronic_ratio
europe_ratio_2022 <- europe_2022$fatal_to_chronic_ratio

europe_yld_share_2000 <- europe_2000$yld_share_dalys
europe_yld_share_2022 <- europe_2022$yld_share_dalys

europe_ratio_abs_change <- europe_ratio_2022 - europe_ratio_2000
europe_ratio_pct_change <- 100 * europe_ratio_abs_change / europe_ratio_2000

eastern_2000 <- region_summary %>%
  dplyr::filter(region == "Eastern Europe") %>%
  dplyr::pull(ratio_2000)

eastern_2022 <- region_summary %>%
  dplyr::filter(region == "Eastern Europe") %>%
  dplyr::pull(ratio_2022)

western_2000 <- region_summary %>%
  dplyr::filter(region == "Western Europe") %>%
  dplyr::pull(ratio_2000)

western_2022 <- region_summary %>%
  dplyr::filter(region == "Western Europe") %>%
  dplyr::pull(ratio_2022)

east_west_gap_2000 <- eastern_2000 - western_2000
east_west_gap_2022 <- eastern_2022 - western_2022

year_effect <- get_model_row("year_c")
sex_effect  <- get_model_row("sexFemale")
west_interaction <- get_model_row("year_c:regionWestern Europe")

incidence_concordance_row <- source_concordance %>%
  dplyr::filter(metric == "Incidence") %>%
  dplyr::slice(1)

mortality_concordance_row <- source_concordance %>%
  dplyr::filter(metric == "Mortality") %>%
  dplyr::slice(1)

best_improvers <- country_change %>%
  dplyr::arrange(change_fatal_to_chronic_ratio) %>%
  dplyr::slice(1:3) %>%
  dplyr::select(country, region, change_fatal_to_chronic_ratio)

slowest_improvers <- country_change %>%
  dplyr::arrange(dplyr::desc(change_fatal_to_chronic_ratio)) %>%
  dplyr::slice(1:3) %>%
  dplyr::select(country, region, change_fatal_to_chronic_ratio)

# ------------------------------------------------------------
# 5) Build tidy key numbers table
# ------------------------------------------------------------
key_numbers_tidy <- tibble::tribble(
  ~section, ~metric, ~value, ~interpretation,
  
  "Europe overall",
  "YLL:YLD ratio in 2000",
  europe_ratio_2000,
  "Average-country estimate across included European countries",
  
  "Europe overall",
  "YLL:YLD ratio in 2022",
  europe_ratio_2022,
  "Average-country estimate across included European countries",
  
  "Europe overall",
  "Absolute change in YLL:YLD ratio, 2000–2022",
  europe_ratio_abs_change,
  "Negative values indicate a shift away from fatal burden",
  
  "Europe overall",
  "Relative change in YLL:YLD ratio, %",
  europe_ratio_pct_change,
  "Negative values indicate a relative decline in fatal-to-chronic burden ratio",
  
  "Europe overall",
  "YLD share of DALYs in 2000",
  europe_yld_share_2000,
  "Proportion of disability-adjusted life-years attributable to years lived with disability",
  
  "Europe overall",
  "YLD share of DALYs in 2022",
  europe_yld_share_2022,
  "Proportion of disability-adjusted life-years attributable to years lived with disability",
  
  "Regional inequality",
  "Eastern Europe YLL:YLD ratio in 2000",
  eastern_2000,
  "Average-country regional estimate",
  
  "Regional inequality",
  "Eastern Europe YLL:YLD ratio in 2022",
  eastern_2022,
  "Average-country regional estimate",
  
  "Regional inequality",
  "Western Europe YLL:YLD ratio in 2000",
  western_2000,
  "Average-country regional estimate",
  
  "Regional inequality",
  "Western Europe YLL:YLD ratio in 2022",
  western_2022,
  "Average-country regional estimate",
  
  "Regional inequality",
  "East-West gap in 2000",
  east_west_gap_2000,
  "Eastern Europe minus Western Europe",
  
  "Regional inequality",
  "East-West gap in 2022",
  east_west_gap_2022,
  "Eastern Europe minus Western Europe",
  
  "Mixed model",
  "Overall yearly slope",
  year_effect$estimate,
  "Change in YLL:YLD ratio per calendar year",
  
  "Mixed model",
  "Overall yearly slope CI low",
  year_effect$conf.low,
  "95% confidence interval lower bound",
  
  "Mixed model",
  "Overall yearly slope CI high",
  year_effect$conf.high,
  "95% confidence interval upper bound",
  
  "Mixed model",
  "Female versus male coefficient",
  sex_effect$estimate,
  "Estimated difference in YLL:YLD ratio for female versus male",
  
  "Mixed model",
  "Female versus male CI low",
  sex_effect$conf.low,
  "95% confidence interval lower bound",
  
  "Mixed model",
  "Female versus male CI high",
  sex_effect$conf.high,
  "95% confidence interval upper bound",
  
  "Mixed model",
  "Western Europe year interaction",
  west_interaction$estimate,
  "Additional yearly change compared with Eastern Europe reference",
  
  "Mixed model",
  "Western Europe year interaction CI low",
  west_interaction$conf.low,
  "95% confidence interval lower bound",
  
  "Mixed model",
  "Western Europe year interaction CI high",
  west_interaction$conf.high,
  "95% confidence interval upper bound",
  
  "External-source concordance",
  "ECIS prevalence concordance Pearson r",
  ecis_concordance$pearson_r,
  "GBD prevalence or YLD signal versus ECIS prevalence, 2020",
  
  "External-source concordance",
  "ECIS prevalence concordance Spearman rho",
  ecis_concordance$spearman_rho,
  "Rank correlation across countries",
  
  "External-source concordance",
  "ECIS prevalence concordance countries",
  ecis_concordance$n_countries,
  "Number of countries included",
  
  "External-source concordance",
  "GBD versus GLOBOCAN incidence Pearson r",
  incidence_concordance_row$pearson_r,
  "Country-level incidence concordance, 2022",
  
  "External-source concordance",
  "GBD versus GLOBOCAN incidence Spearman rho",
  incidence_concordance_row$spearman_rho,
  "Country-level incidence rank concordance, 2022",
  
  "External-source concordance",
  "GBD versus GLOBOCAN mortality Pearson r",
  mortality_concordance_row$pearson_r,
  "Country-level mortality concordance, 2022",
  
  "External-source concordance",
  "GBD versus GLOBOCAN mortality Spearman rho",
  mortality_concordance_row$spearman_rho,
  "Country-level mortality rank concordance, 2022"
)

# ------------------------------------------------------------
# 6) Add optional sex-specific numbers
# ------------------------------------------------------------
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
      interpretation = "Average-country estimate by sex"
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

# ------------------------------------------------------------
# 7) Add optional SII/RII numbers
# ------------------------------------------------------------
if (!is.null(sii_table) && all(c("year", "SII", "RII") %in% names(sii_table))) {
  sii_add <- sii_table %>%
    dplyr::filter(year %in% c(2000, 2022)) %>%
    dplyr::select(year, SII, RII) %>%
    tidyr::pivot_longer(
      cols = c(SII, RII),
      names_to = "metric_raw",
      values_to = "value"
    ) %>%
    dplyr::mutate(
      section = "Health expenditure inequality",
      metric = paste(metric_raw, year),
      interpretation = "Ecological inequality metric based on health expenditure fractional rank"
    ) %>%
    dplyr::select(section, metric, value, interpretation)
  
  key_numbers_tidy <- dplyr::bind_rows(key_numbers_tidy, sii_add)
}

# ------------------------------------------------------------
# 8) Add optional joinpoint breaks
# ------------------------------------------------------------
if (!is.null(joinpoint) && nrow(joinpoint) > 0 && "Est." %in% names(joinpoint)) {
  jp_add <- joinpoint %>%
    dplyr::mutate(
      section = "Joinpoint sensitivity",
      metric = paste0("Breakpoint ", dplyr::row_number(), " year"),
      value = `Est.`,
      interpretation = "Exploratory segmented regression breakpoint"
    ) %>%
    dplyr::select(section, metric, value, interpretation)
  
  key_numbers_tidy <- dplyr::bind_rows(key_numbers_tidy, jp_add)
}

# ------------------------------------------------------------
# 9) Add country extremes
# ------------------------------------------------------------
country_extremes <- dplyr::bind_rows(
  best_improvers %>%
    dplyr::mutate(
      section = "Country extremes",
      metric = paste0("Largest shift away from fatal burden: ", country, " (", region, ")"),
      value = change_fatal_to_chronic_ratio,
      interpretation = "Change in YLL:YLD ratio, 2000–2022"
    ) %>%
    dplyr::select(section, metric, value, interpretation),
  
  slowest_improvers %>%
    dplyr::mutate(
      section = "Country extremes",
      metric = paste0("Smallest shift or residual worsening: ", country, " (", region, ")"),
      value = change_fatal_to_chronic_ratio,
      interpretation = "Change in YLL:YLD ratio, 2000–2022"
    ) %>%
    dplyr::select(section, metric, value, interpretation)
)

key_numbers_tidy <- dplyr::bind_rows(key_numbers_tidy, country_extremes)

# ------------------------------------------------------------
# 10) Save tidy and backup wide key-number tables
# ------------------------------------------------------------
readr::write_csv(
  key_numbers_wide,
  here::here("outputs", "tables", "manuscript_key_numbers_wide.csv")
)

readr::write_csv(
  key_numbers_tidy,
  here::here("outputs", "tables", "key_numbers_for_manuscript.csv")
)

readr::write_csv(
  key_numbers_tidy,
  here::here("outputs", "tables", "manuscript_key_numbers_tidy.csv")
)

# ------------------------------------------------------------
# 11) Brief text for manuscript drafting
# ------------------------------------------------------------
lines <- c(
  "=== HEADLINE NUMBERS FOR MANUSCRIPT DRAFTING ===",
  "",
  "Important methods note:",
  "Europe-wide and regional summaries are unweighted average-country estimates unless stated otherwise.",
  "External-source analyses are concordance checks, not formal validation.",
  "",
  "--- EUROPE OVERALL ---",
  glue::glue(
    "YLL:YLD ratio declined from {fmt2(europe_ratio_2000)} in 2000 to {fmt2(europe_ratio_2022)} in 2022."
  ),
  glue::glue(
    "Absolute change: {fmt2(europe_ratio_abs_change)}; relative change: {fmt1(europe_ratio_pct_change)}%."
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
    "(95% CI {fmt3(year_effect$conf.low)} to {fmt3(year_effect$conf.high)})."
  ),
  glue::glue(
    "Female versus male coefficient: {fmt3(sex_effect$estimate)} ",
    "(95% CI {fmt3(sex_effect$conf.low)} to {fmt3(sex_effect$conf.high)})."
  ),
  glue::glue(
    "Western Europe year interaction: {fmt3(west_interaction$estimate)} ",
    "(95% CI {fmt3(west_interaction$conf.low)} to {fmt3(west_interaction$conf.high)})."
  ),
  "",
  "--- COUNTRY EXTREMES ---",
  "Largest shifts away from fatal burden:",
  purrr::pmap_chr(best_improvers, function(country, region, change_fatal_to_chronic_ratio) {
    glue::glue("  {country} ({region}): {fmt2(change_fatal_to_chronic_ratio)}")
  }),
  "",
  "Smallest shifts or residual worsening:",
  purrr::pmap_chr(slowest_improvers, function(country, region, change_fatal_to_chronic_ratio) {
    glue::glue("  {country} ({region}): {fmt2(change_fatal_to_chronic_ratio)}")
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

if (!is.null(sii_table) && all(c("year", "SII", "RII") %in% names(sii_table))) {
  sii_2000 <- sii_table %>% dplyr::filter(year == 2000) %>% dplyr::slice(1)
  sii_2022 <- sii_table %>% dplyr::filter(year == 2022) %>% dplyr::slice(1)
  
  lines <- c(
    lines,
    "",
    "--- HEALTH EXPENDITURE INEQUALITY ---",
    glue::glue(
      "SII: {fmt2(sii_2000$SII)} in 2000 and {fmt2(sii_2022$SII)} in 2022."
    ),
    glue::glue(
      "RII: {fmt3(sii_2000$RII)} in 2000 and {fmt3(sii_2022$RII)} in 2022."
    ),
    "Negative SII means higher health expenditure was associated with lower residual fatal-to-chronic burden ratio."
  )
}

if (!is.null(joinpoint) && nrow(joinpoint) > 0 && "Est." %in% names(joinpoint)) {
  bp <- round(joinpoint$`Est.`, 1)
  
  lines <- c(
    lines,
    "",
    "--- JOINPOINT SENSITIVITY ---"
  )
  
  if (length(bp) >= 1) lines <- c(lines, glue::glue("Breakpoint 1: {bp[1]}"))
  if (length(bp) >= 2) lines <- c(lines, glue::glue("Breakpoint 2: {bp[2]}"))
}

if (!is.null(analysis_definitions)) {
  lines <- c(
    lines,
    "",
    "--- ANALYSIS DEFINITIONS ---",
    purrr::pmap_chr(analysis_definitions, function(quantity, definition) {
      glue::glue("{quantity}: {definition}")
    })
  )
}

writeLines(
  lines,
  con = here::here("outputs", "tables", "key_messages_brief.txt")
)

message("Key numbers and manuscript brief saved.")
message("- outputs/tables/key_numbers_for_manuscript.csv")
message("- outputs/tables/manuscript_key_numbers_tidy.csv")
message("- outputs/tables/manuscript_key_numbers_wide.csv")
message("- outputs/tables/key_messages_brief.txt")