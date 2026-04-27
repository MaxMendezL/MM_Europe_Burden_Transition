# ============================================================
# Multiple myeloma burden in Europe
# Script 07 of 07: extract headline numbers for the manuscript
# ============================================================

source("scripts/01_project_setup.R")

path_europe      <- here::here("outputs", "tables", "europe_overall_average_country_both.csv")
path_region      <- here::here("outputs", "tables", "table_1_region_summary_2000_2022.csv")
path_country     <- here::here("outputs", "tables", "country_change_2000_2022.csv")
path_model       <- here::here("outputs", "tables", "table_2_model_fixed_effects.csv")
path_era_slopes  <- here::here("outputs", "tables", "table_3_therapy_era_slopes.csv")
path_sii         <- here::here("outputs", "tables", "table_4_inequality_metrics_by_year.csv")
path_validation  <- here::here("outputs", "tables", "prevalence_validation_stats_2020.csv")
path_concordance <- here::here("outputs", "tables", "gbd_globocan_source_concordance_stats_2022.csv")
path_joinpoint   <- here::here("outputs", "tables", "joinpoint_breaks_europe_overall.csv")

# Optional sex-specific outputs
path_sex_summary        <- here::here("outputs", "tables", "table_sex_summary_2000_2022.csv")
path_sex_region_summary <- here::here("outputs", "tables", "table_sex_region_summary_2000_2022.csv")
path_sex_gap_summary    <- here::here("outputs", "tables", "table_sex_east_west_gap_2000_2022.csv")
path_sex_model_terms    <- here::here("outputs", "tables", "table_sex_model_terms.csv")

required <- c(
  path_europe,
  path_region,
  path_country,
  path_model,
  path_validation,
  path_concordance
)

missing <- required[!file.exists(required)]
if (length(missing) > 0) {
  stop(
    "Run script 06_analysis_main.R first.\nMissing:\n",
    paste(missing, collapse = "\n"),
    call. = FALSE
  )
}

# ---------------------------
# Load
# ---------------------------
europe_overall <- readr::read_csv(path_europe, show_col_types = FALSE)
region_summary <- readr::read_csv(path_region, show_col_types = FALSE)
country_change <- readr::read_csv(path_country, show_col_types = FALSE)
model_fixed    <- readr::read_csv(path_model, show_col_types = FALSE)
validation_row <- readr::read_csv(path_validation, show_col_types = FALSE) %>% dplyr::slice(1)
source_concordance <- readr::read_csv(path_concordance, show_col_types = FALSE)

era_slopes <- if (file.exists(path_era_slopes)) {
  readr::read_csv(path_era_slopes, show_col_types = FALSE)
} else {
  NULL
}

sii_table <- if (file.exists(path_sii)) {
  readr::read_csv(path_sii, show_col_types = FALSE)
} else {
  NULL
}

joinpoint <- if (file.exists(path_joinpoint)) {
  readr::read_csv(path_joinpoint, show_col_types = FALSE)
} else {
  NULL
}

sex_summary <- if (file.exists(path_sex_summary)) {
  readr::read_csv(path_sex_summary, show_col_types = FALSE)
} else {
  NULL
}

sex_region_summary <- if (file.exists(path_sex_region_summary)) {
  readr::read_csv(path_sex_region_summary, show_col_types = FALSE)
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

# ---------------------------
# Core extracts
# ---------------------------
europe_ratio_2000 <- europe_overall$fatal_to_chronic_ratio[europe_overall$year == 2000]
europe_ratio_2022 <- europe_overall$fatal_to_chronic_ratio[europe_overall$year == 2022]

best_improvers <- country_change %>%
  dplyr::slice(1:3) %>%
  dplyr::select(country, region, change_fatal_to_chronic_ratio)

slowest_improvers <- country_change %>%
  dplyr::slice((dplyr::n() - 2):dplyr::n()) %>%
  dplyr::select(country, region, change_fatal_to_chronic_ratio)

year_effect <- model_fixed %>%
  dplyr::filter(term == "year_c") %>%
  dplyr::slice(1)

sex_effect <- model_fixed %>%
  dplyr::filter(term == "sexFemale") %>%
  dplyr::slice(1)

west_interaction <- model_fixed %>%
  dplyr::filter(term == "year_c:regionWestern Europe") %>%
  dplyr::slice(1)

eastern_start <- region_summary$ratio_2000[region_summary$region == "Eastern Europe"]
western_start <- region_summary$ratio_2000[region_summary$region == "Western Europe"]

incidence_concordance_row <- source_concordance %>%
  dplyr::filter(metric == "Incidence") %>%
  dplyr::slice(1)

mortality_concordance_row <- source_concordance %>%
  dplyr::filter(metric == "Mortality") %>%
  dplyr::slice(1)

# Optional sex-specific extracts
if (!is.null(sex_summary)) {
  female_2000 <- sex_summary$ratio_2000[sex_summary$sex == "Female"]
  female_2022 <- sex_summary$ratio_2022[sex_summary$sex == "Female"]
  male_2000   <- sex_summary$ratio_2000[sex_summary$sex == "Male"]
  male_2022   <- sex_summary$ratio_2022[sex_summary$sex == "Male"]
} else {
  female_2000 <- female_2022 <- male_2000 <- male_2022 <- NA_real_
}

if (!is.null(sex_gap_summary)) {
  female_gap_2000 <- sex_gap_summary$east_west_gap_2000[sex_gap_summary$sex == "Female"]
  female_gap_2022 <- sex_gap_summary$east_west_gap_2022[sex_gap_summary$sex == "Female"]
  male_gap_2000   <- sex_gap_summary$east_west_gap_2000[sex_gap_summary$sex == "Male"]
  male_gap_2022   <- sex_gap_summary$east_west_gap_2022[sex_gap_summary$sex == "Male"]
} else {
  female_gap_2000 <- female_gap_2022 <- male_gap_2000 <- male_gap_2022 <- NA_real_
}

year_sex_interaction <- if (!is.null(sex_model_terms)) {
  sex_model_terms %>%
    dplyr::filter(term == "year_c:sexFemale") %>%
    dplyr::slice(1)
} else {
  NULL
}

# ---------------------------
# Build key numbers table
# ---------------------------
key_numbers <- tibble::tribble(
  ~section,             ~metric,                                      ~value,
  "Europe overall",     "Fatal-to-chronic ratio in 2000",             europe_ratio_2000,
  "Europe overall",     "Fatal-to-chronic ratio in 2022",             europe_ratio_2022,
  "Europe overall",     "Absolute change 2000 to 2022",               europe_ratio_2022 - europe_ratio_2000,
  "Europe overall",     "Relative change (%)",                        100 * (europe_ratio_2022 - europe_ratio_2000) / europe_ratio_2000,
  "Regional gap",       "Eastern Europe ratio in 2000",               eastern_start,
  "Regional gap",       "Western Europe ratio in 2000",               western_start,
  "Regional gap",       "East-West gap in 2000",                      eastern_start - western_start,
  "Mixed model",        "Overall slope per year (beta)",              year_effect$estimate,
  "Mixed model",        "Overall slope CI low",                       year_effect$conf.low,
  "Mixed model",        "Overall slope CI high",                      year_effect$conf.high,
  "Mixed model",        "Sex effect: Female vs Male (beta)",          sex_effect$estimate,
  "Mixed model",        "Sex effect CI low",                          sex_effect$conf.low,
  "Mixed model",        "Sex effect CI high",                         sex_effect$conf.high,
  "Mixed model",        "Western Europe year interaction (beta)",     west_interaction$estimate,
  "Mixed model",        "Western Europe year interaction CI low",     west_interaction$conf.low,
  "Mixed model",        "Western Europe year interaction CI high",    west_interaction$conf.high,
  "Validation",         "Pearson r ECIS prevalence (2020)",           validation_row$pearson_r,
  "Validation",         "Spearman rho ECIS prevalence (2020)",        validation_row$spearman_rho,
  "Source concordance", "GBD vs GLOBOCAN incidence Pearson r",        incidence_concordance_row$pearson_r,
  "Source concordance", "GBD vs GLOBOCAN mortality Pearson r",        mortality_concordance_row$pearson_r
)

if (!is.null(sex_summary)) {
  key_numbers <- dplyr::bind_rows(
    key_numbers,
    tibble::tribble(
      ~section,       ~metric,                  ~value,
      "Sex summary",  "Female ratio in 2000",   female_2000,
      "Sex summary",  "Female ratio in 2022",   female_2022,
      "Sex summary",  "Male ratio in 2000",     male_2000,
      "Sex summary",  "Male ratio in 2022",     male_2022
    )
  )
}

if (!is.null(sex_gap_summary)) {
  key_numbers <- dplyr::bind_rows(
    key_numbers,
    tibble::tribble(
      ~section,           ~metric,                              ~value,
      "Sex gap summary",  "Female East-West gap in 2000",       female_gap_2000,
      "Sex gap summary",  "Female East-West gap in 2022",       female_gap_2022,
      "Sex gap summary",  "Male East-West gap in 2000",         male_gap_2000,
      "Sex gap summary",  "Male East-West gap in 2022",         male_gap_2022
    )
  )
}

if (!is.null(year_sex_interaction) && nrow(year_sex_interaction) > 0) {
  key_numbers <- dplyr::bind_rows(
    key_numbers,
    tibble::tribble(
      ~section,       ~metric,                                 ~value,
      "Sex model",    "Year x sexFemale interaction (beta)",   year_sex_interaction$estimate,
      "Sex model",    "Year x sexFemale CI low",               year_sex_interaction$conf.low,
      "Sex model",    "Year x sexFemale CI high",              year_sex_interaction$conf.high
    )
  )
}

if (!is.null(sii_table) && "SII" %in% names(sii_table)) {
  sii_2000 <- sii_table$SII[sii_table$year == 2000]
  sii_2022 <- sii_table$SII[sii_table$year == 2022]
  rii_2000 <- sii_table$RII[sii_table$year == 2000]
  rii_2022 <- sii_table$RII[sii_table$year == 2022]
  
  key_numbers <- dplyr::bind_rows(
    key_numbers,
    tibble::tribble(
      ~section,           ~metric,         ~value,
      "Inequality (SII)", "SII in 2000",   sii_2000,
      "Inequality (SII)", "SII in 2022",   sii_2022,
      "Inequality (SII)", "RII in 2000",   rii_2000,
      "Inequality (SII)", "RII in 2022",   rii_2022
    )
  )
}

if (!is.null(joinpoint) && nrow(joinpoint) > 0 && "Est." %in% names(joinpoint)) {
  jp_rows <- joinpoint %>%
    dplyr::mutate(
      section = "Joinpoint",
      metric  = paste0("Breakpoint ", dplyr::row_number(), " (year)"),
      value   = `Est.`
    ) %>%
    dplyr::select(section, metric, value)
  
  key_numbers <- dplyr::bind_rows(key_numbers, jp_rows)
}

# Save for Quarto workbench
readr::write_csv(
  key_numbers,
  here::here("outputs", "tables", "manuscript_key_numbers.csv")
)

readr::write_csv(
  key_numbers,
  here::here("outputs", "tables", "key_numbers_for_manuscript.csv")
)

# ---------------------------
# Brief text for writing
# ---------------------------
lines <- c(
  "=== HEADLINE NUMBERS FOR MANUSCRIPT DRAFTING ===",
  "",
  "--- EUROPE OVERALL ---",
  glue::glue("YLL:YLD ratio: {round(europe_ratio_2000, 2)} (2000) -> {round(europe_ratio_2022, 2)} (2022)"),
  glue::glue("Absolute change: {round(europe_ratio_2022 - europe_ratio_2000, 2)}"),
  glue::glue("Relative change: {round(100 * (europe_ratio_2022 - europe_ratio_2000) / europe_ratio_2000, 1)}%"),
  "",
  "--- REGIONAL GAP ---",
  glue::glue("Eastern Europe 2000: {round(eastern_start, 2)}"),
  glue::glue("Western Europe 2000: {round(western_start, 2)}"),
  glue::glue("East-West gap 2000: {round(eastern_start - western_start, 2)} units"),
  "",
  "--- MIXED MODEL ---",
  glue::glue(
    "Overall slope: {round(year_effect$estimate, 3)} per year ",
    "(95% CI {round(year_effect$conf.low, 3)} to {round(year_effect$conf.high, 3)})"
  ),
  glue::glue(
    "Sex effect (Female vs Male): {round(sex_effect$estimate, 3)} ",
    "(95% CI {round(sex_effect$conf.low, 3)} to {round(sex_effect$conf.high, 3)})"
  ),
  glue::glue(
    "Western Europe faster improvement: year x Western beta = {round(west_interaction$estimate, 3)} ",
    "(95% CI {round(west_interaction$conf.low, 3)} to {round(west_interaction$conf.high, 3)})"
  ),
  ""
)

if (!is.null(sex_summary)) {
  lines <- c(
    lines,
    "--- SEX-SPECIFIC SUMMARY ---",
    glue::glue("Female ratio: {round(female_2000, 2)} (2000) -> {round(female_2022, 2)} (2022)"),
    glue::glue("Male ratio: {round(male_2000, 2)} (2000) -> {round(male_2022, 2)} (2022)")
  )
  
  if (!is.null(year_sex_interaction) && nrow(year_sex_interaction) > 0) {
    lines <- c(
      lines,
      glue::glue(
        "Year x sexFemale interaction: {round(year_sex_interaction$estimate, 3)} ",
        "(95% CI {round(year_sex_interaction$conf.low, 3)} to {round(year_sex_interaction$conf.high, 3)})"
      )
    )
  }
  
  lines <- c(lines, "")
}

if (!is.null(joinpoint) && nrow(joinpoint) > 0 && "Est." %in% names(joinpoint)) {
  bp <- round(joinpoint$`Est.`, 1)
  lines <- c(lines, "--- JOINPOINT BREAKS ---")
  
  if (length(bp) >= 1) lines <- c(lines, glue::glue("Breakpoint 1: {bp[1]}"))
  if (length(bp) >= 2) lines <- c(lines, glue::glue("Breakpoint 2: {bp[2]}"))
  
  lines <- c(lines, "")
}

if (!is.null(sii_table) && "SII" %in% names(sii_table)) {
  lines <- c(
    lines,
    "--- INEQUALITY (SII) ---",
    glue::glue("SII 2000: {round(sii_2000, 2)}  |  SII 2022: {round(sii_2022, 2)}"),
    glue::glue("RII 2000: {round(rii_2000, 3)}  |  RII 2022: {round(rii_2022, 3)}"),
    "Negative SII = higher health expenditure associated with lower fatal-to-chronic ratio",
    ""
  )
}

lines <- c(
  lines,
  "--- COUNTRY EXTREMES ---",
  "Largest improvements:",
  purrr::pmap_chr(best_improvers, function(country, region, change_fatal_to_chronic_ratio) {
    glue::glue("  {country} ({region}): {round(change_fatal_to_chronic_ratio, 2)}")
  }),
  "",
  "Smallest improvements:",
  purrr::pmap_chr(slowest_improvers, function(country, region, change_fatal_to_chronic_ratio) {
    glue::glue("  {country} ({region}): {round(change_fatal_to_chronic_ratio, 2)}")
  }),
  "",
  "--- CROSS-SOURCE VALIDATION ---",
  "",
  "ECIS vs GBD non-fatal burden (2020):",
  glue::glue("  Countries: {validation_row$n_countries}"),
  glue::glue("  Pearson r = {round(validation_row$pearson_r, 3)}; Spearman rho = {round(validation_row$spearman_rho, 3)}"),
  "  Interpretation: moderate-to-strong positive cross-source concordance for the non-fatal burden signal.",
  "",
  "GBD vs GLOBOCAN incidence (2022):",
  glue::glue("  Countries: {incidence_concordance_row$n_countries}"),
  glue::glue("  Pearson r = {round(incidence_concordance_row$pearson_r, 3)}; Spearman rho = {round(incidence_concordance_row$spearman_rho, 3)}"),
  "  Interpretation: strong agreement in country ranking and absolute incidence patterns across sources.",
  "",
  "GBD vs GLOBOCAN mortality (2022):",
  glue::glue("  Countries: {mortality_concordance_row$n_countries}"),
  glue::glue("  Pearson r = {round(mortality_concordance_row$pearson_r, 3)}; Spearman rho = {round(mortality_concordance_row$spearman_rho, 3)}"),
  "  Interpretation: strong cross-source concordance for mortality estimates across European countries."
)

writeLines(
  lines,
  con = here::here("outputs", "tables", "key_messages_brief.txt")
)

message("Key numbers and brief notes saved.")