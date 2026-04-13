
# ============================================================
# Multiple myeloma burden in Europe
# Script 06 of 06: extract headline numbers for the manuscript
#
# Main outputs:
#   outputs/tables/key_numbers_for_manuscript.csv
#   outputs/tables/key_messages_brief.txt
# ============================================================

source("scripts/01_project_setup.R")

path_europe <- here::here("outputs", "tables", "europe_overall_average_country_both.csv")
path_region <- here::here("outputs", "tables", "table_1_region_summary_2000_2022.csv")
path_country <- here::here("outputs", "tables", "country_change_2000_2022.csv")
path_model <- here::here("outputs", "tables", "table_2_model_fixed_effects.csv")
path_validation <- here::here("outputs", "tables", "prevalence_validation_stats_2022.csv")
path_source_concordance <- here::here("outputs", "tables", "gbd_globocan_source_concordance_stats_2022.csv")

required_outputs <- c(
  path_europe,
  path_region,
  path_country,
  path_model,
  path_validation,
  path_source_concordance
)

missing_outputs <- required_outputs[!file.exists(required_outputs)]
if (length(missing_outputs) > 0) {
  stop(
    "Run script 05_analysis_main.R first.\nMissing:\n",
    paste(missing_outputs, collapse = "\n"),
    call. = FALSE
  )
}

europe_overall <- readr::read_csv(path_europe, show_col_types = FALSE)
region_summary <- readr::read_csv(path_region, show_col_types = FALSE)
country_change <- readr::read_csv(path_country, show_col_types = FALSE)
model_fixed <- readr::read_csv(path_model, show_col_types = FALSE)
validation_stats <- readr::read_csv(path_validation, show_col_types = FALSE)
source_concordance <- readr::read_csv(path_source_concordance, show_col_types = FALSE)

europe_baseline_endline <- europe_overall %>%
  dplyr::filter(year %in% c(2000, 2022)) %>%
  dplyr::select(year, fatal_to_chronic_ratio)

europe_ratio_2000 <- europe_baseline_endline$fatal_to_chronic_ratio[europe_baseline_endline$year == 2000]
europe_ratio_2022 <- europe_baseline_endline$fatal_to_chronic_ratio[europe_baseline_endline$year == 2022]

best_improvers <- country_change %>%
  dplyr::slice(1:3) %>%
  dplyr::select(country, region, change_fatal_to_chronic_ratio)

slowest_improvers <- country_change %>%
  dplyr::slice((dplyr::n() - 2):dplyr::n()) %>%
  dplyr::select(country, region, change_fatal_to_chronic_ratio)

year_effect <- model_fixed %>%
  dplyr::filter(term == "year_c") %>%
  dplyr::slice(1)

validation_row <- validation_stats %>% dplyr::slice(1)
incidence_concordance_row <- source_concordance %>% dplyr::filter(metric == "Incidence") %>% dplyr::slice(1)
mortality_concordance_row <- source_concordance %>% dplyr::filter(metric == "Mortality") %>% dplyr::slice(1)

key_numbers <- tibble::tribble(
  ~section, ~metric, ~value,
  "Europe overall", "Fatal-to-chronic ratio in 2000", europe_ratio_2000,
  "Europe overall", "Fatal-to-chronic ratio in 2022", europe_ratio_2022,
  "Europe overall", "Absolute change 2000 to 2022", europe_ratio_2022 - europe_ratio_2000,
  "Validation", "Pearson correlation with ECIS prevalence", validation_row$pearson_r,
  "Validation", "Spearman correlation with ECIS prevalence", validation_row$spearman_rho,
  "Source concordance", "Incidence concordance Pearson r", incidence_concordance_row$pearson_r,
  "Source concordance", "Mortality concordance Pearson r", mortality_concordance_row$pearson_r
)

readr::write_csv(
  key_numbers,
  here::here("outputs", "tables", "key_numbers_for_manuscript.csv")
)

brief_lines <- c(
  "Headline numbers for drafting the abstract and results:",
  "",
  paste0(
    "- The average-country European YLL:YLD ratio changed from ",
    round(europe_ratio_2000, 2),
    " in 2000 to ",
    round(europe_ratio_2022, 2),
    " in 2022 (absolute change ",
    round(europe_ratio_2022 - europe_ratio_2000, 2),
    ")."
  ),
  paste0(
    "- ECIS validation: Pearson r = ",
    round(validation_row$pearson_r, 3),
    "; Spearman rho = ",
    round(validation_row$spearman_rho, 3),
    "."
  ),
  paste0(
    "- GBD versus GLOBOCAN concordance: incidence Pearson r = ",
    round(incidence_concordance_row$pearson_r, 3),
    "; mortality Pearson r = ",
    round(mortality_concordance_row$pearson_r, 3),
    "."
  ),
  "",
  "Largest shifts away from fatal burden (most negative change):"
)

best_lines <- purrr::pmap_chr(
  best_improvers,
  function(country, region, change_fatal_to_chronic_ratio) {
    paste0(
      "  • ", country, " (", region, "): ",
      round(as.numeric(change_fatal_to_chronic_ratio), 2)
    )
  }
)

slow_lines_header <- c("", "Smallest shifts / relative laggards:")
slow_lines <- purrr::pmap_chr(
  slowest_improvers,
  function(country, region, change_fatal_to_chronic_ratio) {
    paste0(
      "  • ", country, " (", region, "): ",
      round(as.numeric(change_fatal_to_chronic_ratio), 2)
    )
  }
)

model_line <- if (nrow(year_effect) > 0) {
  paste0(
    "Mixed-model yearly trend coefficient (reference group): ",
    round(year_effect$estimate[[1]], 3),
    " (95% CI ",
    round(year_effect$conf.low[[1]], 3), " to ",
    round(year_effect$conf.high[[1]], 3), ")."
  )
} else {
  ""
}

writeLines(
  c(brief_lines, best_lines, slow_lines_header, slow_lines, model_line),
  con = here::here("outputs", "tables", "key_messages_brief.txt")
)

message("Saved key numbers and brief writing notes.")
