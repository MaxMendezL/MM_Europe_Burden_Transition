# GBD and ECIS extraction settings for the analysis.
# Download dates and reference-population details remain unspecified where the
# source records are incomplete. Local settings can override this configuration.
source_metadata <- list(
  gbd = list(release = "GBD 2023", download_date = NA_character_,
    download_date_unknown_reason = "The original export date has not been recorded.",
    standard_population = "GBD age standard; reference weights require the source methods record",
    cause = "Multiple myeloma", years = 2000:2022, sexes = c("Both", "Male", "Female"),
    age_group = "Age-standardized", metric = "Rate",
    measures = c("Incidence", "Prevalence", "Deaths", "YLL", "YLD", "DALYs"),
    supplementary_file = "data_raw/gbd/gbd_mm_full_v2xx.csv"),
  ecis = list(file = "data_raw/ECIS/Prevalence_estimates_by_country_summary_table.csv",
    index_year = 2020L, sex = "Both", cancer = "Multiple myeloma",
    prevalence_definition = "Complete prevalence; all years from diagnosis", duration_years = "all",
    standard_population = "ECIS reported age-standardised rate; reference standard to confirm",
    download_date = NA_character_, download_date_text = "12/3/2026",
    download_date_unknown_reason = "The export footer gives 12/3/2026. Its date convention has not been confirmed."),
  # FALSE keeps agreement metrics pending while source definitions are reviewed.
  # TRUE enables agreement metrics only after year, sex, disease definition,
  # age standard and prevalence duration have been reviewed for both sources.
  comparable_rates = list(Incidence = FALSE, Mortality = FALSE, Prevalence = FALSE)
)
