# Explicit local inputs for the publication workflow.
# Paths are relative to the repository root.
#
# The existing master already contains the GBD rates and World Bank context.
# Nordic duration and source-coverage records are retained processed inputs.
#
# The publication runner assigns output_dir and log_dir inside a fresh run
# beneath run_root. Leave these destinations unset in the tracked configuration.

inputs <- list(
  schema_version = 1L,
  mode = "canonical",
  external_mode = "cleaned_sources",
  source_metadata = "config/source_metadata.R",

  run_root = "outputs/publication_runs",
  output_dir = NA_character_,
  log_dir = NA_character_,

  files = list(
    country_definitions = "data_clean/country_dictionary.csv",
    master = "data_clean/analysis_master_mm_europe_2000_2022.csv",
    comparators = "data_clean/gbd_controls_master_europe_2000_2022.csv",
    globocan_clean = "data_clean/globocan_2022_mm_europe.csv",
    ecis_clean = "data_clean/ecis_prevalence_2020_mm_europe.csv",
    nordic_duration = "data_reference/source_duration_counts.csv",
    source_coverage = "data_reference/table_s1_country_inclusion_source_availability.csv"
  )
)
