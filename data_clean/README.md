# Cleaned and processed data

This folder contains cleaned and analysis-ready datasets generated from publicly available source data.

Raw source files are not redistributed in this repository. Users should obtain raw data from the original providers and use the scripts in `/scripts` to reproduce these files.

Key files include:

- `country_dictionary.csv`: country definitions and European regional classification used in the analysis.
- `gbd_long_mm_europe_2000_2022.csv`: cleaned long-format GBD estimates for multiple myeloma in Europe.
- `gbd_master_mm_europe_2000_2022.csv`: main cleaned GBD dataset used for burden analyses.
- `analysis_master_mm_europe_2000_2022.csv`: analysis-ready dataset used for primary results.
- `globocan_2022_mm_europe.csv`: cleaned GLOBOCAN 2022 country-level data.
- `ecis_prevalence_2020_mm_europe.csv`: cleaned ECIS prevalence data for external triangulation.
- `world_bank_country_context.csv`: country-level contextual indicators.
- `world_bank_country_rankings.csv`: country rankings used for inequality analyses.

Some files are intermediate outputs used for validation, benchmarking, or figure generation.
