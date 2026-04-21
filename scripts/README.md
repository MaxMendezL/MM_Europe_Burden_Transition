# Multiple Myeloma European Burden Transition
Reproducible analysis pipeline for studying multiple myeloma burden in Europe, with a focus on the shift from fatal to chronic burden, regional inequality, and cross-source validation using Global Burden of Disease (GBD), GLOBOCAN, and European Cancer Information System (ECIS) data.

## Project aim
This project examines whether Europe has experienced an unequal transition in multiple myeloma burden between 2000 and 2022, moving away from predominantly fatal burden toward a greater chronic burden.

The main analytical backbone uses age-standardised GBD estimates for incidence, prevalence, deaths, DALY, YLL, and YLD. External data sources are used to strengthen interpretation:
- **GLOBOCAN 2022** for cross-sectional benchmarking of incidence and mortality
- **ECIS prevalence 2020** for validation of the non-fatal burden signal
- **ECIS historical registry data** for selected-country trend visualisation and registry-based sensitivity support

## Analytical concept
The core summary metric is the **Fatal-to-chronic burden ratio** = "YLL rate/YLD rate": Lower values indicate a shift away from fatal burden and toward chronic or survivorship-related burden.
Additional metrics include:
- YLD share of disability-adjusted life-years
- Mortality-to-incidence ratio
- Incidence and mortality benchmarking across sources
- External validation of non-fatal burden using ECIS prevalence

## Data sources
Raw Data must be downloaded separately from the original Sources.

How To run: 
### 1. GBD
Used for the primary longitudinal analysis. 
Expected file:
- "data_raw/gbd/gbd_mm_full_v2.csv" or compatible alternative naming handled by the import script
  
Usage:
- age-standardised estimates
- years 2000–2022
- sexes: both, male, female
- measures: incidence, prevalence, deaths, disability-adjusted life-years, years of life lost, years lived with disability
- metrics: number, rate

### 2. GLOBOCAN 2022
Used for same-year cross-sectional benchmarking of incidence and mortality.
Expected files in "data_raw/globocan/":
- "dataset-inc-both-sexes-in-2022-multiple-myeloma.csv"
- "dataset-mort-both-sexes-in-2022-multiple-myeloma.csv"
- "dataset-inc-male-in-2022-multiple-myeloma.csv"
- "dataset-inc-female-in-2022-multiple-myeloma.csv"
- "dataset-mort-male-in-2022-multiple-myeloma.csv"
- "dataset-mort-female-in-2022-multiple-myeloma.csv"

### 3. ECIS prevalence
Used for prevalence validation.
Expected file:
- prevalence-by-country summary CSV inside "data_raw/ecis/" or "data_raw/ECIS/". This source is treated as **2020 prevalence**, not 2022.

### 4. ECIS historical registry data
Used for registry-based selected-country trend figures.
Expected file:
- "data_raw/ECIS/ecis_historical_data.csv"
  or equivalent path adapted in the ECIS historical script

### 5. Scripts
Script overview
- 01_project_setup.R: Loads packages, creates folders, defines helper functions, and writes the country dictionary used across the pipeline.
- 02_import_gbd.R: Imports and cleans GBD data, restricts to age-standardised observations, standardises country names and sex labels, and creates the main GBD master dataset for 2000–2022.
- 03_import_globocan_ecis_prevalence.R: Imports and cleans GLOBOCAN 2022 incidence and mortality data, and cleans ECIS prevalence data for prevalence validation.
- 04_ecis_historical_selected_countries_figure.R: Reads the full ECIS historical registry dataset, filters to multiple myeloma incidence and mortality, aggregates selected countries, and creates the registry-based trend figure.
- 05_build_master_dataset.R: Constructs the analysis-ready merged datasets.
- 06_analysis_main.R: Runs the main analyses and creates figures and tables.
- 07_extract_key_numbers.R: Extracts headline numbers for manuscript writing and exports short drafting notes.


Reproducibility notes
Raw data are not included in this repository.
File paths assume the project is run from the repository root.
Some outputs depend on optional locally available files, such as country-level covariates.
The repository is intended to provide a transparent and versioned record of the analytical workflow as it evolves.
Intended manuscript framing

The working interpretation of this project is that multiple myeloma burden in Europe is undergoing an unequal transition from fatal burden toward chronic burden, with important regional and country heterogeneity.

GBD provides the main comparable European time series. GLOBOCAN provides cross-sectional benchmarking. ECIS adds prevalence validation and registry-based historical context.

Contact: Max Mendez-Lopez, Max.MendezLopez(at)h-och.ch

Repository maintained by Max Mendez-Lopez.
