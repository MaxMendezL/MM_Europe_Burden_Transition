# Multiple Myeloma Burden Transition
Reproducible analysis pipeline to analyle the changing burden of multiple myeloma in Europe with a focus on the shift from fatal to chronic burden and   inequality. The Analysis uses the Global Burden of Disease (GBD) Dataset, and validates the results with the GLOBOCAN and European Cancer Information System (ECIS) data.

# Aim
This project examines whether Europe has experienced an unequal transition in multiple myeloma burden between 2000 and 2022, moving away from predominantly fatal burden toward a more chronic burden.

The main analysis involves age-standardised GBD estimates for incidence, prevalence, deaths, DALY, YLL, and YLD. External data sources are used to strengthen interpretation:
- GLOBOCAN 2022 for cross-sectional benchmarking of incidence and mortality
- ECIS prevalence 2020 for validation of the non-fatal burden signal
- ECIS historical registry data for selected-country trend visualisation and registry-based sensitivity support

# Analytical concept
The summary metric is the **Fatal-to-chronic burden ratio** = "YLL rate/YLD rate", with lower values indicating a shift away from fatal burden and towards chronic-related burden.
Additional analysis include:
- YLD share of disability-adjusted life-years
- Mortality-to-incidence ratio
- Incidence and mortality benchmarking across sources
- External validation of non-fatal burden using ECIS prevalence

# Data sources

This project uses publicly available data sources. Raw source files are not redistributed when users are expected to obtain them directly from the original provider. Processed analysis-ready datasets are provided to support reproducibility of the analyses and figures.

## 1. Global Burden of Disease Study

Used for the primary longitudinal analysis.

Data type:
- age-standardised rates
- all-age numbers
- years 2000–2022
- sexes: both, male, female
- measures: incidence, prevalence, deaths, disability-adjusted life-years, years of life lost, years lived with disability
- metrics: number and rate

Role in analysis:
- primary Europe-wide and country-level burden trajectories
- regional comparisons
- sex-stratified analyses
- YLL:YLD ratio and YLD share of DALYs

Processing scripts:
- `scripts/01_import_gbd.R`
- `scripts/03_prepare_analysis_dataset.R`

## 2. GLOBOCAN 2022
Used for cross-sectional benchmarking of incidence and mortality in 2022.

Role in analysis:
- comparison of country-level incidence and mortality estimates against GBD
- external plausibility check of the fatal burden signal

## 3. European Cancer Information System
Used for prevalence validation and selected registry-based historical context.

Role in analysis:
- validation of the non-fatal burden signal using prevalence estimates
- selected-country registry-based trend visualisation where available

## Notes
- Raw data are not included in this repository.
- Processed data are provided for reproducibility.
- Users should cite the original data providers when reusing or extending the analysis.
- Country definitions and regional groupings are defined in `country_definitions.csv`.

# Contact: Max Mendez-Lopez, Max.MendezLopez(at)h-och.ch
Maintained by Max Mendez-Lopez.
