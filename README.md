# Multiple Myeloma Burden Transition in Europe
Reproducible analysis pipeline to examine the changing burden of multiple myeloma in Europe, with a focus on the shift from fatal to non-fatal burden and regional inequality.
The primary analysis uses Global Burden of Disease (GBD) estimates. GLOBOCAN 2022 and European Cancer Information System (ECIS) data are used for external benchmarking and triangulation.

# Aim
We examined whether Europe has experienced an unequal transition in multiple myeloma burden between 2000 and 2022, moving from predominantly premature-mortality burden toward a greater relative contribution of non-fatal, survivorship-associated burden.
The main analysis uses age-standardised GBD estimates for incidence, prevalence, deaths, disability-adjusted life-years (DALYs), years of life lost (YLLs), and years lived with disability (YLDs). External data sources are used to strengthen interpretation:
- GLOBOCAN 2022 for cross-sectional benchmarking of incidence and mortality
- ECIS prevalence 2020 for external triangulation of the non-fatal burden signal
- ECIS historical registry data for selected-country trend visualisation and registry-based contextual support

# Analysis
The main summary metric is the **YLL/YLD ratio**, calculated as:
`age standardised YLL rate/age standardised YLD rate`
This ratio is interpreted as a fatal-to-non-fatal burden ratio. Lower values indicate a smaller relative contribution of premature mortality compared with disability-related burden. The ratio is interpreted together with YLL rates, YLD rates, DALYs, prevalence, mortality, and external registry-based sources; it is not interpreted as a direct measure of survival or chronicity in isolation.

Additional analyses include:
- YLD share of disability-adjusted life-years
- mortality-to-incidence ratio
- incidence and mortality benchmarking across sources
- external triangulation of non-fatal burden using ECIS prevalence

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
Used for prevalence triangulation and selected registry-based historical context.

Role in analysis:
- external triangulation of the non-fatal burden signal using prevalence estimates
- selected-country registry-based trend visualisation where available


# Contact: Max Mendez-Lopez, Max.MendezLopez(at)h-och.ch
Maintained by Max Mendez-Lopez.
