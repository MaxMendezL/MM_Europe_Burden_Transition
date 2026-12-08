# Data sources
This project uses publicly available epidemiological and contextual data sources. Raw source files are not redistributed when users are expected to obtain them directly from the original provider. Processed analysis-ready datasets are provided to support reproducibility of the analyses and figures.

## Global Burden of Disease Study
Used for the primary longitudinal analysis of multiple myeloma burden in Europe between 2000 and 2022.

Data used:

- age-standardised rates
- all-age numbers
- years 2000-2022
- sexes: both, male, female
- measures: incidence, prevalence, deaths, DALYs, YLLs, and YLDs
- metrics: number and rate

Role in analysis:

- Europe-wide burden trajectories
- country-level trajectories
- regional comparisons
- sex-stratified analyses
- YLL:YLD ratio
- YLD share of DALYs

## GLOBOCAN 2022
Used for cross-sectional benchmarking of incidence and mortality estimates in 2022.

Role in analysis:

- comparison of country-level incidence estimates against GBD
- comparison of country-level mortality estimates against GBD
- external plausibility check of the fatal burden signal

## European Cancer Information System
Used for prevalence triangulation and selected registry-based historical context.

Role in analysis:

- comparison of prevalence estimates against GBD
- external triangulation of the non-fatal burden signal
- selected-country historical registry-based trend visualisation

## World Bank contextual indicators
Used for country-level contextual analyses involving health expenditure and related system-level indicators.

## NORDCAN

The duration-specific analysis uses NORDCAN version 9.6 (30 June 2026), retrieved on 1 October 2026, for Denmark, Finland, Iceland, Norway and Sweden. It selects year-end prevalence for ICD-10 C90 in 2000–2022. Five-to-ten-year counts and European 2013 age-standardised rates are calculated as cumulative ten-year minus five-year prevalence; shares use ten-year prevalence as the denominator. Source snapshots, the readable CSV and checksums are reconciled by script 14.

Larønningen S et al. NORDCAN: Cancer Incidence, Mortality, Prevalence and Survival in the Nordic Countries. Version 9.6 (30.06.2026). Association of the Nordic Cancer Registries; Cancer Registry of Norway. 2026. [Database](https://nordcan.iarc.fr/en/database); [definitions and methods](https://nordcan.iarc.fr/en/additional-information?tab=2).


## Notes
Raw data should be obtained from the original providers.

The country-clustered sensitivity uses the CR2 covariance estimator and Satterthwaite degrees of freedom implemented in [clubSandwich](https://jepusto.github.io/clubSandwich/articles/panel-data-CRVE.html). Expenditure-component models use [HC3 covariance estimates](https://sandwich.r-forge.r-project.org/reference/vcovHC.html). These intervals are conditional on GBD point estimates.
