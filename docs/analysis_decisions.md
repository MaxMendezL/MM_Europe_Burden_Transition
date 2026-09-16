# Analysis decisions

## Study period

The primary analysis covers 2000-2022.

## Country inclusion

Countries were included according to the European country definitions used in this project. Country definitions and regional groupings are provided in `data_clean/country_definitions.csv`.

## Primary data source

The Global Burden of Disease Study was used as the primary longitudinal data source because it provides comparable country-year estimates across Europe.

## Main burden metric

The main summary metric is the YLL:YLD ratio:

`YLL rate / YLD rate`

This ratio is interpreted as a fatal-to-non-fatal burden ratio. Lower values indicate a smaller relative contribution of premature mortality compared with disability-related burden.

## Interpretation of the YLL:YLD ratio

The YLL:YLD ratio is not interpreted as a direct measure of survival, chronicity, access to treatment, or health-system performance in isolation.

It is interpreted together with:

- YLL rates
- YLD rates
- DALYs
- prevalence
- mortality
- incidence
- external benchmarking against GLOBOCAN
- external triangulation against ECIS prevalence data
- contextual country-level indicators

## Regional analyses

Regional analyses use the project-specific country grouping file. Region-level estimates are used descriptively to summarise broad geographic patterns and should not be interpreted as causal regional effects.

## External triangulation

GLOBOCAN and ECIS are used to assess whether the main GBD-based findings are directionally plausible when compared with independent or registry-based data sources.

## Raw data

Raw source files are not redistributed in this repository. Processed analysis-ready datasets are provided for reproducibility, together with scripts and documentation.