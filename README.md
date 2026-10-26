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
- `scripts/02_import_gbd.R`
- `scripts/05_build_master_dataset.R`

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


# Additional figures and tables

Run from the project root using the existing processed analysis files in `data_clean/`:

```sh
Rscript scripts/06_analysis_main.R
Rscript scripts/07_extract_key_numbers.R
Rscript scripts/08_additional_burden_checks.R
Rscript scripts/09_expenditure_component_associations.R
Rscript scripts/11_model_inference_review.R
Rscript scripts/14_duration_prevalence_comparison.R
Rscript scripts/23_expenditure_tertile_trajectories.R
```

The additional scripts require `clubSandwich` (script 11) and `jsonlite` (script 14), alongside the packages used by the original analysis. Install missing packages before running.

| Script | Figures and tables |
|---|---|
| 06 | Updated Figures 1–4 and S3–S4; aggregation sensitivity, country changes and modelled endpoint changes |
| 07 | Manuscript numbers using the table filenames produced by script 06 |
| 08 | Full-period and shorter-period comparisons in `outputs/additional/` |
| 09 | `outputs/tables/expenditure_component_associations.csv` |
| 11 | Paired country endpoints, country-clustered intervals and model sensitivity in `outputs/inference/` |
| 14 | Nordic five-to-ten-year prevalence counts, shares and age-standardised rates in `outputs/duration_prevalence/` |
| 23 | Baseline and full-period expenditure-group trajectories, assignments, coverage and endpoint tables |

Scripts 08 and 11 write a `LATEST.txt` pointer to their completed output folder. Script 14 also writes a `LATEST.txt` pointer. Figures from scripts 06 and 23 are in `outputs/figures/`; their tables are in `outputs/tables/`.

To rebuild the processed data, run scripts 02, 03, 04b, 04c and 05 in that order before the commands above. Script 01 is sourced by the analysis scripts. The original historical ECIS script remains optional. `config/source_metadata.R` records the source settings. The GBD import also needs `data_raw/gbd/gbd_mm_full_v2xx.csv` to restore Romania after reconciling shared estimates and bounds.

Script 14 needs six saved NORDCAN files in `data_reference/`: `duration_multicountry_nordcan_v96.csv`, `duration_multicountry_nordcan_v96_prevalence.json`, `duration_multicountry_nordcan_v96_cancer_dictionary.json`, `duration_multicountry_nordcan_v96_app.js`, `duration_multicountry_nordcan_v96_table.js` and `duration_multicountry_source_manifest.csv`. Raw downloads, processed analysis CSVs and these source snapshots are supplied separately and excluded from Git.

The primary GBD panel contains 39 countries; disease comparisons use the common 38-country panel. Weighting sensitivities average country ratios and shares under each weighting scheme; ratios of mean component rates are reported separately. Model intervals are conditional on GBD point estimates, and covariance flags remain beside the model changes. Joint source uncertainty requires matched GBD draws. The Nordic duration results cover five countries and ICD-10 C90. Expenditure results describe country-level associations.
