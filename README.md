# Multiple myeloma burden trajectories in Europe, 2000-2022

This repository contains analysis code and documentation for a secondary analysis of multiple myeloma burden in 39 European countries from 2000 to 2022, using Global Burden of Disease (GBD) 2023 estimates.

The primary outcomes are age-standardised years of life lost (YLL) and years lived with disability (YLD). The study examines European and regional summaries alongside the joint changes in these components within countries. The YLL:YLD ratio and YLD share of disability-adjusted life-years (DALYs) are secondary measures of burden composition. Additional outcomes include incidence, prevalence, mortality and DALY rates.

**Maintained by:** Max Mendez-Lopez  
**Contact:** Max.MendezLopez(at)h-och.ch

## Data sources

| Source | Role |
|---|---|
| GBD 2023 | Annual age-standardised estimates for multiple myeloma and the comparator diseases, pancreatic cancer and chronic myeloid leukaemia |
| World Bank | National population, current health expenditure per capita in PPP-adjusted international dollars and nominal US dollars, and GDP per capita in constant PPP-adjusted international dollars |
| GLOBOCAN 2022 | Incidence and mortality estimates for cross-source comparisons |
| ECIS/EUROCARE-6 | Source-reported national prevalence estimates for the 2020 comparison |
| NORDCAN release 9.6 | Prevalence by time since an ICD-10 C90 diagnosis in Denmark, Finland, Iceland, Norway and Sweden |

PPP denotes purchasing power parity.

## Study panels

| Analysis | Countries | Definition |
|---|---:|---|
| Primary multiple myeloma analysis | 39 | Complete annual estimates for 2000-2022 |
| Population-weighted summaries | 39 | National population data available for all 23 years |
| Disease comparisons | 38 | Common multiple myeloma, pancreatic cancer and chronic myeloid leukaemia panel; Romania excluded |
| Baseline expenditure groups | 38 | Observed PPP expenditure in 2000; Montenegro excluded |
| Cross-sectional PPP expenditure analysis | 38 | Observed PPP expenditure in 2022; Ukraine excluded |
| Complete-period expenditure groups | 37 | Observed PPP expenditure for all 23 years; Montenegro and Ukraine excluded |
| Nominal-expenditure and GDP sensitivities in 2022 | 39 | Alternative economic exposures |
| GBD-GLOBOCAN comparisons | 39 | Incidence and mortality in 2022 |
| GBD-ECIS prevalence comparison | 30 | Complete pairs of age-standardised prevalence estimates in 2020 |
| Nordic diagnosis-duration prevalence | 5 | ICD-10 C90 in the five Nordic countries listed above |

The primary master contains 897 country-year records for each GBD sex category: Both, Female and Male, giving 2691 records in total. Both-sex estimates provide the primary summaries. Female and male estimates support sex-specific analyses.

European and regional summaries give each country equal weight. Weighting sensitivities use annual national populations or population fixed at its 2000 value. Country ratios and shares are calculated before averaging; composition calculated from weighted component rates is retained separately. Population-weighted summaries of national age-standardised rates are not reconstructed pooled European age-standardised rates.

## Repository structure

| Location | Purpose |
|---|---|
| `R/` | Reusable functions for quality checks, source reconciliation, supplementary analyses, expenditure grouping, model inference and diagnosis-duration prevalence |
| `scripts/` | Runnable data-processing and analysis steps |
| `config/` | Source-extraction metadata and comparability settings |
| `docs/` | Analysis decisions, data-source documentation, variable definitions and validation records |
| `data_raw/` | Local source exports |
| `data_clean/` | Locally generated analytical datasets and tracked country metadata |
| `data_reference/` | Local supporting source snapshots, including NORDCAN inputs |
| `outputs/` | Generated results and selected tracked documentation |
| `reports/` | Quarto reproducibility-report source and locally rendered reports |

## Data availability and source records

Raw downloads, analytical CSVs and NORDCAN sources are excluded from Git. Reproduction requires the corresponding local inputs. The tracked country metadata and documentation describe the analysis framework but do not constitute the complete analytical dataset.


The GBD reconstruction uses:

- `data_raw/gbd/Dataset_complete.csv`
- `data_raw/gbd/gbd_mm_full_v2xx.csv`

The supplementary export supplies Romanian records after reconciliation of shared point estimates and uncertainty bounds.

The principal processed inputs and masters are:

- `data_clean/gbd_master_mm_europe_2000_2022.csv`
- `data_clean/analysis_master_mm_europe_2000_2022.csv`
- `data_clean/world_bank_country_context.csv`
- `data_clean/globocan_2022_mm_europe.csv`
- `data_clean/ecis_prevalence_2020_mm_europe.csv`

GBD and ECIS settings are recorded in [config/source_metadata.R](config/source_metadata.R).

Supporting documentation:

- [Data sources](docs/data_sources.md)
- [Analysis decisions](docs/analysis_decisions.md)
- [Variable dictionary](docs/variable_dictionary.md)
- [Data rebuild validation, 6 December 2026](docs/data_rebuild_validation_2026-12-06.md)

### Required NORDCAN source files

Script 14 requires these six saved files in `data_reference/`:

- `duration_multicountry_nordcan_v96.csv`
- `duration_multicountry_nordcan_v96_prevalence.json`
- `duration_multicountry_nordcan_v96_cancer_dictionary.json`
- `duration_multicountry_nordcan_v96_app.js`
- `duration_multicountry_nordcan_v96_table.js`
- `duration_multicountry_source_manifest.csv`

These are local analysis inputs; public downloads of these retained snapshots are not provided by this repository.

## Running the existing workflow

Run commands from the repository root. Package requirements are declared in the scripts and their shared setup file, `scripts/01_project_setup.R`. Additional dependencies include `clubSandwich` for script 11 and `jsonlite` for script 14.

Script 02 also requires the two GBD source exports listed above.

### Full source-processing sequence

When rebuilding the cleaned inputs from their corresponding sources, the existing sequence is:

```bash
Rscript --vanilla scripts/02_import_gbd.R
Rscript --vanilla scripts/03_import_globocan_ecis_prevalence.R
Rscript --vanilla scripts/04b_build_gbd_controls_master.R
Rscript --vanilla scripts/04c_world_bank_health_exp.R
Rscript --vanilla scripts/05_build_master_dataset.R
```

### Analysis scripts

After the required processed inputs are available, the existing analysis sequence is:

```bash
Rscript --vanilla scripts/06_analysis_main.R
Rscript --vanilla scripts/07_extract_key_numbers.R
Rscript --vanilla scripts/08_additional_burden_checks.R
Rscript --vanilla scripts/09_expenditure_component_associations.R
Rscript --vanilla scripts/11_model_inference_review.R
Rscript --vanilla scripts/14_duration_prevalence_comparison.R
Rscript --vanilla scripts/23_expenditure_tertile_trajectories.R
```

| Script | Role and principal outputs |
|---|---|
| [06_analysis_main.R](scripts/06_analysis_main.R) | Main burden analyses, aggregation sensitivity, country changes, model-based summaries and figures; `outputs/tables/` and `outputs/figures/` |
| [07_extract_key_numbers.R](scripts/07_extract_key_numbers.R) | Key numbers derived from tables produced by script 06 |
| [08_additional_burden_checks.R](scripts/08_additional_burden_checks.R) | Additional summaries and full-period and shorter-period comparisons; `outputs/additional/` |
| [09_expenditure_component_associations.R](scripts/09_expenditure_component_associations.R) | Component-level expenditure associations; `outputs/tables/expenditure_component_associations.csv` |
| [11_model_inference_review.R](scripts/11_model_inference_review.R) | Paired country endpoints, country-clustered intervals and model sensitivity; `outputs/inference/` |
| [14_duration_prevalence_comparison.R](scripts/14_duration_prevalence_comparison.R) | Nordic five-to-ten-year prevalence counts, shares and age-standardised rates; `outputs/duration_prevalence/` |
| [23_expenditure_tertile_trajectories.R](scripts/23_expenditure_tertile_trajectories.R) | Separate baseline and complete-period expenditure groups, coverage, assignments, trajectories and baseline endpoint summaries; `outputs/tables/` and `outputs/figures/` |

Scripts 08, 11 and 14 write `LATEST.txt` pointers in their respective output locations.


## Interpretation

- Country trajectory categories describe the signs of changes in point estimates. They are not tests of statistically established change or ratings of health-system performance.
- A falling YLL:YLD ratio or increasing YLD share does not establish longer survival, treatment benefit or improved care quality. Both components require separate interpretation.
- Health expenditure provides national context. The ecological associations do not establish causal effects or measure individual treatment access.
- GLOBOCAN and ECIS comparisons describe associations across countries. They do not establish agreement in absolute values or validate GBD YLL and YLD.
- Nordic diagnosis-duration prevalence describes the population alive after diagnosis. It does not estimate individual survival probabilities or disability burden.
- Model confidence intervals are conditional on GBD point estimates. Propagating GBD source uncertainty through derived ratios, shares and changes would require matched source uncertainty draws.

## Contributors

Max Mendez-Lopez conceived the study, performed the analysis, and drafted the manuscript. Dor D. Abelman critically reviewed the statistical methods and analysed the data. Max Mendez-Lopez and Dor D. Abelman verified the data sources. Thomas Lehmann contributed to the clinical interpretation of the findings. All authors contributed to manuscript revision and had access to the study data.
