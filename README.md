# Multiple myeloma burden trajectories in Europe, 2000-2022

This repository contains analysis code and documentation for a secondary analysis of multiple myeloma burden in 39 European countries from 2000 to 2022, using Global Burden of Disease (GBD) 2023 estimates.

The primary outcomes are age-standardised years of life lost (YLL) and years lived with disability (YLD). The study examines European and regional summaries alongside the joint changes in these components within countries. The YLL:YLD ratio and YLD share of disability-adjusted life-years (DALYs) are secondary measures of burden composition. Additional outcomes include incidence, prevalence, mortality and DALY rates.

**Maintained by:** Max Mendez-Lopez  

**Contact:** Max.MendezLopez(at)h-och.ch

## Publication workflow and validation

The current publication workflow validates the configured processed inputs, runs the complete statistical analysis including country-clustered models, and exports numerical results as CSV files. Its entry points are [24_run_publication.R](scripts/24_run_publication.R) and [25_verify_publication.py](scripts/25_verify_publication.py).

The maintainer completed the analysis and retained-reference verification locally on 7 December 2026:

| Check | Result |
|---|---:|
| Validated input products | 6 |
| Generated analysis files passing integrity checks | 46/46 |
| Retained-reference comparisons passed | 35/35 |
| Finite numerical values compared | 27,784 |
| Files without direct retained numerical references | 11 |
| Explanatory annotation differences recorded separately | 10 |

The reference comparisons check row identifiers, numerical values, missingness, scientific labels and eligibility flags. The 11 files without direct retained numerical references are identified in the verification report. This establishes reproduction of the retained results under the declared checks; it does not independently validate upstream source estimates or every generated output.

See the [workflow checkpoint](docs/publication_workflow_status_2026-12-07.md) for the completed run identifiers, report location and remaining development work. The validated entry points cover input assembly and statistical CSV outputs. Automated rendering of all publication figures and tables is outside this entry-point workflow.

**Input requirements:** the analytical inputs and frozen verification-reference bundle are local prerequisites and are not distributed in this repository. See [data availability](#data-availability-and-source-records) and the [run instructions](#running-the-validated-publication-workflow).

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
| `data_clean/` | Locally generated analytical datasets and country metadata |
| `data_reference/` | Local supporting source snapshots and retained verification references |
| `outputs/` | Generated results and selected tracked documentation |
| `reports/` | Quarto reproducibility-report source and locally rendered reports |

## Data availability and source records

This repository provides analysis code, analytical definitions and workflow documentation. Raw downloads, analytical estimate CSVs, NORDCAN source snapshots, the retained verification-reference bundle and run-specific output records are excluded from Git. A fresh checkout therefore requires the corresponding local inputs before the full analysis or reference verification can run.

The exact processed inputs and retained reference snapshots used for the reported validation are held locally by the maintainer. Source documentation is provided in [docs/data_sources.md](docs/data_sources.md). For questions about access to those snapshots and reproduction of the reported run, contact Max.MendezLopez(at)h-och.ch. Public download links for these local snapshots are not provided by this repository.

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

- [Publication workflow checkpoint, 7 December 2026](docs/publication_workflow_status_2026-12-07.md)

### NORDCAN source files for the individual script 14 workflow

Script 14 requires these six saved files in `data_reference/`:

- `duration_multicountry_nordcan_v96.csv`

- `duration_multicountry_nordcan_v96_prevalence.json`

- `duration_multicountry_nordcan_v96_cancer_dictionary.json`

- `duration_multicountry_nordcan_v96_app.js`

- `duration_multicountry_nordcan_v96_table.js`

- `duration_multicountry_source_manifest.csv`

These are local inputs for script 14; public downloads of these retained snapshots are not provided by this repository. The validated publication runner uses the prepared duration-count and source-coverage CSVs listed in the next section.

## Running the validated publication workflow

Run commands from the repository root after obtaining the required input snapshots. The successful run used `mode = "canonical"` in [config/publication_inputs.R](config/publication_inputs.R): it assembles the prepared master and supporting inputs listed below. It does not repeat every original raw-source extraction.

### Software

The analysis requires R with `dplyr`, `tidyr`, `sandwich` and `clubSandwich`. Install missing packages explicitly before running the workflow:

```bash
Rscript --vanilla -e 'needed <- c("dplyr", "tidyr", "sandwich", "clubSandwich"); absent <- needed[!vapply(needed, requireNamespace, logical(1), quietly = TRUE)]; if (length(absent)) install.packages(absent, repos = "https://cloud.r-project.org")'
```

The verifier requires Python 3.8 or later and uses only the Python standard library. The R runner records package versions and session information for each run; the verifier records its Python version and executable.

### Explicit input paths

The tracked configuration selects these files:

| Input | Configured path |
|---|---|
| Country dictionary | `data_clean/country_dictionary.csv` |
| Prepared analysis master | `data_clean/analysis_master_mm_europe_2000_2022.csv` |
| Comparator inputs | `data_clean/gbd_controls_master_europe_2000_2022.csv` |
| Cleaned GLOBOCAN estimates | `data_clean/globocan_2022_mm_europe.csv` |
| Cleaned ECIS prevalence | `data_clean/ecis_prevalence_2020_mm_europe.csv` |
| Prepared Nordic duration counts | `data_reference/source_duration_counts.csv` |
| Retained source-coverage record | `data_reference/table_s1_country_inclusion_source_availability.csv` |

Source declarations are read from [config/source_metadata.R](config/source_metadata.R). The run records these declarations; unresolved source settings remain explicitly unverified.

Reference verification additionally requires the unchanged local folder `data_reference/publication_reference_2026-12-06/`, containing the 35 retained reference CSVs and `reference_manifest.json`. The verifier authenticates that manifest and the original reference-file checksums.

### Execute the analysis

An optional file and configuration preflight is available:

```bash
Rscript --vanilla scripts/24_run_publication.R --mode check
```

Run the complete analysis, including input validation and country-clustered models:

```bash
Rscript --vanilla scripts/24_run_publication.R --mode analysis
```

The runner prints the new run directory under `outputs/publication_runs/`. Within that run it creates `inputs/`, `input_audit/` and `analysis/`, together with execution records, code/input checksums and software information. Successful completion is reported as `Run status: analysis_completed`.

### Verify against the retained results

Replace `<run-id>` below with the exact directory name printed by the completed analysis run:

```bash
python3 scripts/25_verify_publication.py --run-dir "outputs/publication_runs/<run-id>"
```

The verifier checks all 46 expected analysis files against their completion manifest and compares the 35 contracted reference tables. Floating-point comparisons use `abs(actual - reference) <= 1e-8 + 1e-7 * abs(reference)`. Missingness and scientific labels must agree; discrete country counts, year fields, duration categories and group codes are checked exactly. Differences in the three explanatory annotation columns named in the frozen contract are recorded separately.

A successful comparison prints `Verification status: passed`. Each verification attempt writes a new `verification_report.json` inside the selected analysis run. The original analysis record remains a record of the analysis stage; the subsequent verification report records reference-comparison status.

## Running the existing workflow

The source-processing and individual analysis scripts are retained below. Their separate commands and output locations are distinct from the validated publication runner described above.

Run commands from the repository root. Package requirements are declared in the scripts and their shared setup file, `scripts/01_project_setup.R`. Additional dependencies include `clubSandwich` for script 11 and `jsonlite` for script 14.

Script 02 also requires the two GBD source exports listed above.

### Processing Scripts

When rebuilding the cleaned inputs from their corresponding sources, the existing sequence is:

scripts/02_import_gbd.R

scripts/03_import_globocan_ecis_prevalence.R

scripts/04b_build_gbd_controls_master.R

scripts/04c_world_bank_health_exp.R

scripts/05_build_master_dataset.R

### Analysis scripts

After the required processed inputs are available, the existing analysis sequence is:

scripts/06_analysis_main.R

scripts/07_extract_key_numbers.R

scripts/08_additional_burden_checks.R

scripts/09_expenditure_component_associations.R

scripts/11_model_inference_review.R

scripts/14_duration_prevalence_comparison.R

scripts/23_expenditure_tertile_trajectories.R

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
