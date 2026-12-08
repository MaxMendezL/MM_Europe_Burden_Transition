# Multiple myeloma burden trajectories in Europe, 2000-2022

Analysis code and documentation for a study of multiple myeloma burden in **39 European countries**, using Global Burden of Disease (GBD) 2023 estimates for 2000-2022.

The primary outcomes are age-standardised years of life lost (YLL) and years lived with disability (YLD). The study examines how these components changed across countries and regions. The YLL:YLD ratio and YLD share of disability-adjusted life-years (DALYs) describe burden composition.

Primary summaries give each country equal weight. Supporting analyses examine sex differences, population weighting, health expenditure, comparator diseases and external sources. Disease comparisons use a common 38-country panel, excluding Romania. Detailed definitions and exclusions are described in the [analysis decisions](docs/analysis_decisions.md).

**Maintained by:** Max Mendez-Lopez  
**Contact:** Max.MendezLopez(at)h-och.ch

## Data sources

| Source | Use |
|---|---|
| GBD 2023 | Multiple myeloma burden and comparison with pancreatic cancer and chronic myeloid leukaemia |
| World Bank | Population, health expenditure and GDP |
| GLOBOCAN 2022 | Incidence and mortality comparisons |
| ECIS/EUROCARE-6 | National prevalence estimates for the 2020 comparison |
| NORDCAN release 9.6 | Prevalence by time since an ICD-10 C90 diagnosis in Denmark, Finland, Iceland, Norway and Sweden |

See [data sources](docs/data_sources.md) and the [variable dictionary](docs/variable_dictionary.md) for the source definitions and analytical variables.

## Data availability

The repository contains code and documentation. The analytical datasets, source snapshots and saved reference results needed for a complete rerun are held separately and are not distributed here. **Downloading this repository alone is therefore insufficient to reproduce the complete analysis.**

The required input paths are listed in [config/publication_inputs.R](config/publication_inputs.R). They include the prepared master dataset, country dictionary, comparator data, cleaned GLOBOCAN and ECIS inputs, Nordic duration counts and the source-coverage record. Reference verification also requires the local folder `data_reference/publication_reference_2026-12-06/`.

Contact the maintainer for questions about access to the exact input snapshots and saved references used in the reported analysis.

## Run the analysis

Run commands from the repository root after the required input files are available.

**Software:** R with `dplyr`, `tidyr`, `sandwich` and `clubSandwich`. Checking the results also requires Python 3.8 or later; no additional Python packages are needed.

### 1. Generate the statistical results

```bash
Rscript --vanilla scripts/24_run_publication.R --mode analysis
```

This validates the prepared inputs and runs the statistical analysis, including the country-clustered models. It creates a new folder under `outputs/publication_runs/` and prints its location. Successful completion is reported as `Run status: analysis_completed`.

### 2. Check the results against the saved references

Replace `<run-id>` with the folder name printed by the completed analysis:

```bash
python3 scripts/25_verify_publication.py --run-dir "outputs/publication_runs/<run-id>"
```

A successful comparison prints `Verification status: passed`. The detailed report is saved inside that run folder. Software versions and the files used are recorded automatically.

These commands produce and check statistical CSV outputs. They do not render the complete publication figure and table package. Earlier source-processing and individual analysis scripts are retained in `scripts/`.

## Verification completed on 7 December 2026

The complete R analysis ran successfully. All **46 generated files** passed integrity checks, and **35/35 comparisons with saved reference results** passed. The remaining 11 files have no direct retained numerical reference. Differences in identified explanatory-text columns were recorded separately.

The [workflow checkpoint](docs/publication_workflow_status_2026-12-07.md) records the run, comparison results and remaining work. The earlier [39-country rebuild record](docs/data_rebuild_validation_2026-12-06.md) documents the data rebuild. Reproducing saved results does not independently validate the upstream source estimates.

## Where to find things

| Folder | Contents |
|---|---|
| `R/` | Statistical functions and data checks |
| `scripts/` | Data preparation and analysis scripts |
| `config/` | Input paths and source settings |
| `docs/` | Methods, data definitions and validation records |
| `outputs/` | Locally generated results |

## Interpretation

- Country trajectory categories describe the signs of changes in point estimates. They are not tests of statistically established change or ratings of health-system performance.
- A falling YLL:YLD ratio or increasing YLD share does not establish longer survival, treatment benefit or improved care quality. Both components require separate interpretation.
- Health expenditure provides national context. The ecological associations do not establish causal effects or measure individual treatment access.
- GLOBOCAN and ECIS comparisons describe associations across countries. They do not establish agreement in absolute values or validate GBD YLL and YLD.
- Nordic diagnosis-duration prevalence describes the population alive after diagnosis. It does not estimate individual survival probabilities or disability burden.
- Model confidence intervals are conditional on GBD point estimates. Propagating GBD source uncertainty through derived ratios, shares and changes would require matched source uncertainty draws.

## Contributors

Max Mendez-Lopez conceived the study, performed the analysis, and drafted the manuscript. Dor D. Abelman critically reviewed the statistical methods and analysed the data. Max Mendez-Lopez and Dor D. Abelman verified the data sources. Thomas Lehmann contributed to the clinical interpretation of the findings. All authors contributed to manuscript revision and had access to the study data.
