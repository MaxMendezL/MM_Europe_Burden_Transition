# Multiple myeloma burden trajectories in Europe, 2000-2022

Analysis code and documentation for a study of multiple myeloma burden in **39 European countries**, using Global Burden of Disease (GBD) 2023 estimates for 2000-2022.

The primary outcomes are age-standardised years of life lost (YLL) and years lived with disability (YLD). The study examines how these components changed across countries and regions. The YLL:YLD ratio and YLD share of disability-adjusted life-years (DALYs) describe burden composition.

Primary summaries give each country equal weight. Supporting analyses examine sex differences, population weighting, health expenditure, comparator diseases and external sources. Disease comparisons use a common 38-country panel, excluding Romania. Detailed definitions and exclusions are described in the [analysis decisions](docs/analysis_decisions.md).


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

The repository include the prepared master dataset, country dictionary, comparator data, cleaned GLOBOCAN and ECIS inputs, Nordic duration counts and the source-coverage record. 


**Software:** R with `dplyr`, `tidyr`, `sandwich` and `clubSandwich`. Checking the results also requires Python 3.8 or later; no additional Python packages are needed.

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

**Maintained by:** Max Mendez-Lopez  
**Contact:** Max.MendezLopez(at)h-och.ch
