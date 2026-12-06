# Data rebuild validation - 6 December 2026

## Checkpoint metadata

| Item | Recorded value |
|---|---|
| Validation date | 6 December 2026 |
| Branch | publication-reorganisation |
| Code revision used for the rebuild | 37d7ccd9822dfae58afb133491a4b76d78ea7d2b |
| Working tree before adding this record | Clean |
| Scope | GBD source reconciliation, rebuilt country panels, primary descriptive results and the ECIS paired-sample check |

The validation date records this reconstruction. It is not a source-download date. The original creation dates of the two earlier master files were not established.

## Preserved state and reconstruction

Before rebuilding, the GBD master and analysis master each contained 38 countries, with Romania absent and 874 observations per sex category. Copies of both files were preserved and their SHA-256 checksums matched the originals.

Backup directory: private_work/before_gbd_rebuild_20261206/data_clean/

The existing import script already contained the source-reconciliation step and the planned-panel check. The configured supplementary export was present, the country dictionary included 39 countries including Romania, and no config/source_metadata.local.R override file was present.

The following existing scripts were then run from the repository root:

    Rscript --vanilla scripts/02_import_gbd.R
    Rscript --vanilla scripts/05_build_master_dataset.R

The second script used the retained cleaned World Bank, GLOBOCAN and ECIS files. It joined World Bank context to the GBD master by country and year with a left join, preserving the GBD panel and recording analysis-specific eligibility separately.

## GBD source reconciliation

The reconciliation report recorded:

| Check | Result |
|---|---:|
| Shared measure records compared | 15 318 |
| Added Romanian measure records | 414 |
| Maximum absolute difference in point estimates | 0 |
| Maximum absolute difference in lower uncertainty bounds | 0 |
| Maximum absolute difference in upper uncertainty bounds | 0 |

These agreement checks apply to the matched records. The 414 Romanian records correspond to 23 years, three sex categories and six measures.

The reconciled raw GBD table contained 51 336 rows. The selected study panel contained 16 146 age-standardised rate records: 39 countries x 23 years x three sex categories x six measures. GBD number estimates were unavailable in this export.

The rebuilt wide GBD master contained 2691 country-sex-year records: 897 for each of Both, Female and Male, including 69 Romanian records. The saved analysis master also contained 2691 records. Checks of the saved files confirmed the expected country-sex-year grid and no duplicate keys.

## Verified data eligibility

| Panel | Countries | Coverage or exclusion |
|---|---:|---|
| Primary GBD panel | 39 | Complete 2000-2022 country-sex-year grid |
| Population weighting | 39 | Positive population values for all 23 years |
| Observed PPP expenditure in 2000 | 38 | Montenegro excluded |
| Observed PPP expenditure in 2022 | 38 | Ukraine excluded |
| Observed PPP expenditure in all 23 years | 37 | Montenegro and Ukraine excluded |
| Nominal expenditure sensitivity in 2022 | 39 | Positive sensitivity exposure available |
| GDP sensitivity in 2022 | 39 | Positive exposure available |

PPP eligibility was checked using health_exp_pc_ppp_observed. Nominal-expenditure eligibility was checked using health_exp_pc_nominal_sensitivity; GDP eligibility used gdp_pc_ppp_constant. These checks establish data availability for each panel.

## Verified primary descriptive results

These are equal-country summaries for both sexes combined in the 39-country panel. Rates are age-standardised and expressed per 100 000 population. Country ratios and shares were averaged after their calculation within countries.

The table retains the precision printed in the validation output. Percentage changes were calculated from the unrounded endpoint means.

| Outcome | 2000 | 2022 | Relative change (%) |
|---|---:|---:|---:|
| YLL rate | 47.41853 | 43.95905 | -7.29563 |
| YLD rate | 1.79901 | 2.29698 | +27.68063 |
| Mean country YLL:YLD ratio | 32.07603 | 23.52420 | -26.66114 |
| Mean country YLD share (%) | 3.37103 | 4.67379 | +38.64569 |
| DALY rate | 49.21754 | 46.25604 | -6.01718 |
| Incidence rate | 3.03248 | 3.38187 | +11.52160 |
| Prevalence rate | 9.19318 | 12.24996 | +33.25051 |
| Mortality rate | 2.20844 | 2.15890 | -2.24291 |

These results agree with the manuscript at its reported precision. The YLD-share change is a relative percentage change; its absolute increase is approximately 1.30 percentage points.

Country classifications based on unrounded component changes were:

| Country pattern | Countries |
|---|---:|
| YLL decreased and YLD increased | 20 |
| Both components increased | 16 |
| Both components decreased | 3 |
| YLL increased and YLD decreased | 0 |
| At least one component unchanged | 0 |

The YLL:YLD ratio decreased in all 39 countries.

## ECIS paired-sample check

The investigator confirmed that the saved 2020 comparison file contained 39 country rows and 30 complete pairs of age-standardised prevalence estimates. Pair eligibility required finite values for both prevalence_rate and ecis_prevalence_asr.

The confirmed correlations were approximately 0.714 for Pearson correlation and 0.709 for Spearman correlation. They are recorded here at three decimal places. These are cross-country associations between source-specific prevalence estimates.

## Scope of this checkpoint

This record covers the data reconstruction, data eligibility and descriptive checks listed above. Regression and longitudinal model outputs, publication figures and publication tables were not rebuilt at this checkpoint. Existing statistical review flags require their own documented resolution.

## SHA-256 manifest

### Preserved master files before rebuilding

Paths in this table are relative to private_work/before_gbd_rebuild_20261206/.

| File | SHA-256 |
|---|---|
| data_clean/gbd_master_mm_europe_2000_2022.csv | f6551d178706b5b1d050caccb07d94b138b98dc3e8c6f335d356d96eb285892d |
| data_clean/analysis_master_mm_europe_2000_2022.csv | d18bcfc6e3fd622d28bc33208d63e348de86fbce6b8f2e02333b70345728155f |

### Current input and output files

Paths in this table are relative to the repository root.

| File | SHA-256 |
|---|---|
| data_raw/gbd/Dataset_complete.csv | 5cf2705375282fd11bff463f2d056ebddfee1ff8c6a8c8cabd9b77b6c7046687 |
| data_raw/gbd/gbd_mm_full_v2xx.csv | 9137f01eff9b18ceb1769886ba69c74cd51f7c7ecec06e4f4bc93aff3c88c54c |
| data_clean/world_bank_country_context.csv | 69823f748d85fd79caada0c0e9f7dda28fad1652cd8b6aab4c50e047ad1f0910 |
| data_clean/globocan_2022_mm_europe.csv | 9060a9983390099cb2652ad2de52024de3cdcb519846d1eb953af50ee0ee4740 |
| data_clean/ecis_prevalence_2020_mm_europe.csv | 03e0a2d3972856a03a7fe598a84bc0a81ec5c03af20827abd410fdf49168a4b1 |
| data_clean/country_dictionary.csv | 139e3aa665f6559d0df43fd0afbb995bc664fd6b01417eac6eddc33ed0eb3c7b |
| data_clean/gbd_master_mm_europe_2000_2022.csv | c397907676df506b1919c9579e62c4bf85c65d4d2af132ebe051bf16335a3e51 |
| data_clean/analysis_master_mm_europe_2000_2022.csv | 57686b930747f529cab7dfbea850ca2e68c08e266d87b19e1b77e2722b471f30 |
| data_clean/comparison_2020_prevalence_sources.csv | 9a7670d8fec512d7f580f27f46f5310e92548e5dafdcbd91d07c1a47ad8a9f07 |
| outputs/tables/gbd_export_reconciliation.csv | 37e7434cec43055f6d14e1d756081876cac0e0cec29fd51782f7423e46f418d3 |

GBD = Global Burden of Disease; ECIS = European Cancer Information System; PPP = purchasing power parity; DALY = disability-adjusted life-year; YLL = years of life lost; YLD = years lived with disability.
