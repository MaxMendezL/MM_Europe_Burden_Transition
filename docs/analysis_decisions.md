# Analysis decisions

## Study period and countries

The study covers multiple myeloma in 39 European countries during 2000-2022. Country definitions and regional groupings are listed in `data_clean/country_definitions.csv`. Primary analyses use both sexes combined; sex-specific analyses are supplementary.

## Primary data and outcomes

GBD 2023 provides the primary longitudinal estimates. The primary outcomes are age-standardised rates of years of life lost (YLL) and years lived with disability (YLD) per 100,000 population, examined together.

Secondary measures describe burden composition:

- YLL:YLD ratio: `YLL rate / YLD rate`.
- YLD share of DALYs (%): `100 * YLD rate / (YLL rate + YLD rate)`.

Incidence, mortality, DALYs and GBD ten-year prevalence are additional secondary outcomes.

## European and regional summaries

Primary summaries give each country equal weight. Ratios and shares are calculated within each country before averaging. Percentage changes in these summaries compare the endpoint means; they are not averages of country-specific percentage changes. Population-weighted summaries are sensitivity analyses.

Regional summaries describe geographic patterns and do not estimate causal regional effects.

## Interpretation and uncertainty

The ratio and share describe the relative composition of health loss. They do not directly measure survival, chronicity, treatment access or health-system performance. A falling ratio can accompany different combinations of increasing or decreasing YLL and YLD.

Country trajectory categories reflect the directions of changes in point estimates, not statistically established changes. Model confidence intervals are conditional on the GBD point estimates; matched source uncertainty draws were unavailable, so source-estimate uncertainty was not propagated.

## Disease comparisons

Multiple myeloma, chronic myeloid leukaemia and pancreatic cancer are compared on the same 38-country panel. Romania is excluded because its comparator estimates were unavailable.

## Health expenditure

Baseline expenditure groups use observed current health expenditure per capita, adjusted for purchasing power parity (PPP), in 2000 and remain fixed over time. They include 38 countries, excluding Montenegro. Cross-sectional PPP expenditure analyses for 2022 include 38 countries, excluding Ukraine. These primary expenditure analyses do not impute missing PPP values.

Expenditure associations are ecological and do not establish treatment effects or causal effects of healthcare spending.

## External-source comparisons

GLOBOCAN 2022 provides incidence and mortality comparisons with GBD. ECIS/EUROCARE-6 provides complete prevalence for comparison with GBD ten-year prevalence in 2020. These comparisons describe cross-country associations; they do not establish agreement in absolute values or validate GBD YLL and YLD estimates. Differences in age standardisation, case definitions and prevalence duration are considered when interpreting them.

## Nordic diagnosis-duration prevalence

NORDCAN release 9.6 provides complementary registry-based evidence from five Nordic countries. Five-to-ten-year prevalence after an ICD-10 C90 diagnosis is calculated as cumulative ten-year minus five-year prevalence. Its share uses ten-year prevalence as the denominator.

These measures describe the population alive after diagnosis. They do not estimate individual survival probabilities or disability burden.
