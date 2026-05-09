# Multiple Myeloma Burden Transition
Reproducible analysis pipeline to analyle the changing burden of multiple myeloma in Europe with a focus on the shift from fatal to chronic burden and   inequality. The Analysis uses the Global Burden of Disease (GBD) Dataset, and validates the results with the GLOBOCAN and European Cancer Information System (ECIS) data.

# Aim
This project examines whether Europe has experienced an unequal transition in multiple myeloma burden between 2000 and 2022, moving away from predominantly fatal burden toward a more chronic burden.

The main analysis involves age-standardised GBD estimates for incidence, prevalence, deaths, DALY, YLL, and YLD. External data sources are used to strengthen interpretation:
- GLOBOCAN 2022 for cross-sectional benchmarking of incidence and mortality
- ECIS prevalence 2020 for validation of the non-fatal burden signal
- ECIS historical registry data for selected-country trend visualisation and registry-based sensitivity support

# Analytical concept
The summary metric is the **Fatal-to-chronic burden ratio** = "YLL rate/YLD rate", with lower values indicating a shift away from fatal burden and towards chronic-related burden.
Additional analysis include:
- YLD share of disability-adjusted life-years
- Mortality-to-incidence ratio
- Incidence and mortality benchmarking across sources
- External validation of non-fatal burden using ECIS prevalence

# Data sources
Original Data sources are provided here and must be downloaded separately. These are freely downloadable. 

How to use: 
## 1. GBD
Used for the primary longitudinal analysis. 
- age-standardised estimates
- years 2000–2022
- sexes: both, male, female
- measures: incidence, prevalence, deaths, disability-adjusted life-years, years of life lost, years lived with disability
- metrics: number, rate

## 2. GLOBOCAN 2022
Used for cross-sectional benchmarking of incidence and mortality (for the year 2022).

## 3. ECIS prevalence and historical registry data
Used for prevalence validation. At the Time of Analysis, available Data was from the Year 2020. 
Used for registry-based selected-country trend figures.


## Notes
- Raw data are not included in this repository, only processed Data.
- The working interpretation of this project is that multiple myeloma burden in Europe is undergoing an unequal transition from fatal burden toward chronic burden, with important regional and country heterogeneity.
- GBD provides the main comparable European time series. GLOBOCAN provides cross-sectional benchmarking. ECIS adds prevalence validation and registry-based historical context.

# Contact: Max Mendez-Lopez, Max.MendezLopez(at)h-och.ch
Maintained by Max Mendez-Lopez.
