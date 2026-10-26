# The shifting burden of multiple myeloma in Europe
# 09. Region-adjusted expenditure associations with the separate components
# Exploratory HC3 intervals are conditional on GBD point estimates.

source("scripts/01_project_setup.R")
master <- readr::read_csv(here::here("data_clean", "analysis_master_mm_europe_2000_2022.csv"), show_col_types = FALSE)
check_rate_panel(master)
check_cohort_dictionary(master, country_dictionary)
both <- as.data.frame(master[master$sex == "Both", ])
health <- both[both$year == 2022 & is.finite(both$health_exp_pc_ppp_observed) &
                 both$health_exp_pc_ppp_observed > 0, ]
health$log_expenditure <- log(health$health_exp_pc_ppp_observed)
component_fits <- bind_rows(lapply(c("yll_rate", "yld_rate", "incidence_rate", "prevalence_rate", "yll_yld_ratio"), function(outcome) {
  health$response <- log(health[[outcome]])
  fit <- lm(response ~ log_expenditure + region, data = health)
  coefficients <- lmtest::coeftest(fit, vcov. = sandwich::vcovHC(fit, type = "HC3"))
  intervals <- lmtest::coefci(fit, vcov. = sandwich::vcovHC(fit, type = "HC3"))
  data.frame(outcome = outcome, n_countries = nobs(fit),
             estimate = coefficients["log_expenditure", 1],
             conf_low = intervals["log_expenditure", 1],
             conf_high = intervals["log_expenditure", 2],
             scope = "Exploratory region-adjusted association conditional on GBD point estimates")
}))
write_table(component_fits, "expenditure_component_associations.csv")
